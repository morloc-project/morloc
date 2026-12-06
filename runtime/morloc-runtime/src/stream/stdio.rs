use super::*;

pub use morloc_runtime_types::stdio_proto::{
    STDIO_KIND_STDIN, STDIO_KIND_STDOUT, STDIO_KIND_STDERR,
};

/// Whether the process that opened a claim, `pid` with start stamp
/// `opener_start_time` (0 when unknown), may still be running. Errs toward
/// alive, so a live owner is never reclaimed.
pub(super) fn stdio_owner_is_alive(pid: u32, opener_start_time: u64) -> bool {
    morloc_runtime_types::process::alive(pid, opener_start_time)
}

/// The registry's online self-heal for a stale/corrupt stdio claim. If the
/// set claim `existing` is unrecoverable garbage (its handle unpacks to an
/// out-of-range/freed/non-stdio slot) or its owning process is gone, clear
/// it so a fresh open can proceed, and return true. A claim held by THIS
/// process, or by a live other process, is left intact so a genuine
/// double-open still errors.
///
/// Without this a leaked or corrupt claim would wedge every @stdout open
/// until the daemon restarts.
pub(super) fn try_reclaim_stale_stdio_claim(
    claim: &std::sync::atomic::AtomicI64,
    existing: i64,
) -> bool {
    use std::sync::atomic::Ordering;
    let (gen_claim, slot_idx) = unpack_handle(existing);
    let slot = match slot_ref(slot_idx) {
        Some(s) => s,
        // Handle unpacks to an out-of-range slot: it cannot correspond to
        // any live owner. Clear it directly.
        None => {
            return claim
                .compare_exchange(existing, STDIO_UNCLAIMED, Ordering::AcqRel, Ordering::Acquire)
                .is_ok();
        }
    };
    let dead_owner = {
        let Ok(_guard) = SlotGuard::lock_any(slot) else { return false };
        if claim.load(Ordering::Acquire) != existing {
            // Someone else changed the claim under us; the caller re-loads.
            return false;
        }
        let gen_now = current_gen(slot);
        let slot_ok = slot.state.load(Ordering::Acquire) == SLOT_STATE_OPEN_SHARED
            && slot.is_stdio.get() != 0
            && gen_now == gen_claim;
        if !slot_ok {
            // Claim points at a freed / reused / non-stdio slot: garbage.
            return claim
                .compare_exchange(existing, STDIO_UNCLAIMED, Ordering::AcqRel, Ordering::Acquire)
                .is_ok();
        }
        !is_this_process(slot.opener_pid.get(), slot.opener_pid_start_time.get())
            && !stdio_owner_is_alive(slot.opener_pid.get(), slot.opener_pid_start_time.get())
    };
    // A dead owner's stream is finished, which clears the claim.
    dead_owner
        && finish_stream(slot_idx, gen_claim, morloc_runtime_types::packet::FOOTER_STATUS_PAUSED as u32).is_ok()
}

/// Open one of stdin/stdout/stderr as a stream handle. The nexus is
/// the sole owner of fd 0/1/2; this call registers a slot that routes
/// `mlc_next` / `mlc_write` through the pool-nexus socket rather than
/// opening any fd of its own.
///
/// `kind` must be `MLC_KIND_ISTREAM` for `STDIO_KIND_STDIN`, or
/// `MLC_KIND_OSTREAM` for `STDIO_KIND_STDOUT` / `STDIO_KIND_STDERR`.
/// Any other pairing is a caller bug.
///
/// Uniqueness across every pool attached to this nexus: the shared
/// header carries three `AtomicI64` claim slots. Second open of the
/// same stdio kind returns a generation-mismatch-shaped error
/// pointing at "already opened."
pub fn open_stdio(kind: u8, stdio_kind: u8, schema_str: &str)
    -> Result<i64, MorlocError>
{
    open_stdio_in(kind, stdio_kind, schema_str, stdout_mode())
}

pub(crate) fn open_stdio_in(kind: u8, stdio_kind: u8, schema_str: &str, mode: StdoutMode)
    -> Result<i64, MorlocError>
{
    use std::sync::atomic::Ordering;

    // The declared schema is published to the nexus, which compares it
    // against the schema on each incoming packet. A pool passes the
    // compiler's hint-bearing string and the wire never carries hints,
    // so store the canonical form.
    let stdout = kind == MLC_KIND_OSTREAM && stdio_kind == STDIO_KIND_STDOUT;
    // DAEMON-15
    if stdout && mode == StdoutMode::Refused {
        return Err(MorlocError::Other(
            "@stdout is not available to a call served by a daemon or an MCP server: \
             its output would not reach the caller. Run this command from the command line."
                .into(),
        ));
    }
    let schema_owned = if schema_str.is_empty() {
        String::new()
    } else {
        morloc_runtime_types::schema::canonical_schema_str(schema_str)?
    };
    let staged = stdout && mode == StdoutMode::Stage;
    let schema_str: &str = &schema_owned;

    // Pool processes attach lazily; without this, the first stdio open
    // from a pool sees a null REGISTRY_BASE and stdio_claim_slot
    // returns None. Idempotent + cheap on the fast path.
    registry_bootstrap()?;

    let claim = stdio_claim_slot(stdio_kind).ok_or_else(|| {
        MorlocError::Other(format!(
            "open_stdio: unknown stdio_kind {}", stdio_kind,
        ))
    })?;

    // Best-effort pre-check so the common "already open" case avoids
    // burning a slot allocation. The real gate is the CAS below. If the
    // claim is set but stale/corrupt (dead owner, or a garbage handle),
    // reclaim it so a fresh open can proceed instead of wedging forever.
    let mut existing = claim.load(Ordering::Acquire);
    if existing != STDIO_UNCLAIMED && try_reclaim_stale_stdio_claim(claim, existing) {
        existing = claim.load(Ordering::Acquire);
    }
    if existing != STDIO_UNCLAIMED {
        // Not reclaimed => a live owner (this process, or another). Report
        // the owner pid so a genuine wedge is diagnosable in the field.
        let (_g, owner_idx) = unpack_handle(existing);
        let owner_pid = slot_ref(owner_idx).map(|s| s.opener_pid.get()).unwrap_or(0);
        return Err(MorlocError::Other(format!(
            "@{} already open in this nexus (handle {:#x}, owner pid {}); \
             at most one open per stdio kind is allowed",
            stdio_kind_name(stdio_kind), existing, owner_pid,
        )));
    }

    // Pre-parse schema so the pool and the nexus (which parses the same
    // string in mlc_stdio_build_stream_header) agree on the stream
    // header's byte length. That length seeds body_start / cursor so
    // the subpacket_entries we accumulate carry meaningful stream-
    // position offsets (matches on-disk offsets for a naive `> file`
    // redirect; still meaningful as a stream position on pipes).
    // The schema string is the value schema `[a]` -- streams are
    // list-shaped and the on-disk metadata must match the wire data.
    let value_schema_parsed = stdio_value_schema(kind, schema_str)?;
    if kind == MLC_KIND_OSTREAM && !schema_str.is_empty() {
        reject_non_list_stream_schema(
            &value_schema_parsed, "open_stdio", stdio_kind_name(stdio_kind),
        )?;
    }
    let stdio_body_start: u64 = if kind == MLC_KIND_OSTREAM {
        morloc_runtime_types::packet::make_stream_header_block(
            &value_schema_parsed,
        )?.len() as u64
    } else {
        0
    };

    // Mint a call_id if the caller has not set one, before the slot is
    // allocated and tagged with it, so the post-dispatch stdio reclaim
    // (pool_reclaim_stdio_after_dispatch) can match this slot. The nexus
    // dispatch always pre-sets a call_id, so this only fires in pool
    // processes, and only when a stdio handle is opened.
    if current_call_id() == CALL_ID_NO_SWEEP {
        set_current_call_id(generate_call_id());
    }
    let (slot_idx, slot, guard) = allocate_slot_cas()?;

    // OStream stdio slots buffer writes through the same pipeline as
    // file-backed OStreams; they need a real write_buffer. IStream
    // stdio slots pull sub-packets straight from the RPC and don't
    // need one.
    let want_write_buffer = kind == MLC_KIND_OSTREAM;

    let (new_gen, ()) = publish_new(&guard, |pending| {
        let sentinel = match stdio_kind {
            STDIO_KIND_STDERR => STDIO_SENTINEL_ERR,
            _ => STDIO_SENTINEL_STD,
        };
        let path_rel = pending.hold(shm_copy_bytes(sentinel.as_bytes())?);
        let schema_rel = pending.hold(shm_copy_bytes(schema_str.as_bytes())?);
        let (buf_rel, buf_size) = if want_write_buffer {
            let buf_bytes = read_write_buffer_bytes_env();
            let buf_abs = crate::shm::shmalloc(first_write_buffer(buf_bytes))?;
            (pending.hold(crate::shm::abs2rel(buf_abs)?), buf_bytes)
        } else {
            (shm_types_crate::RELNULL, 0)
        };
        // OStream stdio slots grow a shared subpacket_entries array
        // just like file-backed OStreams, so `@close`'s final footer
        // can carry a real index. Offsets are stream-position, not fd
        // position; they're accurate whenever the consumer starts
        // reading from the beginning of the emitted output (the
        // `> file` case).
        if kind == MLC_KIND_OSTREAM {
            ready_slot_queue(&guard)?;
        }
        let idx_rel = shm_types_crate::RELNULL;
        Ok((SlotInit {
            kind,
            stdio_kind: Some(stdio_kind),
            staged,
            path: (pending.own(path_rel), sentinel.len() as u32),
            schema: (pending.own(schema_rel), schema_str.len() as u32),
            entries: (pending.own(idx_rel), 0),
            body_start: stdio_body_start,
            cursor: stdio_body_start,
            buffer: (pending.own(buf_rel), buf_size as u64),
            ..Default::default()
        }, ()))
    })?;
    let handle = pack_handle(new_gen, slot_idx);

    // Real uniqueness gate. If we lose the race, roll back the slot.
    if claim.compare_exchange(
        STDIO_UNCLAIMED, handle, Ordering::AcqRel, Ordering::Acquire,
    ).is_err() {
        release_slot_locked(&guard);
        return Err(MorlocError::Other(format!(
            "@{} already open in this nexus; at most one open per \
             stdio kind is allowed", stdio_kind_name(stdio_kind),
        )));
    }
    drop(guard);
    // SLOT-16
    if kind == MLC_KIND_OSTREAM {
        if let Err(e) = crate::custody::adopt(handle) {
            if let Ok(guard) = SlotGuard::lock_any(slot) {
                if slot_generation_is(slot, new_gen) {
                    release_slot_locked(&guard);
                }
            }
            return Err(e);
        }
    }

    install_process_local_slot(handle, stdio_local(new_gen, value_schema_parsed, kind));
    Ok(handle)
}

pub(super) fn stdio_value_schema(kind: u8, schema_str: &str) -> Result<Schema, MorlocError> {
    if schema_str.is_empty() {
        Ok(Schema::primitive(SerialType::Nil))
    } else if kind == MLC_KIND_OSTREAM {
        parse_schema(schema_str).map_err(|e| MorlocError::Schema(format!(
            "open_stdio: unparseable schema '{}': {}", schema_str, e,
        )))
    } else {
        Ok(parse_schema(schema_str).unwrap_or_else(|_| Schema::primitive(SerialType::Nil)))
    }
}

pub(super) fn stdio_local(generation: u64, value_schema: Schema, kind: u8) -> ProcessLocalSlot {
    let elem_schema = if kind == MLC_KIND_OSTREAM && value_schema.serial_type != SerialType::Nil {
        value_schema.parameters[0].clone()
    } else {
        value_schema.clone()
    };
    ProcessLocalSlot::new(generation, value_schema, elem_schema, 0)
}

pub(super) fn stdio_kind_name(k: u8) -> &'static str {
    match k {
        STDIO_KIND_STDIN  => "stdin",
        STDIO_KIND_STDOUT => "stdout",
        STDIO_KIND_STDERR => "stderr",
        _ => "?stdio",
    }
}

/// Return the stdio kind of `handle`, or `Ok(None)` if the handle
/// refers to a file-backed slot. Verifies the generation only; does
/// NOT check opener PID -- both pool-side ops and the nexus's RPC
/// dispatch call this to route by kind, and the nexus is never the
/// opener. Callers on the pool side that need the fork-boundary gate
/// must additionally call `verify_stdio_opener_pid`.
pub fn shared_handle_stdio_kind(handle: i64) -> Result<Option<u8>, MorlocError> {
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "shared_handle_stdio_kind: slot index {} out of range", slot_idx,
    )))?;
    let (is_stdio, kind) = versioned_read(slot, gen_claim, |s| Ok((s.is_stdio.get(), s.stdio_kind.get())))?
        .ok_or_else(|| MorlocError::Other(format!(
            "shared_handle_stdio_kind: handle {:#x} names a closed stream", handle,
        )))?;
    Ok((is_stdio != 0).then_some(kind))
}

/// SLOT-16: standard input is read only by the process that opened it.
pub fn verify_stdio_opener_pid(handle: i64) -> Result<(), MorlocError> {
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "verify_stdio_opener_pid: slot index {} out of range", slot_idx,
    )))?;
    let gen_now = current_gen(slot);
    if gen_now != gen_claim {
        return Err(MorlocError::Other(format!(
            "verify_stdio_opener_pid: generation mismatch (claim {}, slot {})",
            gen_claim, gen_now,
        )));
    }
    let opener = slot.opener_pid.get();
    let me = std::process::id();
    if !is_this_process(opener, slot.opener_pid_start_time.get()) {
        return Err(MorlocError::Other(format!(
            "standard input is read only by the process that opened it (PID {}); this is PID {}",
            opener, me,
        )));
    }
    Ok(())
}
/// True for the stdin fd-0 aliases. `@open` on stdin routes an IStream
/// through the nexus RPC channel (the pool does not own fd 0) and rejects
/// IFile (a pipe is not seekable). The nexus only ever emits the
/// `/dev/stdin` sentinel, but a user may type any alias, so recognize all.
pub(crate) fn is_stdin_device(path: &str) -> bool {
    matches!(path, "/dev/stdin" | "/dev/fd/0" | "/proc/self/fd/0")
}

// DAEMON-15
pub(crate) fn served_stdio_path(path: &str) -> bool {
    serving() && names_server_stdio(path)
}

// DAEMON-15
pub(crate) fn names_server_stdio(path: &str) -> bool {
    path == STDIO_SENTINEL_STD || path == STDIO_SENTINEL_ERR || names_descriptor(std::path::Path::new(path))
}

pub(super) fn names_descriptor(path: &std::path::Path) -> bool {
    use std::io::ErrorKind;
    let mut p = path.to_path_buf();
    for _ in 0..40 {
        if is_descriptor_path(&p) {
            return true;
        }
        let (Some(dir), Some(name)) = (p.parent(), p.file_name()) else {
            return std::fs::canonicalize(&p).map_or(false, |c| is_descriptor_path(&c));
        };
        let dir = if dir.as_os_str().is_empty() { std::path::Path::new(".") } else { dir };
        let dir = match std::fs::canonicalize(dir) {
            Ok(d) => d,
            Err(e) if e.kind() == ErrorKind::NotFound => return false,
            Err(_) => return true,
        };
        let here = dir.join(name);
        if is_descriptor_path(&here) {
            return true;
        }
        match std::fs::read_link(&here) {
            Ok(target) => p = if target.is_relative() { dir.join(target) } else { target },
            Err(e) if e.kind() == ErrorKind::NotFound || e.raw_os_error() == Some(libc::EINVAL) => {
                return false
            }
            Err(_) => return true,
        }
    }
    true
}

pub(super) fn is_descriptor_path(p: &std::path::Path) -> bool {
    use std::path::Component;
    let mut parts = [""; 6];
    let mut n = 0;
    for c in p.components() {
        match c {
            Component::RootDir => {}
            Component::Normal(s) if n < parts.len() => {
                parts[n] = s.to_str().unwrap_or("");
                n += 1;
            }
            _ => return false,
        }
    }
    matches!(
        &parts[..n],
        ["dev", "stdin" | "stdout" | "stderr"]
            | ["dev", "fd", _]
            | ["proc", _, "fd", _]
            | ["proc", _, "task", _, "fd", _]
    )
}

pub(crate) fn served_stdio_error(path: &str) -> MorlocError {
    MorlocError::Other(format!(
        "'{}' names the server's own standard input or output, which a served call cannot use",
        path
    ))
}

/// Refuse `@open` on the `/dev/std{in,out,err}` paths. Opening them
/// as a regular file would race the nexus's own reads/writes on
/// fd 0/1/2. The user must route through `@stdin` / `@stdout` /
/// `@stderr` intrinsics instead.
pub(super) fn reject_dev_stdio_path(path: &str) -> Result<(), MorlocError> {
    if served_stdio_path(path) {
        return Err(served_stdio_error(path));
    }
    match path {
        "/dev/stdin" | "/dev/stdout" | "/dev/stderr" => Err(MorlocError::Other(
            format!(
                "@open '{}' is refused: opening stdio via a file path \
                 would race the nexus's own I/O on fd 0/1/2. Use the \
                 `@stdin` / `@stdout` / `@stderr` intrinsics instead.",
                path,
            ),
        )),
        _ => Ok(()),
    }
}

// SLOT-33: the level a batch of `write_level` is written at on a stream.
pub(super) fn written_level(is_stdio: bool, stdio_kind: u8, write_level: u8) -> u8 {
    if is_stdio && stdio_kind == STDIO_KIND_STDOUT {
        stdio_compression_override().unwrap_or(write_level)
    } else {
        write_level
    }
}

/// SLOT-33: the level the nexus recorded for stdout batches, or `None`
/// for the `@write` level.
pub fn stdio_compression_override() -> Option<u8> {
    use std::sync::atomic::Ordering;
    let base = REGISTRY_BASE.load(Ordering::Acquire);
    if base.is_null() {
        return None;
    }
    // SAFETY: SLOT-9: the registry stays mapped until `registry_teardown`.
    match unsafe { (*base).stdout_level.load(Ordering::Acquire) } {
        0 => None,
        n => Some(n - 1),
    }
}

/// SLOT-33: record the level stdout batches are written at.
pub fn set_stdout_level(level: Option<u8>) -> Result<(), MorlocError> {
    use std::sync::atomic::Ordering;
    registry_bootstrap()?;
    let base = REGISTRY_BASE.load(Ordering::Acquire);
    if base.is_null() {
        return Err(MorlocError::Other("the stream registry is not mapped".into()));
    }
    let stored = match level {
        None => 0,
        Some(l) => {
            morloc_runtime_types::compression::CompressionLevel::from_u8(l)
                .map_err(|_| MorlocError::Other(format!("compression level {l} is out of range")))?;
            l + 1
        }
    };
    // SAFETY: SLOT-9: the registry stays mapped until `registry_teardown`.
    unsafe { (*base).stdout_level.store(stored, Ordering::Release) };
    Ok(())
}
