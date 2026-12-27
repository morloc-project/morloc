use super::*;

/// This process's start stamp: with the pid, it names this process even
/// after the pid is reused. 0 when unknown.
pub(super) fn read_pid_start_time() -> u64 {
    morloc_runtime_types::process::own_start_time()
}

// FORK-14: a pid alone names another process once reused, here or in another pid namespace.
pub(super) fn is_this_process(pid: u32, start: u64) -> bool {
    pid == std::process::id() && (start == 0 || start as u32 == morloc_runtime_types::process::token() as u32)
}

/// Pull the current dispatch's `call_id` from thread-local storage.
/// Returns `CALL_ID_NO_SWEEP` (= 0) if no call is active, which
/// means the slot will never be swept at the end of a call
/// (a deliberate no-op for handles opened outside a dispatch, e.g.
/// from unit tests).
pub(crate) fn current_call_id_for_open() -> u64 {
    current_call_id()
}

pub(super) fn current_call_id() -> u64 {
    CURRENT_CALL_ID.with(|c| c.get())
}

thread_local! {
    /// Per-thread current `call_id`. Set by the daemon dispatch loop
    /// at the start of a request; read by `@open` to tag freshly-allocated
    /// slots for the call sweep.
    static CURRENT_CALL_ID: std::cell::Cell<u64> = const { std::cell::Cell::new(CALL_ID_NO_SWEEP) };
}

/// Set the current thread's `call_id`. Called by the daemon dispatch
/// loop before invoking `morloc_eval`. Returns the previous value
/// so callers can restore on dispatch completion (which the dispatch
/// loop does explicitly so a panic during `morloc_eval` doesn't
/// leave the TLS in an inconsistent state).
pub fn set_current_call_id(new: u64) -> u64 {
    CURRENT_CALL_ID.with(|c| {
        let old = c.get();
        c.set(new);
        old
    })
}

/// Allocate an SHM-resident copy of `bytes` and return its RelPtr.
/// Used to publish path / schema strings into the slot's RelPtr
/// fields. The caller frees via `shfree(rel2abs(rel))` at slot close.
pub(super) fn shm_copy_bytes(bytes: &[u8]) -> Result<RelPtr, MorlocError> {
    // SAFETY: bytes is a live slice.
    let abs = unsafe { crate::shm::shmemcpy(bytes.as_ptr(), bytes.len()) }?;
    crate::shm::abs2rel(abs)
}

/// Allocate an SHM-resident copy of a `[SubpacketEntry]` array (used
/// for the IFile sub-packet entry array). Returns the RelPtr.
pub(super) fn shm_copy_entries_slice(
    slice: &[morloc_runtime_types::packet::SubpacketEntry],
) -> Result<RelPtr, MorlocError> {
    let bytes = unsafe {
        std::slice::from_raw_parts(
            slice.as_ptr() as *const u8,
            slice.len() * std::mem::size_of::<morloc_runtime_types::packet::SubpacketEntry>(),
        )
    };
    shm_copy_bytes(bytes)
}

pub(super) struct ReadIndex {
    pub(super) entries: Vec<morloc_runtime_types::packet::SubpacketEntry>,
    pub(super) element_count: u64,
}

pub(super) fn open_read_file(
    path: &str,
    kind: u8,
    index: impl FnOnce(&crate::stream_format::ParsedStreamFile, AbsPtr, u64) -> Result<ReadIndex, MorlocError>,
) -> Result<i64, MorlocError> {
    reject_dev_stdio_path(path)?;
    let (map_file, mmap_ptr, mmap_size) = mmap_file_readonly_keep(path)?;
    let mapping = crate::stream_format::Mapping::new(mmap_ptr, mmap_size);
    let identity = file_identity_of(&map_file);
    let origin = crate::origin::of_file(identity);
    let map_file = (kind == MLC_KIND_ISTREAM).then_some(map_file);
    let parsed = parse_stream_file(path, mmap_ptr, mmap_size)?;
    // SLOT-29
    parsed.refuse_failed(path)?;
    let index = index(&parsed, mmap_ptr, mmap_size)?;
    let istream = kind == MLC_KIND_ISTREAM;
    let published: &[morloc_runtime_types::packet::SubpacketEntry] = if istream { &[] } else { &index.entries };

    let (slot_idx, _, guard) = allocate_slot_cas()?;
    let (new_gen, ()) = publish_new(&guard, |pending| {
        let path_rel = pending.hold(shm_copy_bytes(path.as_bytes())?);
        let schema_rel = pending.hold(shm_copy_bytes(parsed.root.text().as_bytes())?);
        let idx_rel = if published.is_empty() {
            shm_types_crate::RELNULL
        } else {
            pending.hold(shm_copy_entries_slice(published)?)
        };
        Ok((SlotInit {
            kind,
            file: identity,
            path: (pending.own(path_rel), path.len() as u32),
            schema: (pending.own(schema_rel), parsed.root.text().len() as u32),
            entries: (pending.own(idx_rel), published.len() as u64),
            body_start: parsed.body_start,
            cursor: if istream { parsed.body_start } else { 0 },
            data_end: if istream { parsed.data_end } else { 0 },
            element_count: index.element_count,
            origin,
            ..Default::default()
        }, ()))
    })?;

    let (mmap_ptr, mmap_size) = mapping.into_raw();
    let mut local = ProcessLocalSlot::new(new_gen, parsed.root, parsed.elem_schema, read_cache_cap_env());
    local.mmap_ptr = mmap_ptr;
    local.mmap_size = mmap_size;
    local.map_file = map_file;
    local.subpacket_entries_local = index.entries;
    local.is_data_packet = parsed.is_data_packet;
    local.origin = origin;
    let handle = pack_handle(new_gen, slot_idx);
    install_process_local_slot(handle, local);
    Ok(handle)
}

// SLOT-30
pub(super) fn ifile_index(
    path: &str,
    parsed: &crate::stream_format::ParsedStreamFile,
    mmap_ptr: AbsPtr,
    mmap_size: u64,
) -> Result<ReadIndex, MorlocError> {
    if !parsed.is_data_packet && !parsed.final_footer {
        return Err(MorlocError::Other(format!(
            "@open IFile '{}': file is not cleanly closed (no final footer). \
             Open it as IStream to read it while it is written, or close it \
             with `morloc-nexus file --repair`.",
            path,
        )));
    }
    if !parsed.is_data_packet && crate::packet::verify_index_on_open() {
        crate::stream_format::verified_index(path, parsed, mmap_ptr, mmap_size)?;
    }
    Ok(ReadIndex { entries: parsed.subpacket_entries.clone(), element_count: parsed.element_count })
}

/// Open a file as `IFile` against the shared SHM registry.
pub fn open_ifile(path: &str) -> Result<i64, MorlocError> {
    open_read_file(path, MLC_KIND_IFILE, |parsed, mmap_ptr, mmap_size| {
        ifile_index(path, parsed, mmap_ptr, mmap_size)
    })
}

/// Open a file as `IStream` against the shared SHM registry. Unlike
/// IFile, IStream walks forward by byte cursor and works on
/// temp-footer files (writer in progress).
pub fn open_istream(path: &str) -> Result<i64, MorlocError> {
    open_istream_if(path, |_| Ok(()))
}

// SLOT-29
pub(super) fn open_finished_istream(path: &str) -> Result<i64, MorlocError> {
    open_istream_if(path, |parsed| {
        if parsed.is_data_packet || parsed.final_footer {
            return Ok(());
        }
        let why = if parsed.footer_damaged {
            "its footer is damaged"
        } else {
            "it has no final footer, so it is still being written, was never closed, or was cut short"
        };
        Err(MorlocError::Other(format!(
            "stream file '{path}' is not read whole: {why}. Close it before loading it, open it as an \
             IStream to read it while it is written, or keep its complete batches with \
             `morloc-nexus file --repair {path}`"
        )))
    })
}

fn open_istream_if(
    path: &str,
    accept: impl FnOnce(&crate::stream_format::ParsedStreamFile) -> Result<(), MorlocError>,
) -> Result<i64, MorlocError> {
    open_read_file(path, MLC_KIND_ISTREAM, |parsed, mmap_ptr, mmap_size| {
        accept(parsed)?;
        reject_non_list_stream_schema(parsed.root.tree(), "IStream open", path)?;
        unsafe {
            libc::madvise(mmap_ptr as *mut libc::c_void, mmap_size as usize, libc::MADV_SEQUENTIAL);
        }
        Ok(ReadIndex {
            // SLOT-29: counts come only from a final footer.
            entries: if parsed.final_footer { parsed.subpacket_entries.clone() } else { Vec::new() },
            element_count: parsed.element_count,
        })
    })
}

pub fn open_ostream_with_schema(
    path: &str,
    root: &Arc<SchemaRoot>,
) -> Result<i64, MorlocError> {
    reject_dev_stdio_path(path)?;
    reject_non_list_stream_schema(root.tree(), "OStream open", path)?;
    crate::custody::open(
        morloc_runtime_types::stdio_proto::OPEN_CREATE,
        &absolute_path(path)?,
        root,
    )
}

/// `path` resolved against this process's working directory, which the
/// custodian does not share.
pub(super) fn absolute_path(path: &str) -> Result<String, MorlocError> {
    let abs = std::path::absolute(path).map_err(MorlocError::Io)?;
    abs.into_os_string().into_string().map_err(|_| MorlocError::Other(format!(
        "stream path '{}' is not valid UTF-8", path,
    )))
}

/// Where a custodian starts writing a file it has locked.
pub(super) struct Resume {
    pub(super) cursor: u64,
    pub(super) body_start: u64,
    pub(super) entries: Vec<morloc_runtime_types::packet::SubpacketEntry>,
    pub(super) element_count: u64,
}

/// Open a file `OStream` in the custodian, for the process `(pid, start)`
/// in call `call_id`. `mode` is `stdio_proto::OPEN_CREATE` or `OPEN_APPEND`.
// SLOT-10
pub(crate) fn host_open(
    mode: u8,
    path: &str,
    root: &Arc<SchemaRoot>,
    pid: u32,
    start: u64,
    call_id: u64,
) -> Result<i64, MorlocError> {
    use morloc_runtime_types::stdio_proto::{OPEN_APPEND, OPEN_CREATE};
    reject_dev_stdio_path(path)?;
    let opener = (pid, start, call_id);
    let mut retried = false;
    loop {
        let res = match mode {
            OPEN_CREATE => host_create(path, root, opener),
            OPEN_APPEND => host_append(path, root, opener),
            other => return Err(MorlocError::Other(format!("unknown stream open mode {other}"))),
        };
        match res {
            Err(HostOpenError::Locked(e)) if !retried && finish_dead_openers_of(path) => {
                retried = true;
                let _ = e;
            }
            Err(HostOpenError::Locked(e)) | Err(HostOpenError::Other(e)) => return Err(e),
            Ok(h) => return Ok(h),
        }
    }
}

pub(super) enum HostOpenError {
    Locked(MorlocError),
    Other(MorlocError),
}

impl From<MorlocError> for HostOpenError {
    fn from(e: MorlocError) -> Self {
        HostOpenError::Other(e)
    }
}

pub(super) fn open_for_custody(path: &str, what: &str) -> Result<LockedFd, HostOpenError> {
    match open_locked_for_writing(path) {
        Ok(fd) => Ok(fd),
        Err(WriteOpenError::Open(e)) => Err(HostOpenError::Other(MorlocError::Io(e))),
        Err(WriteOpenError::Lock(why)) => Err(HostOpenError::Locked(MorlocError::Other(format!(
            "{} '{}': could not acquire exclusive flock: {}", what, path, why,
        )))),
    }
}

/// Finish the streams this custodian writes on `path`'s file whose opener
/// has died, as the kernel would have dropped a dead opener's lock. Returns
/// whether it finished any.
pub(super) fn finish_dead_openers_of(path: &str) -> bool {
    let Ok(meta) = std::fs::metadata(path) else { return false };
    let identity = {
        use std::os::unix::fs::MetadataExt;
        (meta.dev(), meta.ino())
    };
    let mut any = false;
    for (idx, gen) in crate::custody::hosted_slots() {
        let Some(slot) = slot_ref(idx) else { continue };
        if current_gen(slot) != gen {
            continue;
        }
        let seen = (slot.file_dev.get(), slot.file_ino.get(), slot.opener_pid.get(), slot.opener_pid_start_time.get());
        if generation_after_read(slot) != gen || (seen.0, seen.1) != identity {
            continue;
        }
        if !morloc_runtime_types::process::alive(seen.2, seen.3)
            && finish_stream(idx, gen, morloc_runtime_types::packet::FOOTER_STATUS_PAUSED as u32).is_ok()
        {
            any = true;
        }
    }
    any
}

pub(super) fn host_create(path: &str, root: &Arc<SchemaRoot>, opener: (u32, u64, u64)) -> Result<i64, HostOpenError> {
    reject_non_list_stream_schema(root.tree(), "OStream open", path)?;
    let header_bytes = morloc_runtime_types::packet::make_stream_header_block(root)?;
    let fd = open_for_custody(path, "@open OStream")?;
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    let fd = if unsafe { libc::fstat(fd.raw(), &mut st) } == 0 && st.st_size == 0 {
        fd
    } else {
        replace_with_fresh_file(fd, path)?
    };
    Ok(start_fresh(fd, path, root, header_bytes, opener)?)
}

pub(super) fn start_fresh(
    fd: LockedFd,
    path: &str,
    root: &Arc<SchemaRoot>,
    header_bytes: Vec<u8>,
    opener: (u32, u64, u64),
) -> Result<i64, MorlocError> {
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    if unsafe { libc::fstat(fd.raw(), &mut st) } != 0
        || (st.st_size != 0 && unsafe { libc::ftruncate(fd.raw(), 0) } != 0)
    {
        return Err(MorlocError::Io(std::io::Error::last_os_error()));
    }
    crate::utility::write_all_to_fd(fd.raw(), &header_bytes).map_err(crate::stream_format::pipe_closed_as_io)?;
    let body_start = header_bytes.len() as u64;
    let resume = Resume { cursor: body_start, body_start, entries: Vec::new(), element_count: 0 };
    start_custody(fd, path, root, resume, opener)
}

/// Publish a slot for the locked file `fd` and start its custodian.
pub(super) fn start_custody(
    fd: LockedFd,
    path: &str,
    root: &Arc<SchemaRoot>,
    resume: Resume,
    opener: (u32, u64, u64),
) -> Result<i64, MorlocError> {
    let durable = !(crate::intrinsics::is_registered_temp(path) || crate::intrinsics::is_run_temp(path));
    let (slot_idx, slot, guard) = allocate_slot_cas_for(opener.0, opener.1, opener.2)?;
    let (new_gen, q) = publish_new(&guard, |pending| {
        let path_rel = pending.hold(shm_copy_bytes(path.as_bytes())?);
        let schema_rel = pending.hold(shm_copy_bytes(root.text().as_bytes())?);
        let buf_bytes = read_write_buffer_bytes_env();
        let buf_abs = crate::shm::shmalloc(first_write_buffer(buf_bytes))?;
        let buf_rel = pending.hold(crate::shm::abs2rel(buf_abs)?);
        let q = ready_slot_queue(&guard)?;
        crate::custody::take_custody(q);
        Ok((SlotInit {
            kind: MLC_KIND_OSTREAM,
            file: file_identity(fd.raw()),
            path: (pending.own(path_rel), path.len() as u32),
            schema: (pending.own(schema_rel), root.text().len() as u32),
            body_start: resume.body_start,
            cursor: resume.cursor,
            element_count: resume.element_count,
            buffer: (pending.own(buf_rel), buf_bytes as u64),
            ..Default::default()
        }, q))
    })?;
    let elem_schema = stream_elem(root.tree());
    let raw = fd.raw();
    fd.hand_over();
    let mut diag = StreamDiag::new();
    diag.subpacket_count = resume.entries.len() as u64;
    diag.element_count = resume.element_count;
    let writer = crate::custody::Writer::new(crate::custody::WriterInit {
        q,
        slot,
        slot_idx,
        gen: new_gen,
        out: crate::custody::Out::File(raw),
        durable,
        root: root.clone(),
        elem_schema,
        cursor: resume.cursor,
        entries: resume.entries,
        diag,
    });
    if let Err(e) = crate::custody::host_spawn(writer) {
        release_slot_locked(&guard);
        drop(guard);
        unlock_and_close(raw);
        return Err(e);
    }
    drop(guard);
    Ok(pack_handle(new_gen, slot_idx))
}

/// Start the custodian of a stdout or stderr stream this process or a pool
/// published.
// SLOT-16
pub(crate) fn host_adopt(handle: i64) -> Result<(), MorlocError> {
    use std::sync::atomic::Ordering;
    let (gen, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "stream handle {:#x}: slot index out of range", handle,
    )))?;
    let (schema, body_start) = versioned_read(slot, gen, |s| {
        if s.state.load(Ordering::Acquire) != SLOT_STATE_OPEN_SHARED
            || s.kind.get() != MLC_KIND_OSTREAM
            || s.is_stdio.get() == 0
        {
            return Err(MorlocError::Other(format!("stream handle {:#x} is not an open stdout or stderr stream", handle)));
        }
        Ok((copy_slot_bytes(s.schema_str.get(), s.schema_str_len.get() as usize)?, s.body_start.get()))
    })?
    .ok_or_else(|| MorlocError::Other(format!("stream handle {:#x} was closed", handle)))?;
    let root = slot_root(handle, &schema)?;
    let elem_schema = stream_elem(root.tree());
    let q = {
        let _guard = SlotGuard::lock(slot)?;
        let q = slot_queue(slot)?;
        if !is_open_at(slot, gen) {
            return Err(MorlocError::Other(format!("stream handle {:#x} was closed", handle)));
        }
        if q.hosted() {
            return Err(MorlocError::Other(format!("stream handle {:#x} already has a writer", handle)));
        }
        if slot.stdio_kind.get() == STDIO_KIND_STDERR {
            crate::custody::admit_stderr_stream()?;
        }
        crate::custody::take_custody(q);
        q
    };
    let writer = crate::custody::Writer::new(crate::custody::WriterInit {
        q,
        slot,
        slot_idx,
        gen,
        out: crate::custody::Out::Stdio,
        durable: true,
        root,
        elem_schema,
        cursor: body_start,
        entries: Vec::new(),
        diag: StreamDiag::new(),
    });
    crate::custody::host_spawn(writer)
}

/// `@append` to a stream file: resume it after its last complete
/// sub-packet, or start it if empty or absent.
pub fn append_to_path(
    path: &str,
    root: &Arc<SchemaRoot>,
) -> Result<i64, MorlocError> {
    reject_dev_stdio_path(path)?;
    reject_non_list_stream_schema(root.tree(), "@append", path)?;
    crate::custody::open(
        morloc_runtime_types::stdio_proto::OPEN_APPEND,
        &absolute_path(path)?,
        root,
    )
}

pub(super) fn host_append(path: &str, requested: &Arc<SchemaRoot>, opener: (u32, u64, u64)) -> Result<i64, HostOpenError> {
    // Lock before reading anything. The size, the choice between starting
    // the file and resuming it, and the truncation that acts on that choice
    // all happen under one lock, so a writer that finishes in between
    // cannot have its records cut away by an offset computed before they
    // existed.
    let fd = open_for_custody(path, "@append")?;

    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    if unsafe { libc::fstat(fd.raw(), &mut st) } != 0 {
        return Err(MorlocError::Io(std::io::Error::last_os_error()).into());
    }
    let file_size = st.st_size as u64;

    // An empty file holds nothing to protect: either it was absent until
    // the open above, or a previous writer died before writing a header.
    // Either way this is where the log starts.
    if file_size == 0 {
        reject_non_list_stream_schema(requested.tree(), "@append", path)?;
        let header_bytes = morloc_runtime_types::packet::make_stream_header_block(requested)?;
        return Ok(start_fresh(fd, path, requested, header_bytes, opener)?);
    }

    // Resume. The mapping is built on the locked descriptor rather than a
    // fresh open, so nothing can change the file between the parse and the
    // truncation below.
    let (mmap_ptr, mmap_size) = mmap_fd_readonly(fd.raw(), file_size, path)?;
    let mapping = crate::stream_format::Mapping::new(mmap_ptr, mmap_size);
    let parsed = parse_stream_file(path, mmap_ptr, mmap_size)?;
    if parsed.is_data_packet {
        return Err(MorlocError::Other(format!(
            "@append: '{}' holds a single value (written by @save), not a stream", path,
        )).into());
    }
    // FMT-12, STRM-1
    if !schemas_equivalent(parsed.root.tree(), requested.tree()) {
        return Err(MorlocError::Other(format!(
            "@append: schema mismatch on '{}': file has '{}', open requested '{}'",
            path, parsed.root.text(), requested.text()
        )).into());
    }
    // SLOT-30
    parsed.refuse_failed(path)?;
    if parsed.footer_status == Some(morloc_runtime_types::packet::FOOTER_STATUS_REPAIRED) {
        return Err(MorlocError::Other(format!(
            "@append: '{path}' was repaired, and extending it would hide that; `@concat` it into a new file"
        )).into());
    }
    if parsed.unfinished {
        return Err(MorlocError::Other(format!(
            "@append: '{path}' has no footer, so it was cut short or its writer was killed, and what \
             followed its last complete batch is lost. `morloc-nexus file --repair` keeps its \
             complete batches; write the new ones to another file and join the two with `@concat`"
        )).into());
    }
    let walked = crate::stream_format::verified_index(path, &parsed, mmap_ptr, mmap_size)?;
    let (entries, element_count, resume_off) = (walked.entries, walked.element_count, walked.end);
    let body_start = parsed.body_start;
    let root = parsed.root.clone();
    drop(mapping);
    if unsafe { libc::ftruncate(fd.raw(), resume_off as libc::off_t) } != 0 {
        return Err(MorlocError::Io(std::io::Error::last_os_error()).into());
    }
    let resume = Resume { cursor: resume_off, body_start, entries, element_count };
    // FMT-12: the file keeps its header.
    Ok(start_custody(fd, path, &root, resume, opener)?)
}

/// Generate a fresh `call_id`. Reads 8 bytes from `/dev/urandom` and
/// ORs with 1 to ensure the value is never `CALL_ID_NO_SWEEP` (0).
/// Reusing a `call_id` is statistically negligible (2^-63 per call)
/// and would only matter for a stale sweep entry; the under-lock
/// re-check rejects.
pub fn generate_call_id() -> u64 {
    use std::io::Read;
    let mut buf = [0u8; 8];
    if let Ok(mut f) = std::fs::File::open("/dev/urandom") {
        if f.read_exact(&mut buf).is_ok() {
            return u64::from_le_bytes(buf) | 1;
        }
    }
    // Fallback: time + counter. Process-private, monotonic enough.
    use std::sync::atomic::{AtomicU64, Ordering};
    static FALLBACK_COUNTER: AtomicU64 = AtomicU64::new(0);
    let now = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map(|d| d.as_nanos() as u64)
        .unwrap_or(0xDEAD_BEEF);
    let n = FALLBACK_COUNTER.fetch_add(1, Ordering::Relaxed);
    (now.wrapping_add(n) ^ 0xA5A5_A5A5_A5A5_A5A5) | 1
}

/// Read the schema string from a stream/data file without opening it as
/// a typed handle. Used by `@fschema`.
pub fn read_schema_from_file(path: &str) -> Result<String, MorlocError> {
    // We need only the first ~4 KiB of the file to parse the header and
    // its metadata block. Use pread rather than full mmap to keep
    // fschema cheap (we don't need the rest of the file).
    use std::io::Read;
    let mut f = std::fs::File::open(path)
        .map_err(|e| MorlocError::Io(e))?;
    let mut buf = vec![0u8; 4096];
    let n = f.read(&mut buf)
        .map_err(|e| MorlocError::Io(e))?;
    if n < PKT_HEADER_SIZE {
        return Err(MorlocError::Packet(format!(
            "file '{}' too short to contain a packet header ({} bytes)",
            path, n
        )));
    }
    buf.truncate(n);
    let header = PacketHeader::from_bytes(buf[..PKT_HEADER_SIZE].try_into().unwrap())?;
    if !header.is_stream() && !header.is_data() {
        return Err(MorlocError::Packet(format!(
            "file '{}' is not a stream or data packet", path
        )));
    }
    // Parse the metadata block in-place.
    let meta_end = PKT_HEADER_SIZE.checked_add(header.offset as usize)
        .ok_or_else(|| MorlocError::Packet("offset overflow".into()))?;
    if meta_end > buf.len() {
        // Schema is past our pread window; read more.
        let mut more = vec![0u8; meta_end];
        more[..buf.len()].copy_from_slice(&buf);
        f.read_exact(&mut more[buf.len()..])
            .map_err(|e| MorlocError::Io(e))?;
        buf = more;
    }
    match read_schema_from_meta(&buf)? {
        Some(s) => Ok(s),
        None => Err(MorlocError::Packet(format!(
            "file '{}' has no schema metadata block", path
        ))),
    }
}

//
// The walker treats an IFile as a logical sequence of `a`-valued
// elements distributed across sub-packets in the file. Each sub-packet
// holds one voidstar Array (`[a]`) whose `size` field is its element
// count and whose `data` relptr points to consecutive element slots.
//
// A pattern access (`.[i] f` or `.[i:j] f`) requires:
//   1. Mapping a global element index to a (sub-packet, local index)
//      pair. The cumulative element-count index supports a binary
//      search; it is built lazily on first random-access query.
//   2. Materializing the sub-packet's payload into SHM. Today this is
//      a fresh copy and relocation per access; the per-handle
//      LRU cache hook is in place but not yet populated.
//   3. Walking to the local element and `deep_copy`ing it (or each
//      slice element) into a fresh result SHM block. The result has
//      `elem_schema.width` bytes for one element, or
//      `n_out * elem_width + sub_block_allocs` for a slice.

/// Container schema = Array(elem_schema). Used to build per-subpacket
/// payload schemas from a cached element schema.
pub(crate) fn array_schema(elem: &Schema) -> Schema {
    Schema::array(elem.clone())
}

// FMT-9: a stream stores `[a]`, an IFile `a`.
pub(crate) fn stream_elem(parsed: &Schema) -> Schema {
    if parsed.serial_type == SerialType::Array && !parsed.parameters.is_empty() {
        parsed.parameters[0].clone()
    } else {
        parsed.clone()
    }
}

/// Enforce the "streams are list-shaped" invariant. Returns a
/// MorlocError::Schema on non-Array schemas naming the operation and
/// target so the user sees which stream failed. `op` is a short label
/// (e.g. "OStream open", "open_stdio"); `target` is the path or stdio
/// stream name.
pub(crate) fn reject_non_list_stream_schema(
    schema: &Schema, op: &str, target: &str,
) -> Result<(), MorlocError> {
    if schema.serial_type == SerialType::Array {
        Ok(())
    } else {
        Err(MorlocError::Schema(format!(
            "{}: streams are only supported for list-shaped data, but \
             '{}' has schema type {:?}. Wrap the value in a list.",
            op, target, schema.serial_type,
        )))
    }
}

pub fn open_dispatch(path: &str, kind: u8) -> Result<i64, MorlocError> {
    if served_stdio_path(path) {
        return Err(served_stdio_error(path));
    }
    if is_stdin_device(path) {
        // stdin is forward-only and lives on the nexus's fd 0. IFile
        // (random access) is impossible; the error is catchable, so the
        // `@catch (@open :: IFile) (@open :: IStream)` idiom falls back to
        // IStream. The reject reads NO bytes, so the fallback consumes the
        // pipe from byte 0. IStream must arrive via the typed
        // `mlc_open_istream` entry (which carries the schema); a bare
        // generic open of stdin as IStream is a codegen/interpreter gap.
        return match kind {
            MLC_KIND_IFILE => Err(MorlocError::Other(
                "@open '/dev/stdin' :: IFile is not seekable; stdin is \
                 forward-only. Open it as IStream (e.g. try IFile first and \
                 fall back to IStream with @catch).".into(),
            )),
            MLC_KIND_ISTREAM => Err(MorlocError::Other(
                "reading stdin as an IStream is not supported in a command \
                 evaluated directly by the nexus (a pure command with no \
                 foreign function calls). Add a call to a sourced function so \
                 the command runs in a language pool, which can read stdin."
                    .into(),
            )),
            _ => Err(MorlocError::Other(format!(
                "mlc_open: stdin device with unsupported kind {} ({})",
                kind, handle_kind_name(kind),
            ))),
        };
    }
    match kind {
        MLC_KIND_IFILE => open_ifile(path),
        MLC_KIND_ISTREAM => open_istream(path),
        MLC_KIND_OSTREAM => Err(MorlocError::Other(
            "mlc_open: OSTREAM requires the typed entry point \
             mlc_open_ostream(schema, path) -- the codegen wires \
             this automatically for `@open :: <IO> (OStream T)`".into(),
        )),
        _ => Err(MorlocError::Other(format!(
            "mlc_open: unknown handle kind {} ({})",
            kind, handle_kind_name(kind),
        ))),
    }
}

// FMT-9
pub fn open_dispatch_istream(path: &str, root: &Arc<SchemaRoot>) -> Result<i64, MorlocError> {
    if served_stdio_path(path) {
        return Err(served_stdio_error(path));
    }
    if is_stdin_device(path) {
        return open_stdio(MLC_KIND_ISTREAM, STDIO_KIND_STDIN, root);
    }
    let handle = open_istream(path)?;
    check_stored_schema(handle, "IStream", path, root)
}

// FMT-9, SLOT-29
pub(crate) fn open_dispatch_finished_istream(path: &str, root: &Arc<SchemaRoot>) -> Result<i64, MorlocError> {
    if served_stdio_path(path) || is_stdin_device(path) {
        return open_dispatch_istream(path, root);
    }
    let handle = open_finished_istream(path)?;
    check_stored_schema(handle, "stream argument", path, root)
}

// FMT-9
pub fn open_dispatch_ifile(path: &str, root: &Arc<SchemaRoot>) -> Result<i64, MorlocError> {
    let handle = open_dispatch(path, MLC_KIND_IFILE)?;
    check_stored_schema(handle, "IFile", path, root)
}

// FMT-9: what the file of the handle typed `handle` stores.
pub(crate) fn handle_storage_root<'a>(handle: &'a Schema, what: &str, path: &str) -> Result<&'a Arc<SchemaRoot>, MorlocError> {
    morloc_runtime_types::schema::handle_storage(handle).ok_or_else(|| no_element_type(what, path))
}

// FMT-12: the list schema `[a]` of a stream `op` opens on `target`.
pub(crate) fn stream_root(op: &str, target: &str, text: &str) -> Result<Arc<SchemaRoot>, MorlocError> {
    if text.is_empty() {
        reject_non_list_stream_schema(&Schema::primitive(SerialType::Nil), op, target)?;
    }
    SchemaRoot::parse(text)
        .map_err(|e| MorlocError::Schema(format!("{op} '{target}': schema '{text}': {e}")))
}

// FMT-9
pub fn open_typed(path: &str, kind: u8, storage: &Arc<SchemaRoot>) -> Result<i64, MorlocError> {
    if kind == MLC_KIND_IFILE {
        open_dispatch_ifile(path, storage)
    } else if kind == MLC_KIND_ISTREAM {
        open_dispatch_istream(path, storage)
    } else {
        open_dispatch(path, kind)
    }
}

// FMT-9: the nexus holds an IFile by path; each reopen checks it again.
pub fn check_ifile_path(path: &str, root: &SchemaRoot) -> Result<(), MorlocError> {
    if served_stdio_path(path) || is_stdin_device(path) {
        return open_dispatch(path, MLC_KIND_IFILE).map(|_| ());
    }
    let stored = read_schema_from_file(path)
        .and_then(|t| SchemaRoot::read_header(&t, &format!("file '{path}'")))
        .map_err(|e| MorlocError::UserThrow(format!("@open IFile '{path}': {e}")))?;
    // WIRE-16
    reads_as(stored.tree(), root.tree()).map(|_| ()).map_err(|m| MorlocError::Other(format!(
        "@open IFile: schema mismatch on '{path}': file has '{}', open requested '{}': {m}",
        stored.text(), root.text()
    )))
}

pub(super) fn no_element_type(what: &str, path: &str) -> MorlocError {
    MorlocError::Other(format!(
        "@open {what} '{path}': no element type was given to check the file against"
    ))
}

pub(super) fn check_stored_schema(handle: i64, what: &str, path: &str, requested: &SchemaRoot) -> Result<i64, MorlocError> {
    let stored = match with_process_local_slot(handle, |local, _| Ok(local.root.clone())) {
        Ok(s) => s,
        Err(e) => {
            let _ = close_handle(handle);
            return Err(e);
        }
    };
    // FMT-9
    match reads_as(stored.tree(), requested.tree()).map_err(|m| m.to_string())
        .and_then(|l| super::local::land_handle(handle, &stored, requested.tree(), l).map_err(|e| e.to_string()))
    {
        Ok(()) => Ok(handle),
        Err(m) => {
            let _ = close_handle(handle);
            Err(MorlocError::Other(format!(
                "@open {what}: schema mismatch on '{path}': file has '{}', open requested '{}': {m}",
                stored.text(), requested.text()
            )))
        }
    }
}

// FMT-9, FMT-12
pub fn check_handle_type(handle: i64, kind: u8, requested: &Arc<SchemaRoot>) -> Result<(), MorlocError> {
    let slot_kind = handle_kind(handle)?;
    let kind_ok = slot_kind == kind
        || (slot_kind == MLC_KIND_CHANNEL && (kind == MLC_KIND_ISTREAM || kind == MLC_KIND_OSTREAM));
    if !kind_ok {
        return Err(MorlocError::Other(format!(
            "a {} handle was passed where {} is expected",
            handle_kind_name(slot_kind), handle_kind_name(kind),
        )));
    }
    let read = kind == MLC_KIND_IFILE || kind == MLC_KIND_ISTREAM;
    let (ok, stored) = super::local::handle_matches(handle, requested, read)?;
    if ok {
        Ok(())
    } else {
        Err(MorlocError::Other(format!(
            "a handle to '{}' was passed where '{}' is expected",
            stored.text(), requested.text()
        )))
    }
}
/// Open a footer-less stream file as an IFile from caller-supplied
/// forward-scan offsets and element count.
pub fn shared_open_ifile_recovered(
    path: &str,
    caller_offsets: &[u64],
    caller_counts: &[u64],
    caller_element_count: u64,
) -> Result<i64, MorlocError> {
    open_read_file(path, MLC_KIND_IFILE, |parsed, mmap_ptr, mmap_size| {
        if parsed.is_data_packet || parsed.final_footer {
            return ifile_index(path, parsed, mmap_ptr, mmap_size);
        }
        if !caller_offsets.is_empty() && caller_offsets.len() != caller_counts.len() {
            return Err(MorlocError::Other(format!(
                "shared_open_ifile_recovered: caller_offsets has {} entries but \
                 caller_counts has {} entries; they must match",
                caller_offsets.len(), caller_counts.len(),
            )));
        }
        if !caller_offsets.is_empty()
            && (caller_offsets.windows(2).any(|w| w[1].checked_sub(w[0]).is_none_or(|gap| gap < PKT_HEADER_SIZE as u64))
                || caller_offsets[0] < parsed.body_start
                || caller_offsets[caller_offsets.len() - 1].saturating_add(PKT_HEADER_SIZE as u64) > parsed.data_end
                || caller_counts.iter().try_fold(0u64, |n, &c| n.checked_add(c)) != Some(caller_element_count))
        {
            return Err(MorlocError::Other(format!(
                "shared_open_ifile_recovered: the index given for '{path}' is not a list of \
                 sub-packets inside its body whose counts add up to its element count"
            )));
        }
        if caller_offsets.is_empty() {
            let walked = crate::stream_format::walked_index(path, parsed, mmap_ptr, mmap_size)?;
            return Ok(ReadIndex { entries: walked.entries, element_count: walked.element_count });
        }
        Ok(ReadIndex {
            entries: caller_offsets.iter().zip(caller_counts.iter()).map(|(&offset, &elem_count)|
                morloc_runtime_types::packet::SubpacketEntry { offset, elem_count }
            ).collect(),
            element_count: caller_element_count,
        })
    })
}
