use super::*;

//
// Pool-side of the stdio protocol described in
// `morloc-nexus/src/stdio_server.rs`. Connects to the socket exported
// via `_MORLOC_NEXUS_STDIO_SOCK`, sends a request, waits for the
// response synchronously. The connection is opened lazily and cached
// in thread-local storage so tight `@next` loops don't pay the
// connect cost per call.

use morloc_runtime_types::stdio_proto::{Reply, OP_NEXT_STDIO};

thread_local! {
    // FORK-14
    static STDIO_SOCK: std::cell::RefCell<Option<(u64, std::os::unix::net::UnixStream)>> =
        std::cell::RefCell::new(None);
}

pub(super) fn stdio_sock_connect() -> Result<std::os::unix::net::UnixStream, MorlocError> {
    let set = morloc_runtime_types::env::NEXUS_STDIO_SOCK.get().map(|p| p.to_string_lossy().into_owned());
    #[cfg(test)]
    let set = set.or_else(|| crate::custody::TEST_SOCK.get().cloned());
    let path = set.ok_or_else(|| MorlocError::Other(format!(
        "@stdin/@stdout/@stderr: {} is not set. The pool was not started by a morloc nexus, \
         or the nexus failed to bind its stdio server.",
        morloc_runtime_types::env::NEXUS_STDIO_SOCK.name
    )))?;
    std::os::unix::net::UnixStream::connect(&path).map_err(|e| MorlocError::Other(
        format!("@stdio: connect({}): {}", path, e),
    ))
}

pub(crate) fn with_stdio_sock<R>(
    f: impl FnOnce(&mut std::os::unix::net::UnixStream) -> Result<R, MorlocError>,
) -> Result<R, MorlocError> {
    // FORK-14
    let generation = crate::fork_policy::generation();
    let mut f = Some(f);
    let cached = STDIO_SOCK.try_with(|cell| {
        let mut opt = cell.borrow_mut();
        if opt.as_ref().map_or(true, |(owner, _)| *owner != generation) {
            *opt = Some((generation, stdio_sock_connect()?));
        }
        let (_, s) = opt.as_mut().expect("populated above");
        let result = (f.take().expect("called once"))(s);
        if result.is_err() {
            *opt = None;
        }
        result
    });
    match cached {
        Ok(r) => r,
        // FORK-5: prepare's drain can run from a thread-local destructor.
        Err(_) => (f.take().expect("not called"))(&mut stdio_sock_connect()?),
    }
}

pub(crate) fn stdio_rpc(
    s: &mut std::os::unix::net::UnixStream,
    req: &[u8],
    valued: bool,
    what: &str,
) -> Result<Reply, MorlocError> {
    use std::io::Write;
    s.write_all(req).map_err(|e| MorlocError::Other(format!("{what}: send: {e}")))?;
    Reply::read(s, valued).map_err(|e| MorlocError::Other(format!("{what}: recv: {e}")))
}

/// Ask the nexus to start and watch a channel's producer; see `mlc_spawn`.
pub fn nexus_spawn(handle: i64, mid: u32, socket_path: &[u8], packets: &[&[u8]])
    -> Result<(), MorlocError>
{
    let req = morloc_runtime_types::stdio_proto::Spawn { handle, mid, socket_path, packets }.encode();
    with_stdio_sock(|s| match stdio_rpc(s, &req, false, "@spawn")? {
        Reply::Ack => Ok(()),
        Reply::Err(m) => Err(MorlocError::Other(format!("@spawn: {m}"))),
        other => Err(MorlocError::Other(format!("@spawn: unexpected reply {other:?}"))),
    })
}

/// `@next` on a stdio-bound IStream. Round-trips one sub-packet
/// through the nexus. The returned pointer is a fresh SHM block
/// holding the sub-packet's `MORLOC_DATA_PACKET` bytes; the caller's
/// deserializer materializes it into `[a]`.
pub(super) fn stdio_next_via_rpc(handle: i64, stdio_kind: u8)
    -> Result<AbsPtr, MorlocError>
{
    if stdio_kind != STDIO_KIND_STDIN {
        return Err(MorlocError::Other(format!(
            "@next requires an @stdin handle, got {}",
            stdio_kind_name(stdio_kind),
        )));
    }
    let req = morloc_runtime_types::stdio_proto::handle_request(OP_NEXT_STDIO, handle);
    with_stdio_sock(|s| {
        match stdio_rpc(s, &req, true, "@next")? {
            Reply::Value(relptr, _) => {
                let packet_abs = crate::shm::rel2abs(relptr as crate::shm::RelPtr)?;
                let result = stdio_decode_packet(handle, packet_abs);
                free_uncounted(packet_abs);
                result
            }
            Reply::Eof => empty_shm_array(),
            Reply::Err(m) => Err(MorlocError::Other(format!("@next: {m}"))),
            other => Err(MorlocError::Other(format!("@next: unexpected reply {other:?}"))),
        }
    })
}

/// Decode an SHM-resident data packet into an `Array<a>` voidstar
/// using the slot's cached element schema. The packet was written by
/// the nexus on receipt from stdin; we route it through the same
/// `get_morloc_data_packet_value` reader every file-backed packet
/// goes through.
pub(super) fn stdio_decode_packet(handle: i64, packet_abs: crate::shm::AbsPtr)
    -> Result<crate::shm::AbsPtr, MorlocError>
{
    use morloc_runtime_types::cschema::CSchema;
    let root = with_process_local_slot(handle, |local, _| Ok(local.root.clone()))?;
    // FMT-12: decoded under the landing, so the stored leaves are checked.
    let schema = match unsafe { stdin_landing(packet_abs as *const u8, &root)? } {
        Some(landing) => CSchema::from_rust(&landing),
        None => CSchema::from_root(&root),
    };
    use crate::ffi::free_schema;
    use crate::packet_ffi::get_morloc_data_packet_value_from;
    unsafe {
        let mut err: *mut std::os::raw::c_char = std::ptr::null_mut();
        let voidstar = get_morloc_data_packet_value_from(
            packet_abs as *const u8, schema, &mut err, Some(crate::origin::Origin::Outside),
        );
        free_schema(schema);
        if voidstar.is_null() {
            let msg = if !err.is_null() {
                let m = std::ffi::CStr::from_ptr(err).to_string_lossy().into_owned();
                libc::free(err as *mut std::ffi::c_void);
                m
            } else {
                "@next: get_morloc_data_packet_value returned NULL".to_string()
            };
            return Err(MorlocError::Other(msg));
        }
        Ok(voidstar as crate::shm::AbsPtr)
    }
}

// WIRE-16, FMT-12
unsafe fn stdin_landing(packet: *const u8, opened: &Arc<SchemaRoot>) -> Result<Option<Schema>, MorlocError> {
    use morloc_runtime_types::packet::{decode_schema_entry, iter_metadata, PacketHeader, METADATA_TYPE_SCHEMA_STRING};
    let header = PacketHeader::from_bytes(&*(packet as *const [u8; PKT_HEADER_SIZE]))?;
    let meta = std::slice::from_raw_parts(packet.add(PKT_HEADER_SIZE), { header.offset } as usize);
    let text = iter_metadata(meta)
        .find(|(kind, _)| *kind == METADATA_TYPE_SCHEMA_STRING)
        .map(|(_, data)| decode_schema_entry(data))
        .ok_or_else(|| MorlocError::Other("@next: a stdin sub-packet carries no schema".into()))?;
    let stored = SchemaRoot::read_header(&text, "a stdin sub-packet")?;
    reads_as(stored.tree(), opened.tree()).map_err(|m| MorlocError::Other(format!(
        "@next: a stdin sub-packet of schema `{}` cannot be read as `{}`: {m}",
        stored.text(), opened.text(),
    )))
}
