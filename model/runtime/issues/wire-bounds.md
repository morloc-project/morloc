# Unchecked lengths in packets and stream files

Gap in FMT-1: nothing states that every length and offset read from a peer
or a file is checked before use. Fix each with a test that feeds a
malformed packet or file. Paths under runtime; RT =
morloc-runtime-types/src/packet.rs, FFI = morloc-runtime/src/packet_ffi.rs.

- [read] Readers that take a packet pointer without its length
  (`get_morloc_data_packet_value`, `read_morloc_call_packet`,
  `morloc_packet_size`) check every length against the packet's own header,
  not against the bytes the caller holds. Taking `(ptr, len)` is an ABI
  change (/work/plans/brittleness-2026-10-23/1-abi-bundle-proposal.md).
- [read] RT:841-842 (`make_footer_packet`): a footer sets `offset = length = body length`, so the
  generic size counts the body twice. Decide what the fields mean.
- [read] FMT-1: the `version` field is never read, and the header is written
  in host byte order though FMT-1 says little-endian.
- [read, 2026-11-01] stream_format.rs `parse_stream_file` discards
  `ForwardScan.partial` (set when a sub-packet runs past the end).
- [speculative, 2026-11-01] ipc_ffi.rs ~698 `let copied =
  have.min(packet_length)` drops bytes past the first packet from one
  4096-byte head read; a pipelined peer would lose its second packet. The
  declared length is malloc'd before any byte arrives (NET-10).
- [reproduced 2026-11-02] `@stdin` IStream allocates a stdin sub-packet's
  claimed length before its bytes arrive (`stdio_bridge::read_into_shm`):
  a 69-byte input claiming 2^40 bytes makes a 1 TiB file-backed volume
  before failing (exit 1). Do not rerun at that size. The value lands in
  one SHM block and there is no SHM realloc, so reading first means a
  copy of every large legitimate packet; needs a choice (bounded direct
  allocation, then staging past a size?).
- [read 2026-11-02] daemon_ffi/reply.rs `reply_reference` reads the reply
  through packet_ffi.rs `rptr_payload_of` (:937-949), which checks the
  packet type and length but not the magic.
- [read 2026-11-04] Metadata lengths still cast with `as u32`:
  packet_ffi.rs `new_metadata_size as u32` and `extended_offset as u32`
  (original metadata plus a frame index, as compression.rs's now-checked
  one), morloc-runtime-types compression.rs:965, cache.rs:1069,
  intrinsics.rs `build_voidstar_data_packet_parts`, stream_format.rs:894.
  `meta_len_u32` is crate-private to morloc-runtime-types.
- [read 2026-11-04] The FILE-packet writers (`make_data_indirection_packet`,
  `make_program_file_packet`, `make_table_file_packet`) accept a path of
  any length; every reader refuses one past 4096 bytes, so the refusal
  happens in another process, far from where the path was made.
- [read 2026-11-04] The FILE-source readers take a packet pointer whose
  size comes from its own header (`read_file_payload`,
  `stream_file_payload`), so their bounds rest on the caller.
- [read 2026-11-28] morloc-runtime-types stdio_proto.rs `Reply::read` allocates the
  `u32` length the nexus sends (up to 4 GiB) before reading the body; the
  nexus caps its own request fields at 1 MiB (stdio_server.rs:412).
- [read 2026-11-28] cache.rs hash walk (~766-771) resolves `arr.data` with
  `rel2abs` (extent 0) and reads `elem_width * arr.size` bytes, with the
  product unchecked and the length not bounded by the volume (SHM-18
  bounds nested reads). Use `rel2abs_extent` with a checked multiply, also
  for the per-element path.
- [read 2026-11-29] stream/files.rs `shared_materialize_subpacket_from_bytes`
  sums header size, metadata and the header's payload length unchecked: a
  length near u64::MAX panics (debug) or slices start > end (release).
- [read 2026-11-29] nexus dispatch.rs `run_remote_command` computes
  `offset + length` from a pool reply unchecked and allocates it with no
  cap; use `PacketHeader::packet_len` and the net_limits cap.
- [read 2026-11-29] `stdio_proto::OpenStream::encode` writes a field longer
  than OPEN_STREAM_MAX_FIELD; `decode` refuses it by dropping the
  connection, so the pool sees a socket failure that does not name the limit.
- [read 2026-11-29] stdio_proto.rs `Spawn::decode` allocates each packet's
  claimed u64 length and loops over a u32 count before any bytes arrive; a
  peer of the nexus stdio socket can abort the nexus.
- [read, 2026-12-06] packet_ffi.rs ~229 writes a schema's length as
  `schema_len as u32`, truncating silently past 4 GiB (FMT-13 sets no
  length limit). Needs a checked conversion.
