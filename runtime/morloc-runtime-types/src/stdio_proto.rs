//! Wire constants for the pool <-> nexus stdio RPC.
//!
//! The pool client (`morloc_runtime::stream`) and the nexus server
//! (`morloc_nexus::stdio_server`) share this module so opcodes and
//! status bytes can't drift between the two ends of the socket.

/// `@next` on a stdio-bound IStream: request one sub-packet from stdin.
pub const OP_NEXT_STDIO:  u8 = 1;

/// `@spawn`: start a channel's producer and watch it from the nexus, the one
/// process that outlives every pool worker. Request after the opcode:
/// `[handle: i64][mid: u32][path_len: u32][path][nargs: u32]` then per
/// argument packet `[len: u64][bytes]`. Response: ok, or err with a message.
pub const OP_SPAWN: u8 = 4;

/// `@open` or `@append` of a file `OStream`: the nexus opens, locks and
/// starts writing the file, and publishes its slot. The request is an
/// `OpenStream`. Response: ok with the handle in the relptr field, or err
/// with a message.
pub const OP_OPEN_STREAM: u8 = 5;

/// An `OP_OPEN_STREAM` request.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OpenStream<T = Vec<u8>> {
    pub mode: u8,
    pub pid: u32,
    pub start: u64,
    pub call_id: u64,
    pub path: T,
    pub schema: T,
}

/// The longest path or schema an `OP_OPEN_STREAM` request may carry.
pub const OPEN_STREAM_MAX_FIELD: usize = 1 << 20;

impl<T: AsRef<[u8]>> OpenStream<T> {
    /// The request's bytes, opcode first: `[OP_OPEN_STREAM][mode: u8]
    /// [pid: u32][start: u64][call_id: u64][path_len: u32][path]
    /// [schema_len: u32][schema]`, little-endian.
    pub fn encode(&self) -> Vec<u8> {
        let (path, schema) = (self.path.as_ref(), self.schema.as_ref());
        let mut req = Vec::with_capacity(1 + 1 + 4 + 8 + 8 + 4 + path.len() + 4 + schema.len());
        req.push(OP_OPEN_STREAM);
        req.push(self.mode);
        req.extend_from_slice(&self.pid.to_le_bytes());
        req.extend_from_slice(&self.start.to_le_bytes());
        req.extend_from_slice(&self.call_id.to_le_bytes());
        for field in [path, schema] {
            req.extend_from_slice(&(field.len() as u32).to_le_bytes());
            req.extend_from_slice(field);
        }
        req
    }
}

impl OpenStream {
    /// Read a request whose opcode `r` has already given.
    pub fn decode(r: &mut impl std::io::Read) -> std::io::Result<Self> {
        let mut head = [0u8; 1 + 4 + 8 + 8];
        r.read_exact(&mut head)?;
        let path = read_field(r)?;
        let schema = read_field(r)?;
        Ok(OpenStream {
            mode: head[0],
            pid: u32::from_le_bytes(head[1..5].try_into().unwrap()),
            start: u64::from_le_bytes(head[5..13].try_into().unwrap()),
            call_id: u64::from_le_bytes(head[13..21].try_into().unwrap()),
            path,
            schema,
        })
    }
}

fn read_field(r: &mut impl std::io::Read) -> std::io::Result<Vec<u8>> {
    let mut len = [0u8; 4];
    r.read_exact(&mut len)?;
    let n = u32::from_le_bytes(len) as usize;
    if n > OPEN_STREAM_MAX_FIELD {
        return Err(std::io::Error::new(std::io::ErrorKind::InvalidData, "request field too long"));
    }
    let mut v = vec![0u8; n];
    r.read_exact(&mut v)?;
    Ok(v)
}

/// A stdout or stderr `OStream` a pool has published: the nexus starts
/// writing it. Request after the opcode: `[handle: i64]`. Response: ok, or
/// err with a message.
pub const OP_ADOPT_STREAM: u8 = 6;

pub const OPEN_CREATE: u8 = 0;
pub const OPEN_APPEND: u8 = 1;

pub const STATUS_OK:  u8 = 0;
pub const STATUS_ERR: u8 = 1;
pub const STATUS_EOF: u8 = 2;

/// The downstream consumer closed the pipe (a stdout/stderr write hit
/// `EPIPE`). Distinct from `STATUS_ERR` so the pool surfaces it as an
/// `<IO>` condition (`MorlocError::PipeClosed`) that `@catch` must not
/// swallow, rather than a generic recoverable error.
pub const STATUS_PIPE_CLOSED: u8 = 3;

/// Stdio kind byte carried in the SHM registry slot and in RPC
/// dispatch. Immutable after `@open`.
pub const STDIO_KIND_STDIN:  u8 = 0;
pub const STDIO_KIND_STDOUT: u8 = 1;
pub const STDIO_KIND_STDERR: u8 = 2;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn an_open_stream_request_decodes_to_what_was_encoded() {
        let sent = OpenStream { mode: OPEN_APPEND, pid: 4242, start: u64::MAX - 1, call_id: 7, path: b"/tmp/a b".as_slice(), schema: b"ai4".as_slice() };
        let bytes = sent.encode();
        assert_eq!(bytes[0], OP_OPEN_STREAM);
        assert_eq!(bytes.len(), 1 + 1 + 4 + 8 + 8 + 4 + 8 + 4 + 3);
        let got = OpenStream::decode(&mut &bytes[1..]).unwrap();
        assert_eq!(got, OpenStream { mode: OPEN_APPEND, pid: 4242, start: u64::MAX - 1, call_id: 7, path: b"/tmp/a b".to_vec(), schema: b"ai4".to_vec() });
    }

    #[test]
    fn an_open_stream_field_past_the_limit_is_refused() {
        let mut bytes = OpenStream { mode: OPEN_CREATE, pid: 1, start: 2, call_id: 3, path: b"p".as_slice(), schema: b"s".as_slice() }.encode();
        bytes[22..26].copy_from_slice(&(OPEN_STREAM_MAX_FIELD as u32 + 1).to_le_bytes());
        assert_eq!(OpenStream::decode(&mut &bytes[1..]).unwrap_err().kind(), std::io::ErrorKind::InvalidData);
    }
}
