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

/// The longest path or schema an `OP_OPEN_STREAM` request, or socket path an
/// `OP_SPAWN` request, may carry.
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

/// An `OP_SPAWN` request.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Spawn<T = Vec<u8>, P = Vec<Vec<u8>>> {
    pub handle: i64,
    pub mid: u32,
    pub socket_path: T,
    pub packets: P,
}

impl<T: AsRef<[u8]>, P: AsRef<[T]>> Spawn<T, P> {
    /// The request's bytes, opcode first, as `OP_SPAWN` lays them out.
    pub fn encode(&self) -> Vec<u8> {
        let (path, packets) = (self.socket_path.as_ref(), self.packets.as_ref());
        let body: usize = packets.iter().map(|p| 8 + p.as_ref().len()).sum();
        let mut req = Vec::with_capacity(1 + 8 + 4 + 4 + path.len() + 4 + body);
        req.push(OP_SPAWN);
        req.extend_from_slice(&self.handle.to_le_bytes());
        req.extend_from_slice(&self.mid.to_le_bytes());
        req.extend_from_slice(&(path.len() as u32).to_le_bytes());
        req.extend_from_slice(path);
        req.extend_from_slice(&(packets.len() as u32).to_le_bytes());
        for p in packets {
            let p = p.as_ref();
            req.extend_from_slice(&(p.len() as u64).to_le_bytes());
            req.extend_from_slice(p);
        }
        req
    }
}

impl Spawn {
    /// Read a request whose opcode `r` has already given.
    pub fn decode(r: &mut impl std::io::Read) -> std::io::Result<Self> {
        let mut head = [0u8; 8 + 4];
        r.read_exact(&mut head)?;
        let socket_path = read_field(r)?;
        let mut n = [0u8; 4];
        r.read_exact(&mut n)?;
        let nargs = u32::from_le_bytes(n) as usize;
        let mut packets = Vec::with_capacity(nargs.min(64));
        for _ in 0..nargs {
            let mut len = [0u8; 8];
            r.read_exact(&mut len)?;
            let mut p = vec![0u8; u64::from_le_bytes(len) as usize];
            r.read_exact(&mut p)?;
            packets.push(p);
        }
        Ok(Spawn {
            handle: i64::from_le_bytes(head[0..8].try_into().unwrap()),
            mid: u32::from_le_bytes(head[8..12].try_into().unwrap()),
            socket_path,
            packets,
        })
    }
}

/// An `OP_NEXT_STDIO` or `OP_ADOPT_STREAM` request: `[op][handle: i64]`.
pub fn handle_request(op: u8, handle: i64) -> [u8; 9] {
    let mut req = [0u8; 9];
    req[0] = op;
    req[1..].copy_from_slice(&handle.to_le_bytes());
    req
}

/// The handle of a request `handle_request` wrote, after its opcode.
pub fn read_handle(r: &mut impl std::io::Read) -> std::io::Result<i64> {
    let mut h = [0u8; 8];
    r.read_exact(&mut h)?;
    Ok(i64::from_le_bytes(h))
}

/// A response: a status byte, then `Value` carries `[relptr: i64][size: u64]`
/// and `Err` carries `[len: u32][message]`. `OP_SPAWN` answers `Ack` or
/// `Err`; every other opcode answers `Value`, `Eof` or `Err`.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Reply {
    Value(i64, u64),
    Ack,
    Eof,
    Err(String),
    PipeClosed,
}

impl Reply {
    pub fn write(&self, w: &mut impl std::io::Write) -> std::io::Result<()> {
        match self {
            Reply::Value(relptr, size) => {
                let mut out = [0u8; 17];
                out[0] = STATUS_OK;
                out[1..9].copy_from_slice(&relptr.to_le_bytes());
                out[9..].copy_from_slice(&size.to_le_bytes());
                w.write_all(&out)
            }
            Reply::Ack => w.write_all(&[STATUS_OK]),
            Reply::Eof => w.write_all(&[STATUS_EOF]),
            Reply::PipeClosed => w.write_all(&[STATUS_PIPE_CLOSED]),
            Reply::Err(msg) => {
                let bytes = &msg.as_bytes()[..msg.len().min(u32::MAX as usize)];
                let mut out = Vec::with_capacity(1 + 4 + bytes.len());
                out.push(STATUS_ERR);
                out.extend_from_slice(&(bytes.len() as u32).to_le_bytes());
                out.extend_from_slice(bytes);
                w.write_all(&out)
            }
        }
    }

    /// Read the response to a request whose success carries a value
    /// (`valued`) or none.
    pub fn read(r: &mut impl std::io::Read, valued: bool) -> std::io::Result<Reply> {
        let mut status = [0u8; 1];
        r.read_exact(&mut status)?;
        match status[0] {
            STATUS_OK if valued => {
                let mut v = [0u8; 16];
                r.read_exact(&mut v)?;
                Ok(Reply::Value(
                    i64::from_le_bytes(v[..8].try_into().unwrap()),
                    u64::from_le_bytes(v[8..].try_into().unwrap()),
                ))
            }
            STATUS_OK => Ok(Reply::Ack),
            STATUS_EOF => Ok(Reply::Eof),
            STATUS_PIPE_CLOSED => Ok(Reply::PipeClosed),
            STATUS_ERR => {
                let mut len = [0u8; 4];
                r.read_exact(&mut len)?;
                let mut msg = vec![0u8; u32::from_le_bytes(len) as usize];
                r.read_exact(&mut msg)?;
                Ok(Reply::Err(String::from_utf8_lossy(&msg).into_owned()))
            }
            other => Err(std::io::Error::new(
                std::io::ErrorKind::InvalidData,
                format!("unknown status byte {other}"),
            )),
        }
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
    fn a_spawn_request_decodes_to_what_was_encoded() {
        let packets: [&[u8]; 2] = [b"one", b""];
        let bytes = Spawn { handle: -3, mid: 9, socket_path: b"/tmp/pipe-py".as_slice(), packets: packets.as_slice() }.encode();
        assert_eq!(bytes[0], OP_SPAWN);
        assert_eq!(bytes.len(), 1 + 8 + 4 + 4 + 12 + 4 + 8 + 3 + 8);
        let got = Spawn::decode(&mut &bytes[1..]).unwrap();
        assert_eq!(got, Spawn { handle: -3, mid: 9, socket_path: b"/tmp/pipe-py".to_vec(), packets: vec![b"one".to_vec(), vec![]] });
    }

    #[test]
    fn a_handle_request_reads_back_its_handle() {
        let bytes = handle_request(OP_NEXT_STDIO, i64::MIN + 5);
        assert_eq!(bytes[0], OP_NEXT_STDIO);
        assert_eq!(read_handle(&mut &bytes[1..]).unwrap(), i64::MIN + 5);
    }

    #[test]
    fn every_reply_reads_back_as_written() {
        for (reply, valued, len) in [
            (Reply::Value(-1, u64::MAX), true, 17),
            (Reply::Ack, false, 1),
            (Reply::Eof, true, 1),
            (Reply::PipeClosed, true, 1),
            (Reply::Err("no such file".into()), true, 1 + 4 + 12),
        ] {
            let mut bytes = Vec::new();
            reply.write(&mut bytes).unwrap();
            assert_eq!(bytes.len(), len);
            assert_eq!(Reply::read(&mut bytes.as_slice(), valued).unwrap(), reply);
        }
        assert_eq!(Reply::read(&mut [9u8].as_slice(), true).unwrap_err().kind(), std::io::ErrorKind::InvalidData);
    }

    #[test]
    fn an_open_stream_field_past_the_limit_is_refused() {
        let mut bytes = OpenStream { mode: OPEN_CREATE, pid: 1, start: 2, call_id: 3, path: b"p".as_slice(), schema: b"s".as_slice() }.encode();
        bytes[22..26].copy_from_slice(&(OPEN_STREAM_MAX_FIELD as u32 + 1).to_le_bytes());
        assert_eq!(OpenStream::decode(&mut &bytes[1..]).unwrap_err().kind(), std::io::ErrorKind::InvalidData);
    }
}
