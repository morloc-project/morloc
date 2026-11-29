//! How long a remote client may take over a request (model/runtime/network.md NET-2).

use std::io;
use std::time::{Duration, Instant};

/// The request line and headers, or a length prefix, arrive within this of
/// the connection being served.
pub const HEAD_LIMIT: Duration = Duration::from_secs(30);

/// A body arrives within this, plus a second for every `BODY_MIN_RATE` bytes.
pub const BODY_BASE: Duration = Duration::from_secs(30);
pub const BODY_MIN_RATE: u64 = 16 * 1024;

pub fn body_limit(len: usize) -> Duration {
    BODY_BASE + Duration::from_secs(len as u64 / BODY_MIN_RATE)
}

/// How long a server reads and discards what a client still sends after a
/// refusal, so the client can read it (NET-10).
pub const LINGER: Duration = Duration::from_secs(2);

/// Stop writing to `fd`, discard what the client still sends for up to
/// `LINGER`, then close it (NET-10).
///
/// # Safety
///
/// `fd` must be an open socket the caller owns; it is closed.
pub unsafe fn linger_close(fd: libc::c_int) {
    libc::shutdown(fd, libc::SHUT_WR);
    let until = Instant::now() + LINGER;
    let mut buf = [0u8; 65536];
    while let Ok(n) = recv_by(fd, buf.as_mut_ptr(), buf.len(), until) {
        if n == 0 {
            break;
        }
    }
    libc::close(fd);
}

/// The body of the reply to a connection past the cap (NET-3).
pub const BUSY_BODY: &[u8] = br#"{"error":"too many connections"}"#;

/// Send `reply` without blocking, discard a little of what the client
/// sent, then close the connection (NET-3).
pub fn refuse_busy(conn: std::os::fd::OwnedFd, reply: &[u8]) {
    use std::os::fd::AsRawFd;
    let fd = conn.as_raw_fd();
    unsafe {
        libc::send(fd, reply.as_ptr() as *const libc::c_void, reply.len(), libc::MSG_DONTWAIT);
        // NET-3: unread request bytes at close would reset the connection and lose the reply.
        libc::shutdown(fd, libc::SHUT_WR);
        let mut buf = [0u8; 4096];
        for _ in 0..16 {
            if libc::recv(fd, buf.as_mut_ptr() as *mut libc::c_void, buf.len(), libc::MSG_DONTWAIT) <= 0 {
                break;
            }
        }
    }
}

/// Read up to `len` bytes into `buf` from `fd`, giving up at `until`
/// however the bytes trickle in. `Ok(0)` is end of file.
///
/// # Safety
///
/// `buf` must be valid for `len` bytes of writes.
pub unsafe fn recv_by(fd: libc::c_int, buf: *mut u8, len: usize, until: Instant) -> io::Result<usize> {
    recv_flags_by(fd, buf, len, until, 0)
}

/// As `recv_by`, but the bytes stay queued on the socket.
///
/// # Safety
///
/// `buf` must be valid for `len` bytes of writes.
pub unsafe fn peek_by(fd: libc::c_int, buf: *mut u8, len: usize, until: Instant) -> io::Result<usize> {
    recv_flags_by(fd, buf, len, until, libc::MSG_PEEK)
}

unsafe fn recv_flags_by(fd: libc::c_int, buf: *mut u8, len: usize, until: Instant, flags: libc::c_int) -> io::Result<usize> {
    loop {
        if Instant::now() >= until {
            return Err(io::Error::new(io::ErrorKind::TimedOut, "the client took too long to send its request"));
        }
        let n = libc::recv(fd, buf as *mut libc::c_void, len, libc::MSG_DONTWAIT | flags);
        if n >= 0 {
            return Ok(n as usize);
        }
        let e = io::Error::last_os_error();
        match e.kind() {
            io::ErrorKind::Interrupted => continue,
            io::ErrorKind::WouldBlock => {}
            _ => return Err(e),
        }
        let left = until.saturating_duration_since(Instant::now());
        let mut pfd = libc::pollfd { fd, events: libc::POLLIN, revents: 0 };
        let ms = left.as_millis().clamp(1, i32::MAX as u128) as libc::c_int;
        if libc::poll(&mut pfd, 1, ms) < 0 {
            let e = io::Error::last_os_error();
            if e.kind() != io::ErrorKind::Interrupted {
                return Err(e);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_request_trickling_in_ends_at_its_deadline() {
        let mut fds = [0; 2];
        assert_eq!(unsafe { libc::socketpair(libc::AF_UNIX, libc::SOCK_STREAM, 0, fds.as_mut_ptr()) }, 0);
        let (reader, writer) = (fds[0], fds[1]);
        let dripper = std::thread::spawn(move || {
            for _ in 0..40 {
                if unsafe { libc::write(writer, b"x".as_ptr() as *const libc::c_void, 1) } != 1 {
                    break;
                }
                std::thread::sleep(Duration::from_millis(25));
            }
            unsafe { libc::close(writer) };
        });
        let start = Instant::now();
        let until = start + Duration::from_millis(300);
        let mut buf = [0u8; 64];
        let mut got = 0;
        let end = loop {
            match unsafe { recv_by(reader, buf.as_mut_ptr(), 1, until) } {
                Ok(0) => break Ok(()),
                Ok(n) => got += n,
                Err(e) => break Err(e),
            }
        };
        assert_eq!(end.unwrap_err().kind(), io::ErrorKind::TimedOut);
        assert!(got > 0 && got < 40, "read {got} bytes");
        assert!(start.elapsed() < Duration::from_millis(600));
        unsafe { libc::close(reader) };
        dripper.join().unwrap();
    }

    #[test]
    fn a_large_body_gets_time_in_proportion() {
        assert_eq!(body_limit(0), BODY_BASE);
        assert_eq!(body_limit(64 * 1024 * 1024), BODY_BASE + Duration::from_secs(4096));
    }
}

/// The first step a declared length is read in. Past it a buffer grows by
/// doubling, capped at the declared length, so a length past the input
/// costs at most twice the bytes that arrived (NET-10).
pub const DECLARED_CHUNK: usize = 64 << 20;

/// Append `len` declared bytes to `buf`, each step read by `fill` (true:
/// the step was filled; false: the input ended). Ok(false) when the input
/// ended first, with `buf` back to what it held before.
pub fn read_declared<E>(
    buf: &mut Vec<u8>,
    len: u64,
    mut fill: impl FnMut(&mut [u8]) -> Result<bool, E>,
) -> Result<bool, E> {
    let start = buf.len();
    let Some(target) = usize::try_from(len).ok().and_then(|n| start.checked_add(n)) else {
        return Ok(false);
    };
    while buf.len() < target {
        let at = buf.len();
        if at == buf.capacity() {
            buf.reserve_exact(buf.capacity().max(DECLARED_CHUNK).min(target - at));
        }
        let end = buf.capacity().min(target);
        buf.resize(end, 0);
        if !fill(&mut buf[at..end])? {
            buf.truncate(start);
            return Ok(false);
        }
    }
    Ok(true)
}

#[cfg(test)]
mod declared_tests {
    use super::*;

    #[test]
    fn a_declared_length_past_the_input_costs_only_what_arrived() {
        let mut src: &[u8] = &[7u8; 1000];
        let mut buf = vec![1u8, 2];
        let got = read_declared(&mut buf, 1 << 40, |b| {
            Ok::<_, ()>(std::io::Read::read_exact(&mut src, b).is_ok())
        });
        assert_eq!(got, Ok(false));
        assert_eq!(buf, vec![1u8, 2]);
        assert!(buf.capacity() <= 2 + DECLARED_CHUNK);
    }

    #[test]
    fn a_declared_length_the_input_holds_is_read_to_its_exact_size() {
        let data: Vec<u8> = (0..300_000u32).map(|i| i as u8).collect();
        let mut src: &[u8] = &data;
        let mut buf = Vec::new();
        let got = read_declared(&mut buf, data.len() as u64, |b| {
            Ok::<_, ()>(std::io::Read::read_exact(&mut src, b).is_ok())
        });
        assert_eq!(got, Ok(true));
        assert_eq!(buf, data);
        assert_eq!(buf.capacity(), data.len());
    }
}
