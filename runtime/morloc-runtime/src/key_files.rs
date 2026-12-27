//! The files a cache key covers through its handles (ANN-13).

use std::cell::RefCell;
use std::collections::HashMap;
use std::io::Read;
use std::os::unix::fs::MetadataExt;
use std::time::{SystemTime, UNIX_EPOCH};

use morloc_runtime_types::hash::{mix, xxh64_with_seed};

use crate::error::MorlocError;
use crate::shm::AbsPtr;

const CHUNK: usize = 1 << 20;
const MEMO_MAX: usize = 256;
// ANN-13
const SETTLED_NS: i128 = 10_000_000_000;

pub(crate) enum KeyFile {
    Handle(i64),
    Path(String),
}

#[derive(Clone, Copy, PartialEq)]
struct Stamp {
    dev: u64,
    ino: u64,
    len: u64,
    mtime: i128,
    ctime: i128,
}

impl Stamp {
    fn of(m: &std::fs::Metadata) -> Self {
        let ns = |s: i64, n: i64| i128::from(s) * 1_000_000_000 + i128::from(n);
        Stamp {
            dev: m.dev(),
            ino: m.ino(),
            len: m.len(),
            mtime: ns(m.mtime(), m.mtime_nsec()),
            ctime: ns(m.ctime(), m.ctime_nsec()),
        }
    }

    fn settled(&self) -> bool {
        let now = SystemTime::now().duration_since(UNIX_EPOCH).map_or(0, |d| d.as_nanos());
        i128::try_from(now).is_ok_and(|now| now - self.ctime > SETTLED_NS)
    }
}

pub(crate) struct Covered {
    file: KeyFile,
    content: u64,
    stamp: Option<Stamp>,
}

struct Watched {
    key: u64,
    files: Vec<Covered>,
}

thread_local! {
    // ANN-13
    static WATCHED: RefCell<Vec<Watched>> = const { RefCell::new(Vec::new()) };
    // ANN-13
    static HASHED: RefCell<HashMap<(u64, u64), (Stamp, u64)>> = RefCell::new(HashMap::new());
}

/// The path a key takes for `file`, and what the file holds.
pub(crate) fn cover(file: KeyFile) -> Result<(Vec<u8>, Covered), MorlocError> {
    let path = path_of(&file)?;
    let (content, stamp) = content_hash(&file, &path)?;
    Ok((path.into_bytes(), Covered { file, content, stamp }))
}

impl Covered {
    pub(crate) fn content(&self) -> u64 {
        self.content
    }

    fn unchanged(&self) -> bool {
        let now = path_of(&self.file).and_then(|p| content_hash(&self.file, &p));
        self.stamp.is_some() && now.is_ok_and(|(content, stamp)| content == self.content && stamp == self.stamp)
    }
}

pub(crate) fn watch(key: u64, files: Vec<Covered>) {
    if !files.is_empty() {
        let _ = WATCHED.try_with(|w| w.borrow_mut().push(Watched { key, files }));
    }
}

/// Stop watching the files of `key`, and of the calls made since that failed.
fn take(key: u64) -> Option<Vec<Covered>> {
    WATCHED
        .try_with(|w| {
            let mut w = w.borrow_mut();
            let at = w.iter().rposition(|e| e.key == key)?;
            let files = w.drain(at..).next().map(|e| e.files);
            files
        })
        .ok()
        .flatten()
}

pub(crate) fn forget(key: u64) {
    let _ = take(key);
}

/// Whether the files `key` covers still hold what they held when it was
/// computed.
pub(crate) fn still_current(key: u64) -> bool {
    take(key).is_none_or(|files| files.iter().all(Covered::unchanged))
}

pub(crate) fn watched() -> usize {
    WATCHED.try_with(|w| w.borrow().len()).unwrap_or(0)
}

pub(crate) fn forget_from(mark: usize) {
    let _ = WATCHED.try_with(|w| w.borrow_mut().truncate(mark));
}

fn path_of(file: &KeyFile) -> Result<String, MorlocError> {
    match file {
        KeyFile::Handle(h) => crate::stream::handle_path(*h),
        KeyFile::Path(p) => Ok(p.clone()),
    }
}

fn content_hash(file: &KeyFile, path: &str) -> Result<(u64, Option<Stamp>), MorlocError> {
    match file {
        KeyFile::Path(_) => {
            let mut f = std::fs::File::open(path)
                .map_err(|e| MorlocError::Other(format!("cache key: cannot read the file '{path}': {e}")))?;
            let before = Stamp::of(&f.metadata()?);
            let content = memoized(before, || read_hash(&mut f))?;
            Ok((content, (Stamp::of(&f.metadata()?) == before).then_some(before)))
        }
        KeyFile::Handle(h) => {
            let opened = crate::stream::handle_file_identity(*h)?;
            let stamp = || std::fs::metadata(path).ok().map(|m| Stamp::of(&m)).filter(|s| (s.dev, s.ino) == opened);
            crate::stream::with_mapped_file(*h, |map: AbsPtr, len: u64| {
                let before = stamp();
                if before.is_some_and(|s| s.len < len) {
                    return Err(MorlocError::Other(format!("cache key: the file '{path}' was cut short after it was opened")));
                }
                let hash = || {
                    // SAFETY: SLOT-9: the mapping is `len` bytes of a slot taken out by this thread.
                    let bytes = unsafe { std::slice::from_raw_parts(map as *const u8, morloc_runtime_types::width::usize_from_u64(len)) };
                    Ok(mix(bytes.chunks(CHUNK).fold(0, |h, c| xxh64_with_seed(c, h)), len))
                };
                let content = match before.filter(|s| s.len == len) {
                    Some(s) => memoized(s, hash)?,
                    None => hash()?,
                };
                Ok((content, before.filter(|b| b.len == len && stamp() == Some(*b))))
            })
        }
    }
}

fn read_hash(f: &mut std::fs::File) -> Result<u64, MorlocError> {
    let mut buf = Vec::with_capacity(CHUNK);
    let (mut h, mut len) = (0, 0u64);
    loop {
        buf.clear();
        let n = f.by_ref().take(CHUNK as u64).read_to_end(&mut buf)?;
        if n == 0 {
            return Ok(mix(h, len));
        }
        h = xxh64_with_seed(&buf, h);
        len += n as u64;
    }
}

// ANN-13
fn memoized(stamp: Stamp, hash: impl FnOnce() -> Result<u64, MorlocError>) -> Result<u64, MorlocError> {
    let id = (stamp.dev, stamp.ino);
    let known = HASHED.try_with(|m| m.borrow().get(&id).filter(|(s, _)| *s == stamp).map(|(_, h)| *h));
    if let Ok(Some(h)) = known {
        return Ok(h);
    }
    let settled = stamp.settled();
    let h = hash()?;
    if settled {
        let _ = HASHED.try_with(|m| {
            let mut m = m.borrow_mut();
            if m.len() >= MEMO_MAX {
                m.clear();
            }
            m.insert(id, (stamp, h));
        });
    }
    Ok(h)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn covered(path: &std::path::Path) -> Covered {
        cover(KeyFile::Path(path.to_str().unwrap().into())).unwrap().1
    }

    #[test]
    fn a_rewrite_of_the_same_size_changes_what_a_file_adds_to_a_key() {
        let dir = crate::test_support::TempDir::new("key_files_rewrite");
        let path = dir.join("f");
        std::fs::write(&path, b"abc").unwrap();
        let first = covered(&path).content();
        std::fs::write(&path, b"abd").unwrap();
        assert_ne!(covered(&path).content(), first);
        std::fs::write(&path, b"abc").unwrap();
        assert_eq!(covered(&path).content(), first);
    }

    #[test]
    fn a_file_touched_since_its_key_was_made_is_not_current() {
        let dir = crate::test_support::TempDir::new("key_files_touched");
        let path = dir.join("f");
        std::fs::write(&path, vec![7u8; CHUNK + 1]).unwrap();
        watch(1, vec![covered(&path)]);
        assert!(still_current(1));
        watch(2, vec![covered(&path)]);
        std::thread::sleep(std::time::Duration::from_millis(20));
        std::fs::write(&path, vec![7u8; CHUNK + 1]).unwrap();
        assert!(!still_current(2));
        assert!(still_current(3), "a call given no file is current");
    }

    #[test]
    fn a_stored_call_forgets_the_calls_that_failed_inside_it() {
        let dir = crate::test_support::TempDir::new("key_files_nested");
        let path = dir.join("f");
        std::fs::write(&path, b"abc").unwrap();
        let mark = watched();
        watch(1, vec![covered(&path)]);
        watch(2, vec![covered(&path)]);
        assert!(still_current(1));
        assert_eq!(watched(), mark);
    }
}
