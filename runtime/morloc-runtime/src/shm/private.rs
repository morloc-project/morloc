use super::*;

/// The segments of a run that is one process: each an anonymous kernel file,
/// or an unlinked file of the run directory, found by name here.
// SOLO-2
pub(crate) struct PrivateSegments {
    files: Vec<(String, OwnedFd)>,
    /// The bytes that a segment being grown will hold.
    growing: Vec<(String, usize)>,
}

pub(crate) static PRIVATE: Held<PrivateSegments> =
    Held::new(20, PrivateSegments { files: Vec::new(), growing: Vec::new() });

pub(super) fn are_private() -> bool {
    crate::role::role() == crate::role::Role::Standalone
}

impl PrivateSegments {
    fn find(&self, name: &str) -> Option<&OwnedFd> {
        self.files.iter().find(|(n, _)| n == name).map(|(_, fd)| fd)
    }

    fn in_memory(&self) -> usize {
        self.files.iter().map(|(_, fd)| memory_of(fd)).sum()
    }

    /// The memory the segments hold, or will once those being grown are.
    fn taken(&self) -> usize {
        let to_come = self.growing.iter().map(|(name, size)| size.saturating_sub(self.find(name).map_or(0, memory_of)));
        to_come.fold(self.in_memory(), usize::saturating_add)
    }
}

fn memory_of(fd: &OwnedFd) -> usize {
    // SAFETY: SOLO-2: fstat only writes the struct it is given.
    let mut st: libc::stat = unsafe { std::mem::zeroed() };
    let known = unsafe { libc::fstat(fd.as_raw_fd(), &mut st) } == 0;
    if known && !on_disk(fd) { st.st_blocks as usize * 512 } else { 0 }
}

// SOLO-2: only a file in memory has seals.
fn on_disk(fd: &OwnedFd) -> bool {
    #[cfg(target_os = "linux")]
    {
        let seals = unsafe { libc::fcntl(fd.as_raw_fd(), libc::F_GET_SEALS) };
        seals < 0
    }
    #[cfg(not(target_os = "linux"))]
    {
        let _ = fd;
        true
    }
}

/// Room for a segment's pages about to be made, given back when dropped: by
/// then the pages count for themselves.
// SOLO-2
pub(super) struct Room(Option<(String, usize)>);

impl Drop for Room {
    fn drop(&mut self) {
        if let Some(mine) = self.0.take() {
            let mut t = PRIVATE.lock();
            if let Some(i) = t.growing.iter().position(|g| *g == mine) {
                t.growing.swap_remove(i);
            }
        }
    }
}

// SOLO-2: `None` when `size` more bytes in segment `name` would pass the
// run's share of memory.
pub(super) fn room_for(name: &str, size: usize) -> Option<Room> {
    if !are_private() || size == 0 {
        return Some(Room(None));
    }
    let limit = memory_share();
    let mut t = PRIVATE.lock();
    if t.taken().saturating_add(size) > limit {
        return None;
    }
    let grown = (name.to_string(), t.find(name).map_or(0, memory_of).saturating_add(size));
    t.growing.push(grown.clone());
    Some(Room(Some(grown)))
}

#[cfg(test)]
pub(super) static TEST_SHARE: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

fn memory_share() -> usize {
    #[cfg(test)]
    if TEST_SHARE.load(Ordering::Relaxed) > 0 {
        return TEST_SHARE.load(Ordering::Relaxed);
    }
    static SHARE: morloc_runtime_types::publish_once::PublishOnce<usize> =
        morloc_runtime_types::publish_once::PublishOnce::new();
    *SHARE.get_or_init(|| crate::cpus::usable_memory() / 2)
}

// SOLO-3
pub(super) fn refuse_in_forked_child(name: &str) -> Result<(), MorlocError> {
    if are_private() && crate::fork_policy::generation() != 0 {
        OUT_OF_SPACE.with(|f| f.set(true));
        return Err(MorlocError::Shm(format!(
            "a process forked by the program cannot make shared memory of its own ('{name}')"
        )));
    }
    Ok(())
}

/// A new, empty anonymous file, claimed under `name`; `None` when the name
/// is taken.
pub(super) fn create_private(name: &str) -> Result<Option<OwnedFd>, std::io::Error> {
    let mut t = PRIVATE.lock();
    if t.find(name).is_some() {
        return Ok(None);
    }
    let fd = anonymous_file(name)?;
    let kept = fd.try_clone()?;
    t.files.push((name.to_string(), kept));
    Ok(Some(fd))
}

#[cfg(target_os = "linux")]
fn anonymous_file(name: &str) -> Result<OwnedFd, std::io::Error> {
    let c = std::ffi::CString::new(name)?;
    let fd = unsafe { libc::memfd_create(c.as_ptr(), libc::MFD_CLOEXEC) };
    if fd < 0 {
        return Err(std::io::Error::last_os_error());
    }
    // SAFETY: SOLO-2: the descriptor just made, owned by nothing else.
    Ok(unsafe { OwnedFd::from_raw_fd(fd) })
}

#[cfg(not(target_os = "linux"))]
fn anonymous_file(_name: &str) -> Result<OwnedFd, std::io::Error> {
    Err(std::io::Error::from(std::io::ErrorKind::Unsupported))
}

/// Keep the file at `path` as segment `name`, in place of any anonymous file
/// of that name, and remove its path.
pub(super) fn adopt_file(name: &str, path: &str) -> std::io::Result<()> {
    let file = std::fs::OpenOptions::new().read(true).write(true).open(path)?;
    std::fs::remove_file(path)?;
    let mut t = PRIVATE.lock();
    t.files.retain(|(n, _)| n != name);
    t.files.push((name.to_string(), OwnedFd::from(file)));
    Ok(())
}

pub(super) fn open_private(name: &str) -> std::io::Result<OwnedFd> {
    match PRIVATE.lock().find(name) {
        Some(fd) => fd.try_clone(),
        None => Err(std::io::Error::from_raw_os_error(libc::ENOENT)),
    }
}

pub(super) fn forget_private(name: &str) {
    PRIVATE.lock().files.retain(|(n, _)| n != name);
}

pub(super) fn forget_private_volumes(stem: &str) {
    PRIVATE
        .lock()
        .files
        .retain(|(n, _)| !morloc_runtime_types::shm_names::is_volume_of(stem, n.trim_start_matches('/')));
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{child_test, is_test_child, rerun_output, wait_status};

    const DONE: i32 = 42;

    extern "C" fn end_the_run(status: i32) -> ! {
        unsafe { libc::_exit(status) }
    }

    extern "C" fn nothing() {}

    fn in_a_standalone_run(work: impl FnOnce(&str)) {
        if !is_test_child() {
            return;
        }
        crate::role::set_standalone(end_the_run, nothing);
        let dir = std::env::temp_dir().join(format!("mlc-private-seg-{}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let dir = dir.to_str().unwrap().to_string();
        shm_set_fallback_dir(&dir);
        let base = format!("mlc-solo-{}", std::process::id());
        shinit(&base, 0xffff).unwrap();
        work(&dir);
        let left = std::fs::read_dir(&dir).unwrap().count();
        std::fs::remove_dir_all(&dir).unwrap();
        assert_eq!(left, 0, "files left in the run directory");
        unsafe { libc::_exit(DONE) };
    }

    fn passes(test: &str) -> String {
        let out = rerun_output(test, &[]);
        let err = String::from_utf8_lossy(&out.stderr).into_owned();
        assert_eq!(out.status.code(), Some(DONE), "{err}");
        err
    }

    fn named_objects() -> usize {
        let mine = format!("mlc-solo-{}", std::process::id());
        std::fs::read_dir("/dev/shm")
            .map(|d| d.flatten().filter(|e| e.file_name().to_string_lossy().contains(&mine)).count())
            .unwrap_or(0)
    }

    #[test]
    fn a_standalone_run_names_no_object() {
        passes(child_test!(child_allocates));
    }

    #[test]
    #[ignore]
    fn child_allocates() {
        in_a_standalone_run(|_| {
            let blocks: Vec<AbsPtr> = [100, 1 << 20, 100 << 20].map(|n| shcalloc(1, n).unwrap()).to_vec();
            assert_eq!(named_objects(), 0);
            for p in blocks {
                let rel = abs2rel(p).unwrap();
                assert_eq!(rel2abs(rel).unwrap(), p);
                shfree(p).unwrap();
            }
        });
    }

    #[test]
    fn a_volume_past_the_share_of_memory_is_an_unlinked_file() {
        let err = passes(child_test!(child_passes_its_share));
        assert!(err.contains("falling back to file-backed"), "{err}");
    }

    #[test]
    #[ignore]
    fn child_passes_its_share() {
        in_a_standalone_run(|_| {
            TEST_SHARE.store(8 << 20, Ordering::Relaxed);
            let p = shcalloc(1, 32 << 20).unwrap();
            unsafe { *p.add((32 << 20) - 1) = 7 };
            let in_memory = PRIVATE.lock().in_memory();
            assert!(in_memory <= 8 << 20, "{in_memory} bytes in memory");
            assert!(PRIVATE.lock().growing.is_empty());
        });
    }

    // SOLO-2: only a file in memory counts, and only Linux makes one.
    #[cfg(target_os = "linux")]
    #[test]
    fn a_page_made_for_a_growing_segment_is_counted_once() {
        passes(child_test!(child_counts_as_it_grows));
    }

    #[cfg(target_os = "linux")]
    #[test]
    #[ignore]
    fn child_counts_as_it_grows() {
        in_a_standalone_run(|_| {
            const MIB: usize = 1 << 20;
            let before = PRIVATE.lock().taken();
            let room = room_for("/mlc-grown", 4 * MIB).unwrap();
            assert_eq!(PRIVATE.lock().taken(), before + 4 * MIB);
            let file = std::fs::File::from(create_private("/mlc-grown").unwrap().unwrap());
            for half in 0..2 {
                std::os::unix::fs::FileExt::write_all_at(&file, &vec![1u8; 2 * MIB], (half * 2 * MIB) as u64).unwrap();
                assert_eq!(PRIVATE.lock().taken(), before + 4 * MIB);
            }
            drop(room);
            assert_eq!(PRIVATE.lock().taken(), before + 4 * MIB);
            forget_private("/mlc-grown");
            assert_eq!(PRIVATE.lock().taken(), before);
        });
    }

    // SOLO-3: the child's failure counts nothing, so the parent's next
    // volume is numbered and found as if there had been no child.
    #[test]
    fn a_forked_child_makes_no_volume() {
        let err = passes(child_test!(child_forks_and_grows));
        assert!(err.contains("cannot make shared memory of its own"), "{err}");
    }

    #[test]
    #[ignore]
    fn child_forks_and_grows() {
        in_a_standalone_run(|_| {
            let shared = shcalloc(1, 64).unwrap();
            let pid = unsafe { libc::fork() };
            if pid == 0 {
                unsafe { *shared = 9 };
                let _ = shmalloc(200 << 20);
                unsafe { libc::_exit(0) };
            }
            assert_eq!(wait_status(pid), 1);
            assert_eq!(unsafe { *shared }, 9);
            assert!(!volume_was_made(PRIMARY_VOLUME + 1));
            let p = shmalloc(200 << 20).unwrap();
            shfree(p).unwrap();
        });
    }
}
