use super::*;

/// Map the primary volume of the program named `shm_basename`, creating it
/// with `shm_size` data bytes when it does not exist yet. The process that
/// creates it owns the program's volumes; the others are made by growth.
pub fn shinit(shm_basename: &str, shm_size: usize) -> Result<*mut ShmHeader, MorlocError> {
    crate::stream::registry_reopen();
    // Unmap (and, for the owner, remove) the volumes on any normal exit,
    // even one that bypasses an explicit shclose.
    if !ATEXIT_REGISTERED.swap(true, Ordering::SeqCst) {
        unsafe { libc::atexit(shclose_atexit) };
    }
    if get_common_basename() == shm_basename {
        let mapped = VOLUMES.lock().slots[PRIMARY_VOLUME].ptr();
        if !mapped.is_null() {
            return Ok(mapped);
        }
    }
    // SHM-12: one program's volumes at a time; a new one follows shclose.
    let current = get_common_basename();
    if !current.is_empty() && current != shm_basename {
        return Err(MorlocError::Shm(format!(
            "shinit: shared memory is open for '{}'; close it before opening '{}'",
            current, shm_basename
        )));
    }
    {
        let mut cb = COMMON_BASENAME.lock();
        set_cstr(&mut *cb, shm_basename);
    }
    let shm_name = volume_name(shm_basename, PRIMARY_VOLUME);
    if let Some(shm) = create_and_register(&shm_name, PRIMARY_VOLUME, shm_size, VOLUME_GENERAL)? {
        claim_program();
        crate::shm_stats::init()?;
        return Ok(shm);
    }
    match open_and_register(&shm_name, PRIMARY_VOLUME)? {
        Ok(shm) => {
            crate::shm_stats::init()?;
            Ok(shm)
        }
        Err(miss) => Err(MorlocError::Shm(format!(
            "volume '{}' exists but cannot be opened: {:?}",
            shm_name, miss
        ))),
    }
}

/// The fork generation of the process that created the program's primary
/// volume, or `u64::MAX` (FORK-14). Only it removes volumes: a volume lives as long as the program, since any
/// process may hold a pointer into one another process created, and a
/// removed name can be created again as a different volume under the
/// same index.
static OWNER_GENERATION: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(u64::MAX);

// FORK-14
pub(super) fn claim_program() {
    OWNER_GENERATION.store(crate::fork_policy::generation(), Ordering::SeqCst);
}

pub(crate) fn owns_program() -> bool {
    OWNER_GENERATION.load(Ordering::SeqCst) == crate::fork_policy::generation()
}

/// Create volume `name` with `data_size` data bytes, initialise it, and
/// map it at `volume_index`; `None` when the name is already taken.
pub(super) fn create_and_register(
    name: &str,
    volume_index: usize,
    data_size: usize,
    kind: u32,
) -> Result<Option<*mut ShmHeader>, MorlocError> {
    let full_size = data_size
        .checked_add(std::mem::size_of::<ShmHeader>())
        .ok_or_else(|| MorlocError::Shm(format!("volume size {} overflows", data_size)))?;
    let Some(seg) = create_segment_with(name, full_size, kind == VOLUME_LARGE)? else {
        return Ok(None);
    };
    let shm = seg.ptr as *mut ShmHeader;
    let data_size = seg.len - std::mem::size_of::<ShmHeader>();
    // SAFETY: SHM-12: this process created the volume and nothing can use it
    // before its magic is stored, which `init_volume` does last.
    if let Err(e) = unsafe { init_volume(shm, volume_index, &seg.label, data_size, kind) } {
        discard_segment(&seg, name);
        return Err(e);
    }
    Ok(Some(register_volume(volume_index, shm, data_size)))
}

/// Write a new volume's header and its single free block, then publish it
/// by storing the magic.
///
/// # Safety
/// `shm` must be a fresh mapping of `data_size` data bytes that no process
/// can have used, since its magic has never been stored.
// SHM-13, SHM-18
pub(super) unsafe fn init_volume(
    shm: *mut ShmHeader,
    volume_index: usize,
    label: &str,
    data_size: usize,
    kind: u32,
) -> Result<(), MorlocError> {
    let (first_block, first_size) = if kind == VOLUME_LARGE {
        (large_block(shm), data_size.checked_sub(large_data_offset()))
    } else {
        (volume_data(shm) as *mut BlockHeader, data_size.checked_sub(std::mem::size_of::<BlockHeader>()))
    };
    let first_size =
        first_size.ok_or_else(|| MorlocError::Shm(format!("a {} byte volume cannot hold a block", data_size)))?;
    (*shm).kind.store(kind, Ordering::Relaxed);
    (*shm).committed.store(0, Ordering::Relaxed);
    let mut name_buf = [0u8; MAX_FILENAME_SIZE];
    set_cstr(&mut name_buf, label);
    (*shm).volume_name = name_buf;
    (*shm).volume_index = volume_index as i32;
    (*shm).poison = poison_on_free() as usize;
    (*shm).volume_size = data_size;
    ShmLock::init(std::ptr::addr_of_mut!((*shm).lock))?;
    (*shm).cursor = if kind == VOLUME_LARGE { VOLNULL } else { 0 };
    // SHM-12
    (*shm).next_index.store(
        if volume_index == PRIMARY_VOLUME { PRIMARY_VOLUME as u32 + 1 } else { 0 },
        Ordering::Relaxed,
    );
    // SIDE-11
    (*shm).next_ordinal.store(1, Ordering::Relaxed);
    (*first_block).reference_count.store(0, Ordering::Relaxed);
    (*first_block).set_size(first_size);
    (*first_block).set_magic(BLK_MAGIC);
    (*shm).magic.store(SHM_MAGIC, Ordering::Release);
    Ok(())
}

/// Take the program-wide settings a volume's header records: the primary
/// volume's poison setting holds for every process (SHM-6).
///
/// # Safety
/// `shm` must point to a published volume header.
pub(super) unsafe fn adopt_volume_settings(volume_index: usize, shm: *const ShmHeader) {
    if volume_index == PRIMARY_VOLUME {
        POISON.store(if (*shm).poison != 0 { 2 } else { 1 }, Ordering::Relaxed);
    }
}

// SHM-10: a volume this process already maps keeps that mapping; the new
// one is dropped and the existing header returned.
fn register_volume(volume_index: usize, shm: *mut ShmHeader, data_size: usize) -> *mut ShmHeader {
    let mut vols = VOLUMES.lock();
    let existing = vols.slots[volume_index].ptr();
    if !existing.is_null() {
        drop(vols);
        // SAFETY: mapped by the caller with this length and not yet shared.
        unsafe { libc::munmap(shm as *mut libc::c_void, data_size + std::mem::size_of::<ShmHeader>()) };
        return existing;
    }
    unsafe { adopt_volume_settings(volume_index, shm) };
    let listed = vols.used.iter().any(|&i| i as usize == volume_index);
    vols.slots[volume_index].set(shm, data_size);
    vols.mark_used(volume_index);
    // SHM-18: a large volume is published with no size, so every resolve
    // into it takes the path that bounds it by its committed bytes.
    let large = unsafe { (*shm).kind.load(Ordering::Acquire) } == VOLUME_LARGE;
    if volume_index < MAX_VOLUME_NUMBER {
        LARGE_SIZE[volume_index].store(if large { data_size } else { 0 }, Ordering::Release);
    }
    publish_vol(volume_index, shm, if large { 0 } else { data_size });
    // SHM-10
    if !listed && volume_index < MAX_VOLUME_NUMBER {
        let n = PUBLISHED_LEN.load(Ordering::Relaxed);
        PUBLISHED[n].store(volume_index as u16, Ordering::Relaxed);
        PUBLISHED_LEN.store(n + 1, Ordering::Release);
    }
    shm
}

/// Map an existing, initialised volume at `volume_index`.
pub(super) fn open_and_register(
    name: &str,
    volume_index: usize,
) -> Result<Result<*mut ShmHeader, ShopenMiss>, MorlocError> {
    let (shm, data_size) = match open_volume(name)? {
        Ok(v) => v,
        Err(miss) => return Ok(Err(miss)),
    };
    let stored = unsafe { (*shm).volume_index };
    if usize::try_from(stored).ok() != Some(volume_index) {
        // SAFETY: mapped just above with this length.
        unsafe {
            libc::munmap(shm as *mut libc::c_void, data_size + std::mem::size_of::<ShmHeader>());
        }
        return Err(MorlocError::Shm(format!(
            "volume '{}' records index {}, not {}",
            name, stored, volume_index
        )));
    }
    Ok(Ok(register_volume(volume_index, shm, data_size)))
}

/// Reason `shopen_diag` could not return a mapped volume, so callers
/// (notably `rel2abs`) can render a precise diagnostic.
#[derive(Debug)]
pub enum ShopenMiss {
    /// COMMON_BASENAME is empty: this process never called `shinit`, so a
    /// relptr was used before initialisation.
    NotInitialized,
    /// Basename is set but neither `/dev/shm/<basename>-<i>` nor the
    /// file-backed fallback at `<fallback_dir>/<basename>-<i>` could be
    /// opened. Common causes: the writer never created this volume,
    /// the writer crashed before sending, basename mismatch between
    /// writer and reader, or another process (or stale-SHM cleanup)
    /// unlinked the segment.
    FileMissing {
        basename: String,
        volume_index: usize,
        fallback_dir: String,
        shm_errno: i32,
    },
}

/// Map an existing volume (or return the cached mapping), or say why it
/// could not be mapped.
pub fn shopen_diag(
    volume_index: usize,
) -> Result<Result<*mut ShmHeader, ShopenMiss>, MorlocError> {
    {
        let vols = VOLUMES.lock();
        if !vols.slots[volume_index].is_null() {
            return Ok(Ok(vols.slots[volume_index].ptr()));
        }
    }
    let basename = {
        let cb = COMMON_BASENAME.lock();
        get_cstr_buf(&cb).to_string()
    };
    if basename.is_empty() {
        return Ok(Err(ShopenMiss::NotInitialized));
    }
    open_and_register(&volume_name(&basename, volume_index), volume_index)
}

/// Open the existing segment `name`: the tmpfs object, or, when that is an
/// empty stub or absent, the file of the same name in the fallback
/// directory. Returns the descriptor and the segment's size.
pub(crate) fn open_segment(name: &str) -> Result<Result<(OwnedFd, usize), ShopenMiss>, MorlocError> {
    let name_cstr = std::ffi::CString::new(name)
        .map_err(|_| MorlocError::Shm(format!("segment name '{}' contains NUL", name)))?;
    // SOLO-2
    if are_private() {
        return match open_private(name) {
            Ok(fd) => {
                let size = fd_size(&fd, name)?;
                Ok(Ok((fd, size)))
            }
            Err(e) => {
                let (basename, volume_index) = split_volume_name(name);
                Ok(Err(ShopenMiss::FileMissing {
                    basename: basename.to_string(),
                    volume_index,
                    fallback_dir: String::new(),
                    shm_errno: e.raw_os_error().unwrap_or(0),
                }))
            }
        };
    }
    // SAFETY: name_cstr is a valid null-terminated CString.
    let fd = unsafe { libc::shm_open(name_cstr.as_ptr(), libc::O_RDWR, 0o666) };
    let shm_errno = if fd == -1 { unsafe { crate::utility::errno_val() } } else { 0 };
    if fd != -1 {
        let fd = unsafe { OwnedFd::from_raw_fd(fd) };
        let size = fd_size(&fd, name)?;
        // An empty tmpfs object is the stub a creator leaves when the
        // segment itself had to go to the fallback directory.
        if size > 0 {
            return Ok(Ok((fd, size)));
        }
    }
    let fallback = get_fallback_dir().unwrap_or_default();
    let missing = |fallback_dir: String| {
        let (basename, volume_index) = split_volume_name(name);
        let basename = basename.to_string();
        ShopenMiss::FileMissing { basename, volume_index, fallback_dir, shm_errno }
    };
    if fallback.is_empty() {
        return Ok(Err(missing(fallback)));
    }
    let path = std::ffi::CString::new(fallback_file(&fallback, name))
        .map_err(|_| MorlocError::Shm(format!("segment path for '{}' contains NUL", name)))?;
    let fd = unsafe { libc::open(path.as_ptr(), libc::O_RDWR | libc::O_CLOEXEC) };
    if fd == -1 {
        return Ok(Err(missing(fallback)));
    }
    let fd = unsafe { OwnedFd::from_raw_fd(fd) };
    match fd_size(&fd, name)? {
        0 => Ok(Err(missing(fallback))),
        size => Ok(Ok((fd, size))),
    }
}

fn fd_size(fd: &OwnedFd, name: &str) -> Result<usize, MorlocError> {
    // SAFETY: zeroed memory is valid for libc::stat.
    let mut sb: libc::stat = unsafe { std::mem::zeroed() };
    if unsafe { libc::fstat(fd.as_raw_fd(), &mut sb) } == -1 {
        return Err(MorlocError::Shm(format!("Cannot fstat SHM segment '{}'", name)));
    }
    Ok(usize::try_from(sb.st_size).unwrap_or(0))
}

/// Map the existing volume `name`. The header is read and checked before
/// anything is mapped, so a truncated or uninitialised file is refused
/// instead of faulting.
fn open_volume(name: &str) -> Result<Result<(*mut ShmHeader, usize), ShopenMiss>, MorlocError> {
    let (fd, file_size) = match open_segment(name)? {
        Ok(v) => v,
        Err(miss) => return Ok(Err(miss)),
    };
    let hdr = std::mem::size_of::<ShmHeader>();
    if file_size < hdr {
        return Err(MorlocError::Shm(format!(
            "SHM volume '{}' is {} bytes, too small to hold its header",
            name, file_size
        )));
    }
    // The header is read through a mapping of its own: macOS shared-memory
    // objects support mmap but not read.
    let head = map_shared(&fd, hdr)
        .ok_or_else(|| lost(MorlocError::Shm(format!("Cannot read the header of SHM volume '{}'", name))))?;
    // SAFETY: `head` maps `hdr` bytes of the file, which holds at least that
    // many, and every bit pattern is a valid header.
    let (magic, data_size) = unsafe {
        let header = &*(head as *const ShmHeader);
        let fields = (header.magic.load(Ordering::Acquire), header.volume_size);
        libc::munmap(head as *mut libc::c_void, hdr);
        fields
    };
    if magic != SHM_MAGIC {
        return Err(MorlocError::Shm(format!(
            "SHM volume '{}' is not initialised (its creator may have died)",
            name
        )));
    }
    let full_size = match data_size.checked_add(hdr) {
        Some(n) if n <= file_size => n,
        _ => {
            return Err(MorlocError::Shm(format!(
                "SHM volume '{}' claims {} data bytes but the file holds {}",
                name, data_size, file_size
            )))
        }
    };
    let ptr = map_shared(&fd, full_size)
        .ok_or_else(|| lost(MorlocError::Shm(format!("Cannot mmap SHM volume '{}'", name))))?;
    Ok(Ok((ptr as *mut ShmHeader, data_size)))
}

/// Map `len` bytes of `fd` shared, read-write.
pub(crate) fn map_shared(fd: &OwnedFd, len: usize) -> Option<*mut u8> {
    // SAFETY: mmap on a valid descriptor; the result is checked.
    let ptr = unsafe {
        libc::mmap(
            std::ptr::null_mut(),
            len,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_SHARED,
            fd.as_raw_fd(),
            0,
        )
    };
    (ptr != libc::MAP_FAILED).then_some(ptr as *mut u8)
}

/// Unmap every SHM volume, and remove the program's volumes if this process
/// owns them (see `OWNER_GENERATION`). Runs registered `shclose` hooks
/// first (companion segment teardowns) so callers of `shclose` don't
/// have to know which subsystems are alive. The allocator is then back in
/// its pre-`shinit` state: allocating fails until `shinit` runs again,
/// rather than growing a volume that no owner would ever remove.
pub fn shclose() -> Result<(), MorlocError> {
    run_shclose_hooks();
    let mut vols = VOLUMES.lock();
    shclose_locked(&mut vols);
    CURRENT_VOLUME.store(0, Ordering::Release);
    COMMON_BASENAME.lock().fill(0);
    Ok(())
}

// DAEMON-5: set when the process starts to exit; teardown hooks then remove
// names and keep their mappings.
pub(super) static EXITING: AtomicBool = AtomicBool::new(false);

pub(crate) fn exiting() -> bool {
    EXITING.load(Ordering::SeqCst)
}

// DAEMON-5
pub fn shretire() -> Result<(), MorlocError> {
    EXITING.store(true, Ordering::SeqCst);
    run_shclose_hooks();
    let vols = VOLUMES.lock();
    retire_names();
    drop(vols);
    COMMON_BASENAME.lock().fill(0);
    Ok(())
}

pub(super) fn retire_names() {
    if owns_program() {
        let basename = get_cstr_buf(&COMMON_BASENAME.lock()).to_string();
        let fallback = get_cstr_buf(&FALLBACK_DIR.lock()).to_string();
        remove_program_volumes(&basename, &fallback);
        OWNER_GENERATION.store(u64::MAX, Ordering::SeqCst);
    }
}

/// Blocks currently held across every mapped volume, and the bytes they
/// cover. Walks each volume's block chain; a block is held when its
/// reference count is non-zero.
///
/// Volume files only ever grow, so their size records what has been
/// allocated rather than what is still in use. This reports the latter,
/// which is what tells a leak apart from a working set that has settled.
/// `hist` receives a count per power-of-two size class (index i covers
/// sizes in [2^i, 2^(i+1))), which identifies what is being held rather
/// than only how much.
pub fn live_block_stats(hist: &mut [usize]) -> (usize, usize) {
    let hdr_size = std::mem::size_of::<BlockHeader>();
    let mut blocks = 0usize;
    let mut bytes = 0usize;
    let vols = VOLUMES.lock();
    for &slot_idx in &vols.used {
        let slot = vols.slots[slot_idx as usize];
        if slot.is_null() {
            continue;
        }
        if is_large(slot_idx as usize) {
            let blk = large_block(slot.ptr());
            // SAFETY: SHM-18: the header lies in the volume's committed first page.
            let n = unsafe { (*blk).reference_count.load(Ordering::Relaxed) };
            if n != 0 {
                // SAFETY: SHM-18: as above.
                let size = unsafe { (*blk).size() };
                blocks += 1;
                bytes += size;
                if !hist.is_empty() {
                    let cls = (usize::BITS - size.leading_zeros()) as usize;
                    hist[cls.min(hist.len() - 1)] += 1;
                }
            }
            continue;
        }
        unsafe {
            let base = volume_data(slot.ptr());
            let end = base.add(slot.data_size()) as *const u8;
            let mut blk = base as *mut BlockHeader;
            while (blk as *const u8) < end
                && (end as usize) - (blk as usize) >= hdr_size
            {
                if (*blk).magic() != BLK_MAGIC {
                    break;
                }
                let size = (*blk).size();
                if size == 0 || size > slot.data_size() {
                    break;
                }
                if (*blk).reference_count.load(Ordering::Relaxed) != 0 {
                    blocks += 1;
                    bytes += size;
                    if !hist.is_empty() {
                        let cls = (usize::BITS - size.leading_zeros()) as usize;
                        hist[cls.min(hist.len() - 1)] += 1;
                    }
                }
                blk = data_of(blk).add(size) as *mut BlockHeader;
            }
        }
    }
    (blocks, bytes)
}

/// Returns true if `ptr` falls inside any currently-mapped SHM volume.
/// Used by `shfree` as a safety guard against being called with a
/// stale pointer after `shclose` (e.g. a worker that was holding an
/// SHM ptr when its request was failed by the recovery quiesce).
pub(super) fn ptr_is_in_any_volume(ptr: AbsPtr) -> bool {
    published_volume_of(ptr).is_some()
}

pub(super) fn ptr_in_volumes(vols: &VolumeTable, ptr: AbsPtr) -> bool {
    let p = ptr as usize;
    for &slot_idx in &vols.used {
        let slot = vols.slots[slot_idx as usize];
        if slot.is_null() {
            continue;
        }
        let base = volume_data(slot.ptr()) as usize;
        if p >= base && p < base + slot.data_size() {
            return true;
        }
    }
    false
}

/// Internal: do the unlink/munmap walk under already-held locks.
fn shclose_locked(vols: &mut VolumeTable) {
    // Drain `used` once into a local list; `mark_free` would O(N) on
    // each removal otherwise.
    let used: Vec<u16> = std::mem::take(&mut vols.used);
    // SHM-10, DAEMON-1
    PUBLISHED_LEN.store(0, Ordering::Release);
    for slot_idx in used {
        let i = slot_idx as usize;
        let shm = vols.slots[i].ptr();
        if shm.is_null() {
            continue;
        }
        // Withdraw from the lock-free table BEFORE we unmap, so any
        // racing rel2abs inline can't read a stale data_base and
        // dereference an unmapped page. The Release-store ensures the
        // null is visible before munmap is observed.
        unpublish_vol(i);
        // SAFETY: shm is a valid mmap'd pointer stored in VOLUMES, mapped
        // with this length.
        unsafe {
            let full_size = (*shm).volume_size + std::mem::size_of::<ShmHeader>();
            libc::munmap(shm as *mut libc::c_void, full_size);
        }
        vols.slots[i] = SendPtr::null();
    }
    retire_names();
}

/// Remove every volume named for `basename`, whichever process created it:
/// the shared-memory objects its markers record and the file-backed volumes,
/// both found in the fallback directory.
fn remove_program_volumes(basename: &str, fallback: &str) {
    let stem = basename.trim_start_matches('/');
    if stem.is_empty() {
        return;
    }
    // SOLO-2
    if are_private() {
        return forget_private_volumes(stem);
    }
    let is_volume = |file: &str| morloc_runtime_types::shm_names::is_volume_of(stem, file);
    if fallback.is_empty() {
        // Nothing records this program's objects: try every numbered index,
        // and the one being created if its creator died before counting it
        // (SHM-12).
        let last = published_header(PRIMARY_VOLUME)
            .map(|p| unsafe { (*p).next_index.load(Ordering::Acquire) } as usize)
            .filter(|&n| n > PRIMARY_VOLUME)
            .map_or(MAX_VOLUME_NUMBER - 1, |n| n.min(MAX_VOLUME_NUMBER - 1));
        for i in 1..=last {
            if let Ok(c) = std::ffi::CString::new(volume_name(basename, i)) {
                unsafe { libc::shm_unlink(c.as_ptr()) };
            }
        }
        return;
    }
    let dir = fallback.trim_end_matches('/');
    let Ok(entries) = std::fs::read_dir(dir) else { return };
    for file in entries.flatten().filter_map(|e| e.file_name().into_string().ok()) {
        let (object, path) = match file.strip_suffix(MARKER_SUFFIX) {
            Some(seg) if is_volume(seg) => (Some(format!("/{seg}")), format!("{dir}/{file}")),
            None if is_volume(&file) => (None, format!("{dir}/{file}")),
            _ => continue,
        };
        // The object goes before its marker; see `unlink_segment`.
        if let Some(c) = object.and_then(|o| std::ffi::CString::new(o).ok()) {
            unsafe { libc::shm_unlink(c.as_ptr()) };
        }
        if let Ok(c) = std::ffi::CString::new(path) {
            unsafe { libc::unlink(c.as_ptr()) };
        }
    }
}
