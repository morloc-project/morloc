use super::*;

//
// The SHM `RegistrySlot` holds the IDENTITY of an open stream (path,
// schema, cursor, etc.). The per-process `ProcessLocalSlot` holds the
// PHYSICAL OS state for that slot in this process: fd, mmap region,
// decompression cache. Splitting them this way lets the SHM slot be
// shared across pools without trying to share fds (which can't be
// safely shared across forks anyway).
//
// Lazy invalidation: every access through `with_process_local_slot`
// re-checks the SHM slot's generation against the cached_generation.
// On mismatch, the local entry is dropped (closing the fd and unmap)
// and the access falls back to attach-by-path-from-SHM.

/// Per-process physical state for an open SHM slot.
pub struct ProcessLocalSlot {
    /// Generation observed at the last validation. If the SHM slot's
    /// current generation differs, this entry is stale and must be
    /// dropped before use.
    pub cached_generation: u64,

    /// PROT_READ mmap of the underlying file. For IFile/IStream this
    /// covers the entire file. For OStream this is null (writes go
    /// through `pwrite` against `fd`).
    pub mmap_ptr:  AbsPtr,
    pub mmap_size: u64,

    /// How much of the start of the mapping has been handed back to the
    /// kernel ('drop_read_pages'): an IStream reads its file forward, once.
    pub pages_dropped: u64,

    /// IStream only: the file the mapping was made from, kept open so that
    /// 'drop_read_pages' can map read pages afresh.
    pub map_file: Option<std::fs::File>,

    /// Per-handle decompressed-sub-packet LRU. Lives on the heap so
    /// dropping the entry from the HashMap shfree's the SHM blocks
    /// referenced by the cache.
    pub(crate) cache: crate::fork_policy::ForkLocal<Box<StreamCache>>,

    // FMT-12
    pub root: Arc<SchemaRoot>,

    /// Parsed element schema (for list-valued kinds, the schema of
    /// one element).
    pub elem_schema: Schema,

    // SLOT-36
    pub(crate) leaf_scan: Option<morloc_runtime_types::schema::SymbolScan>,

    /// IFile only: copy of the SHM slot's sub-packet entry array.
    /// Resident in process-local memory for fast random access without
    /// going through `rel2abs` per query. Empty for IStream / OStream.
    pub subpacket_entries_local: Vec<morloc_runtime_types::packet::SubpacketEntry>,

    /// IFile only: cumulative element-count per sub-packet, built
    /// lazily on first random-access query from `subpacket_entries_local`.
    /// `cum[i]` is the total element count of sub-packets `0..i`, so a
    /// global element index `g` lands in the sub-packet
    /// `locate_elem(cum, g)`. Survives across bracket accesses on the
    /// same handle.
    pub subpacket_elem_cum: Option<Vec<u64>>,

    /// For DATA_PACKET files opened as IFile, the file is a single
    /// "sub-packet" starting at offset 0 and the entry array has one
    /// entry (offset=0, elem_count=<Array size>). The walker handles
    /// this flag to skip the stream-header / footer parsing paths.
    pub is_data_packet: bool,

    /// `FORK_EPOCH` when this slot was made. A slot from before a fork that
    /// the child reaches is its parent's: its descriptor was closed.
    pub(crate) fork_epoch: u64,

    // FMT-10
    pub(crate) origin: crate::origin::Origin,

    // FMT-9
    pub(super) landed: Option<Arc<Schema>>,
}

pub(super) fn fork_epoch() -> u64 {
    crate::fork_policy::generation()
}

impl ProcessLocalSlot {
    pub(super) fn new(cached_generation: u64, root: Arc<SchemaRoot>, elem_schema: Schema, cache_cap: u64) -> Self {
        ProcessLocalSlot {
            root,
            cached_generation,
            mmap_ptr: std::ptr::null_mut(),
            mmap_size: 0,
            pages_dropped: 0,
            map_file: None,
            cache: crate::fork_policy::ForkLocal::new(Box::new(StreamCache::new(cache_cap))),
            leaf_scan: super::txn::leaf_scan(&elem_schema),
            elem_schema,
            subpacket_entries_local: Vec::new(),
            subpacket_elem_cum: None,
            is_data_packet: false,
            fork_epoch: fork_epoch(),
            origin: crate::origin::Origin::Outside,
            landed: None,
        }
    }

    // FMT-9: the cache was checked under the old element schema.
    fn land(&mut self, root: Arc<Schema>) {
        self.release_cache();
        self.elem_schema = super::open::stream_elem(&root);
        self.leaf_scan = super::txn::leaf_scan(&self.elem_schema);
        self.landed = Some(root);
    }

    pub(super) fn decode_root(&self) -> Arc<Schema> {
        self.landed.clone().unwrap_or_else(|| Arc::new(self.root.tree().clone()))
    }

    fn release_cache(&mut self) {
        if self.cache.is_inherited() {
            return;
        }
        for entry in self.cache.entries.drain(..) {
            let _ = crate::shm::release(entry.shm_packet);
        }
        ahead_join(&mut self.cache);
        for entry in self.cache.ahead.drain(..) {
            let _ = crate::shm::release(entry.block);
        }
        for (block, _) in self.cache.spare.drain(..) {
            let _ = crate::shm::release(block);
        }
        let held = self.cache.current_bytes;
        self.cache.uncount(held);
    }
}

impl Drop for ProcessLocalSlot {
    fn drop(&mut self) {
        // Drop the decompression cache first, releasing the cache's own
        // references (SHM-7). Then unmap the file region.
        self.release_cache();
        if !self.mmap_ptr.is_null() && self.mmap_size > 0 {
            unsafe {
                libc::munmap(self.mmap_ptr as *mut libc::c_void, self.mmap_size as usize);
            }
        }
    }
}

// SAFETY: ProcessLocalSlot's only !Send field is `mmap_ptr` (a raw
// `*mut u8` returned by mmap) and the AbsPtr fields inside `cache`.
// The mmap region is process-wide (kernel-resident, not thread-bound),
// the fd is a kernel handle with no thread affinity, and the cache's
// SHM blocks are refcounted in SHM. Access is serialised by the
// PROCESS_LOCAL_SLOTS Mutex; we move ownership across threads only
// while the entry is detached from the map.
unsafe impl Send for ProcessLocalSlot {}

/// A process's entry for one handle.

/// Per-process map from handle int to physical OS state. Lazily
/// initialised on first access; cleared on `shclose_atexit`-style
/// teardown.
///
/// An operation takes one of a handle's idle slots out of the map, or
/// attaches another when every one is out, and puts it back when it ends. Threads writing one handle at once take turns on its
/// stream's slot lock; a written handle's slot holds only its schemas. The
/// map lock is never held across an operation's I/O.
/// A handle's idle slots in this process, and the bytes their caches hold.
#[derive(Default)]
pub(crate) struct HandleSlots {
    pub(super) idle: Vec<ProcessLocalSlot>,
    pub(super) cache_bytes: std::sync::Arc<std::sync::atomic::AtomicU64>,
    pub(super) root: Option<Arc<SchemaRoot>>,
    pub(super) checked: Vec<(Arc<SchemaRoot>, bool, bool)>,
    pub(super) landing: Option<Arc<Schema>>,
}

// FMT-9: a read handle's elements decode under the type this process reads it at.
pub(super) fn land_handle(handle: i64, stored: &SchemaRoot, requested: &Schema, landing: Option<Schema>) -> Result<(), MorlocError> {
    let root = landing.unwrap_or_else(|| requested.clone());
    let mut guard = PROCESS_LOCAL_SLOTS.lock();
    let slots = guard.get_or_insert_with(std::collections::HashMap::new).entry(handle).or_default();
    match &slots.landing {
        Some(old) if schemas_equivalent(old, &root) => Ok(()),
        Some(_) => Err(MorlocError::Other(format!(
            "the handle to '{}' is already read in this process with elements of another fixed length",
            stored.text(),
        ))),
        None => {
            slots.landing = Some(Arc::new(root));
            Ok(())
        }
    }
}

// FMT-12
pub(super) fn handle_matches(handle: i64, requested: &Arc<SchemaRoot>, read: bool) -> Result<(bool, Arc<SchemaRoot>), MorlocError> {
    let known = {
        let guard = PROCESS_LOCAL_SLOTS.lock();
        match guard.as_ref().and_then(|m| m.get(&handle)) {
            None => None,
            Some(slots) => {
                let stored = slots.root.clone().or_else(|| slots.idle.first().map(|l| l.root.clone()));
                if let (Some(stored), Some((_, _, ok))) = (&stored, slots.checked.iter().find(|(r, k, _)| *k == read && Arc::ptr_eq(r, requested))) {
                    return Ok((*ok, stored.clone()));
                }
                stored
            }
        }
    };
    let stored = match known {
        Some(root) => root,
        None => slot_root(handle, shared_handle_schema_str(handle)?.as_bytes())?,
    };
    // FMT-9: a read handle widens and lands; a written one stays exact.
    let ok = if read {
        match reads_as(stored.tree(), requested.tree()) {
            Ok(landing) => {
                land_handle(handle, &stored, requested.tree(), landing)?;
                true
            }
            Err(_) => false,
        }
    } else {
        Arc::ptr_eq(&stored, requested) || schemas_compatible(stored.tree(), requested.tree())
    };
    let mut guard = PROCESS_LOCAL_SLOTS.lock();
    let slots = guard.get_or_insert_with(std::collections::HashMap::new).entry(handle).or_default();
    slots.root.get_or_insert_with(|| stored.clone());
    if slots.checked.len() < 8 {
        slots.checked.push((requested.clone(), read, ok));
    }
    Ok((ok, stored))
}

pub(crate) static PROCESS_LOCAL_SLOTS: Held<Option<std::collections::HashMap<i64, HandleSlots>>> =
    Held::new(2, None);

// SHM-8: what keeps a worker from retiring.
pub(crate) fn morloc_retire_blockers() -> i64 {
    drop_ended_slots();
    crate::shm::held_references()
}

/// This thread's use of a handle's slot, put back with `give_back`.
pub(super) struct LocalClaim {
    pub(super) handle: i64,
}

impl LocalClaim {
    pub(super) fn give_back(self, local: ProcessLocalSlot) {
        let mut guard = PROCESS_LOCAL_SLOTS.lock();
        let idle = &mut guard.get_or_insert_with(std::collections::HashMap::new).entry(self.handle).or_default().idle;
        let spare = if idle.len() < idle_slots_kept() {
            idle.push(local);
            None
        } else {
            Some(local)
        };
        drop(guard);
        drop(spare);
    }
}

/// Claim `handle`'s slot for one operation, taking its idle slot if there
/// is one.
pub(super) fn claim_process_local_slot(
    handle: i64,
) -> (LocalClaim, Option<ProcessLocalSlot>, std::sync::Arc<std::sync::atomic::AtomicU64>, Option<Arc<Schema>>) {
    let mut guard = PROCESS_LOCAL_SLOTS.lock();
    let slots = guard.get_or_insert_with(std::collections::HashMap::new).entry(handle).or_default();
    (LocalClaim { handle }, slots.idle.pop(), slots.cache_bytes.clone(), slots.landing.clone())
}

/// Idle slots kept per handle: threads using one handle at once each find
/// a warm one (a read slot's mapping and decompressed cache) when they come
/// back, rather than building one that is then discarded.
pub(super) fn idle_slots_kept() -> usize {
    static KEPT: morloc_runtime_types::publish_once::PublishOnce<usize> = morloc_runtime_types::publish_once::PublishOnce::new();
    *KEPT.get_or_init(|| std::thread::available_parallelism().map_or(4, |n| n.get()).clamp(1, 16))
}

/// Run `f` against the process-local slot for `handle`. On entry the
/// function validates the SHM slot's generation against the cached
/// entry; if stale (or missing), it drops any stale entry and
/// attaches afresh by reading the SHM slot's path + kind.
pub fn with_process_local_slot<R>(
    handle: i64,
    f: impl FnOnce(&mut ProcessLocalSlot, &'static RegistrySlot) -> Result<R, MorlocError>,
) -> Result<R, MorlocError> {
    let (claim, mut local, slot) = enter_local(handle)?;
    let result = match std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        f(&mut local, slot)
    })) {
        Ok(r) => r,
        Err(panic) => {
            leave_local(handle, claim, local);
            std::panic::resume_unwind(panic);
        }
    };
    leave_local(handle, claim, local);
    result
}

pub(super) fn enter_local(handle: i64) -> Result<(LocalClaim, ProcessLocalSlot, &'static RegistrySlot), MorlocError> {
    use std::sync::atomic::Ordering;
    refuse_inside_txn()?;

    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "stream handle {:#x}: slot index {} out of range; \
         registry not initialised or handle is corrupt",
        handle, slot_idx,
    )))?;

    // Versioned-pointer pre-check: read generation under Acquire so
    // any subsequent reads of immutable-after-open fields see the
    // current publication.
    let gen_now = current_gen(slot);
    if gen_now != gen_claim {
        return Err(MorlocError::Other(format!(
            "stream handle {:#x}: generation mismatch (claim {}, slot has {}); \
             handle was closed or refers to a recycled slot",
            handle, gen_claim, gen_now,
        )));
    }
    let state = slot.state.load(Ordering::Acquire);
    if state != SLOT_STATE_OPEN_SHARED {
        return Err(MorlocError::Other(format!(
            "stream handle {:#x}: slot is not OPEN (state = {})",
            handle, state,
        )));
    }
    // SLOT-16: any process holding the handle writes a stdio stream.
    let (claim, mut taken, cache_bytes, landing) = claim_process_local_slot(handle);

    // Validate cached_generation; dispose on mismatch. The stream it
    // belonged to has ended.
    if taken.as_ref().is_some_and(|l| l.cached_generation != gen_now) {
        drop(taken.take().expect("checked above"));
    }
    let mut local = match taken {
        Some(s) => s,
        None => attach_process_local_slot(handle, slot, gen_now)?,
    };

    // Re-validate generation AFTER reads of immutable-after-open
    // fields (versioned-pointer pattern epilogue). If the slot was
    // closed and reopened during attach, the second read catches
    // it; we error and let the caller retry rather than papering
    // over the race.
    let gen_after = generation_after_read(slot);
    if gen_after != gen_now {
        // The local slot is now stale; dispose of it.
        drop(claim);
        drop(local);
        return Err(MorlocError::Other(format!(
            "stream handle {:#x}: slot was closed mid-attach (generation \
             went from {} to {}); retry",
            handle, gen_now, gen_after,
        )));
    }

    if local.cache.is_inherited() {
        local.cache = crate::fork_policy::ForkLocal::new(Box::new(StreamCache::new(read_cache_cap_env())));
    }
    if let Some(elem) = landing.filter(|l| !local.landed.as_ref().is_some_and(|x| Arc::ptr_eq(x, l))) {
        local.land(elem);
    }
    // SLOT-23
    if !std::sync::Arc::ptr_eq(&local.cache.handle_bytes, &cache_bytes) {
        // SLOT-27: a running pass settles against the counter it reserved in.
        ahead_join(&mut local.cache);
        let held = local.cache.current_bytes;
        let own = std::mem::replace(&mut local.cache.handle_bytes, cache_bytes);
        own.fetch_sub(held, std::sync::atomic::Ordering::Relaxed);
        local.cache.handle_bytes.fetch_add(held, std::sync::atomic::Ordering::Relaxed);
    }

    Ok((claim, local, slot))
}

pub(super) fn leave_local(handle: i64, claim: LocalClaim, local: ProcessLocalSlot) {
    if local.fork_epoch != fork_epoch() || has_ended(handle, &local) {
        drop(claim);
        drop(local);
    } else {
        claim.give_back(local);
    }
}

/// Helper: insert an entry into the process-local map, replacing any
/// existing entry (the caller already validated generation).
pub(super) fn install_process_local_slot(handle: i64, slot: ProcessLocalSlot) {
    let mut guard = PROCESS_LOCAL_SLOTS.lock();
    let map = guard.get_or_insert_with(std::collections::HashMap::new);
    let cache_bytes = slot.cache.handle_bytes.clone();
    let replaced = map.insert(handle, HandleSlots { idle: vec![slot], cache_bytes, ..Default::default() });
    drop(guard);
    drop(replaced);
}

/// Explicitly invalidate (drop) the process-local entry for `handle`
/// without consulting the SHM slot, once its stream has ended. Used by
/// `close_handle` after it releases the SHM slot, so the next
/// access reattaches (which will then fail the generation check cleanly).
pub fn invalidate_process_local_slot(handle: i64) {
    let mut guard = PROCESS_LOCAL_SLOTS.lock();
    let removed = guard.as_mut().and_then(|map| map.remove(&handle));
    drop(guard);
    drop(removed);
}

/// Open the underlying file and mmap it (for read kinds), producing
/// a fresh `ProcessLocalSlot` for this pool. Reads `file_path` and
/// `kind` from the SHM slot via versioned-pointer reads (the caller
/// has already confirmed the slot is OPEN at this generation).
pub(super) fn attach_process_local_slot(
    handle: i64,
    slot: &'static RegistrySlot,
    cached_generation: u64,
) -> Result<ProcessLocalSlot, MorlocError> {
    struct View {
        is_stdio: u8,
        stdio_kind: u8,
        kind: u8,
        path: Vec<u8>,
        schema: Vec<u8>,
        entries: Vec<morloc_runtime_types::packet::SubpacketEntry>,
        body_start: u64,
        identity: (u64, u64),
        program_file: u8,
    }
    let view = versioned_read(slot, cached_generation, |s| {
        // SLOT-8: an open OStream's entry array grows under its lock.
        let entries = if s.kind.get() == MLC_KIND_IFILE || s.kind.get() == MLC_KIND_ISTREAM {
            let width = std::mem::size_of::<morloc_runtime_types::packet::SubpacketEntry>();
            let extent = (s.subpacket_entries_len.get() as usize).checked_mul(width).ok_or_else(|| {
                MorlocError::Other(format!("stream handle {:#x}: sub-packet index length overflows", handle))
            })?;
            copy_slot_bytes(s.subpacket_entries.get(), extent)?
                .chunks_exact(width)
                .map(|e| unsafe {
                    std::ptr::read_unaligned(e.as_ptr() as *const morloc_runtime_types::packet::SubpacketEntry)
                })
                .collect()
        } else {
            Vec::new()
        };
        Ok(View {
            is_stdio: s.is_stdio.get(),
            stdio_kind: s.stdio_kind.get(),
            kind: s.kind.get(),
            path: copy_slot_bytes(s.file_path.get(), s.file_path_len.get() as usize)?,
            schema: copy_slot_bytes(s.schema_str.get(), s.schema_str_len.get() as usize)?,
            entries,
            body_start: s.body_start.get(),
            identity: (s.file_dev.get(), s.file_ino.get()),
            program_file: s.program_file.get(),
        })
    })?
    .ok_or_else(|| MorlocError::Other(format!(
        "stream handle {:#x}: slot raced during attach (the handle names generation {})",
        handle, cached_generation,
    )))?;
    // SLOT-16
    if view.is_stdio != 0 {
        if view.kind != MLC_KIND_OSTREAM {
            return Err(MorlocError::Other(format!(
                "stream handle {:#x}: attach_process_local_slot called on a \
                 stdio input slot (kind byte {}); the caller is missing its stdio \
                 RPC short-circuit",
                handle, view.stdio_kind,
            )));
        }
        return Ok(stdio_local(cached_generation, slot_root(handle, &view.schema)?, view.kind));
    }
    let kind = view.kind;
    // A channel has no file: this process needs only its schemas.
    if kind == MLC_KIND_CHANNEL {
        return Ok(channel_local(cached_generation, slot_root(handle, &view.schema)?));
    }
    if view.path.is_empty() {
        return Err(MorlocError::Other(format!(
            "stream handle {:#x}: slot has no file_path (corrupt slot \
             or partially-published @open)",
            handle,
        )));
    }
    let path_str = String::from_utf8(view.path).map_err(|e| {
        MorlocError::Other(format!(
            "stream handle {:#x}: file_path is not valid UTF-8: {}",
            handle, e,
        ))
    })?;

    let root = slot_root(handle, &view.schema)?;
    if kind == MLC_KIND_ISTREAM || kind == MLC_KIND_OSTREAM {
        reject_non_list_stream_schema(root.tree(), "stream slot attach", &format!("handle {:#x}", handle))?;
    }

    // Open + mmap depending on kind.
    let (map_file, mmap_ptr, mmap_size) = match kind {
        x if x == MLC_KIND_IFILE || x == MLC_KIND_ISTREAM => {
            let (f, mp, sz) = mmap_file_readonly_keep(&path_str)?;
            if let Err(e) = check_identity(handle, view.identity, &path_str, file_identity_of(&f)) {
                unsafe { libc::munmap(mp as *mut libc::c_void, sz as usize); }
                return Err(e);
            }
            let keep = if x == MLC_KIND_ISTREAM { Some(f) } else { None };
            (keep, mp, sz)
        }
        // SLOT-10: a writer needs no descriptor; the custodian has the file.
        x if x == MLC_KIND_OSTREAM => (None, std::ptr::null_mut(), 0),
        other => {
            return Err(MorlocError::Other(format!(
                "stream handle {:#x}: unknown kind byte {}", handle, other,
            )));
        }
    };

    let subpacket_entries_local = view.entries;

    // Detect DATA_PACKET shape (single sub-packet at offset 0, no
    // stream header). Convention from `parse_stream_file`:
    // is_data_packet => body_start == 0 AND the entry array is a
    // single (offset=0, elem_count=<Array size>) pair.
    let is_data_packet = view.body_start == 0
        && subpacket_entries_local.len() == 1
        && subpacket_entries_local[0].offset == 0;

    let elem_schema = stream_elem(root.tree());
    let mut local = ProcessLocalSlot::new(cached_generation, root, elem_schema, read_cache_cap_env());
    local.mmap_ptr = mmap_ptr;
    local.mmap_size = mmap_size;
    local.map_file = map_file;
    local.subpacket_entries_local = subpacket_entries_local;
    local.is_data_packet = is_data_packet;
    if view.program_file != 0 {
        local.origin = crate::origin::Origin::Program;
    }
    Ok(local)
}

// FMT-12: a slot holds text a root of this build wrote.
pub(super) fn slot_root(handle: i64, bytes: &[u8]) -> Result<Arc<SchemaRoot>, MorlocError> {
    let text = std::str::from_utf8(bytes).map_err(|e| MorlocError::Other(format!(
        "stream handle {:#x}: schema_str is not UTF-8: {}", handle, e,
    )))?;
    SchemaRoot::parse(text).map_err(|e| MorlocError::Schema(format!(
        "stream handle {:#x}: slot schema: {}", handle, e,
    )))
}
