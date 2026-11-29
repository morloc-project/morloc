use super::*;

//
// `RegistrySlot` is the SHM-resident per-slot record. The registry's
// data region holds:
//
//   offset 0:                       RegistryHeader (64 bytes)
//   offset 64:                      RegistrySlot[0]
//   offset 64 + N*STREAM_ENTRY_SIZE: RegistrySlot[N-1]
//
// SLOT-8: fields fixed while the slot is open (file_path, schema_str,
// kind, final_footer, body_start, and subpacket_entries for IFile and
// IStream) are read through versioned_read. An OStream's
// subpacket_entries and compression_level change under the lock.
//
// Mutable-under-lock fields (cursor, element_count) require
// taking `lock` before read or write. Lockfree snapshot reads of
// these are explicitly NOT supported by this protocol.

/// Per-slot state byte. Stored in the `state` AtomicU8. `FREE` is
/// re-allocatable (implicit zero on init); `OPEN_SHARED` marks a slot
/// in active use.
pub const SLOT_STATE_FREE: u8 = 0;
pub const SLOT_STATE_OPEN_SHARED: u8 = 1;

/// Sentinel `call_id` value: "this slot should NOT be swept at end of
/// any call". Used by the cross-nexus return-serialization path to
/// transfer slot ownership from the remote's call to the caller's
/// scope. A call sweep matches non-zero `call_id`s only, so slots with
/// this value are always skipped.
pub const CALL_ID_NO_SWEEP: u64 = 0;

/// Sentinel value stored in `stdio_slot_{stdin,stdout,stderr}` when no
/// process holds that stdio kind. CAS from this to a real handle at open.
pub const STDIO_UNCLAIMED: i64 = -1;

/// SHM-resident per-slot record. Layout is pinned at 512 bytes
/// (`STREAM_ENTRY_SIZE`) so the slot array can be addressed by
/// fixed-stride arithmetic without indirection.
///
/// Fields are grouped by mutability + protection:
///   - **Immutable after @open**: `kind`, `opener_pid`,
///     `opener_pid_start_time`, `file_path`, `file_path_len`,
///     `schema_str`, `schema_str_len`, `final_footer`,
///     `compression_level`, `subpacket_entries`, `subpacket_entries_len`,
///     `body_start`. Readers use the versioned-pointer pattern
///     described above.
///   - **Mutated under `lock`**: `cursor`, `element_count`.
///   - **Independently atomic**: `generation`, `call_id`, `state`,
///     `lock`. These are accessed without holding any other lock.
/// SLOT-8: a slot field, written under the slot's lock and read under it
/// or behind a generation check, so a read may race a write.
pub(crate) trait SlotField {
    type Value;
    fn get(&self) -> Self::Value;
    fn set(&self, v: Self::Value);
}

macro_rules! slot_field {
    ($atomic:ty, $value:ty) => {
        impl SlotField for $atomic {
            type Value = $value;
            #[inline]
            fn get(&self) -> $value {
                self.load(std::sync::atomic::Ordering::Relaxed)
            }
            #[inline]
            fn set(&self, v: $value) {
                self.store(v, std::sync::atomic::Ordering::Relaxed)
            }
        }
    };
}
slot_field!(std::sync::atomic::AtomicU8, u8);
slot_field!(std::sync::atomic::AtomicU32, u32);
slot_field!(std::sync::atomic::AtomicU64, u64);
slot_field!(std::sync::atomic::AtomicIsize, isize);

#[repr(C, align(64))]
pub struct RegistrySlot {
    /// Bumped on every close. Publication-
    /// order: all field writes happen-before the Release-store of this
    /// at @open's end. Cross-pool readers Acquire-load this BEFORE
    /// reading other fields and re-load AFTER; if changed, retry.
    pub generation:           std::sync::atomic::AtomicU64,    // off 0..8

    /// call_id assigned at @open time. `CALL_ID_NO_SWEEP` (= 0) means
    /// "do not sweep" -- used by cross-nexus return-serialization to
    /// transfer ownership.
    pub call_id:              std::sync::atomic::AtomicU64,    // off 8..16

    /// SLOT_STATE_FREE / SLOT_STATE_OPEN_SHARED.
    /// Allocation is a CAS on this field (FREE -> OPEN_SHARED).
    pub state:                std::sync::atomic::AtomicU8,     // off 16
    /// MLC_KIND_IFILE / MLC_KIND_ISTREAM / MLC_KIND_OSTREAM.
    /// Immutable after @open's generation publication.
    pub kind:                 std::sync::atomic::AtomicU8,                              // off 17
    pub(super) _pad0:                    [u8; 6],                         // off 18..24

    /// Opener-pool process start stamp (`process::start_time`). Defends against PID reuse
    /// across pool restarts in the PID sweep. Plain u64;
    /// immutable after @open publication.
    pub opener_pid_start_time: std::sync::atomic::AtomicU64,                            // off 24..32

    /// OS PID of the pool that opened the slot. Used only by the
    /// PID sweep on pool exit / crash recovery.
    pub opener_pid:           std::sync::atomic::AtomicU32,                             // off 32..36
    pub(super) _pad1:                    [u8; 4],                         // off 36..40

    /// IStream only: the end of the last sub-packet when the stream was
    /// opened. A reader never reads at or past it: a later @append cuts
    /// and rewrites the bytes beyond, and every process sharing the
    /// stream must agree where it ends.
    pub data_end:             std::sync::atomic::AtomicU64,                             // off 40..48

    /// SHM RelPtr to a UTF-8 path string. Allocated from the shared
    /// SHM allocator at @open; freed at @close via shfree. Length is
    /// in `file_path_len`. NOT canonicalised; the planfile commits
    /// to explicit-only multi-writer sharing (no realpath dedup).
    pub file_path:            BlockField,                                              // off 48..56
    pub file_path_len:        std::sync::atomic::AtomicU32,                             // off 56..60
    pub(super) _pad3:                    [u8; 4],                         // off 60..64

    pub schema_str:           BlockField,                                              // off 64..72
    pub schema_str_len:       std::sync::atomic::AtomicU32,                             // off 72..76
    pub(super) _pad4:                    [u8; 4],                         // off 76..80

    // -- Mutable state under `lock` --
    /// IStream/OStream cursor (byte offset). IFile leaves at 0
    /// (random access goes through `subpacket_entries` instead).
    pub cursor:               std::sync::atomic::AtomicU64,                             // off 80..88
    pub element_count:        std::sync::atomic::AtomicU64,                             // off 88..96

    /// IFile only; set at @open from the file's footer. Plain u8 0/1
    /// for cross-process clarity. Immutable after @open publication.
    pub(super) _retired_96:              u8,                                                       // off 96
    pub compression_level:    std::sync::atomic::AtomicU8,                              // off 97
    pub(super) _pad5:                    [u8; 6],                         // off 98..104

    /// IFile only; SHM RelPtr to a `[SubpacketEntry]` array of
    /// (offset, elem_count) pairs, one per sub-packet. Length in
    /// `subpacket_entries_len`. Immutable after @open publication;
    /// freed at @close.
    pub subpacket_entries:    BlockField,                                              // off 104..112
    pub subpacket_entries_len:std::sync::atomic::AtomicU64,                             // off 112..120

    /// IStream initial cursor (right after stream header). Immutable
    /// after @open publication.
    pub body_start:           std::sync::atomic::AtomicU64,                             // off 120..128

    /// Unused bytes, kept so the fields after them stay where they are.
    pub(super) _pad_128:                 [u8; std::mem::size_of::<StreamDiag>()],                // off 128..288

    /// SHM RelPtr to a per-slot write buffer, grown up to
    /// `write_buffer_limit` (SLOT-20) and freed at slot release. The
    /// buffer's first 16 bytes are
    /// reserved for the Array header (filled at flush); bytes 16..
    /// 16+`index_cap`*elem_width are the inline element index; the
    /// remainder is the variable-data section. The block holds the
    /// records in use and, once any element has variable bytes, the
    /// whole index and data section; with none, the index may end past
    /// the block. Cross-pool writers
    /// append to this same buffer under the slot lock.
    pub write_buffer:           BlockField,                                            // off 288..296

    /// Current index-section capacity in ELEMENTS. Starts at
    /// `WRITE_BUFFER_INDEX_INITIAL_CAP` (1024); doubles when filled
    /// (shifting the data region right). Always >= write_buffer_index_count.
    pub write_buffer_index_cap: std::sync::atomic::AtomicU64,                           // off 296..304

    /// Number of elements currently buffered (i.e. inline entries
    /// in the index section). Reset to 0 after each flush.
    pub write_buffer_index_count: std::sync::atomic::AtomicU64,                         // off 304..312

    /// Bytes currently used in the data section (variable-length
    /// portion). Reset to 0 after each flush.
    pub write_buffer_data_used: std::sync::atomic::AtomicU64,                           // off 312..320

    /// The size sub-packets are cut at, fixed at open (SLOT-20); 0 for a
    /// stream with no write buffer.
    pub write_buffer_limit:   std::sync::atomic::AtomicU64,                             // off 320..328

    /// Non-zero when this slot is bound to stdin/stdout/stderr rather
    /// than a real file. Immutable after publication.
    pub is_stdio:             std::sync::atomic::AtomicU8,                              // off 328
    /// When `is_stdio` is set, the specific stdio kind: 0=stdin,
    /// 1=stdout, 2=stderr. Immutable after publication.
    pub stdio_kind:           std::sync::atomic::AtomicU8,                              // off 329
    /// Non-zero on a staged stdout (see `stdout_staged`): each `@write`
    /// is emitted as exactly one sub-packet, never split or merged, an
    /// empty batch included, so the stream keeps the producer's batch
    /// boundaries. Immutable after publication.
    pub staged:               std::sync::atomic::AtomicU8,                              // off 330
    // FMT-10: non-zero when the file is the stage's saved output; immutable after publication (SLOT-8).
    pub program_file:         std::sync::atomic::AtomicU8,                              // off 331
    pub(super) _stdio_pad:               [u8; 4],                         // off 332..336

    pub(super) _retired_wb:              [u8; 10],                        // off 336..346
    /// Non-zero once a process died holding `lock`: what it protects may
    /// be half-updated, so every operation but releasing the slot fails.
    pub poisoned:             std::sync::atomic::AtomicU8,                              // off 346
    pub(super) _wb_pad:                  [u8; 5],                         // off 347..352
    /// A written stream's queue to its custodian (`custody::CustodyQueue`).
    pub custody:              BlockField,                                              // off 352

    /// Device and inode of an OStream's file, from its locked descriptor,
    /// so a reopen blocked by the lock can find the stream holding it.
    pub file_dev:             std::sync::atomic::AtomicU64,                             // off 360
    pub file_ino:             std::sync::atomic::AtomicU64,                             // off 368
    pub(super) _retired_end:             [u8; 8],                         // off 376

    /// Per-slot mutation lock. Held for cursor / element_count
    /// updates. NOT held for lockfree reads of immutable-after-open
    /// fields (those use the versioned-pointer pattern against
    /// `generation`). Survives a holder's death; see `SlotGuard`.
    pub lock:                 RecoverableLock,                 // off 384

    /// Padding to round the slot up to STREAM_ENTRY_SIZE so the next
    /// slot starts on a fresh cache-line-aligned boundary.
    pub(super) _tail_pad:                [u8; 128 - std::mem::size_of::<RecoverableLock>()],
}

const _: () = {
    assert!(std::mem::size_of::<RegistrySlot>() == STREAM_ENTRY_SIZE);
    assert!(std::mem::offset_of!(RegistrySlot, lock) == 384);
    assert!(std::mem::size_of::<BlockField>() == std::mem::size_of::<std::sync::atomic::AtomicIsize>());
    assert!(std::mem::align_of::<BlockField>() == std::mem::align_of::<std::sync::atomic::AtomicIsize>());
    assert!(std::mem::offset_of!(RegistrySlot, file_path) == 48);
    assert!(std::mem::offset_of!(RegistrySlot, schema_str) == 64);
    assert!(std::mem::offset_of!(RegistrySlot, subpacket_entries) == 104);
    assert!(std::mem::offset_of!(RegistrySlot, write_buffer) == 288);
    assert!(std::mem::offset_of!(RegistrySlot, custody) == 352);
    assert!(std::mem::offset_of!(RegistrySlot, program_file) == 331);
};

#[inline]
pub(crate) fn slot_ref(slot_idx: usize) -> Option<&'static RegistrySlot> {
    let _ = registry_bootstrap();
    registry_slots().get(slot_idx)
}

/// Pack a slot's current generation + slot index into a handle int.
/// Layout: 47 bits of generation in bits 16-62, 16 bits of slot
/// index in bits 0-15. Bit 63 is held at 0 so that handles are
/// always non-negative i64 -- callers across the FFI use a
/// negative return value as the error sentinel.
#[inline]
pub(crate) fn pack_handle(generation: u64, slot_idx: usize) -> i64 {
    ((generation << 16) | (slot_idx as u64 & 0xFFFF)) as i64
}

/// Decode a handle int into (generation, slot_idx). Inverse of
/// `pack_handle`. Returns the upper-47-bit generation and the
/// 16-bit slot index.
#[inline]
pub(crate) fn unpack_handle(handle: i64) -> (u64, usize) {
    let h = handle as u64;
    let generation = h >> 16;
    let slot_idx = (h & 0xFFFF) as usize;
    (generation, slot_idx)
}

/// Bit mask for the generation field carried in handle ints. The
/// generation occupies 47 bits so that `pack_handle`'s output --
/// formed by left-shifting the masked generation by 16 -- always
/// has bit 63 clear, keeping handles non-negative. FFI callers
/// treat negative return values as error sentinels, so a packed
/// handle must never collide with that domain.
pub(crate) const GENERATION_MASK: u64 = 0x0000_7FFF_FFFF_FFFF;

#[inline]
pub(crate) fn current_gen(slot: &RegistrySlot) -> u64 {
    slot.generation.load(std::sync::atomic::Ordering::Acquire) & GENERATION_MASK
}

#[inline]
pub(crate) fn slot_generation_is(slot: &RegistrySlot, gen_claim: u64) -> bool {
    current_gen(slot) == gen_claim
}

#[inline]
pub(super) fn is_open_at(slot: &RegistrySlot, gen_claim: u64) -> bool {
    slot_generation_is(slot, gen_claim)
        && slot.state.load(std::sync::atomic::Ordering::Acquire) == SLOT_STATE_OPEN_SHARED
}

// -- Slot lock --
//
// Each `RegistrySlot` has its own `lock`, which serialises mutations to
// `cursor`, `element_count` and the write buffer. It is held while elements
// are copied in and, when the queue is full, while the writer waits for the
// custodian (SLOT-12), so waiters block rather than spin. A process killed while holding it (a
// signal, the OOM killer) poisons the slot: its state may be half-updated,
// so operations on the stream fail from then on, and releasing the slot
// leaks its SHM blocks rather than free pointers that may be mid-swap.

pub(super) fn died_inside() -> MorlocError {
    MorlocError::Other(
        "a process died while using this stream; it is incomplete and can \
         no longer be read or written".into(),
    )
}


//
// `allocate_slot_cas`: random-probe the slot array, CAS the `state`
// byte from FREE to OPEN_SHARED. Returns the slot index and a guard
// reference to fill in. Caller is responsible for writing the
// remaining fields (path, schema, kind, etc.) and Release-storing
// the new generation last.
//
// `release_slot_locked`: caller already holds the slot lock; we
// just zero `state` and bump `generation`. Used by both
// `close_handle` (after finalisation) and the call sweep.

/// Pull 4 bytes of entropy as a slot-probe seed. We don't need
/// cryptographic randomness; the goal is just to spread allocations
/// across the slot space.
pub(super) fn slot_probe_seed() -> usize {
    // SLOT-10
    #[cfg(test)]
    if let Some(i) = PROBE_SLOT.with(|p| p.take()) {
        return i;
    }
    use std::sync::atomic::{AtomicUsize, Ordering};
    static SEED: AtomicUsize = AtomicUsize::new(0);
    let prev = SEED.fetch_add(1, Ordering::Relaxed);
    if prev == 0 {
        // First call: mix in /dev/urandom so independent processes
        // start at different positions.
        use std::io::Read;
        let mut buf = [0u8; std::mem::size_of::<usize>()];
        if let Ok(mut f) = std::fs::File::open("/dev/urandom") {
            let _ = f.read_exact(&mut buf);
        }
        let seed = usize::from_le_bytes(buf);
        SEED.store(seed, Ordering::Relaxed);
        return seed;
    }
    prev
}

pub(crate) fn allocate_slot_cas(
) -> Result<(usize, &'static RegistrySlot, SlotGuard<'static>), MorlocError> {
    allocate_slot_cas_for(std::process::id(), read_pid_start_time(), current_call_id())
}

/// Allocate a slot for a stream opened by process `(pid, start)` in call
/// `call_id`.
pub(crate) fn allocate_slot_cas_for(
    pid: u32,
    start: u64,
    call_id: u64,
) -> Result<(usize, &'static RegistrySlot, SlotGuard<'static>), MorlocError> {
    use std::sync::atomic::Ordering;
    // Lazily attach to the shared registry. Pool processes (py/r/cpp)
    // only call `shinit` on startup, not `stream_registry_init`; the
    // first stream FFI call from a pool would otherwise see "not
    // initialised". `registry_bootstrap` is idempotent and cheap on the
    // fast path (a single Acquire-load of REGISTRY_BASE).
    registry_bootstrap()?;
    let slots = registry_slots();
    let slot_count = slots.len();
    if slot_count == 0 {
        return Err(MorlocError::Other(
            "stream registry: not initialised (call registry_bootstrap first)".into(),
        ));
    }
    let start_idx = slot_probe_seed() % slot_count;
    for off in 0..slot_count {
        let idx = (start_idx + off) % slot_count;
        let slot = &slots[idx];
        if slot.state
            .compare_exchange(
                SLOT_STATE_FREE, SLOT_STATE_OPEN_SHARED,
                Ordering::AcqRel, Ordering::Relaxed,
            )
            .is_ok()
        {
            let guard = match SlotGuard::lock_any(slot) {
                Ok(g) => g,
                Err(e) => {
                    slot.state.store(SLOT_STATE_FREE, Ordering::Release);
                    return Err(e);
                }
            };
            // A process that died inside the slot before it was freed
            // left the mark; the stream about to be published owns every
            // field afresh. The opener is recorded first, so the crash
            // sweeps can reclaim the slot if it dies before publishing it.
            slot.poisoned.set(0);
            slot.opener_pid.set(pid);
            slot.opener_pid_start_time.set(start);

            slot.call_id.store(call_id, Ordering::Release);
            return Ok((idx, slot, guard));
        }
    }
    Err(MorlocError::Other(format!(
        "stream registry: all {} slots are in use; raise \
         MORLOC_REGISTRY_SLOT_COUNT (current cap {}) or close more handles",
        slot_count, STREAM_REGISTRY_MAX_SLOT_COUNT,
    )))
}

/// The slot's custody queue, ready for a new stream: the one its index
/// already has, or a new one the slot keeps from now on.
// SLOT-10
pub(super) fn ready_slot_queue(g: &SlotGuard) -> Result<&'static crate::custody::CustodyQueue, MorlocError> {
    let slot = g.slot();
    let depth = crate::write_behind::depth().max(1);
    if let Ok(q) = slot_queue(slot) {
        // SLOT-18: a writer still leaving keeps the old queue and frees it.
        if !q.abandon() {
            q.reset_for_open(depth);
            return Ok(q);
        }
    }
    let rel = crate::custody::new_queue()?;
    g.set_block(Block::Custody, slot_owns(rel));
    slot_queue(slot)
}

/// Transfer a freshly allocated block to the registry. The slot owns it
/// from here: its lifetime is the slot's, which spans dispatches and can
/// be shared across processes, so it must not be released when the
/// allocating eval scope exits. Returns the relptr for assignment.
// SHM-8: the slot, not this process, holds the reference from here.
/// Blocks allocated for a slot being published, until the slot holds them:
/// freed if publishing fails first.
#[derive(Default)]
pub(super) struct Unpublished(pub(super) Vec<RelPtr>);

impl Unpublished {
    pub(super) fn hold(&mut self, rel: RelPtr) -> RelPtr {
        if rel != shm_types_crate::RELNULL {
            self.0.push(rel);
        }
        rel
    }

    /// `rel`, now held by the slot.
    pub(super) fn own(&mut self, rel: RelPtr) -> RelPtr {
        self.0.retain(|r| *r != rel);
        slot_owns(rel)
    }
}

impl Drop for Unpublished {
    fn drop(&mut self) {
        for rel in self.0.drain(..) {
            if let Ok(abs) = crate::shm::rel2abs(rel) {
                let _ = crate::shm::shfree(abs);
            }
        }
    }
}

pub(crate) fn slot_owns(rel: RelPtr) -> RelPtr {
    if rel != shm_types_crate::RELNULL {
        if let Ok(abs) = crate::shm::rel2abs(rel) {
            crate::eval_arena::forget_if_active(abs);
            crate::shm::hand_on_reference();
        }
    }
    rel
}

// SHM-8: release a block no process counts: a slot's, or one another process allocated.
pub(super) fn free_uncounted(abs: crate::shm::AbsPtr) {
    crate::shm::free_uncounted(abs);
}

#[cfg(test)]
pub(super) static RELEASE_GAP_HOOK: Mutex<Option<fn(&RegistrySlot)>> = Mutex::new(None);
#[cfg(test)]
pub(super) static READ_GAP_HOOK: Mutex<Option<fn(&RegistrySlot)>> = Mutex::new(None);

// SLOT-8: the fields read since the first load are ordered before this one.
pub(super) fn generation_after_read(slot: &RegistrySlot) -> u64 {
    std::sync::atomic::fence(std::sync::atomic::Ordering::Acquire);
    current_gen(slot)
}

// SLOT-8: `copy` only copies; its result is used only once the slot is
// known to have held `claim` throughout. `None` means the handle is stale.
pub(super) fn versioned_read<T>(
    slot: &RegistrySlot,
    claim: u64,
    copy: impl FnOnce(&RegistrySlot) -> Result<T, MorlocError>,
) -> Result<Option<T>, MorlocError> {
    let before = current_gen(slot);
    if before != claim {
        return Ok(None);
    }
    let copied = copy(slot);
    #[cfg(test)]
    {
        let hook = *READ_GAP_HOOK.lock().unwrap();
        if let Some(hook) = hook {
            hook(slot);
        }
    }
    if generation_after_read(slot) != before {
        return Ok(None);
    }
    copied.map(Some)
}

// SLOT-8: bounds-checked against the volume, so a torn pointer and
// length pair is an error rather than a read past the mapping.
pub(super) fn copy_slot_bytes(rel: RelPtr, len: usize) -> Result<Vec<u8>, MorlocError> {
    if rel == shm_types_crate::RELNULL || len == 0 {
        return Ok(Vec::new());
    }
    let abs = crate::shm::rel2abs_extent(rel, len)?;
    Ok(unsafe { std::slice::from_raw_parts(abs, len) }.to_vec())
}

pub(super) fn release_slot_locked(g: &SlotGuard) {
    use std::sync::atomic::Ordering;
    let slot = g.slot();

    // Release the stdio claim if it names this slot. Must happen before
    // the slot's fields are zeroed so the claim kind is still readable. A
    // slot that lost the race to claim its kind, or one released a second
    // time after its holder died, must not clear another slot's claim.
    if slot.is_stdio.get() != 0 {
        if let Some(claim) = stdio_claim_slot(slot.stdio_kind.get()) {
            let _ = claim.compare_exchange(
                slot_handle(slot), STDIO_UNCLAIMED, Ordering::AcqRel, Ordering::Acquire,
            );
        }
    }

    // SLOT-8: the generation moves before any field or block changes.
    let bump = registry_gen_salt() | 1;
    slot.generation.fetch_add(bump, Ordering::AcqRel);
    std::sync::atomic::fence(Ordering::Release);

    // Free path / schema / subpacket_entries / write_buffer SHM blocks.
    // Best-effort: a leaked block here is bounded by the registry's
    // lifetime (cleaned at nexus shclose), and erroring would obscure
    // the primary `state = FREE` transition.
    // SLOT-39: a poisoned slot's block fields may be mid-swap; its blocks leak.
    if slot.poisoned.get() == 0 {
        free_slot_blocks(g);
    }

    clear_slot_fields(g);
    #[cfg(test)]
    {
        let hook = *RELEASE_GAP_HOOK.lock().unwrap();
        if let Some(hook) = hook {
            hook(slot);
        }
    }

    // Reset call_id to the no-sweep sentinel (which is also the
    // logical "free slot" value -- a call sweep skips it anyway).
    slot.call_id.store(CALL_ID_NO_SWEEP, Ordering::Release);

    // Finally: release the slot. State = FREE is the publication
    // gate that allows other allocators' CAS to succeed.
    slot.state.store(SLOT_STATE_FREE, Ordering::Release);
    // SLOT-9: counted, not woken: each process drops its slot for the stream
    // at its next dispatch end.
    if let Some(bell) = release_doorbell() {
        bell.fetch_add(1, Ordering::Release);
    }
}

pub(super) fn free_slot_blocks(g: &SlotGuard) {
    let slot = g.slot();
    free_rel(slot.file_path.get());
    free_rel(slot.schema_str.get());
    if slot.kind.get() == MLC_KIND_CHANNEL {
        channel_free_queue(g);
    }
    free_rel(slot.subpacket_entries.get());
    free_rel(slot.write_buffer.get());
    // SLOT-10: the queue itself stays with the slot index, for its next stream.
    if let Ok(p) = g.custody() {
        p.drain_spares().into_iter().for_each(free_rel);
    }
}

/// What a newly opened stream's slot holds; fields left at their default
/// read as zero or null. `publish_slot` writes every one of them, so no
/// opener leaves a field from the slot's previous stream.
pub(super) struct SlotInit {
    pub(super) kind: u8,
    pub(super) stdio_kind: Option<u8>,
    pub(super) staged: bool,
    pub(super) file: (u64, u64),
    pub(super) path: (RelPtr, u32),
    pub(super) schema: (RelPtr, u32),
    pub(super) entries: (RelPtr, u64),
    pub(super) body_start: u64,
    pub(super) cursor: u64,
    pub(super) data_end: u64,
    pub(super) element_count: u64,
    pub(super) buffer: (RelPtr, u64),
    pub(super) origin: crate::origin::Origin,
}

impl Default for SlotInit {
    fn default() -> Self {
        let null = shm_types_crate::RELNULL;
        SlotInit {
            kind: 0,
            stdio_kind: None,
            staged: false,
            file: (0, 0),
            path: (null, 0),
            schema: (null, 0),
            entries: (null, 0),
            body_start: 0,
            cursor: 0,
            data_end: 0,
            element_count: 0,
            buffer: (null, 0),
            origin: crate::origin::Origin::Outside,
        }
    }
}

pub(super) fn write_slot_fields(g: &SlotGuard, i: &SlotInit) {
    let slot = g.slot();
    slot.kind.set(i.kind);
    slot.is_stdio.set(i.stdio_kind.is_some() as u8);
    slot.stdio_kind.set(i.stdio_kind.unwrap_or(0));
    slot.staged.set(i.staged as u8);
    slot.program_file.set((i.origin == crate::origin::Origin::Program) as u8);
    slot.file_dev.set(i.file.0);
    slot.file_ino.set(i.file.1);
    g.set_block(Block::FilePath, i.path.0);
    slot.file_path_len.set(i.path.1);
    g.set_block(Block::SchemaStr, i.schema.0);
    slot.schema_str_len.set(i.schema.1);
    g.set_block(Block::SubpacketEntries, i.entries.0);
    slot.subpacket_entries_len.set(i.entries.1);
    slot.body_start.set(i.body_start);
    slot.cursor.set(i.cursor);
    slot.data_end.set(i.data_end);
    slot.element_count.set(i.element_count);
    slot.compression_level.set(0);
    g.set_block(Block::WriteBuffer, i.buffer.0);
    slot.write_buffer_limit.set(i.buffer.1);
    slot.write_buffer_index_cap.set(0);
    slot.write_buffer_index_count.set(0);
    slot.write_buffer_data_used.set(0);
}

// SLOT-8: the fields are written, then the generation bump publishes them.
pub(super) fn publish_slot(g: &SlotGuard, i: &SlotInit) -> u64 {
    use std::sync::atomic::Ordering;
    write_slot_fields(g, i);
    let bump = registry_gen_salt() | 1;
    g.slot().generation.fetch_add(bump, Ordering::AcqRel).wrapping_add(bump) & GENERATION_MASK
}

pub(super) fn publish_new<T>(
    g: &SlotGuard,
    build: impl FnOnce(&mut Unpublished) -> Result<(SlotInit, T), MorlocError>,
) -> Result<(u64, T), MorlocError> {
    let mut pending = Unpublished::default();
    match build(&mut pending) {
        Ok((init, extra)) => Ok((publish_slot(g, &init), extra)),
        Err(e) => {
            drop(pending);
            release_slot_locked(g);
            Err(e)
        }
    }
}

pub(super) fn clear_slot_fields(g: &SlotGuard) {
    write_slot_fields(g, &SlotInit::default());
    let slot = g.slot();
    slot.opener_pid.set(0);
    slot.opener_pid_start_time.set(0);
    slot.poisoned.set(0);
}
