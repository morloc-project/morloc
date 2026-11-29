//! Wire-format types and constants for shared memory.
//!
//! These are the type definitions and constants that describe SHM
//! layout. They carry no behaviour and reference no statics, so they
//! are safe to live in `morloc-runtime-types` and be shared between
//! `libmorloc.so` and `morloc-nexus`.
//!
//! The actual SHM state (volume table, allocator mutex, atexit
//! handler, mmap'd region) lives in `morloc-runtime::shm` and is
//! reached only through libmorloc.so's C ABI.

use std::sync::atomic::{AtomicPtr, AtomicU32, AtomicUsize};

pub const SHM_MAGIC: u32 = 0xFECA_0DF0;
pub const BLK_MAGIC: u32 = 0x0CB1_0DF0;
pub const MAX_VOLUME_NUMBER: usize = 32768;

/// The volume every process of a program shares, created by the first to
/// start. Volume 0 is never mapped: a buffer- or file-relative offset reads
/// as volume 0, so an offset that reaches SHM unrebased fails to resolve
/// instead of landing in live memory.
pub const PRIMARY_VOLUME: usize = 1;
pub const MAX_FILENAME_SIZE: usize = 128;
pub const MAX_PATH_SIZE: usize = 512;

/// Magic word written at the start of the stream-registry volume's
/// data region by the bootstrap winner. Loser processes (and pool
/// attaches) spin-wait on an Acquire-load of this until it appears,
/// so all subsequent reads of slot fields happen-after the winner's
/// initialization writes.
pub const STREAM_REGISTRY_MAGIC: u64 = 0x4D4C_5354_5245_4758; // "MLSTREGX"

/// Sentinel value used during bootstrap. A process that CAS-swaps the
/// magic from 0 to this value has won the bootstrap and is responsible
/// for filling `slot_count` / `gen_salt` and finally storing
/// `STREAM_REGISTRY_MAGIC` with Release ordering. Concurrent attaching
/// processes observe this sentinel and continue spin-waiting.
pub const STREAM_REGISTRY_MAGIC_INIT: u64 = 0x4D4C_5354_5245_4749; // "MLSTREGI"

/// Relative pointer: encodes a (volume index, in-volume offset) pair.
///
/// Layout (64-bit):
///   bit 63        sign / sentinel flag
///   bits 62..48   15-bit volume index   (0..=32767)
///   bits 47..0    48-bit in-volume offset (0..=256 TiB)
///
/// RELNULL = -1 (all bits set) is reserved as the absent-value sentinel.
/// Other negative values are reserved for future sentinel use.
pub type RelPtr = isize;
/// Volume-local pointer: offset within a single volume (no encoding).
pub type VolPtr = isize;
/// Absolute pointer: virtual address in this process.
pub type AbsPtr = *mut u8;

pub const RELNULL: RelPtr = -1;
pub const VOLNULL: VolPtr = -1;

pub const VOL_IDX_SHIFT: u32 = 48;
pub const VOL_IDX_MASK: u64 = 0x7FFF;                          // bits 62..48
pub const OFFSET_MASK: u64  = 0x0000_FFFF_FFFF_FFFF;            // bits 47..0
pub const SENTINEL_MASK: u64 = 0x8000_0000_0000_0000;           // bit 63

/// Pack a (volume_index, offset) pair into a RelPtr.
///
/// `volume_index` must be < `MAX_VOLUME_NUMBER` (15 bits) and `offset`
/// must fit in 48 bits. Producers always satisfy both; debug builds
/// assert it.
#[inline]
pub const fn encode_relptr(volume_index: usize, offset: usize) -> RelPtr {
    debug_assert!(volume_index < MAX_VOLUME_NUMBER);
    debug_assert!(offset <= OFFSET_MASK as usize);
    (((volume_index as u64) << VOL_IDX_SHIFT) | (offset as u64 & OFFSET_MASK)) as RelPtr
}

/// Extract the volume index from a (non-sentinel, non-negative) relptr.
#[inline]
pub const fn relptr_volume_index(ptr: RelPtr) -> usize {
    (((ptr as u64) >> VOL_IDX_SHIFT) & VOL_IDX_MASK) as usize
}

/// Extract the in-volume offset from a (non-sentinel, non-negative) relptr.
#[inline]
pub const fn relptr_offset(ptr: RelPtr) -> usize {
    ((ptr as u64) & OFFSET_MASK) as usize
}

/// True if the relptr carries the sentinel bit (RELNULL or future
/// reserved sentinels). Callers should special-case sentinels before
/// decoding the (volume, offset) pair.
#[inline]
pub const fn relptr_is_sentinel(ptr: RelPtr) -> bool {
    (ptr as u64) & SENTINEL_MASK != 0
}

pub const BLOCK_ALIGN: usize = std::mem::align_of::<BlockHeader>();

#[inline]
pub const fn align_up(x: usize, align: usize) -> usize {
    (x + align - 1) & !(align - 1)
}

/// One entry in `MORLOC_VOL_TABLE`. Holds the data-region base address
/// and size of one SHM volume **in this process's address space**. Each
/// loaded volume publishes its entry from `shinit` / `shopen_diag`; the
/// `data_base != null` check serves as the publication gate.
///
/// The struct is exposed via `#[no_mangle]` static and consumed
/// directly from C/C++/Python/R bridges, so the layout is part of the
/// libmorloc.so ABI:
///
/// ```c
/// struct morloc_vol_entry {
///     _Atomic(void*)  data_base;   // 0 if slot empty in this process
///     _Atomic(size_t) data_size;   // valid when data_base != 0
/// };
/// ```
///
/// On x86-64 and ARM64 (the supported targets), `_Atomic(void*)` and
/// `_Atomic(size_t)` are layout-compatible with the plain types and
/// match Rust's `AtomicPtr<u8>` (which is `repr(transparent)` over
/// `*mut u8`) and `AtomicUsize`. The C side asserts the layout via
/// `_Static_assert`.
#[repr(C)]
pub struct MorlocVolEntry {
    pub data_base: AtomicPtr<u8>,
    pub data_size: AtomicUsize,
}

impl MorlocVolEntry {
    pub const fn empty() -> Self {
        MorlocVolEntry {
            data_base: AtomicPtr::new(std::ptr::null_mut()),
            data_size: AtomicUsize::new(0),
        }
    }
}

/// Aligned to sixteen, and sized to a multiple of it, because the
/// volume's first block starts immediately after: a block's alignment is
/// only as good as the data region's.
#[repr(C, align(16))]
pub struct ShmHeader {
    /// `SHM_MAGIC`, stored last by the volume's creator: a volume whose
    /// magic reads otherwise is not yet, or never was, initialised.
    pub magic: AtomicU32,
    pub volume_name: [u8; MAX_FILENAME_SIZE],
    pub volume_index: i32,
    pub volume_size: usize,
    /// Nonzero when the program fills released blocks with the poison byte;
    /// the primary volume's value holds for every process (SHM-6).
    pub poison: usize,
    pub lock: crate::shm_lock::ShmLock,
    pub cursor: VolPtr,
    /// SHM-12: in the primary volume, the program's volumes are numbered
    /// below this; growth takes `grow_lock` to create the next one.
    pub next_index: std::sync::atomic::AtomicU32,
    pub grow_lock: crate::recoverable_lock::RecoverableLock,
    /// SHM-18: `VOLUME_GENERAL` or `VOLUME_LARGE`.
    pub kind: std::sync::atomic::AtomicU32,
    /// SHM-18: in a large volume, the bytes of its block's data from the
    /// start that are committed.
    pub committed: std::sync::atomic::AtomicUsize,
    /// SIDE-11: in the primary volume, the next process ordinal to draw.
    pub next_ordinal: std::sync::atomic::AtomicU64,
}

/// SHM-18
pub const VOLUME_GENERAL: u32 = 0;
/// SHM-18
pub const VOLUME_LARGE: u32 = 1;

const _: () = assert!(std::mem::size_of::<ShmHeader>() % std::mem::align_of::<BlockHeader>() == 0);

/// Aligned to sixteen so that a block's data is too. A block holds
/// whatever a value needs, and the widest thing any of them contains is
/// a 128-bit word: an Arrow decimal, or the view descriptors of a
/// string-view column. Those are read where they lie, by another
/// language's Arrow library, which is entitled to assume its own types'
/// alignment and will refuse a buffer that does not have it. The header
/// is itself sixteen bytes, so data starts one header past a
/// sixteen-aligned block and is sixteen-aligned in turn.
///
/// Every field is atomic (SHM-13).
#[repr(C, align(16))]
pub struct BlockHeader {
    magic: AtomicU32,
    pub reference_count: AtomicU32,
    size: std::sync::atomic::AtomicUsize,
}

impl BlockHeader {
    #[inline]
    pub fn magic(&self) -> u32 {
        self.magic.load(std::sync::atomic::Ordering::Acquire)
    }
    /// SHM-13
    #[inline]
    pub fn set_magic(&self, m: u32) {
        self.magic.store(m, std::sync::atomic::Ordering::Release)
    }
    /// The data bytes the block covers.
    #[inline]
    pub fn size(&self) -> usize {
        self.size.load(std::sync::atomic::Ordering::Relaxed) & BLOCK_SIZE_MASK
    }
    /// Set the size, keeping the generation.
    #[inline]
    pub fn set_size(&self, n: usize) {
        debug_assert!(n <= BLOCK_SIZE_MASK);
        let g = self.size.load(std::sync::atomic::Ordering::Relaxed) & !BLOCK_SIZE_MASK;
        self.size.store(g | n, std::sync::atomic::Ordering::Relaxed)
    }
    /// Every byte of the header zero, as an absorbed header becomes.
    #[inline]
    pub fn zero(&self) {
        use std::sync::atomic::Ordering::Relaxed;
        self.magic.store(0, Relaxed);
        self.reference_count.store(0, Relaxed);
        self.size.store(0, Relaxed);
    }
    /// SHM-13: which allocation of this address the block holds.
    #[inline]
    pub fn generation(&self) -> u16 {
        (self.size.load(std::sync::atomic::Ordering::Relaxed) >> BLOCK_SIZE_BITS) as u16
    }
    /// Advance the generation, skipping 0; the caller holds the volume lock.
    #[inline]
    pub fn bump_generation(&self) {
        use std::sync::atomic::Ordering::Relaxed;
        let w = self.size.load(Relaxed);
        let g = ((w >> BLOCK_SIZE_BITS) as u16).wrapping_add(1).max(1);
        self.size.store(((g as usize) << BLOCK_SIZE_BITS) | (w & BLOCK_SIZE_MASK), Relaxed);
    }
    #[inline]
    pub fn set_generation(&self, g: u16) {
        let n = self.size();
        self.size.store(((g as usize) << BLOCK_SIZE_BITS) | n, std::sync::atomic::Ordering::Relaxed)
    }
    /// SHM-2, SHM-13: move a free block's count to `TEARING_DOWN`; the
    /// count found when the block is not free.
    #[inline]
    pub fn try_reserve(&self) -> Result<(), u32> {
        use std::sync::atomic::Ordering::{AcqRel, Relaxed};
        self.reference_count.compare_exchange(0, TEARING_DOWN, AcqRel, Relaxed).map(|_| ())
    }
    /// SHM-4: take one more reference on a held block; the count found when
    /// the block is free, being released or claimed, or full.
    #[inline]
    pub fn try_take(&self) -> Result<(), u32> {
        use std::sync::atomic::Ordering::{AcqRel, Acquire};
        loop {
            let cur = self.reference_count.load(Acquire);
            if cur == 0 || cur >= TEARING_DOWN - 1 {
                return Err(cur);
            }
            if self.reference_count.compare_exchange_weak(cur, cur + 1, AcqRel, Acquire).is_ok() {
                return Ok(());
            }
        }
    }
}

/// SHM-6, SHM-13: the count of a block being released or claimed.
pub const TEARING_DOWN: u32 = u32::MAX;

/// The low bits of a block header's size word hold the size; the top 16 the
/// generation (SHM-13).
pub const BLOCK_SIZE_BITS: u32 = 48;
pub const BLOCK_SIZE_MASK: usize = (1usize << BLOCK_SIZE_BITS) - 1;

const _: () = assert!(
    std::mem::size_of::<BlockHeader>()
        == std::mem::size_of::<u32>()
            + std::mem::size_of::<AtomicU32>()
            + std::mem::size_of::<usize>()
);
// Data sits one header past the block, so the header's own size has to
// preserve the alignment the block was given.
const _: () = assert!(
    std::mem::size_of::<BlockHeader>() % std::mem::align_of::<BlockHeader>() == 0
);

/// Variable-length array/string representation in SHM.
#[derive(Clone, Copy)]
#[repr(C)]
pub struct Array {
    pub size: usize,
    pub data: RelPtr,
}

/// `bytes` as the flat voidstar form of a `[U8]` value: its `Array`, then
/// the bytes it points to.
pub fn flat_byte_array(bytes: &[u8]) -> Vec<u8> {
    let head = std::mem::size_of::<Array>();
    let mut out = Vec::with_capacity(head + bytes.len());
    out.extend_from_slice(&bytes.len().to_le_bytes());
    out.extend_from_slice(&(head as RelPtr).to_le_bytes());
    out.extend_from_slice(bytes);
    out
}

#[cfg(test)]
mod encoding_tests {
    use super::*;

    #[test]
    fn roundtrip_vol_idx_and_offset() {
        for &(v, o) in &[
            (0usize, 0usize),
            (0, 1),
            (1, 0),
            (1, 0x1234),
            (42, 0xABCDEF),
            (MAX_VOLUME_NUMBER - 1, 1usize << 47),
            (1234, (1usize << 48) - 1),
        ] {
            let p = encode_relptr(v, o);
            assert!(!relptr_is_sentinel(p), "vol={v} off={o}: leaked into sign bit");
            assert_eq!(relptr_volume_index(p), v, "vol roundtrip failed for ({v}, {o})");
            assert_eq!(relptr_offset(p), o, "offset roundtrip failed for ({v}, {o})");
        }
    }

    #[test]
    fn relnull_is_sentinel() {
        assert!(relptr_is_sentinel(RELNULL));
    }

    #[test]
    fn the_primary_volume_is_never_volume_zero() {
        assert_ne!(PRIMARY_VOLUME, 0, "volume 0 is never mapped");
    }

    #[test]
    fn small_values_decode_as_vol0() {
        // A buffer- or file-relative offset decodes as (volume 0, offset).
        // Volume 0 is never mapped, so such an offset fails to resolve if
        // it reaches SHM without a rebase.
        for &p in &[0i64, 1, 16, 1024, 0xFFFF] {
            let rp = p as RelPtr;
            assert!(!relptr_is_sentinel(rp));
            assert_eq!(relptr_volume_index(rp), 0);
            assert_eq!(relptr_offset(rp), p as usize);
        }
    }

    #[test]
    fn max_offset_in_bounds() {
        // 48-bit offset field can address exactly 256 TiB - 1 within a
        // single volume; anything larger should be rejected by callers
        // (debug_assert in encode_relptr).
        let off = (1usize << 48) - 1;
        let p = encode_relptr(0, off);
        assert_eq!(relptr_offset(p), off);
    }
}
