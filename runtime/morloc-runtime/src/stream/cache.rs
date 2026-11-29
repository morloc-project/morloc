use super::*;

/// Per-handle cache of decompressed (and relptr-adjusted) sub-packets in
/// SHM. Approximate clock-hand LRU; eviction is `shfree` on the entry's
/// `shm_packet` block -- the `BlockHeader` refcount makes any still-in-
/// flight reader safe via the existing `shincref` mechanism.
#[derive(Debug)]
pub struct StreamCache {
    pub capacity_bytes: u64,
    pub current_bytes: u64,
    /// Bytes cached for this handle by every slot of this process, which
    /// `capacity_bytes` bounds.
    pub handle_bytes: std::sync::Arc<std::sync::atomic::AtomicU64>,
    pub entries: Vec<CacheEntry>,
    /// Index of the next entry the clock hand will scan on eviction.
    pub clock_hand: usize,
    /// IStream only: sub-packets decoded ahead of the cursor, by file
    /// offset, served when this slot claims that offset (ZIP-10).
    pub ahead: Vec<AheadEntry>,
    /// IStream only: where this slot's last claim ended.
    pub last_claim_end: u64,
    /// IStream only: the pass decoding in the background (SLOT-27).
    pub job: Option<AheadJob>,
    /// IStream only: blocks of batches already decoded by the pool and
    /// handed back, reused as the landings of later passes (SLOT-27).
    pub spare: Vec<(AbsPtr, u64)>,
}

#[derive(Debug, Clone, Copy)]
pub struct AheadEntry {
    pub offset: u64,
    pub block: AbsPtr,
    pub size_bytes: u64,
    pub frames: usize,
}

/// A pass of sub-packets decoding on a thread of its own (SLOT-27): its
/// blocks are the cache's, reserved in the handle's bound, and nothing
/// reads, serves or releases them until the job is joined.
#[derive(Debug)]
pub struct AheadJob {
    pub(super) handle: std::thread::JoinHandle<()>,
    /// Per pick, the block the job landed it in and whether it decoded;
    /// filled as the job allocates, so a job that panics leaves its blocks
    /// here to be released.
    pub(super) blocks: std::sync::Arc<std::sync::Mutex<Vec<Option<(usize, bool)>>>>,
    /// Per pick: its offset, frames, and the bytes reserved for its block.
    pub(super) picks: Vec<(u64, usize, u64)>,
}

#[derive(Debug, Clone, Copy)]
pub struct CacheEntry {
    pub subpacket_idx: u64,
    pub shm_packet: AbsPtr,
    pub size_bytes: u64,
    /// 0 = candidate for eviction on next clock pass; 1 = recently used.
    /// Cleared by the clock hand during a sweep; set on every hit.
    pub clock_bit: u8,
}

impl StreamCache {
    #[inline]
    pub(super) fn uncount(&mut self, bytes: u64) {
        self.current_bytes = self.current_bytes.saturating_sub(bytes);
        self.handle_bytes.fetch_sub(bytes, std::sync::atomic::Ordering::Relaxed);
    }

    pub(super) fn new(capacity_bytes: u64) -> Self {
        Self {
            capacity_bytes,
            current_bytes: 0,
            handle_bytes: Default::default(),
            entries: Vec::new(),
            clock_hand: 0,
            ahead: Vec::new(),
            last_claim_end: 0,
            job: None,
            spare: Vec::new(),
        }
    }
}

/// Locates one sub-packet's voidstar Array within the IFile, telling
/// the walker how to resolve in-payload relptrs.
///
/// `File` is the zero-copy path: the Array struct and the variable-
/// length tails the walker chases all live in the mmap'd file region.
/// File-internal relptrs are plain offsets relative to `payload_base`.
///
/// `Shm` is the path for compressed sub-packets, where we must
/// materialise the decompressed bytes into SHM (decompression has to
/// write somewhere). After materialisation the relptrs are SHM-
/// relative and the standard `shm::rel2abs` resolver applies. `Shm`
/// blocks are refcounted; the caller drops their reference with
/// `release()` once the walk is done.
pub(crate) enum SubpacketSrc {
    File {
        arr_base: AbsPtr,
        payload_base: AbsPtr,
        payload_len: u64,
        /// Producer's Layer-3 `vol_idx` hint (high 15 bits of every
        /// emitted relptr). The file resolver ignores it for live
        /// dereferences; a copy out of the file (`copy_runs`) relocates
        /// by it.
        vol_idx_hint: u16,
    },
    Shm {
        /// SHM-7: the caller's reference.
        arr_base: AbsPtr,
        /// SHM-14: taken on a block the cache holds.
        acquired: bool,
    },
}

// The `File` variant's mapping is owned by its slot.
impl Drop for SubpacketSrc {
    fn drop(&mut self) {
        match *self {
            // SHM-14: a reference taken for itself leaves the arena alone.
            SubpacketSrc::Shm { arr_base, acquired: true } => {
                let _ = shm::release(arr_base);
            }
            SubpacketSrc::Shm { arr_base, acquired: false } => {
                let _ = shm::shfree(arr_base);
            }
            SubpacketSrc::File { .. } => {}
        }
    }
}

impl SubpacketSrc {
    pub(crate) fn arr_base(&self) -> AbsPtr {
        match *self {
            SubpacketSrc::File { arr_base, .. } => arr_base,
            SubpacketSrc::Shm { arr_base, .. } => arr_base,
        }
    }
    // SHM-7
    pub(crate) fn release(self) {}

    /// Hand the caller's reference on with the block.
    pub(crate) fn into_block(self) -> AbsPtr {
        // SHM-14: only a reference the arena may hold is handed on.
        assert!(!matches!(self, SubpacketSrc::Shm { acquired: true, .. }));
        let p = self.arr_base();
        std::mem::forget(self);
        p
    }

    /// The space the sub-packet's relptrs resolve in.
    pub(crate) fn space(&self) -> SrcSpace {
        match *self {
            // SAFETY: a File source's payload stays mapped as long as its
            // slot, which outlives every use of the source.
            SubpacketSrc::File { payload_base, payload_len, .. } => SrcSpace::File(unsafe {
                voidstar::Local::new(payload_base, width::usize_from_u64(payload_len))
            }),
            SubpacketSrc::Shm { .. } => SrcSpace::Shm(voidstar::Arena),
        }
    }

    /// The sub-packet's root array: its length and the address of its
    /// records of `width` bytes each, the whole region checked to lie in
    /// the source. Null for an empty array.
    pub(crate) fn records(&self, width: usize) -> Result<(usize, AbsPtr), MorlocError> {
        // SAFETY: a source's root is an Array header, checked to fit its
        // payload when the source was made.
        let arr = unsafe { &*(self.arr_base() as *const shm_types_crate::Array) };
        if arr.size == 0 {
            return Ok((0, std::ptr::null_mut()));
        }
        let bytes = voidstar::region_len(arr.size, width)?;
        Ok((arr.size, self.space().resolve(arr.data, bytes)?))
    }

    /// The records of the array `arr` inside this sub-packet, `width` bytes
    /// each, the whole region checked to lie in the source. Null when empty.
    pub(crate) fn array_data(&self, arr: &shm_types_crate::Array, width: usize) -> Result<AbsPtr, MorlocError> {
        if arr.size == 0 {
            return Ok(std::ptr::null_mut());
        }
        self.space().resolve(arr.data, voidstar::region_len(arr.size, width)?)
    }
}

/// Where a sub-packet's relptrs point: its mapped file payload, or SHM.
pub(crate) enum SrcSpace {
    File(voidstar::Local),
    Shm(voidstar::Arena),
}

impl voidstar::Space for SrcSpace {
    #[inline]
    fn resolve(&self, rel: RelPtr, extent: usize) -> Result<AbsPtr, MorlocError> {
        match self {
            SrcSpace::File(l) => l.resolve(rel, extent),
            SrcSpace::Shm(a) => a.resolve(rel, extent),
        }
    }
}

pub(super) fn read_cache_cap_env() -> u64 {
    #[cfg(test)]
    {
        if let Some(n) = crate::test_support::IFILE_CACHE_BYTES.get() {
            return n;
        }
    }
    use morloc_runtime_types::env;
    env::IFILE_CACHE_BYTES.get().unwrap_or_else(|e| env::exit_on(e))
}

/// Build the cumulative element-count vector from the footer's
/// per-sub-packet counts, if not already cached. Idempotent; built
/// lazily on first bracket access.
pub(super) fn ensure_elem_cum(local: &mut ProcessLocalSlot) -> Result<(), MorlocError> {
    if local.subpacket_elem_cum.is_some() {
        return Ok(());
    }
    let n = local.subpacket_entries_local.len();
    let mut cum = Vec::with_capacity(n + 1);
    cum.push(0u64);
    for entry in &local.subpacket_entries_local {
        let last = *cum.last().unwrap();
        cum.push(last.saturating_add(entry.elem_count));
    }
    local.subpacket_elem_cum = Some(cum);
    Ok(())
}

#[inline]
pub(super) fn locate_elem(cum: &[u64], i: u64) -> (usize, u64) {
    let k = cum.partition_point(|&c| c <= i) - 1;
    (k, i - cum[k])
}

/// Locate a sub-packet's source. For uncompressed sub-packets this is
/// zero-copy: returns a `File` descriptor pointing into the mmap.
/// For compressed sub-packets, decompresses the payload into a fresh
/// SHM block, rebases its relptrs to be SHM-relative, and returns a
/// `Shm` descriptor (refcount = 1, owned by the caller).
pub(super) fn materialize_subpacket(
    local: &ProcessLocalSlot,
    sub_k: usize,
) -> Result<SubpacketSrc, MorlocError> {
    if sub_k >= local.subpacket_entries_local.len() {
        return Err(MorlocError::Other(format!(
            "sub-packet index {} out of range (have {})",
            sub_k, local.subpacket_entries_local.len(),
        )));
    }
    let entry = local.subpacket_entries_local[sub_k];
    let (src, _on_disk_size) = materialize_subpacket_at_offset(local, entry.offset)?;
    if local.value_schema.serial_type == SerialType::Array {
        // SLOT-30
        let held = width::u64_from_usize(src.records(local.elem_schema.width)?.0);
        if held != entry.elem_count {
            return Err(MorlocError::Other(format!(
                "corrupt sub-packet index: sub-packet {} holds {} elements, the index says {}",
                sub_k, held, entry.elem_count,
            )));
        }
    }
    Ok(src)
}

/// Materialise the sub-packet whose header starts at `subpacket_off`
/// (a byte offset into the mmap'd file). Returns the materialised
/// source AND the sub-packet's full on-disk size (header + metadata +
/// payload), so the caller can advance a byte cursor past it.
///
/// Used by IStream's forward walker (cursor-driven, no index needed)
/// and by `materialize_subpacket` (index-driven, used by IFile).
pub(super) fn materialize_subpacket_at_offset(
    local: &ProcessLocalSlot,
    subpacket_off: u64,
) -> Result<(SubpacketSrc, u64), MorlocError> {
    let (header, payload_off, payload_len) =
        read_subpacket_header(local, subpacket_off)?;
    let on_disk_size = PKT_HEADER_SIZE as u64 + header.offset as u64 + header.length;
    let data = unsafe { header.command.data };

    // The producer's Layer-3 vol_idx hint, from the header + metadata
    // bytes. Every copy out of the file relocates by it; walks that read
    // the mmap in place ignore it via the file resolver.
    let vol_idx_hint = {
        // SAFETY: bounds verified by read_subpacket_header.
        let hint_bytes = unsafe {
            std::slice::from_raw_parts(
                (local.mmap_ptr as *const u8).add(subpacket_off as usize),
                PKT_HEADER_SIZE + header.offset as usize,
            )
        };
        morloc_runtime_types::packet::read_vol_index_from_meta(hint_bytes)
            .ok()
            .flatten()
            .unwrap_or(0)
    };

    // Uncompressed and aligned: walks read directly from the mmap'd
    // region; no SHM allocation, no copy. The kernel page cache shares
    // pages across pools opening the same path. A payload that does not
    // start 8-aligned (a file written before sub-packets were padded, or
    // one joined by @concat after an unpadded one) holds relptrs and
    // numbers no reader may load in place, so it is copied into SHM like
    // a decompressed payload.
    let payload_aligned =
        (local.mmap_ptr as usize).wrapping_add(payload_off as usize) % 8 == 0;
    if data.compression == PACKET_COMPRESSION_NONE && !payload_aligned {
        // SAFETY: bounds verified by read_subpacket_header.
        let bytes = unsafe {
            std::slice::from_raw_parts(
                (local.mmap_ptr as *const u8).add(payload_off as usize),
                payload_len as usize,
            )
        };
        let base = payload_into_shm(bytes, &local.elem_schema, vol_idx_hint, local.origin)?;
        return Ok((SubpacketSrc::Shm { arr_base: base, acquired: false }, on_disk_size));
    }
    if data.compression == PACKET_COMPRESSION_NONE {
        if payload_len < width::u64_from_usize(std::mem::size_of::<shm_types_crate::Array>()) {
            return Err(MorlocError::Other(format!(
                "sub-packet payload of {} bytes cannot hold its root array", payload_len
            )));
        }
        let arr_base = unsafe {
            (local.mmap_ptr as *const u8).add(payload_off as usize) as AbsPtr
        };
        return Ok((SubpacketSrc::File {
            arr_base,
            payload_base: arr_base,
            payload_len,
            vol_idx_hint,
        }, on_disk_size));
    }

    // Slow path: compressed. Decompress the payload straight into SHM and
    // rebase its relptrs there.
    if data.compression != PACKET_COMPRESSION_ZSTD {
        return Err(MorlocError::Packet(format!(
            "sub-packet at {} has unknown compression byte {}",
            subpacket_off, data.compression,
        )));
    }
    // SAFETY: read_subpacket_header verified the header, metadata and
    // payload, which lie contiguously from `subpacket_off`, inside the mmap.
    let packet = unsafe {
        std::slice::from_raw_parts(
            (local.mmap_ptr as *const u8).add(subpacket_off as usize),
            (payload_off + payload_len - subpacket_off) as usize,
        )
    };
    let base = compressed_payload_into_shm(packet, &header, &local.elem_schema, vol_idx_hint, local.origin)?;
    Ok((SubpacketSrc::Shm { arr_base: base, acquired: false }, on_disk_size))
}

/// Decompress a zstd sub-packet's payload into one fresh SHM block and
/// relocate it there. `packet` is the whole sub-packet -- header, metadata
/// (which carries the frame index) and payload. The frames decode in
/// parallel directly into the block: no intermediate buffer holds the
/// packet or its decompressed payload.
pub(super) fn compressed_payload_into_shm(
    packet: &[u8],
    header: &PacketHeader,
    elem_schema: &Schema,
    vol_idx_hint: u16,
    origin: crate::origin::Origin,
) -> Result<AbsPtr, MorlocError> {
    let payload_start = header.payload_start();
    let payload_end = payload_start
        .checked_add(header.length as usize)
        .filter(|end| *end <= packet.len())
        .ok_or_else(|| MorlocError::Packet("compressed payload extends past the sub-packet".into()))?;
    let frames = morloc_runtime_types::packet::read_frame_index_from_meta(packet)?
        .ok_or_else(|| MorlocError::Packet(
            "compressed sub-packet missing METADATA_TYPE_FRAME_INDEX entry".into(),
        ))?;
    voidstar::land_compressed_frames(
        &frames,
        &packet[payload_start..payload_end],
        &array_schema(elem_schema),
        vol_idx_hint,
        origin,
    )
}

/// Resolve a global element index, normalising negatives Python-style.
/// Returns `(sub_packet_k, local_idx)`.
pub(super) fn resolve_global_index(
    local: &mut ProcessLocalSlot,
    requested: i64,
) -> Result<(usize, u64), MorlocError> {
    ensure_elem_cum(local)?;
    let cum = local
        .subpacket_elem_cum
        .as_ref()
        .expect("ensure_elem_cum just populated subpacket_elem_cum");
    let total = *cum.last().unwrap_or(&0u64);
    let idx_u = slice::resolve_index(requested, total).ok_or_else(|| {
        MorlocError::Other(format!(
            "IFile bracket index {} out of bounds (have {} elements)",
            requested, total,
        ))
    })?;
    Ok(locate_elem(cum, idx_u))
}

/// Acquire a source descriptor for sub-packet `sub_k`. Uncompressed
/// sub-packets are zero-copy (`File` variant); compressed sub-packets
/// are decompressed into SHM and cached (`Shm` variant) with the
/// `shincref` discipline so eviction of an entry that another caller
/// still holds is benign.
///
/// Caller drops their source descriptor via `SubpacketSrc::release()`.
pub(super) fn cache_get_or_materialize(
    local: &mut ProcessLocalSlot,
    sub_k: usize,
) -> Result<SubpacketSrc, MorlocError> {
    if let Some(src) = cache_hit(local, sub_k)? {
        return Ok(src);
    }
    // Miss: materialise. For uncompressed sub-packets this returns a
    // File descriptor pointing at the mmap (no SHM allocation); for
    // compressed sub-packets a fresh SHM block (refcount = 1).
    let src = materialize_subpacket(local, sub_k)?;

    // Cache compressed (Shm) sub-packets; uncompressed (File) ones
    // don't need our cache -- the kernel pagecache handles them.
    if let (SubpacketSrc::Shm { arr_base, .. }, true) = (&src, local.cache.capacity_bytes > 0) {
        let arr_base = *arr_base;
        let size_bytes = unsafe { shm::shm_block_size(arr_base).unwrap_or(0) } as u64;
        cache_make_room_for(&mut local.cache, size_bytes);
        // SLOT-23: past the handle's bound, a sub-packet is served uncached.
        if cache_reserve(&local.cache, size_bytes, true) {
            // Install: shincref so the cache owns one ref and the caller
            // owns the other. Both decrement independently on shfree.
            // SAFETY: arr_base is the live SHM block of the materialised array.
            unsafe { shm::shincref(arr_base) }?;
            local.cache.entries.push(CacheEntry {
                subpacket_idx: sub_k as u64,
                shm_packet: arr_base,
                size_bytes,
                clock_bit: 1,
            });
            local.cache.current_bytes = local.cache.current_bytes.saturating_add(size_bytes);
        }
    }
    Ok(src)
}

/// Make room in the cache for `needed` bytes via the clock-hand
/// approximate-LRU rule. Entries with `clock_bit == 0` are evictable;
/// the hand sweeps and clears clock bits as it goes.
pub(super) fn cache_make_room_for(cache: &mut StreamCache, needed: u64) {
    if cache.capacity_bytes == 0 {
        return;
    }
    // Bound the eviction loop to two full passes so the clock-hand
    // sweep is guaranteed to terminate.
    let mut passes_remaining = 2 * cache.entries.len().max(1);
    while cache.handle_bytes.load(std::sync::atomic::Ordering::Relaxed).saturating_add(needed) > cache.capacity_bytes
        && !cache.entries.is_empty()
        && passes_remaining > 0
    {
        passes_remaining -= 1;
        if cache.clock_hand >= cache.entries.len() {
            cache.clock_hand = 0;
        }
        let i = cache.clock_hand;
        if cache.entries[i].clock_bit == 0 {
            // Evict.
            let entry = cache.entries.swap_remove(i);
            cache.uncount(entry.size_bytes);
            // SHM-7: the cache's own reference.
            let _ = shm::release(entry.shm_packet);
            // `swap_remove` filled slot `i` with the last entry; keep
            // the hand pointing at `i` so the next pass starts there.
        } else {
            // Second-chance: clear and advance.
            cache.entries[i].clock_bit = 0;
            cache.clock_hand += 1;
        }
    }
}
