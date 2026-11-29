use super::*;

/// Sub-packets one decode-ahead pass takes at most, and the frames past
/// which it stops adding more (ZIP-10).
pub(super) const AHEAD_MAX_SUBPACKETS: usize = 64;
pub(super) const AHEAD_FRAMES_PER_WORKER: usize = 2;
pub(super) const AHEAD_PASS_BYTES: u64 = 8 << 20;
pub(super) const AHEAD_MAX_SPARES: usize = 1;

/// One compressed sub-packet of a decode-ahead pass.
pub(super) struct AheadPick {
    pub(super) offset: u64,
    pub(super) frames: Vec<morloc_runtime_types::packet::FrameEntry>,
    pub(super) payload_off: u64,
    pub(super) payload_len: u64,
    pub(super) vol_idx_hint: u16,
    pub(super) uncompressed: usize,
}

pub(super) struct AheadInput {
    pub(super) frames: Vec<morloc_runtime_types::packet::FrameEntry>,
    pub(super) compressed: usize,
    pub(super) compressed_len: usize,
    pub(super) len: usize,
    pub(super) vol_idx_hint: u16,
    pub(super) landing: Option<(usize, usize)>,
}

/// Parse the compressed sub-packet at `off` for a decode-ahead pass; `None`
/// for anything else (the end of the data, a footer, an uncompressed or
/// malformed sub-packet).
pub(super) fn ahead_pick(local: &ProcessLocalSlot, off: u64, end: u64) -> Option<AheadPick> {
    if off + PKT_HEADER_SIZE as u64 > end {
        return None;
    }
    let (header, payload_off, payload_len) = read_subpacket_header(local, off).ok()?;
    if !header.is_data() || unsafe { header.command.data }.compression != PACKET_COMPRESSION_ZSTD {
        return None;
    }
    if payload_off + payload_len > end {
        return None;
    }
    // SAFETY: read_subpacket_header checked the header, metadata and
    // payload lie inside the mapping.
    let packet = unsafe {
        std::slice::from_raw_parts((local.mmap_ptr as *const u8).add(off as usize), (payload_off + payload_len - off) as usize)
    };
    let frames = morloc_runtime_types::packet::read_frame_index_from_meta(packet).ok()??;
    let (uncompressed, compressed) = morloc_runtime_types::packet::frame_totals(&frames).ok()?;
    if compressed as u64 != payload_len {
        return None;
    }
    let meta = &packet[..(payload_off - off) as usize];
    let vol_idx_hint = morloc_runtime_types::packet::read_vol_index_from_meta(meta).ok().flatten().unwrap_or(0);
    Some(AheadPick { offset: off, frames, payload_off, payload_len, vol_idx_hint, uncompressed })
}

/// Reserve `size` bytes of the handle's cache bound (SLOT-23); with `first`,
/// the first entry is admitted whatever its size.
pub(super) fn cache_reserve(cache: &StreamCache, size: u64, first: bool) -> bool {
    use std::sync::atomic::Ordering;
    let mut held = cache.handle_bytes.load(Ordering::Relaxed);
    loop {
        if !(first && held == 0) && held.saturating_add(size) > cache.capacity_bytes {
            return false;
        }
        match cache.handle_bytes.compare_exchange_weak(held, held + size, Ordering::Relaxed, Ordering::Relaxed) {
            Ok(_) => return true,
            Err(now) => held = now,
        }
    }
}

/// Join the slot's background pass, if any (SLOT-27): the sub-packets it
/// decoded join the ones kept ahead, the rest are released.
pub(super) fn ahead_join(cache: &mut StreamCache) {
    let Some(job) = cache.job.take() else { return };
    let finished = job.handle.join().is_ok();
    let done = std::mem::take(&mut *job.blocks.lock().unwrap_or_else(|p| p.into_inner()));
    for (i, (offset, frames, reserved)) in job.picks.into_iter().enumerate() {
        let got = done.get(i).copied().flatten().map(|(b, ok)| (b, ok && finished));
        let block = got.map(|(b, _)| b as AbsPtr);
        let size_bytes = block.and_then(|b| unsafe { shm::shm_block_size(b) }).unwrap_or(0) as u64;
        // SLOT-23: settle the reservation at the block's size.
        if size_bytes > reserved {
            cache.handle_bytes.fetch_add(size_bytes - reserved, std::sync::atomic::Ordering::Relaxed);
        } else {
            cache.handle_bytes.fetch_sub(reserved - size_bytes, std::sync::atomic::Ordering::Relaxed);
        }
        match (block, got.map(|(_, ok)| ok)) {
            (Some(b), Some(true)) => {
                cache.current_bytes = cache.current_bytes.saturating_add(size_bytes);
                cache.ahead.push(AheadEntry { offset, block: b, size_bytes, frames });
            }
            (Some(b), _) => {
                cache.handle_bytes.fetch_sub(size_bytes, std::sync::atomic::Ordering::Relaxed);
                // SHM-7: the job's block, not recorded in any arena.
                let _ = shm::release(b);
            }
            (None, _) => {}
        }
    }
}

/// Start decoding the next pass on a thread of its own when the slot holds
/// less than a pass of sub-packets decoded ahead (SLOT-27). The pass starts
/// after the last sub-packet taken ahead, or at `from`. The job allocates
/// its blocks and reads the compressed bytes where they are mapped, past the
/// claim that started it.
pub(super) fn ahead_schedule(local: &mut ProcessLocalSlot, from: u64, end: u64) {
    if local.cache.job.is_some() || local.cache.capacity_bytes == 0 {
        return;
    }
    let enough_frames = AHEAD_FRAMES_PER_WORKER * crate::compression::frame_workers();
    let held_frames: usize = local.cache.ahead.iter().map(|e| e.frames).sum();
    let held_bytes: u64 = local.cache.ahead.iter().map(|e| e.size_bytes).sum();
    if held_frames >= enough_frames || held_bytes >= AHEAD_PASS_BYTES {
        return;
    }
    let mut next = match local.cache.ahead.last() {
        Some(e) => {
            let Ok((_, po, pl)) = read_subpacket_header(local, e.offset) else { return };
            po + pl
        }
        None => from,
    };
    let mut picks: Vec<(u64, usize, u64)> = Vec::new();
    let mut inputs: Vec<AheadInput> = Vec::new();
    let (mut frames, mut bytes) = (0, 0u64);
    while picks.len() < AHEAD_MAX_SUBPACKETS && frames < enough_frames && bytes < AHEAD_PASS_BYTES {
        let Some(p) = ahead_pick(local, next, end) else { break };
        // A spare block large enough lands the pick; its bytes are already
        // in the bound and now count as its reservation.
        let want = p.uncompressed as u64;
        let slack = (want / 8).max(64 << 10);
        let spare = local
            .cache
            .spare
            .iter()
            .enumerate()
            .filter(|(_, &(_, sz))| sz >= want && sz - want <= slack)
            .min_by_key(|(_, &(_, sz))| sz)
            .map(|(i, _)| i);
        let (landing, reserved) = match spare {
            Some(i) => {
                let (b, sz) = local.cache.spare.swap_remove(i);
                local.cache.current_bytes = local.cache.current_bytes.saturating_sub(sz);
                (Some((b as usize, sz as usize)), sz)
            }
            None => {
                // SLOT-23: a block is at most its bytes and a page.
                let reserved = p.uncompressed as u64 + 4096;
                if !cache_reserve(&local.cache, reserved, false) {
                    break;
                }
                (None, reserved)
            }
        };
        frames += p.frames.len();
        bytes += p.uncompressed as u64;
        next = p.payload_off + p.payload_len;
        let compressed = local.mmap_ptr as usize + p.payload_off as usize;
        picks.push((p.offset, p.frames.len(), reserved));
        inputs.push(AheadInput {
            frames: p.frames,
            compressed,
            compressed_len: p.payload_len as usize,
            len: p.uncompressed,
            vol_idx_hint: p.vol_idx_hint,
            landing,
        });
    }
    if picks.is_empty() {
        return;
    }
    let schema = array_schema(&local.elem_schema);
    let origin = local.origin;
    let lent: Vec<(usize, u64)> = inputs.iter().zip(&picks).filter_map(|(i, p)| i.landing.map(|(b, _)| (b, p.2))).collect();
    let shared: std::sync::Arc<std::sync::Mutex<Vec<Option<(usize, bool)>>>> =
        std::sync::Arc::new(std::sync::Mutex::new(inputs.iter().map(|i| i.landing.map(|(b, _)| (b, false))).collect()));
    let job_blocks = shared.clone();
    #[cfg(test)]
    let hook = crate::compression::frame_spawn_hook();
    let spawned = std::thread::Builder::new().name("morloc-decode-ahead".into()).spawn(move || {
        #[cfg(test)]
        crate::compression::set_frame_spawn_hook(hook);
        let mut blocks: Vec<Option<(usize, bool)>> = Vec::with_capacity(inputs.len());
        for (k, AheadInput { len, landing, .. }) in inputs.iter().enumerate() {
            let b = match landing {
                Some((b, size)) => {
                    // A reused block's bytes past this batch are an earlier
                    // batch's; they are cleared (SHM-6).
                    // SAFETY: the block is `size` bytes, at least `len`.
                    unsafe { std::ptr::write_bytes((*b as *mut u8).add(*len), 0, size - len) };
                    Some((*b, false))
                }
                None => {
                    let b = voidstar::Landing::new(*len).ok().map(|l| (l.into_block() as usize, false));
                    job_blocks.lock().unwrap_or_else(|p| p.into_inner())[k] = b;
                    b
                }
            };
            blocks.push(b);
        }
        let decoded = {
            let mut sets: Vec<crate::compression::FrameSet<'_>> = inputs
                .iter()
                .zip(&blocks)
                .filter_map(|(AheadInput { frames, compressed, compressed_len, len, .. }, b)| {
                    let (block, _) = (*b)?;
                    Some(crate::compression::FrameSet {
                        frames,
                        // SAFETY: SLOT-27: the payload lies in the slot's
                        // mapping past the claim that started this job.
                        compressed: unsafe { std::slice::from_raw_parts(*compressed as *const u8, *compressed_len) },
                        // SAFETY: a block of at least `len` bytes only this
                        // job holds.
                        dest: unsafe { std::slice::from_raw_parts_mut(block as *mut u8, *len) },
                    })
                })
                .collect();
            crate::compression::parallel_decompress_frame_sets(&mut sets, crate::compression::ahead_workers())
        };
        if decoded.is_ok() {
            for (k, AheadInput { len, vol_idx_hint, .. }) in inputs.iter().enumerate() {
                if let Some((block, _)) = blocks[k] {
                    // SAFETY: as above; the block now holds its landed bytes.
                    let ok = unsafe { voidstar::relocate_landed(block as AbsPtr, *len, &schema, *vol_idx_hint, origin) }.is_ok();
                    blocks[k] = Some((block, ok));
                }
            }
        }
        *job_blocks.lock().unwrap_or_else(|p| p.into_inner()) = blocks;
    });
    match spawned {
        Ok(handle) => {
            local.cache.job = Some(AheadJob { handle, blocks: shared, picks })
        }
        Err(_) => {
            let lent_bytes: u64 = lent.iter().map(|(_, sz)| sz).sum();
            let reserved: u64 = picks.iter().map(|p| p.2).sum();
            local.cache.handle_bytes.fetch_sub(reserved - lent_bytes, std::sync::atomic::Ordering::Relaxed);
            for (b, sz) in lent {
                local.cache.current_bytes = local.cache.current_bytes.saturating_add(sz);
                local.cache.spare.push((b as AbsPtr, sz));
            }
        }
    }
}

/// Keep the block of a batch the pool has decoded as a landing for a later
/// pass, when the slot decodes ahead and the block is the caller's alone;
/// release it otherwise (SLOT-27).
pub(super) fn ahead_recycle(local: &mut ProcessLocalSlot, block: AbsPtr) {
    let only = unsafe { shm::reference_count(block) } == Some(1);
    let size = unsafe { shm::shm_block_size(block) }.unwrap_or(0) as u64;
    let decoding_ahead = local.cache.job.is_some() || !local.cache.ahead.is_empty();
    if only
        && decoding_ahead
        && local.cache.spare.len() < AHEAD_MAX_SPARES
        && cache_reserve(&local.cache, size, false)
    {
        // SHM-7: the block becomes the cache's.
        crate::eval_arena::forget_if_active(block);
        local.cache.current_bytes = local.cache.current_bytes.saturating_add(size);
        local.cache.spare.push((block, size));
        return;
    }
    let _ = shm::shfree(block);
}

/// Release the blocks kept as landings (SLOT-27).
pub(super) fn spare_release(cache: &mut StreamCache) {
    let mut spare = std::mem::take(&mut cache.spare);
    for (block, size) in spare.drain(..) {
        cache.uncount(size);
        // SHM-7: the cache's own reference.
        let _ = shm::release(block);
    }
    cache.spare = spare;
}

/// Join the passes of every idle reader slot of the process before the
/// shared memory they write into is unmapped (SLOT-27), releasing their
/// blocks. The jobs are taken out under the table's lock and joined after.
pub(super) fn ahead_join_idle() {
    let jobs: Vec<AheadJob> = {
        let mut guard = PROCESS_LOCAL_SLOTS.lock();
        let Some(map) = guard.as_mut() else { return };
        map.values_mut()
            .flat_map(|slots| slots.idle.iter_mut())
            .filter(|l| !l.cache.is_inherited())
            .filter_map(|l| l.cache.job.take())
            .collect()
    };
    for job in jobs {
        let _ = job.handle.join();
        for (b, _) in job.blocks.lock().unwrap_or_else(|p| p.into_inner()).drain(..).flatten() {
            let _ = shm::release(b as AbsPtr);
        }
    }
}

/// Take the block decoded ahead for the sub-packet at `off`, releasing the
/// ones before it, which another reader claimed.
pub(super) fn ahead_take(cache: &mut StreamCache, off: u64) -> Option<AbsPtr> {
    if cache.ahead.is_empty() {
        return None;
    }
    ahead_release(cache, |o| o < off);
    let i = cache.ahead.iter().position(|e| e.offset == off)?;
    let e = cache.ahead.remove(i);
    cache.uncount(e.size_bytes);
    Some(e.block)
}

/// Release the blocks decoded ahead whose offsets `gone` selects.
pub(super) fn ahead_release(cache: &mut StreamCache, gone: impl Fn(u64) -> bool) {
    let mut kept = Vec::with_capacity(cache.ahead.len());
    for e in std::mem::take(&mut cache.ahead) {
        if !gone(e.offset) {
            kept.push(e);
            continue;
        }
        cache.uncount(e.size_bytes);
        // SHM-7: the cache's own reference.
        let _ = shm::release(e.block);
    }
    cache.ahead = kept;
}
