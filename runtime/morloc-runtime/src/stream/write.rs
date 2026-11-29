use super::*;

// Shared op functions run against the SHM slot + process-local mmap cache.
// They coordinate cursor + sub-packet-index updates via the slot lock so
// concurrent pools writing to or reading from the same handle stay
// consistent.

/// Debug check that a sub-packet payload is portable: every stream-handle
/// field names its file by path (`TAG_PATH`), never by a registry slot.
pub(super) fn debug_assert_portable(bytes: &[u8], schema: &Schema) -> Result<(), MorlocError> {
    if cfg!(debug_assertions) {
        let fields = crate::handle_scan::collect_stream_fields(bytes, schema)?;
        assert!(
            fields.iter().all(|f| unsafe {
                morloc_runtime_types::stream_handle::read_tag(bytes.as_ptr().add(f.offset))
                    != morloc_runtime_types::stream_handle::TAG_HANDLE
            }),
            "a sub-packet payload holds a registry handle",
        );
    }
    Ok(())
}

/// Read the current handle for a slot under its lock. Both fields are
/// derived from immutable-after-@open state, so this is a plain load.
pub(super) fn slot_handle(slot: &RegistrySlot) -> i64 {
    pack_handle(current_gen(slot), slot_index(slot))
}

/// Raise the write buffer's index-section capacity. Caller MUST hold
/// the slot lock and have already made the block hold the new capacity
/// plus current data_used (SLOT-20). Memmoves the
/// data region right by `(new_cap - old_cap) * elem_width` and
/// shifts every inline element's relptrs by the same amount.
pub(super) fn grow_index_capacity(
    slot: &RegistrySlot,
    local: &ProcessLocalSlot,
    new_cap: u64,
) -> Result<(), MorlocError> {
    let w = local.elem_schema.width;
    let old_cap = slot.write_buffer_index_cap.get();
    let data_used = slot.write_buffer_data_used.get() as usize;
    let n = slot.write_buffer_index_count.get();

    let old_data_offset = BufLayout::new(w, old_cap as usize).data_start();
    let new_data_offset = BufLayout::new(w, new_cap as usize).data_start();
    let shift: isize = (new_data_offset - old_data_offset) as isize;

    let buf_abs = crate::shm::rel2abs(slot.write_buffer.get())?;
    if data_used > 0 {
        unsafe {
            std::ptr::copy(
                buf_abs.add(old_data_offset),
                buf_abs.add(new_data_offset),
                data_used,
            );
        }
        let res = crate::recur::Resolver::new(&local.elem_schema);
        for i in 0..n {
            let inline_off = record_at(w, i as usize);
            // SLOT-35: the buffer's own bytes, moved, cannot be put back.
            if let Err(e) = unsafe {
                crate::voidstar::shift_buffer_relptrs_with(
                    buf_abs, new_data_offset + data_used, inline_off,
                    &local.elem_schema, shift, &res,
                )
            } {
                panic!("a stream's write buffer holds a relptr its own layout cannot shift: {e}");
            }
        }
    }
    slot.write_buffer_index_cap.set(new_cap);

    Ok(())
}

/// Take the lock of a stream about to be written, flushed or closed.
pub(super) fn lock_for_write<'a>(
    slot: &'a RegistrySlot,
    gen_claim: u64,
    stale: &str,
) -> Result<SlotGuard<'a>, MorlocError> {
    let guard = SlotGuard::lock(slot)?;
    if !slot_generation_is(slot, gen_claim) {
        return Err(MorlocError::Other(stale.into()));
    }
    if slot.kind.get() == MLC_KIND_OSTREAM {
        let q = slot_queue(slot)?;
        if let Some(e) = q.failure() {
            return Err(e);
        }
        if q.is_closed() {
            return Err(MorlocError::Other(stale.into()));
        }
    } else if slot.kind.get() == MLC_KIND_CHANNEL {
        let Ok(c) = guard.channel() else {
            return Err(MorlocError::Other(stale.into()));
        };
        if let Some(e) = c.refusal(stale) {
            return Err(e);
        }
    }
    Ok(guard)
}

pub(super) fn slot_queue(slot: &RegistrySlot) -> Result<&'static crate::custody::CustodyQueue, MorlocError> {
    crate::custody::queue_at(slot.custody.get())
}

/// Queue the buffered elements; `refill` installs a fresh buffer for later
/// writes, which a closing stream does not need.
pub(super) fn queue_buffer_then(g: &SlotGuard, refill: bool, level: u8) -> Result<(), MorlocError> {
    let slot = g.slot();
    if slot.write_buffer_index_count.get() == 0 {
        return Ok(());
    }
    let p = g.custody()?;
    if refill {
        p.queue().wait_room()?;
    }
    let fresh = if refill { fresh_buffer(slot, &p)? } else { shm_types_crate::RELNULL };
    if let Err(e) = p.push(sealed_item(slot, level)) {
        free_rel(fresh);
        return Err(e);
    }
    // SLOT-39
    #[cfg(test)]
    if EXIT_BEFORE_INSTALL.with(|f| f.get()) {
        unsafe { libc::_exit(EXIT_BEFORE_INSTALL_STATUS) };
    }
    install_buffer(g, fresh);
    Ok(())
}

// SLOT-37
pub(super) fn would_block() -> MorlocError {
    MorlocError::Other("@write: placing would wait for queue room".into())
}

// SLOT-37: `queue_buffer_then` with a fresh buffer, refused where it would
// sleep; `would` is then the depth the push saw.
pub(super) fn queue_buffer_nowait(g: &SlotGuard, level: u8, would: &std::cell::Cell<Option<u32>>) -> Result<(), MorlocError> {
    let slot = g.slot();
    let p = g.custody()?;
    let q = p.queue();
    if q.lacks_room() {
        would.set(Some(q.depth()));
        return Err(would_block());
    }
    let fresh = fresh_buffer(slot, &p)?;
    match p.try_push(sealed_item(slot, level)) {
        Ok(Some(_)) => {}
        Ok(None) => {
            free_rel(fresh);
            would.set(Some(q.depth()));
            return Err(would_block());
        }
        Err(e) => {
            free_rel(fresh);
            return Err(e);
        }
    }
    install_buffer(g, fresh);
    Ok(())
}

// SLOT-12, SLOT-32: the buffer's elements as one queue entry.
pub(super) fn sealed_item(slot: &RegistrySlot, level: u8) -> crate::custody::Item {
    crate::custody::Item {
        kind: crate::custody::ENTRY_BUFFER,
        status: 0,
        block: slot.write_buffer.get(),
        elems: slot.write_buffer_index_count.get(),
        index_cap: slot.write_buffer_index_cap.get(),
        data_used: slot.write_buffer_data_used.get(),
        len: 0,
        oversize: false,
        level,
    }
}

// SLOT-12: `elems` elements laid out as one sub-packet of `len` bytes.
pub(super) fn block_item(block: RelPtr, len: usize, elems: u64, oversize: bool, level: u8) -> crate::custody::Item {
    crate::custody::Item {
        kind: crate::custody::ENTRY_BLOCK,
        status: 0,
        block,
        elems,
        index_cap: 0,
        data_used: 0,
        len: len as u64,
        oversize,
        level,
    }
}

// SLOT-20, SLOT-32: a spare, or a block the size of the current buffer.
pub(super) fn fresh_buffer(slot: &RegistrySlot, p: &crate::custody::Producer) -> Result<RelPtr, MorlocError> {
    if let Some(r) = p.take_spare() {
        return Ok(r);
    }
    let size = write_buffer_block_size(slot)?;
    let abs = crate::shm::shmalloc(size)?;
    Ok(slot_owns(crate::shm::abs2rel(abs).inspect_err(|_| drop(Unqueued(abs)))?))
}

// SLOT-20: an empty buffer, keeping the index capacity.
pub(super) fn install_buffer(g: &SlotGuard, block: RelPtr) {
    let slot = g.slot();
    g.set_block(Block::WriteBuffer, block);
    forget_write_room();
    slot.write_buffer_index_count.set(0);
    slot.write_buffer_data_used.set(0);
}

pub(super) struct Unqueued(pub(super) AbsPtr);

impl Drop for Unqueued {
    fn drop(&mut self) {
        let _ = crate::shm::shfree(self.0);
    }
}

// SLOT-12
#[allow(clippy::too_many_arguments)]
pub(super) fn queue_filled_block(
    g: &SlotGuard,
    local: &ProcessLocalSlot,
    batch: &mut Batch,
    len: usize,
    elems: u64,
    oversize: bool,
    fill: impl FnOnce(*mut u8) -> Result<(), MorlocError>,
) -> Result<(), MorlocError> {
    let slot = g.slot();
    let p = g.custody()?;
    let block = Unqueued(crate::shm::shmalloc(len.max(1))?);
    fill(block.0)?;
    // SAFETY: SLOT-20: `fill` defined all `len` bytes of the block.
    debug_assert_portable(unsafe { std::slice::from_raw_parts(block.0 as *const u8, len) }, &local.value_schema)?;
    let cap = write_buffer_capacity(slot)?;
    let level = batch.level;
    batch.hand_on(slot, elems, || {
        // SLOT-32: a block larger than a sub-packet waits for an empty queue.
        if len > cap {
            p.queue().wait_room_for(Some(1))?;
        }
        let abs = block.0;
        let rel = slot_owns(crate::shm::abs2rel(abs)?);
        std::mem::forget(block);
        let item = block_item(rel, len, elems, oversize, level);
        if let Err(e) = p.push(item) {
            free_uncounted(abs);
            return Err(e);
        }
        Ok(())
    })
}

// SLOT-35
pub(super) struct Batch {
    pub(super) level: u8,
    pub(super) unpinned_channel: bool,
    pub(super) queue: Option<&'static crate::custody::CustodyQueue>,
    pub(super) start_count: u64,
    pub(super) start_data_used: u64,
    pub(super) placed: u64,
    pub(super) handed: u64,
    pub(super) pending: Option<Pending>,
    pub(super) nowait: bool,
    pub(super) blocked: bool,
    pub(super) wait_depth: Option<u32>,
}

// SLOT-36
#[derive(Default)]
pub(super) struct Pending {
    pub(super) blocks: Vec<Private>,
    pub(super) first: Option<FirstSealed>,
}

// SLOT-36
pub(super) struct Private {
    pub(super) item: crate::custody::Item,
    pub(super) ours: u64,
}

// SLOT-36
pub(super) struct FirstSealed {
    pub(super) start_count: u64,
    pub(super) start_data_used: u64,
}

#[cfg(test)]
thread_local! {
    pub(crate) static FAIL_PLACE_AT: std::cell::Cell<Option<u64>> = const { std::cell::Cell::new(None) };
    pub(crate) static FAIL_HAND_ON_AT: std::cell::Cell<Option<u64>> = const { std::cell::Cell::new(None) };
    pub(crate) static FAIL_COMMIT_PUSH_AT: std::cell::Cell<Option<usize>> = const { std::cell::Cell::new(None) };
    pub(crate) static FORCE_NO_ROOM: std::cell::Cell<Option<bool>> = const { std::cell::Cell::new(None) };
    pub(crate) static PROBE_SLOT: std::cell::Cell<Option<usize>> = const { std::cell::Cell::new(None) };
    pub(crate) static EXIT_BEFORE_INSTALL: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

#[cfg(test)]
pub(super) const EXIT_BEFORE_INSTALL_STATUS: i32 = 39;

impl Batch {
    pub(super) fn begin(slot: &RegistrySlot, level: u8) -> Result<Self, MorlocError> {
        let unpinned_channel = slot.kind.get() == MLC_KIND_CHANNEL
            && slot.element_count.get() == 0
            && slot.write_buffer_index_count.get() == 0;
        let queue = match slot.kind.get() {
            MLC_KIND_OSTREAM => Some(slot_queue(slot)?),
            _ => None,
        };
        let checked = if let Some(q) = queue {
            q.check_level(&slot.compression_level, level)
        } else if !unpinned_channel && slot.compression_level.get() != level {
            Err(slot.compression_level.get())
        } else {
            Ok(())
        };
        checked.map_err(|was| level_mismatch(was, level))?;
        Ok(Batch {
            level,
            unpinned_channel,
            queue,
            start_count: slot.write_buffer_index_count.get(),
            start_data_used: slot.write_buffer_data_used.get(),
            placed: 0,
            handed: 0,
            pending: None,
            nowait: false,
            blocked: false,
            wait_depth: None,
        })
    }

    // SLOT-35
    pub(super) fn pin(&self, slot: &RegistrySlot) {
        match self.queue {
            Some(q) => {
                if let Err(was) = q.pin_level(&slot.compression_level, self.level) {
                    panic!("{}", level_mismatch(was, self.level));
                }
            }
            None if self.unpinned_channel => slot.compression_level.set(self.level),
            None => {}
        }
    }

    // SLOT-35: once any of its elements is handed on, a batch cannot be undone.
    pub(super) fn past_undo(&self) -> bool {
        self.handed > 0
    }

    // SLOT-35: `ours` is how many of this batch's elements the push holds.
    pub(super) fn hand_on(&mut self, slot: &RegistrySlot, ours: u64, push: impl FnOnce() -> Result<(), MorlocError>) -> Result<(), MorlocError> {
        #[cfg(test)]
        if FAIL_HAND_ON_AT.with(|f| f.get()).is_some_and(|at| self.placed >= at) {
            return Err(MorlocError::Other(format!("@write: handing on before element {} failed", self.placed)));
        }
        let clamped = self.queue.and_then(|q| q.clamp_before_pin(self.level));
        if let Err(e) = push() {
            if let (Some(q), Some(was)) = (self.queue, clamped) {
                q.unclamp(was);
            }
            return Err(e);
        }
        self.handed += ours;
        self.pin(slot);
        Ok(())
    }

    // SLOT-35
    pub(super) fn seal(&mut self, g: &SlotGuard, local: &mut ProcessLocalSlot) -> Result<(), MorlocError> {
        let slot = g.slot();
        let count = slot.write_buffer_index_count.get();
        if count == 0 {
            return Ok(());
        }
        // SLOT-37
        #[cfg(test)]
        let forced = || FORCE_NO_ROOM.with(|f| f.get().is_some() && f.replace(f.get().map(|b| !b)) == Some(true));
        #[cfg(not(test))]
        let forced = || false;
        if self.nowait && (forced() || self.queue.is_some_and(|q| q.lacks_room())) {
            self.blocked = true;
            return Err(would_block());
        }
        let ours = count.saturating_sub(self.start_count);
        // SLOT-36: a buffer holding none of the batch's elements is handed on.
        if self.pending.is_some() && ours > 0 {
            return self.seal_pending(g, ours);
        }
        let level = self.level;
        if self.nowait {
            let would = std::cell::Cell::new(None);
            let handed = self.hand_on(slot, ours, || queue_buffer_nowait(g, level, &would));
            if let Some(depth) = would.get() {
                self.blocked = true;
                self.wait_depth = Some(depth);
            }
            handed?;
        } else {
            self.hand_on(slot, ours, || flush_write_buffer_at(g, local, level))?;
        }
        self.start_count = 0;
        self.start_data_used = 0;
        Ok(())
    }

    #[inline(always)]
    pub(super) fn placing(&mut self, k: u64) -> Result<(), MorlocError> {
        #[cfg(test)]
        if let Some(at) = FAIL_PLACE_AT.with(|f| f.get()) {
            if (self.placed..self.placed + k).contains(&at) {
                return Err(MorlocError::Other(format!("@write: element {at} failed to place")));
            }
        }
        self.placed += k;
        Ok(())
    }

    pub(super) fn roll_back(&self, slot: &RegistrySlot) {
        slot.write_buffer_index_count.set(self.start_count);
        slot.write_buffer_data_used.set(self.start_data_used);
    }

    // SLOT-36
    pub(super) fn output_queue(&self) -> &'static crate::custody::CustodyQueue {
        self.queue.expect("an in-place batch is on an output stream")
    }

    // SLOT-36, SLOT-20
    pub(super) fn seal_pending(&mut self, g: &SlotGuard, ours: u64) -> Result<(), MorlocError> {
        let slot = g.slot();
        let q = self.output_queue();
        // SLOT-37
        if !self.nowait {
            q.wait_room()?;
        }
        let fresh = fresh_buffer(slot, &g.custody()?)?;
        let item = sealed_item(slot, self.level);
        let Some(p) = self.pending.as_mut() else { unreachable!("seal_pending runs in place") };
        if p.first.is_none() {
            p.first = Some(FirstSealed { start_count: self.start_count, start_data_used: self.start_data_used });
        }
        p.blocks.push(Private { item, ours });
        install_buffer(g, fresh);
        self.start_count = 0;
        self.start_data_used = 0;
        Ok(())
    }

    // SLOT-36
    pub(super) fn hold_oversize(&mut self, len: usize) -> Result<AbsPtr, MorlocError> {
        let abs = crate::shm::shmalloc(len)?;
        let block = slot_owns(crate::shm::abs2rel(abs).inspect_err(|_| drop(Unqueued(abs)))?);
        // SAFETY: SLOT-20: the block holds `len >= 16` bytes, zero (SHM-6).
        unsafe { oversize_header(abs) };
        let item = block_item(block, len, 1, true, self.level);
        match self.pending.as_mut() {
            Some(p) => p.blocks.push(Private { item, ours: 1 }),
            None => unreachable!("hold_oversize runs in place"),
        }
        Ok(abs)
    }

    // SLOT-36
    pub(super) fn commit_pending(&mut self, g: &SlotGuard) -> Result<(), MorlocError> {
        let slot = g.slot();
        let producer = g.custody().inspect_err(|_| self.abort_pending(g))?;
        let cap = write_buffer_capacity(slot).inspect_err(|_| self.abort_pending(g))?;
        let p = self.pending.take().unwrap_or_default();
        for (k, b) in p.blocks.iter().enumerate() {
            let item = b.item;
            #[cfg(test)]
            let refused = FAIL_COMMIT_PUSH_AT.with(|f| f.get()) == Some(k);
            #[cfg(not(test))]
            let refused = false;
            let pushed = self.hand_on(slot, b.ours, || {
                if refused {
                    return Err(MorlocError::Other(format!("@write: pushing block {k} of a commit failed")));
                }
                // SLOT-32: a block larger than a sub-packet waits for an empty queue.
                producer.queue().wait_room_for(if item.len as usize > cap { Some(1) } else { None })?;
                producer.push(item).map(|_| ())
            });
            if let Err(e) = pushed {
                if k == 0 {
                    self.pending = Some(p);
                    self.abort_pending(g);
                    return Err(e);
                }
                for b in &p.blocks[k..] {
                    free_rel(b.item.block);
                }
                free_rel(slot.write_buffer.get());
                g.set_block(Block::WriteBuffer, shm_types_crate::RELNULL);
                forget_write_room();
                slot.element_count.set(slot.element_count.get() + self.handed);
                fail_stream(g, &format!("a @write batch failed after part of it was queued: {e}"));
                return Err(e);
            }
        }
        self.pin(slot);
        Ok(())
    }

    // SLOT-36
    pub(super) fn abort_pending(&mut self, g: &SlotGuard) {
        let slot = g.slot();
        let p = self.pending.take().unwrap_or_default();
        let sealed = p.blocks.iter().find(|b| b.item.kind == crate::custody::ENTRY_BUFFER).map(|b| b.item);
        match (p.first, sealed) {
            (Some(first), Some(item)) => {
                free_rel(slot.write_buffer.get());
                for b in p.blocks.iter().filter(|b| b.item.block != item.block) {
                    free_rel(b.item.block);
                }
                g.set_block(Block::WriteBuffer, item.block);
                slot.write_buffer_index_cap.set(item.index_cap);
                slot.write_buffer_index_count.set(first.start_count);
                slot.write_buffer_data_used.set(first.start_data_used);
            }
            _ => {
                for b in &p.blocks {
                    free_rel(b.item.block);
                }
                self.roll_back(slot);
            }
        }
        forget_write_room();
    }
}

// SHM-8
pub(super) fn free_rel(rel: RelPtr) {
    if rel != shm_types_crate::RELNULL {
        if let Ok(abs) = crate::shm::rel2abs(rel) {
            free_uncounted(abs);
        }
    }
}

// SLOT-35: a batch that cannot be undone fails its stream, which then
// takes no more writes; what is left of it is never handed on.
pub(super) fn fail_stream(g: &SlotGuard, msg: &str) {
    let slot = g.slot();
    if slot.kind.get() == MLC_KIND_OSTREAM {
        slot_queue(slot)
            .unwrap_or_else(|e| panic!("a written stream has no custody queue: {e}"))
            .fail(crate::custody::FAILED_IO, msg);
    } else if let Err(e) = channel_fail_locked(g, msg) {
        panic!("a written channel has no channel block: {e}");
    }
    slot.write_buffer_index_count.set(0);
    slot.write_buffer_data_used.set(0);
}

/// SLOT-35: a sink whose put raised fails its output stream or channel; the
/// buffer stays the slot's, freed with it.
pub fn fail_written(handle: i64, msg: &str) {
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let Some(slot) = slot_ref(slot_idx) else { return };
    let Ok(g) = lock_for_write(slot, gen_claim, "") else { return };
    match g.slot().kind.get() {
        MLC_KIND_OSTREAM => {
            if let Ok(q) = slot_queue(g.slot()) {
                q.fail(crate::custody::FAILED_IO, msg);
            }
        }
        MLC_KIND_CHANNEL => {
            let _ = channel_fail_locked(&g, msg);
        }
        _ => {}
    }
}

// SLOT-35: a closing channel whose buffered batches cannot be handed on fails.
pub(super) fn flush_channel_or_fail(g: &SlotGuard, local: &mut ProcessLocalSlot) -> Result<(), MorlocError> {
    let slot = g.slot();
    let dropped = slot.write_buffer_index_count.get();
    flush_write_buffer(g, local).inspect_err(|e| {
        fail_stream(g, &format!("the stream's buffered batches could not be handed on: {e}"));
        slot.element_count.set(slot.element_count.get().saturating_sub(dropped));
    })
}

pub(super) fn level_mismatch(was: u8, level: u8) -> MorlocError {
    MorlocError::Other(format!(
        "@write level mismatch: stream was opened/written at level {} \
         but this call passed {}. All sub-packets must share a level.",
        was, level,
    ))
}

/// Hand the buffered elements on: an `OStream`'s to its custodian, a
/// channel's compacted onto its queue. Caller MUST hold the slot lock.
pub(super) fn flush_write_buffer(g: &SlotGuard, local: &mut ProcessLocalSlot) -> Result<(), MorlocError> {
    flush_write_buffer_at(g, local, g.slot().compression_level.get())
}

pub(super) fn flush_write_buffer_at(
    g: &SlotGuard,
    local: &mut ProcessLocalSlot,
    level: u8,
) -> Result<(), MorlocError> {
    let slot = g.slot();
    if slot.kind.get() != MLC_KIND_CHANNEL {
        return queue_buffer_then(g, true, level);
    }
    let n = slot.write_buffer_index_count.get();
    if n == 0 {
        return Ok(());
    }
    let buf_abs = crate::shm::rel2abs(slot.write_buffer.get())?;
    let elem = &local.elem_schema;
    let w = elem.width;
    let cap = slot.write_buffer_index_cap.get() as usize;
    let data_used = slot.write_buffer_data_used.get() as usize;
    let records = n as usize * w;
    let packed = BufLayout::new(w, n as usize);
    let len = packed.data_at(data_used);
    let landing = voidstar::Landing::new(len)?;
    let dst = landing.as_mut_ptr();
    // SAFETY: SLOT-20: the buffer holds `n` records at HDR and `data_used`
    // bytes at its data region; the landing holds `len` bytes.
    unsafe {
        std::ptr::write_unaligned(dst as *mut shm_types_crate::Array, shm_types_crate::Array { size: n as usize, data: HDR as RelPtr });
        std::ptr::copy_nonoverlapping(buf_abs.add(HDR), dst.add(HDR), records);
        if data_used > 0 {
            std::ptr::copy_nonoverlapping(buf_abs.add(BufLayout::new(w, cap).data_start()), dst.add(packed.data_start()), data_used);
        }
        crate::write_behind::shift_records(dst, n as usize, (cap - n as usize) * w, data_used, elem)?;
    }
    debug_assert_portable(unsafe { std::slice::from_raw_parts(dst as *const u8, len) }, &local.value_schema)?;
    let arr = landing.relocate(&array_schema(elem), 0, crate::origin::Origin::Program)?;
    channel_push(g, arr)?;
    slot.write_buffer_index_count.set(0);
    slot.write_buffer_data_used.set(0);
    Ok(())
}

// SLOT-20: the size a sub-packet is cut at, fixed when the stream opened.
pub(crate) fn write_buffer_capacity(slot: &RegistrySlot) -> Result<usize, MorlocError> {
    match slot.write_buffer_limit.get() as usize {
        0 => Err(MorlocError::Other("stream has no write buffer size".into())),
        limit => Ok(limit),
    }
}

pub(super) fn write_buffer_block_size(slot: &RegistrySlot) -> Result<usize, MorlocError> {
    let block = crate::shm::rel2abs(slot.write_buffer.get())?;
    unsafe { crate::shm::shm_block_size(block) }
        .ok_or_else(|| MorlocError::Other("stream write buffer is not an SHM block".into()))
}

/// The block a stream's first write buffer takes: small, since most
/// streams write little and a block's whole extent is scrubbed when freed.
pub(super) fn first_write_buffer(limit: usize) -> usize {
    const FIRST: usize = 64 << 10;
    limit.min(FIRST)
}

thread_local! {
    // SLOT-20: the write buffer and its block size as this thread last saw
    // them under the slot lock; cleared when a batch starts and whenever the
    // buffer is replaced, since a freed block's pointer can name a smaller
    // block later.
    static WRITE_ROOM: std::cell::Cell<(RelPtr, usize)> = const { std::cell::Cell::new((shm_types_crate::RELNULL, 0)) };
}

pub(super) fn forget_write_room() {
    WRITE_ROOM.with(|r| r.set((shm_types_crate::RELNULL, 0)));
}

// SLOT-20: grow the write buffer's block to hold `need` bytes, at least
// doubling and never past the limit, carrying over what it holds; offsets
// inside the buffer are relative to it. Caller holds the slot lock.
pub(super) fn ensure_write_room(g: &SlotGuard, need: usize) -> Result<(), MorlocError> {
    let slot = g.slot();
    let rel = slot.write_buffer.get();
    let (seen, size) = WRITE_ROOM.with(|r| r.get());
    if rel == seen && rel != shm_types_crate::RELNULL && need <= size {
        return Ok(());
    }
    let have = write_buffer_block_size(slot)?;
    if need <= have {
        WRITE_ROOM.with(|r| r.set((rel, have)));
        return Ok(());
    }
    let limit = write_buffer_capacity(slot)?.max(need);
    let size = need.max(have.saturating_mul(2)).min(limit);
    let old = crate::shm::rel2abs(slot.write_buffer.get())?;
    let fresh = crate::shm::shmalloc(size)?;
    // SAFETY: SLOT-20: the old block's bytes up to `have` are the buffer's,
    // and the fresh block holds `size > have` bytes.
    unsafe { std::ptr::copy_nonoverlapping(old, fresh, have) };
    let fresh_rel = slot_owns(crate::shm::abs2rel(fresh)?);
    g.set_block(Block::WriteBuffer, fresh_rel);
    WRITE_ROOM.with(|r| r.set((fresh_rel, size)));
    free_uncounted(old);
    Ok(())
}

/// The index capacity a write buffer starts at: the default, clamped to what
/// a buffer of `buf_size` can hold at `w` bytes an element. Capacity then
/// doubles while the buffer has room.
pub(super) fn initial_index_cap(buf_size: usize, w: usize) -> u64 {
    let max_index_cap = max_records(buf_size, w);
    (WRITE_BUFFER_INDEX_INITIAL_CAP as usize).min(max_index_cap).max(1) as u64
}

// SLOT-20
pub(super) fn full_index_cap(buf_size: usize, w: usize) -> u64 {
    let max_cap = max_records(buf_size, w) as u64;
    let cap = initial_index_cap(buf_size, w);
    match max_cap / cap {
        0 => cap,
        ratio => cap << ratio.ilog2(),
    }
}

/// Append `n` elements of a fixed-width type, laid out contiguously at
/// `src`, to the write buffer: one memcpy per buffer-full, flushing a
/// sub-packet whenever the buffer's record region fills. A fixed-width
/// element holds no pointer and its padding is zero, so its bytes are
/// already its flattened form and no per-element walk is needed.
pub(super) fn append_flat_run(
    g: &SlotGuard,
    local: &mut ProcessLocalSlot,
    batch: &mut Batch,
    src: AbsPtr,
    n: usize,
    buf_size: usize,
) -> Result<(), MorlocError> {
    let slot = g.slot();
    let w = local.elem_schema.width;
    let mut done = 0usize;
    while done < n {
        let (at, k) = place_flat(g, local, batch, n - done, buf_size)?;
        let buf_abs = crate::shm::rel2abs(slot.write_buffer.get())?;
        // SAFETY: SLOT-20: the block holds `at + k * w` bytes and `src`
        // holds `n` elements.
        unsafe {
            std::ptr::copy_nonoverlapping(src.add(done * w), buf_abs.add(at), k * w);
        }
        done += k;
    }
    Ok(())
}

// SLOT-20
pub(super) fn place_flat(
    g: &SlotGuard,
    local: &mut ProcessLocalSlot,
    batch: &mut Batch,
    want: usize,
    buf_size: usize,
) -> Result<(usize, usize), MorlocError> {
    let slot = g.slot();
    let w = local.elem_schema.width;
    let cap = full_index_cap(buf_size, w);
    debug_assert_eq!(slot.write_buffer_data_used.get(), 0, "fixed-width elements have no variable bytes");
    let mut count = slot.write_buffer_index_count.get();
    if count >= cap {
        batch.seal(g, local)?;
        count = slot.write_buffer_index_count.get();
    }
    let k = (cap - count).min(want as u64) as usize;
    batch.placing(k as u64)?;
    let at = record_at(w, count as usize);
    // SLOT-20: the index capacity never depends on the block's size.
    let mut index_cap = match slot.write_buffer_index_cap.get() {
        0 => initial_index_cap(buf_size, w),
        c => c,
    };
    while index_cap < count + k as u64 {
        index_cap *= 2;
    }
    ensure_write_room(g, at + k * w)?;
    slot.write_buffer_index_cap.set(index_cap.min(cap).max(count + k as u64));
    slot.write_buffer_index_count.set(count + k as u64);
    Ok((at, k))
}

// SLOT-20
pub(super) enum Placement {
    Buffer { slot_at: usize, data_at: usize, raw: usize, var: usize },
    Oversize { len: usize },
}

// SLOT-20: place one element whose flat form is `flat_len` bytes.
pub(super) fn place_one(
    g: &SlotGuard,
    local: &mut ProcessLocalSlot,
    batch: &mut Batch,
    flat_len: usize,
    buf_size: usize,
) -> Result<Placement, MorlocError> {
    let slot = g.slot();
    let w = local.elem_schema.width;
    batch.placing(1)?;
    let too_big = || MorlocError::Other("@write: an element's size overflows".into());
    let raw_variable_size = flat_len
        .checked_sub(w)
        .ok_or_else(|| MorlocError::Other(format!("@write: an element of {flat_len} bytes is smaller than its slot of {w}")))?;
    let variable_size = raw_variable_size.checked_add(7).ok_or_else(too_big)? & !7;

    if slot.write_buffer_index_cap.get() == 0 {
        slot.write_buffer_index_cap.set(initial_index_cap(buf_size, w));
    }

    // SLOT-20: an element an empty buffer with a one-slot index cannot hold.
    let min_required = record_at(w, 1).checked_add(variable_size).ok_or_else(too_big)?;
    if min_required > buf_size {
        batch.seal(g, local)?;
        let len = HDR.checked_add(flat_len).ok_or_else(too_big)?;
        return Ok(Placement::Oversize { len });
    }

    loop {
        let need_index_grow =
            slot.write_buffer_index_count.get() + 1 > slot.write_buffer_index_cap.get();
        let candidate_cap = if need_index_grow {
            slot.write_buffer_index_cap.get().saturating_mul(2)
        } else {
            slot.write_buffer_index_cap.get()
        };
        let required = BufLayout::new(w, candidate_cap as usize).data_start()
            .checked_add(slot.write_buffer_data_used.get() as usize)
            .and_then(|r| r.checked_add(variable_size))
            .ok_or_else(too_big)?;
        if required <= buf_size {
            ensure_write_room(g, required)?;
            if need_index_grow {
                grow_index_capacity(slot, local, candidate_cap)?;
            }
            break;
        }
        // Doesn't fit. On an empty buffer the element fits once the index
        // stops claiming the room its variable bytes need: a flush keeps the
        // capacity the previous sub-packet grew to, which a run of elements
        // with no variable bytes can grow to fill the whole buffer. With
        // nothing buffered, shrinking it moves nothing, and the oversize
        // check above guarantees one slot fits.
        if slot.write_buffer_index_count.get() == 0 {
            let fit = max_records(buf_size - variable_size, w).max(1) as u64;
            slot.write_buffer_index_cap.set(fit.min(slot.write_buffer_index_cap.get()));
            continue;
        }
        batch.seal(g, local)?;
    }

    let layout = BufLayout::new(w, slot.write_buffer_index_cap.get() as usize);
    let slot_at = layout.slot(slot.write_buffer_index_count.get() as usize);
    let data_at = layout.data_at(slot.write_buffer_data_used.get() as usize);
    slot.write_buffer_index_count.set(slot.write_buffer_index_count.get() + 1);
    slot.write_buffer_data_used.set(slot.write_buffer_data_used.get() + variable_size as u64);
    Ok(Placement::Buffer { slot_at, data_at, raw: raw_variable_size, var: variable_size })
}

// SLOT-20: an oversize sub-packet holds one element, its slot at HDR.
// SAFETY: SLOT-20: `base` addresses at least HDR writable bytes.
pub(super) unsafe fn oversize_header(base: *mut u8) {
    std::ptr::write_unaligned(base as *mut shm_types_crate::Array, shm_types_crate::Array { size: 1, data: HDR as RelPtr });
}

// SLOT-20: one element from `elem_src`, into the write buffer or a
// sub-packet of its own.
pub(super) fn append_one_element(
    g: &SlotGuard,
    local: &mut ProcessLocalSlot,
    batch: &mut Batch,
    elem_src: AbsPtr,
    buf_size: usize,
    elem: &Schema,
    res: &crate::recur::Resolver<'_>,
) -> Result<(), MorlocError> {
    let slot = g.slot();
    let w = elem.width;
    let inline_int = elem.serial_type == SerialType::Int
        // SAFETY: SLOT-20: an Int's slot starts with its limb count.
        && unsafe { morloc_runtime_types::slots::int_limbs(elem_src) } <= 1;
    let table = elem.serial_type == SerialType::Table;
    let flat_len = if inline_int {
        w
    } else {
        crate::ffi::calc_voidstar_size_portable_with(elem_src, elem, res)?
    };
    let (slot_at, data_at, raw_variable_size, var) = match place_one(g, local, batch, flat_len, buf_size)? {
        Placement::Buffer { slot_at, data_at, raw, var } => (slot_at, data_at, raw, var),
        Placement::Oversize { len: oversize_len } => {
            let fill = |base: *mut u8| unsafe {
                oversize_header(base);
                if table || inline_int {
                    std::ptr::copy_nonoverlapping(elem_src as *const u8, base.add(HDR), flat_len);
                    crate::voidstar::shift_buffer_relptrs(base, oversize_len, HDR, elem, HDR as isize)
                } else {
                    crate::voidstar::flatten_portable_in_place(base, HDR, record_at(w, 1), flat_len, elem_src, elem, res)
                }
            };
            if slot.kind.get() != MLC_KIND_CHANNEL {
                return queue_filled_block(g, local, batch, oversize_len, 1, true, fill);
            }
            let landing = voidstar::Landing::new(oversize_len)?;
            fill(landing.as_mut_ptr())?;
            let arr = landing.relocate(&array_schema(&local.elem_schema), 0, crate::origin::Origin::Program)?;
            let arr = Unqueued(arr);
            return batch.hand_on(slot, 1, move || {
                let abs = arr.0;
                std::mem::forget(arr);
                channel_push(g, abs)
            });
        }
    };

    let buf_abs = crate::shm::rel2abs(slot.write_buffer.get())?;
    if table || inline_int {
        // SAFETY: SLOT-20: room for the slot and `var` bytes.
        unsafe {
            let src = elem_src as *const u8;
            std::ptr::copy_nonoverlapping(src, buf_abs.add(slot_at), w);
            std::ptr::copy_nonoverlapping(src.add(w), buf_abs.add(data_at), raw_variable_size);
            std::ptr::write_bytes(buf_abs.add(data_at + raw_variable_size), 0, var - raw_variable_size);
        }
        let shift: isize = (data_at as isize) - (w as isize);
        if table && shift != 0 {
            unsafe {
                crate::voidstar::shift_element_relptrs(
                    buf_abs, data_at + raw_variable_size, slot_at,
                    elem, shift, res, None,
                )?;
            }
        }
    } else {
        // SAFETY: SLOT-20: room for the slot and `var` bytes.
        unsafe {
            crate::voidstar::flatten_portable_in_place(
                buf_abs, slot_at, data_at, w + var, elem_src, elem, res,
            )?;
        }
    }
    Ok(())
}

/// `@write level value handle` on an OStream slot. Appends each
/// element of the incoming `[a]` to the slot's SHM write buffer;
/// flushes a sub-packet when the buffer fills. Oversize single
/// elements (>buffer-size) get their own sub-packet.
///
/// Element atomicity is preserved: a single element is never split
/// across sub-packets. Multi-element overflow (a list that partly
/// fits and partly doesn't) is handled per-element -- elements that
/// fit are appended, then the buffer flushes, then the remaining
/// elements continue accumulating in the fresh buffer.
pub fn write_subpacket(
    handle: i64,
    level: crate::compression::CompressionLevel,
    payload_voidstar: AbsPtr,
) -> Result<(), MorlocError> {
    if payload_voidstar.is_null() {
        return Err(MorlocError::Other("@write: null payload".into()));
    }
    let level = level.raw();

    if channel_slot(handle)?.is_some() {
        channel_wait_room(handle)?;
    }
    let (gen_claim, _) = unpack_handle(handle);
    with_process_local_slot(handle, |local, slot| {
        if slot.kind.get() != MLC_KIND_OSTREAM && slot.kind.get() != MLC_KIND_CHANNEL {
            return Err(MorlocError::Other(format!(
                "@write on non-OStream handle (kind = {})",
                handle_kind_name(slot.kind.get()),
            )));
        }

        let arr = unsafe { &*(payload_voidstar as *const shm_types_crate::Array) };
        let n_elements = arr.size as u64;
        let elem_data_base = if n_elements == 0 {
            std::ptr::null_mut()
        } else {
            crate::shm::rel2abs(arr.data)?
        };

        let guard = lock_for_write(slot, gen_claim, "the stream was closed, or its reader stopped")?;

        // SLOT-35
        let _paths = if crate::handle_scan::holds_stream_fields(&local.elem_schema) {
            Some(crate::handle_scan::resolve_batch_paths(payload_voidstar, &local.value_schema)?)
        } else {
            None
        };

        let level = written_level(slot.is_stdio.get() != 0, slot.stdio_kind.get(), level);
        let mut batch = Batch::begin(slot, level)?;
        forget_write_room();
        match write_batch(&guard, local, &mut batch, payload_voidstar, n_elements, elem_data_base) {
            Ok(()) => {
                batch.pin(slot);
                // SLOT-35: the batch's elements are counted once it is whole.
                slot.element_count.set(slot.element_count.get() + n_elements);
                Ok(())
            }
            Err(e) if !batch.past_undo() => {
                batch.roll_back(slot);
                Err(e)
            }
            Err(e) => {
                // SLOT-35: what was handed on is counted, though the batch failed.
                slot.element_count.set(slot.element_count.get() + batch.handed);
                fail_stream(&guard, &format!("a @write batch failed after part of it was handed on: {e}"));
                Err(e)
            }
        }
    })
}

// SLOT-20, SLOT-35
pub(super) fn write_batch(
    g: &SlotGuard,
    local: &mut ProcessLocalSlot,
    batch: &mut Batch,
    payload_voidstar: AbsPtr,
    n_elements: u64,
    elem_data_base: AbsPtr,
) -> Result<(), MorlocError> {
    let slot = g.slot();
    let w = local.elem_schema.width;
    if slot.staged.get() != 0 {
        batch.seal(g, local)?;
        let schema = &local.value_schema;
        let res = crate::recur::Resolver::new(schema);
        let total = crate::ffi::calc_voidstar_size_portable_with(payload_voidstar, schema, &res)?;
        let table = schema.serial_type == SerialType::Table;
        batch.placing(n_elements)?;
        return queue_filled_block(g, local, batch, total, n_elements, false, |base| unsafe {
            if table {
                std::ptr::copy_nonoverlapping(payload_voidstar as *const u8, base, total);
                Ok(())
            } else {
                crate::voidstar::flatten_portable_in_place(base, 0, schema.width, total, payload_voidstar, schema, &res)
            }
        });
    }
    let buf_size = write_buffer_capacity(slot)?;
    if flat_route(&local.elem_schema, buf_size, false, 0) {
        return append_flat_run(g, local, batch, elem_data_base, n_elements as usize, buf_size);
    }
    let elem = local.elem_schema.clone();
    let res = crate::recur::Resolver::new(&elem);
    // SAFETY: SLOT-20: element `i` of the batch starts with its limb count.
    let inline_int = |i: u64| elem.serial_type == SerialType::Int
        && unsafe { morloc_runtime_types::slots::int_limbs(elem_data_base.add(i as usize * w)) } <= 1;
    let mut i = 0u64;
    while i < n_elements {
        if flat_route(&elem, buf_size, inline_int(i), slot.write_buffer_data_used.get()) {
            let mut j = i + 1;
            while j < n_elements && inline_int(j) {
                j += 1;
            }
            // SAFETY: SLOT-20: elements i..j lie within the batch.
            let run = unsafe { elem_data_base.add(i as usize * w) };
            append_flat_run(g, local, batch, run, (j - i) as usize, buf_size)?;
            i = j;
            continue;
        }
        // SAFETY: SLOT-20: element `i` lies within the batch.
        let elem_src = unsafe { elem_data_base.add((i as usize) * w) };
        append_one_element(g, local, batch, elem_src, buf_size, &elem, &res)?;
        i += 1;
    }
    Ok(())
}

/// `@flush handle`: hand the buffered elements on now, without closing the
/// stream. On an `OStream` it returns once they are in the file (SLOT-15).
pub fn shared_flush_buffer(handle: i64) -> Result<(), MorlocError> {
    let (gen_claim, _) = unpack_handle(handle);
    let waiting = with_process_local_slot(handle, |local, slot| {
        if slot.kind.get() != MLC_KIND_OSTREAM && slot.kind.get() != MLC_KIND_CHANNEL {
            return Err(MorlocError::Other(format!(
                "@flush on non-OStream handle (kind = {})",
                handle_kind_name(slot.kind.get()),
            )));
        }
        let guard = lock_for_write(slot, gen_claim, "the stream was closed, or its reader stopped")?;
        flush_write_buffer(&guard, local)?;
        if slot.kind.get() != MLC_KIND_OSTREAM {
            return Ok(None);
        }
        let p = guard.custody()?;
        let q = p.queue();
        let seq = p.push(crate::custody::Item::marker(crate::custody::ENTRY_FLUSH, 0))?;
        Ok(Some((q, seq, q.epoch())))
    })?;
    match waiting {
        Some((q, seq, epoch)) => q.wait_done(seq, epoch),
        None => Ok(()),
    }
}

pub fn read_write_buffer_bytes_env() -> usize {
    #[cfg(test)]
    {
        if let Some(n) = crate::test_support::WRITE_BUFFER_BYTES.get() {
            return (n as usize).max(4096);
        }
    }
    use morloc_runtime_types::env;
    env::WRITE_BUFFER_BYTES.get().unwrap_or_else(|e| env::exit_on(e)) as usize
}
