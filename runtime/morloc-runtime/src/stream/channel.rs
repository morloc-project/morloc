use super::*;
use crate::error::MorlocError;
use std::sync::atomic::AtomicU32;

const CHANNEL_RUNNING: u32 = 0;
const CHANNEL_DONE: u32 = 1;
const CHANNEL_FAILED: u32 = 2;

const RELNULL: RelPtr = morloc_runtime_types::shm_types::RELNULL;

#[repr(C)]
struct ChannelBlock {
    status: u32,
    delivered: u32,
    count: u64,
    head: RelPtr,
    tail: RelPtr,
    fail_msg: RelPtr,
    fail_len: u64,
    // SLOT-21
    seq: AtomicU32,
    // SLOT-21
    waiters: u32,
    // FMT-15: the failure is a failed conversion.
    unconverted: u32,
    reserved: u32,
}

#[repr(C)]
struct ChannelNode {
    next: RelPtr,
    arr: RelPtr,
}

// SLOT-39: a fresh, running channel block, not yet published in a slot.
pub(super) fn new_block() -> Result<AbsPtr, MorlocError> {
    let block_abs = crate::shm::shcalloc(1, std::mem::size_of::<ChannelBlock>())?;
    let b = block_abs as *mut ChannelBlock;
    // SAFETY: SHM-6: a zeroed block of the right size, reachable from nowhere yet.
    unsafe {
        (*b).status = CHANNEL_RUNNING;
        (*b).head = RELNULL;
        (*b).tail = RELNULL;
        (*b).fail_msg = RELNULL;
    }
    Ok(block_abs)
}

// SLOT-39: the channel block of a slot, reached only through a guard of it.
pub(super) struct Channel<'g> {
    b: *mut ChannelBlock,
    _guard: std::marker::PhantomData<&'g ()>,
}

pub(super) enum Taken {
    Batch(AbsPtr),
    End,
    Empty,
}

impl<'a> SlotGuard<'a> {
    // SLOT-39
    pub(super) fn channel(&self) -> Result<Channel<'_>, MorlocError> {
        let b = crate::shm::rel2abs(self.slot().subpacket_entries.get())? as *mut ChannelBlock;
        Ok(Channel { b, _guard: std::marker::PhantomData })
    }
}

impl Channel<'_> {
    pub(super) fn count(&self) -> u64 {
        // SAFETY: SLOT-39
        unsafe { (*self.b).count }
    }

    // SLOT-21: the caller has just changed the channel.
    fn changed(&self) {
        // SAFETY: SLOT-21: the block is the slot's, held under its lock.
        let (seq, waiters) = unsafe { (&(*self.b).seq, (*self.b).waiters) };
        seq.fetch_add(1, std::sync::atomic::Ordering::Release);
        if waiters > 0 {
            morloc_runtime_types::wait_word::wake_all(seq);
        }
    }

    // SLOT-21: register as a waiter and read the word; the caller waits after
    // releasing the lock and deregisters at its next look.
    pub(super) fn seen(&self) -> (&'static AtomicU32, u32) {
        // SAFETY: SLOT-21: shared memory stays mapped (DAEMON-1), so the word
        // stays readable after the block is freed; a wait on it then ends at
        // the slice and the slot's generation answers.
        let seq: &'static AtomicU32 = unsafe {
            (*self.b).waiters += 1;
            &(*self.b).seq
        };
        let seen = seq.load(std::sync::atomic::Ordering::Acquire);
        (seq, seen)
    }

    // SLOT-21: end a registration made under the lock earlier.
    pub(super) fn unwait(&self, registered: &mut bool) {
        if std::mem::take(registered) {
            // SAFETY: SLOT-21: the slot still holds the channel this side registered on.
            unsafe { (*self.b).waiters = (*self.b).waiters.saturating_sub(1) };
        }
    }

    // SLOT-35: a channel that is not running takes no writes; a failed one
    // says why.
    pub(super) fn refusal(&self, finished: &str) -> Option<MorlocError> {
        // SAFETY: SLOT-39
        match unsafe { (*self.b).status } {
            CHANNEL_RUNNING => None,
            _ => Some(self.failure().unwrap_or_else(|| MorlocError::Other(finished.into()))),
        }
    }

    pub(super) fn failure(&self) -> Option<MorlocError> {
        // SAFETY: SLOT-39
        (unsafe { (*self.b).status } == CHANNEL_FAILED).then(|| MorlocError::Other(self.fail_message()))
    }

    pub(super) fn delivered_failure(&self) -> Option<String> {
        // SAFETY: SLOT-39
        let delivered = unsafe { (*self.b).status == CHANNEL_FAILED && (*self.b).delivered != 0 };
        delivered.then(|| self.fail_message())
    }

    fn fail_message(&self) -> String {
        let text = self.fail_text();
        // SAFETY: SLOT-39
        if unsafe { (*self.b).unconverted } != 0 {
            // FMT-15: the reader's request ends as the producer's did.
            crate::ipc_ffi::morloc_note_conversion_failure(text.as_bytes());
        }
        text
    }

    fn fail_text(&self) -> String {
        // SAFETY: SLOT-39
        unsafe {
            if (*self.b).fail_msg == RELNULL {
                return "the stream's producer failed".into();
            }
            match crate::shm::rel2abs((*self.b).fail_msg) {
                Ok(p) => String::from_utf8_lossy(std::slice::from_raw_parts(p, (*self.b).fail_len as usize)).into_owned(),
                Err(_) => "the stream's producer failed".into(),
            }
        }
    }

    pub(super) fn push(&self, arr: AbsPtr) -> Result<(), MorlocError> {
        let b = self.b;
        let arr = Unqueued(arr);
        // FMT-15: a reader takes nothing written after a failed conversion.
        if let Some(text) = crate::ipc_ffi::conversion_failed() {
            let text = String::from_utf8_lossy(&text);
            self.fail(&text, true);
            return Err(MorlocError::Other(text.into_owned()));
        }
        let node = Unqueued(crate::shm::shmalloc(std::mem::size_of::<ChannelNode>())?);
        // SAFETY: SLOT-4
        let tail = match unsafe { (*b).tail } {
            RELNULL => None,
            t => Some(crate::shm::rel2abs(t)? as *mut ChannelNode),
        };
        let node_rel = crate::shm::abs2rel(node.0)?;
        let arr_rel = crate::shm::abs2rel(arr.0)?;
        let node_abs = node.0 as *mut ChannelNode;
        std::mem::forget(node);
        std::mem::forget(arr);
        // SAFETY: SLOT-4
        unsafe {
            (*node_abs).next = RELNULL;
            (*node_abs).arr = slot_owns(arr_rel);
            match tail {
                None => (*b).head = node_rel,
                Some(tail) => (*tail).next = node_rel,
            }
            (*b).tail = slot_owns(node_rel);
            (*b).count += 1;
        }
        self.changed();
        Ok(())
    }

    // SLOT-35: a failure handed to a reader is marked delivered.
    pub(super) fn take(&self) -> Result<Taken, MorlocError> {
        let b = self.b;
        // SAFETY: SLOT-39
        unsafe {
            if (*b).count > 0 {
                let node_abs = crate::shm::rel2abs((*b).head)?;
                let node = node_abs as *mut ChannelNode;
                let arr = crate::shm::rel2abs((*node).arr)?;
                (*b).head = (*node).next;
                if (*b).head == RELNULL {
                    (*b).tail = RELNULL;
                }
                (*b).count -= 1;
                self.changed();
                free_uncounted(node_abs);
                // SHM-8: the batch is this process's from here.
                crate::shm::take_on_reference();
                return Ok(Taken::Batch(arr));
            }
            match (*b).status {
                CHANNEL_DONE => Ok(Taken::End),
                CHANNEL_FAILED => {
                    (*b).delivered = 1;
                    Err(MorlocError::Other(self.fail_message()))
                }
                _ => Ok(Taken::Empty),
            }
        }
    }

    pub(super) fn finish(&self) {
        // SAFETY: SLOT-39
        unsafe {
            if (*self.b).status == CHANNEL_RUNNING {
                (*self.b).status = CHANNEL_DONE;
                self.changed();
            }
        }
    }

    pub(super) fn fail(&self, msg: &str, unconverted: bool) {
        let b = self.b;
        // SAFETY: SLOT-39
        unsafe {
            if (*b).status == CHANNEL_FAILED {
                (*b).unconverted |= u32::from(unconverted);
                return;
            }
            // FMT-15: a producer may close its channel and then report that a
            // conversion failed.
            if (*b).status == CHANNEL_DONE && !unconverted {
                return;
            }
            (*b).status = CHANNEL_FAILED;
            (*b).unconverted = u32::from(unconverted);
            if let Ok(rel) = shm_copy_bytes(msg.as_bytes()) {
                (*b).fail_msg = slot_owns(rel);
                (*b).fail_len = msg.len() as u64;
            }
        }
        self.changed();
    }

    // SLOT-39: the block itself is freed with the slot's other blocks.
    pub(super) fn free_queue(&self) {
        let b = self.b;
        // SLOT-21: waiters look again and find the slot released.
        self.changed();
        // SAFETY: SLOT-39
        unsafe {
            let mut node_rel = (*b).head;
            while node_rel != RELNULL {
                let Ok(node_abs) = crate::shm::rel2abs(node_rel) else { break };
                let node = node_abs as *mut ChannelNode;
                if let Ok(arr) = crate::shm::rel2abs((*node).arr) {
                    free_uncounted(arr);
                }
                node_rel = (*node).next;
                free_uncounted(node_abs);
            }
            (*b).head = RELNULL;
            (*b).tail = RELNULL;
            (*b).count = 0;
            if (*b).fail_msg != RELNULL {
                if let Ok(p) = crate::shm::rel2abs((*b).fail_msg) {
                    free_uncounted(p);
                }
                (*b).fail_msg = RELNULL;
            }
        }
    }
}

// -- Channels -------------------------------------------------------------
//
// A channel is a stream whose producer and readers run at the same time: a
// producer writes it as an OStream (`@write`, `@flush`, `@close`) and any
// pool reads it as an IStream (`@next`), with every batch passing through
// shared memory. Each flushed sub-packet is copied into one SHM block and
// relocated in place there ('payload_into_shm'), so a reader takes a ready
// array without a further copy. The queue is a linked list; a writer waits
// before a `@write` while the queue holds `channel_depth()` batches or more,
// so memory stays bounded by that depth plus the batch being written.
//
// The slot's `subpacket_entries` field (IFile/OStream bookkeeping, unused by
// a channel) holds the channel block. Every mutation of the block is made
// under the slot lock; waits happen outside it.

/// Why a channel cannot be named by a path: it exists only in this
/// program's shared memory, so it cannot be sent to a remote pool, stored
/// in a stream file, used as a cache key or returned as a result.
pub const CHANNEL_HAS_NO_PATH: &str =
    "a stream read from a @parse argument exists only while this command runs \
     and cannot leave it (sent to a remote pool, stored, cached or returned); \
     save it to a file first";

pub(super) fn channel_depth() -> u64 {
    static DEPTH: morloc_runtime_types::publish_once::PublishOnce<u64> = morloc_runtime_types::publish_once::PublishOnce::new();
    *DEPTH.get_or_init(|| {
        use morloc_runtime_types::env;
        env::CHANNEL_DEPTH.get().unwrap_or_else(|e| env::exit_on(e))
    })
}

/// How long a channel wait sleeps before it looks at the slot again.
pub(super) const CHANNEL_WAIT_SLICE: std::time::Duration = std::time::Duration::from_millis(100);

/// Looks, yielding between them, before a channel wait sleeps: a busy
/// channel changes within a few, and a sleep costs a wake.
pub(super) const CHANNEL_YIELDS: u32 = 64;

/// The slot a handle names, if it is still that channel.
pub(super) fn channel_slot(handle: i64) -> Result<Option<(&'static RegistrySlot, u64)>, MorlocError> {
    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "stream handle {:#x}: slot index {} out of range", handle, slot_idx,
    )))?;
    if !is_open_at(slot, gen_claim) {
        return Ok(None);
    }
    if slot.kind.get() != MLC_KIND_CHANNEL {
        return Ok(None);
    }
    Ok(Some((slot, gen_claim)))
}

// FMT-12
pub fn shared_open_channel(root: &Arc<SchemaRoot>) -> Result<i64, MorlocError> {
    reject_non_list_stream_schema(root.tree(), "channel open", "<channel>")?;

    let (slot_idx, _, guard) = allocate_slot_cas()?;
    let (new_gen, ()) = publish_new(&guard, |pending| {
        let schema_rel = pending.hold(shm_copy_bytes(root.text().as_bytes())?);
        let buf_bytes = read_write_buffer_bytes_env();
        let buf_abs = crate::shm::shmalloc(first_write_buffer(buf_bytes))?;
        let buf_rel = pending.hold(crate::shm::abs2rel(buf_abs)?);
        let block_abs = new_block()?;
        let block_rel = pending.hold(crate::shm::abs2rel(block_abs)?);
        Ok((SlotInit {
            kind: MLC_KIND_CHANNEL,
            schema: (pending.own(schema_rel), root.text().len() as u32),
            entries: (pending.own(block_rel), 0),
            buffer: (pending.own(buf_rel), buf_bytes as u64),
            ..Default::default()
        }, ()))
    })?;
    drop(guard);
    let handle = pack_handle(new_gen, slot_idx);
    install_process_local_slot(handle, channel_local(new_gen, root.clone()));
    Ok(handle)
}

/// A channel's process-local state: its schemas; no file.
pub(super) fn channel_local(generation: u64, root: Arc<SchemaRoot>) -> ProcessLocalSlot {
    let elem = root.tree().parameters[0].clone();
    ProcessLocalSlot::new(generation, root, elem, 0)
}

/// Before a `@write` to a channel: wait, outside the slot lock, until the
/// queue has room. A channel no longer running refuses the write -- its
/// readers are gone (the slot was released) or it was already finished --
/// which is what stops a producer nobody reads any more.
pub(super) fn channel_wait_room(handle: i64) -> Result<(), MorlocError> {
    let mut registered = false;
    let mut yields = 0u32;
    // NET-9: a worker waiting on another counts busy.
    let mut busy = None;
    loop {
        let Some((slot, gen_claim)) = channel_slot(handle)? else {
            return Err(MorlocError::Other("the reader of this stream has stopped".into()));
        };
        let word = {
            let g = SlotGuard::lock(slot)?;
            if !slot_generation_is(slot, gen_claim) {
                return Err(MorlocError::Other("the reader of this stream has stopped".into()));
            }
            let c = g.channel()?;
            c.unwait(&mut registered);
            if let Some(e) = c.refusal("this stream was already finished") {
                return Err(e);
            }
            if c.count() < channel_depth() {
                return Ok(());
            }
            if yields < CHANNEL_YIELDS {
                None
            } else {
                registered = true;
                Some(c.seen())
            }
        };
        match word {
            Some((seq, seen)) => {
                busy.get_or_insert_with(crate::fork_pool::busy);
                morloc_runtime_types::wait_word::wait(seq, seen, CHANNEL_WAIT_SLICE)
            }
            None => {
                yields += 1;
                std::thread::yield_now();
            }
        }
    }
}

pub(super) fn channel_push(g: &SlotGuard, arr: AbsPtr) -> Result<(), MorlocError> {
    g.channel()?.push(arr)
}

/// Take the next batch of a channel, waiting for the producer: `Some` array,
/// `None` at the end, or the producer's failure (which is then marked
/// delivered).
pub(super) fn channel_pop(handle: i64) -> Result<Option<AbsPtr>, MorlocError> {
    let mut registered = false;
    let mut yields = 0u32;
    // NET-9: a worker waiting on another counts busy.
    let mut busy = None;
    loop {
        let Some((slot, gen_claim)) = channel_slot(handle)? else {
            return Err(MorlocError::Other(format!(
                "stream handle {:#x}: the stream was closed", handle,
            )));
        };
        let word = {
            let g = SlotGuard::lock(slot)?;
            if !slot_generation_is(slot, gen_claim) {
                registered = false;
                continue;
            }
            let c = g.channel()?;
            c.unwait(&mut registered);
            match c.take()? {
                Taken::Batch(arr) => return Ok(Some(arr)),
                Taken::End => return Ok(None),
                Taken::Empty => {}
            }
            if yields < CHANNEL_YIELDS {
                None
            } else {
                registered = true;
                Some(c.seen())
            }
        };
        match word {
            Some((seq, seen)) => {
                busy.get_or_insert_with(crate::fork_pool::busy);
                morloc_runtime_types::wait_word::wait(seq, seen, CHANNEL_WAIT_SLICE)
            }
            None => {
                yields += 1;
                std::thread::yield_now();
            }
        }
    }
}

/// The producer finished: every batch it wrote has been queued. One that took
/// a failed conversion did not finish.
pub(super) fn channel_finish(g: &SlotGuard) -> Result<(), MorlocError> {
    match crate::ipc_ffi::conversion_failed() {
        Some(text) => g.channel()?.fail(&String::from_utf8_lossy(&text), true),
        None => g.channel()?.finish(),
    }
    Ok(())
}

/// The producer stopped without finishing: its readers see `msg` after the
/// batches already queued. No effect on a channel already finished or
/// released.
pub fn shared_channel_fail(handle: i64, msg: &str) -> Result<(), MorlocError> {
    fail_channel(handle, msg, false)
}

/// The same for a producer that ended in a failed conversion between
/// languages.
pub fn shared_channel_unconverted(handle: i64, msg: &str) -> Result<(), MorlocError> {
    fail_channel(handle, msg, true)
}

fn fail_channel(handle: i64, msg: &str, unconverted: bool) -> Result<(), MorlocError> {
    let Some((slot, gen_claim)) = channel_slot(handle)? else {
        return Ok(());
    };
    let g = SlotGuard::lock(slot)?;
    if !slot_generation_is(slot, gen_claim) {
        return Ok(());
    }
    g.channel()?.fail(msg, unconverted);
    Ok(())
}

pub(super) fn channel_fail_locked(g: &SlotGuard, msg: &str) -> Result<(), MorlocError> {
    g.channel()?.fail(msg, crate::ipc_ffi::conversion_failed().is_some());
    Ok(())
}

/// The producer's call returned. It closes the channel when it finishes, so
/// this only matters for one that returned without closing it: its readers
/// see the end after what it queued.
pub fn shared_channel_ended(handle: i64) -> Result<(), MorlocError> {
    let Some((slot, gen_claim)) = channel_slot(handle)? else {
        return Ok(());
    };
    let g = SlotGuard::lock(slot)?;
    if !slot_generation_is(slot, gen_claim) {
        return Ok(());
    }
    g.channel()?.finish();
    Ok(())
}

/// Settle a channel once its readers are done with it, releasing the slot.
/// A failure a reader was handed is returned as the error; a failure in
/// input nobody read, and a producer still running (its readers stopped
/// early), are not errors: the producer's next write is refused. Never
/// waits for the producer.
pub fn shared_settle_channel(handle: i64) -> Result<(), MorlocError> {
    let Some((slot, gen_claim)) = channel_slot(handle)? else {
        return Ok(());
    };
    let failure = {
        let guard = SlotGuard::lock_any(slot)?;
        if !slot_generation_is(slot, gen_claim) {
            return Ok(());
        }
        if slot.poisoned.get() != 0 {
            release_slot_locked(&guard);
            drop(guard);
            invalidate_process_local_slot(handle);
            return Err(died_inside());
        }
        let failure = guard.channel()?.delivered_failure();
        release_slot_locked(&guard);
        failure
    };
    invalidate_process_local_slot(handle);
    match failure {
        Some(msg) => Err(MorlocError::Other(msg)),
        None => Ok(()),
    }
}

// SLOT-39
pub(super) fn channel_free_queue(g: &SlotGuard) {
    if let Ok(c) = g.channel() {
        c.free_queue();
    }
}
