use super::*;

/// End the stream `(slot_idx, gen_claim)` names with a final footer of
/// `status` (or none, for `custody::STATUS_DISCARD`), and release its slot.
/// Waits, unlocked, for its custodian to write everything queued. A stream
/// another process is already ending is refused.
// SLOT-12, SLOT-14, SLOT-15
pub(crate) fn finish_stream(slot_idx: usize, gen_claim: u64, status: u32) -> Result<(), MorlocError> {
    close_stream(slot_idx, gen_claim, status, crate::custody::Closing::Wait)
}

// SLOT-19: a detached close leaves the slot to the writer.
pub(super) fn close_stream(slot_idx: usize, gen_claim: u64, status: u32, closing: crate::custody::Closing) -> Result<(), MorlocError> {
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "stream slot index {} out of range", slot_idx,
    )))?;
    let waiting = {
        let guard = SlotGuard::lock_any(slot)?;
        if !is_open_at(slot, gen_claim) {
            return Err(MorlocError::Other("the stream was closed".into()));
        }
        let p = if slot.kind.get() == MLC_KIND_OSTREAM {
            guard.custody().ok().filter(|p| p.queue().hosted() && !p.queue().is_stopped())
        } else {
            None
        };
        if let Some(p) = p {
            let q = p.queue();
            let poisoned = slot.poisoned.get() != 0;
            let tail = if poisoned || status == crate::custody::STATUS_DISCARD {
                Ok(())
            } else {
                queue_buffer_then(&guard, false, slot.compression_level.get())
            };
            let status = if poisoned || tail.is_err() {
                morloc_runtime_types::packet::FOOTER_STATUS_FAILED as u32
            } else {
                status
            };
            match p.push_close(status, closing) {
                Ok(seq) => Some((q, seq, q.epoch(), tail, poisoned)),
                // SLOT-10: a writer that is gone reads the slot no more.
                Err(_) if q.is_stopped() => {
                    release_slot_locked(&guard);
                    None
                }
                Err(e) => return Err(e),
            }
        } else {
            // No writer took the stream, or it has stopped: nothing reads it.
            release_slot_locked(&guard);
            None
        }
    };
    invalidate_process_local_slot(pack_handle(gen_claim, slot_idx));
    let Some((q, seq, epoch, tail, poisoned)) = waiting else { return Ok(()) };
    if closing == crate::custody::Closing::Detach {
        return tail;
    }
    let done = q.wait_done(seq, epoch);
    release_closed_slot(slot_idx, gen_claim);
    if poisoned {
        return Err(died_inside());
    }
    tail?;
    done
}

/// Release the slot of a stream whose close has been written.
pub(crate) fn release_closed_slot(slot_idx: usize, gen_claim: u64) {
    let Some(slot) = slot_ref(slot_idx) else { return };
    let Ok(guard) = SlotGuard::lock_any(slot) else { return };
    if is_open_at(slot, gen_claim) {
        release_slot_locked(&guard);
    }
}

/// Whether `local` belongs to a stream that has since ended.
// SLOT-9: such a slot is disposed of rather than kept.
pub(super) fn has_ended(handle: i64, local: &ProcessLocalSlot) -> bool {
    let (_, idx) = unpack_handle(handle);
    match slot_ref(idx) {
        Some(slot) => {
            current_gen(slot) != local.cached_generation
        }
        None => true,
    }
}

/// Held across a release pass, which frees SHM blocks, so a fork never
/// copies the allocator's lock mid-pass into a child without the thread.
pub(crate) static RELEASE_PASS: Held<()> = Held::new(1, ());

// SLOT-9: the doorbell's count when this process last released ended slots.
pub(super) static RELEASES_SEEN: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(0);

// SLOT-9: run at dispatch ends; a pass only when some stream was released.
pub(crate) fn release_ended_if_rung() {
    use std::sync::atomic::Ordering;
    let Some(bell) = release_doorbell() else { return };
    let now = bell.load(Ordering::Acquire);
    let seen = RELEASES_SEEN.swap(now, Ordering::AcqRel);
    if seen != now && !drop_ended_slots() {
        // A pass already runs; a later dispatch end tries again.
        let _ = RELEASES_SEEN.compare_exchange(now, seen, Ordering::AcqRel, Ordering::Relaxed);
    }
}

fn handle_is_current(handle: i64) -> bool {
    let (gen, idx) = unpack_handle(handle);
    slot_ref(idx).is_some_and(|slot| current_gen(slot) == gen)
}

// SLOT-9: never waits: a running pass is left alone. Returns false if a pass
// was running.
pub(crate) fn drop_ended_slots() -> bool {
    let Some(_pass) = RELEASE_PASS.try_lock() else { return false };
    let ended: Vec<ProcessLocalSlot> = {
        let mut guard = PROCESS_LOCAL_SLOTS.lock();
        let Some(map) = guard.as_mut() else { return true };
        let handles: Vec<i64> = map
            .iter()
            .filter_map(|(h, slots)| {
                let gone = slots.idle.is_empty() && (slots.root.is_some() || slots.landing.is_some()) && !handle_is_current(*h);
                (gone || slots.idle.iter().any(|l| has_ended(*h, l))).then_some(*h)
            })
            .collect();
        handles.into_iter().filter_map(|h| map.remove(&h)).flat_map(|s| s.idle).collect()
    };
    drop(ended);
    true
}

pub(super) fn release_doorbell() -> Option<&'static std::sync::atomic::AtomicU32> {
    use std::sync::atomic::Ordering;
    let base = REGISTRY_BASE.load(Ordering::Acquire);
    if base.is_null() {
        return None;
    }
    // SAFETY: SLOT-9: the registry stays mapped until `registry_teardown`.
    Some(unsafe { &(*base).release_doorbell })
}

// SLOT-15: explicit @close; a dropped OStream goes through discard_handle (SLOT-36).
pub fn close_handle(handle: i64) -> Result<(), MorlocError> {
    shared_close_handle_with_status(
        handle,
        morloc_runtime_types::packet::FOOTER_STATUS_CLOSED,
    )
}

/// Same as `close_handle` but records `status` in the final
/// footer's `METADATA_TYPE_FOOTER_STATUS` block, so a stream a sweep ends
/// (`FOOTER_STATUS_PAUSED`) can be told from a `@close` that ran to
/// completion.
pub fn shared_close_handle_with_status(
    handle: i64,
    status: u8,
) -> Result<(), MorlocError> {
    use std::sync::atomic::Ordering;

    let (gen_claim, slot_idx) = unpack_handle(handle);
    let slot = slot_ref(slot_idx).ok_or_else(|| MorlocError::Other(format!(
        "close_handle: slot index {} out of range", slot_idx,
    )))?;
    // STRM-8, SLOT-16
    if slot.is_stdio.get() != 0 && !is_this_process(slot.opener_pid.get(), slot.opener_pid_start_time.get()) {
        return Err(MorlocError::Other(format!(
            "a standard stream is closed only by the process that opened it (PID {}); this is PID {}",
            slot.opener_pid.get(), std::process::id(),
        )));
    }
    // SLOT-36
    if let Ok(Some(())) = with_live_txn(|t| t.discards.0.push(Ending::Close(handle, status))) {
        return Ok(());
    }

    // Snapshot the kind under a versioned read; if mismatch, abort.
    let gen_pre = current_gen(slot);
    if gen_pre != gen_claim {
        return Err(MorlocError::Other(format!(
            "close_handle: generation mismatch (claim {}, slot {})",
            gen_claim, gen_pre,
        )));
    }
    if slot.state.load(Ordering::Acquire) != SLOT_STATE_OPEN_SHARED {
        return Err(MorlocError::Other(
            "close_handle: slot is not OPEN".into(),
        ));
    }
    match close_open_stream(handle, slot, gen_claim, status) {
        Ok(()) => Ok(()),
        Err(e) => Err(release_poisoned(handle, slot, gen_claim).unwrap_or(e)),
    }
}

/// End a stream a process died inside, recording the failure in its footer.
/// Returns the error to report, or `None` if the stream was not poisoned.
pub(super) fn release_poisoned(handle: i64, slot: &RegistrySlot, gen_claim: u64) -> Option<MorlocError> {
    if slot.poisoned.get() == 0 || !is_open_at(slot, gen_claim) {
        return None;
    }
    let (_, idx) = unpack_handle(handle);
    let _ = finish_stream(idx, gen_claim, morloc_runtime_types::packet::FOOTER_STATUS_FAILED as u32);
    Some(died_inside())
}

pub(super) fn close_open_stream(
    handle: i64,
    slot: &RegistrySlot,
    gen_claim: u64,
    status: u8,
) -> Result<(), MorlocError> {
    let kind = slot.kind.get();

    // Closing a channel finishes it: what is buffered is queued and readers
    // see the end after it. The slot stays until the channel is settled.
    if kind == MLC_KIND_CHANNEL {
        let closed = with_process_local_slot(handle, |local, slot| {
            let guard = SlotGuard::lock(slot)?;
            if !slot_generation_is(slot, gen_claim) {
                return Err(MorlocError::Other("the reader of this stream has stopped".into()));
            }
            flush_channel_or_fail(&guard, local)?;
            // SLOT-35: closing a failed channel reports its failure.
            if let Some(e) = guard.channel()?.failure() {
                return Err(e);
            }
            channel_finish(&guard)
        });
        invalidate_process_local_slot(handle);
        return closed;
    }

    if kind == MLC_KIND_OSTREAM {
        if slot.poisoned.get() != 0 {
            return Err(died_inside());
        }
        let (_, idx) = unpack_handle(handle);
        return finish_stream(idx, gen_claim, status as u32);
    }

    // IFile / IStream: no finalisation; just release.
    let guard = SlotGuard::lock(slot)?;
    let gen_now = current_gen(slot);
    if gen_now != gen_claim {
        return Err(MorlocError::Other(
            "close_handle: slot generation changed under us".into(),
        ));
    }
    release_slot_locked(&guard);
    drop(guard);
    invalidate_process_local_slot(handle);
    Ok(())
}

/// End a stream without completing it: what was queued is written, the
/// unflushed buffer is dropped, and an `OStream`'s file keeps its temporary
/// footer (the "writer did not finish" signal). Used by the sweeps of
/// abandoned handles and by cleanup after errors.
pub fn shared_discard_handle(handle: i64) -> Result<(), MorlocError> {
    let (gen_claim, slot_idx) = unpack_handle(handle);
    finish_stream(slot_idx, gen_claim, crate::custody::STATUS_DISCARD)
}
/// End every open stream opened in call `call_id`, an `OStream` with a
/// PAUSED footer, without waiting for its writer (SLOT-19).
pub fn sweep_call(call_id: u64) {
    abort_leaked_txn();
    if call_id == CALL_ID_NO_SWEEP {
        return;
    }
    sweep_matching(|slot| slot.call_id.load(std::sync::atomic::Ordering::Acquire) == call_id);
}

pub(super) fn sweep_matching(matches: impl Fn(&RegistrySlot) -> bool) {
    use std::sync::atomic::Ordering;
    for (idx, slot) in registry_slots().iter().enumerate() {
        if slot.state.load(Ordering::Acquire) != SLOT_STATE_OPEN_SHARED {
            continue;
        }
        let gen = current_gen(slot);
        let hit = matches(slot);
        if generation_after_read(slot) != gen || !hit {
            continue;
        }
        let _ = close_stream(idx, gen, morloc_runtime_types::packet::FOOTER_STATUS_PAUSED as u32, crate::custody::Closing::Detach);
    }
}

/// Reclaim a stdio singleton claim (@stdout/@stderr/@stdin) left open by
/// the pool dispatch that just returned. Only the three stdio singletons:
/// a leaked stdio claim is never legitimate, whereas a file-backed OStream
/// handle may outlive its opening dispatch. Its buffered output reaches the
/// nexus before this returns, so a caller that replies after it is not
/// overtaken by its own output.
///
/// Gate: the per-thread `call_id` is `CALL_ID_NO_SWEEP` unless THIS
/// dispatch opened a stdio handle (`open_stdio` lazily mints one), so the
/// common no-stdio dispatch pays only a thread-local read and returns.
/// Matching on the dispatch's own `call_id` keeps a concurrent same-pid
/// worker's live claim (Threads mode) safe. Resets the per-thread `call_id`
/// before returning.
pub(crate) fn pool_reclaim_stdio_after_dispatch() {
    use std::sync::atomic::Ordering;
    abort_leaked_txn();
    let call_id = current_call_id();
    if call_id == CALL_ID_NO_SWEEP {
        return;
    }
    for stdio_kind in [STDIO_KIND_STDIN, STDIO_KIND_STDOUT, STDIO_KIND_STDERR] {
        let Some(claim) = stdio_claim_slot(stdio_kind) else { continue };
        let existing = claim.load(Ordering::Acquire);
        if existing == STDIO_UNCLAIMED {
            continue;
        }
        let (gen, slot_idx) = unpack_handle(existing);
        let Some(slot) = slot_ref(slot_idx) else { continue };
        let owned = slot.is_stdio.get() != 0 && slot.call_id.load(Ordering::Acquire) == call_id;
        if !owned || generation_after_read(slot) != gen {
            continue;
        }
        if let Err(e) = finish_stream(slot_idx, gen, morloc_runtime_types::packet::FOOTER_STATUS_PAUSED as u32) {
            if !matches!(e, MorlocError::PipeClosed) {
                eprintln!("morloc: a stream write failed after its call returned: {e}");
            }
        }
    }
    set_current_call_id(CALL_ID_NO_SWEEP);
}

/// Release a handle without writing a final footer. Used by the
/// eval_arena Drop path: when an OStream goes out of scope without an
/// explicit `@close`, we deliberately leave the temp footer in place
/// so downstream tooling can distinguish "writer crashed / never
/// finished" from "writer completed cleanly". The slot is freed;
/// subsequent ops on the handle return generation-mismatch errors.
///
/// IFile / IStream entries take the same release path as `close_handle`
/// (they have nothing to finalise either way).
pub fn discard_handle(handle: i64) -> Result<(), MorlocError> {
    // SLOT-36
    if let Ok(Some(())) = with_live_txn(|t| t.discards.0.push(Ending::Discard(handle))) {
        return Ok(());
    }
    shared_discard_handle(handle)
}
