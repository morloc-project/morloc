use super::*;

// SLOT-34
pub(super) fn slice_ends(mut subs: impl DoubleEndedIterator<Item = usize>) -> (Option<usize>, Option<usize>) {
    let first = subs.next();
    (first, subs.next_back().or(first))
}

// SLOT-34
pub(super) fn slice_source(
    local: &mut ProcessLocalSlot,
    sub_k: usize,
    ends: (Option<usize>, Option<usize>),
) -> Result<SubpacketSrc, MorlocError> {
    if ends.0 == Some(sub_k) || ends.1 == Some(sub_k) {
        return cache_get_or_materialize(local, sub_k);
    }
    match cache_hit(local, sub_k)? {
        Some(src) => Ok(src),
        None => materialize_subpacket(local, sub_k),
    }
}

// SLOT-38
pub(super) fn strided_runs(cum: &[u64], slice: &slice::Slice, step: i64) -> Vec<(usize, usize, usize)> {
    let mut runs = Vec::new();
    let Some(mut at) = slice.indices().next() else { return runs };
    let s = step.unsigned_abs();
    let mut left = slice.len();
    while left > 0 {
        let (k, off) = locate_elem(cum, at);
        let room = if step > 0 { (cum[k + 1] - 1 - at) / s } else { off / s } + 1;
        let count = room.min(left);
        runs.push((k, width::usize_from_u64(off), width::usize_from_u64(count)));
        left -= count;
        if left > 0 {
            at = if step > 0 { at + count * s } else { at - count * s };
        }
    }
    runs
}

// SLOT-38
pub(super) struct StridedCut {
    pub(super) elem_width: usize,
    pub(super) proj_offset: usize,
    pub(super) step: i64,
    pub(super) n_out: usize,
}

impl StridedCut {
    pub(super) fn locate(&self, src: &SubpacketSrc, first: usize, count: usize) -> Result<(*const u8, isize), MorlocError> {
        let s = width::usize_from_u64(self.step.unsigned_abs());
        let reach = (count - 1)
            .checked_mul(s)
            .ok_or_else(|| MorlocError::Other("IFile slice: a run's stride overflows".into()))?;
        let low = if self.step > 0 {
            first
        } else {
            first
                .checked_sub(reach)
                .ok_or_else(|| MorlocError::Other("IFile slice: a run starts before its sub-packet".into()))?
        };
        let records = run_records(src, self.elem_width, low, reach + 1)?;
        // SAFETY: SLOT-38: run_records placed all reach + 1 records from low inside the payload.
        let at = unsafe { records.add((first - low) * self.elem_width + self.proj_offset) };
        let stride = if count > 1 { (s * self.elem_width) as isize } else { 0 };
        Ok((at, if self.step > 0 { stride } else { -stride }))
    }
}

// SLOT-38
pub(super) fn release_passed(local: &ProcessLocalSlot, src: SubpacketSrc, interior: bool) {
    let mapped = match src {
        SubpacketSrc::File { payload_base, payload_len, .. } => Some((payload_base as u64 - local.mmap_ptr as u64, payload_len)),
        SubpacketSrc::Shm { .. } => None,
    };
    src.release();
    if let Some((off, len)) = mapped.filter(|_| interior) {
        drop_mapped_range(local, off, off + len);
    }
}

// SLOT-38
pub(super) fn walk_runs(
    local: &mut ProcessLocalSlot,
    runs: &[(usize, usize, usize)],
    cut: &StridedCut,
    visit: &mut dyn FnMut(&SubpacketSrc, *const u8, isize, usize) -> Result<(), MorlocError>,
) -> Result<(), MorlocError> {
    let ends = slice_ends(runs.iter().map(|r| r.0));
    for (i, &(sub_k, first, count)) in runs.iter().enumerate() {
        let src = slice_source(local, sub_k, ends)?;
        let visited = cut.locate(&src, first, count).and_then(|(at, stride)| visit(&src, at, stride, count));
        release_passed(local, src, i > 0 && i + 1 < runs.len());
        visited?;
        slice_run_passed();
    }
    Ok(())
}

// SLOT-38
pub(super) unsafe fn copy_strided(src: *const u8, stride: isize, dst: *mut u8, w: usize, count: usize) {
    unsafe fn fixed<const W: usize>(src: *const u8, stride: isize, dst: *mut u8, count: usize) {
        for j in 0..count {
            std::ptr::copy_nonoverlapping(src.offset(j as isize * stride), dst.add(j * W), W);
        }
    }
    match w {
        1 => fixed::<1>(src, stride, dst, count),
        2 => fixed::<2>(src, stride, dst, count),
        4 => fixed::<4>(src, stride, dst, count),
        8 => fixed::<8>(src, stride, dst, count),
        16 => fixed::<16>(src, stride, dst, count),
        24 => fixed::<24>(src, stride, dst, count),
        _ => {
            for j in 0..count {
                std::ptr::copy_nonoverlapping(src.offset(j as isize * stride), dst.add(j * w), w);
            }
        }
    }
}

// SLOT-38
pub(super) fn slice_strided_flat(
    local: &mut ProcessLocalSlot,
    runs: &[(usize, usize, usize)],
    cut: &StridedCut,
    out_w: usize,
) -> Result<AbsPtr, MorlocError> {
    let size = cut
        .n_out
        .checked_mul(out_w)
        .ok_or_else(|| MorlocError::Other("IFile slice: the result is too large".into()))?;
    let (block, buf) = alloc_array_block(size)?;
    let mut k = 0usize;
    let built = walk_runs(local, runs, cut, &mut |_, at, stride, count| {
        // SAFETY: SLOT-38: locate bounds the source records, and the run's count elements fit the result's remaining slots.
        unsafe { copy_strided(at, stride, buf.add(k * out_w), out_w, count) };
        k += count;
        Ok(())
    })
    .and_then(|()| {
        let out = unsafe { &mut *(block as *mut shm_types_crate::Array) };
        out.size = k;
        out.data = shm::abs2rel(buf as AbsPtr)?;
        Ok(())
    });
    if let Err(e) = built {
        let _ = shm::shfree(block);
        return Err(e);
    }
    Ok(block)
}

// SLOT-38
pub(super) fn slice_strided_deep(
    local: &mut ProcessLocalSlot,
    runs: &[(usize, usize, usize)],
    cut: &StridedCut,
    proj_schema: &Schema,
) -> Result<AbsPtr, MorlocError> {
    let out_w = proj_schema.width;
    let arr_ptr = shm::shcalloc(1, std::mem::size_of::<shm_types_crate::Array>())?;
    let mut parts: Vec<AbsPtr> = Vec::new();
    let walked = (|| -> Result<(), MorlocError> {
        let buf_ptr: AbsPtr = shm::shcalloc(cut.n_out, out_w)?;
        parts.push(buf_ptr);
        let mut k = 0usize;
        walk_runs(local, runs, cut, &mut |src, at, stride, count| {
            let space = src.space();
            for j in 0..count {
                // SAFETY: SLOT-38: locate bounds the source records; slot k of the bank is inside it.
                unsafe {
                    voidstar::deep_copy_alloc(
                        at.offset(j as isize * stride),
                        (buf_ptr as *mut u8).add(k * out_w),
                        proj_schema,
                        &space,
                        voidstar::CopyAlloc::Recording(&mut parts),
                    )?;
                }
                k += 1;
            }
            Ok(())
        })?;
        let arr = unsafe { &mut *(arr_ptr as *mut shm_types_crate::Array) };
        arr.size = k;
        arr.data = shm::abs2rel(buf_ptr)?;
        Ok(())
    })();
    if let Err(e) = walked {
        for p in parts {
            let _ = shm::shfree(p);
        }
        let _ = shm::shfree(arr_ptr);
        return Err(e);
    }
    let out_schema = array_schema(proj_schema);
    // SAFETY: SLOT-38: `parts` lists every block the copies took and the bank they were written into.
    unsafe { voidstar::consolidate(arr_ptr, &out_schema, &parts) }.and_then(|p| require_checked(p, &out_schema, local.origin))
}

#[cfg(test)]
thread_local! {
    static SLICE_RUN_PROBE: std::cell::RefCell<Option<Box<dyn FnMut()>>> = const { std::cell::RefCell::new(None) };
}

#[cfg(test)]
pub(crate) fn set_slice_run_probe(f: Option<Box<dyn FnMut()>>) {
    SLICE_RUN_PROBE.with(|p| *p.borrow_mut() = f);
}

pub(super) fn slice_run_passed() {
    #[cfg(test)]
    SLICE_RUN_PROBE.with(|p| {
        if let Some(f) = p.borrow_mut().as_mut() {
            f()
        }
    });
}

pub(super) fn unit_runs(cum: &[u64], lo: u64, hi: u64) -> Vec<(usize, usize, usize)> {
    (locate_elem(cum, lo).0..=locate_elem(cum, hi - 1).0)
        .map(|k| {
            let first = lo.max(cum[k]) - cum[k];
            let end = hi.min(cum[k + 1]) - cum[k];
            (k, width::usize_from_u64(first), width::usize_from_u64(end - first))
        })
        .collect()
}

// SLOT-25
pub fn shared_ifile_slice_with(
    handle: i64,
    start: Option<i64>,
    stop: Option<i64>,
    on_begin: &mut dyn FnMut(usize) -> bool,
    decode: &mut dyn FnMut(*const u8, voidstar::MorlocSpace) -> bool,
) -> Result<bool, MorlocError> {
    with_process_local_slot(handle, |local, slot| {
        if slot.kind.get() != MLC_KIND_IFILE {
            return Err(MorlocError::Other(format!(
                "bracket slice on non-IFile handle (kind = {})",
                handle_kind_name(slot.kind.get()),
            )));
        }
        if local.root.tree().serial_type != SerialType::Array {
            return Err(MorlocError::Other("bracket slice on an IFile that does not hold a list".into()));
        }
        let elem_schema = local.elem_schema.clone();
        if voidstar::schema_holds(&elem_schema, SerialType::Table) {
            return Err(MorlocError::Other(
                "IFile slice over elements holding an Arrow table is not supported".into(),
            ));
        }
        ensure_elem_cum(local)?;
        let runs = {
            let cum = local.subpacket_elem_cum.as_ref().expect("ensure_elem_cum populates subpacket_elem_cum");
            match slice::Slice::new(*cum.last().unwrap_or(&0u64), start, stop, None)?.unit_range() {
                Some((lo, hi)) => unit_runs(cum, lo, hi),
                None => Vec::new(),
            }
        };
        if !on_begin(runs.iter().map(|r| r.2).sum()) {
            return Ok(false);
        }
        let ends = slice_ends(runs.iter().map(|r| r.0));
        for (i, &(sub_k, first, count)) in runs.iter().enumerate() {
            {
                let _guard = SlotGuard::lock(slot)?;
                if !slot_generation_is(slot, local.cached_generation) {
                    return Err(MorlocError::Other(format!(
                        "stream handle {:#x}: the stream was closed", handle,
                    )));
                }
            }
            let src = slice_source(local, sub_k, ends)?;
            let decoded = slice_piece(&src, &elem_schema, local.origin, first, count, &mut *decode);
            release_passed(local, src, i > 0 && i + 1 < runs.len());
            if !decoded? {
                return Ok(false);
            }
        }
        Ok(true)
    })
}

// SLOT-25
pub(super) fn slice_piece(
    src: &SubpacketSrc,
    elem_schema: &Schema,
    origin: crate::origin::Origin,
    first: usize,
    count: usize,
    decode: &mut dyn FnMut(*const u8, voidstar::MorlocSpace) -> bool,
) -> Result<bool, MorlocError> {
    let records = run_records(src, elem_schema.width, first, count)?;
    let (hdr, space) = match *src {
        SubpacketSrc::File { payload_base, payload_len, vol_idx_hint, .. } => {
            let payload_len = width::usize_from_u64(payload_len);
            // SAFETY: SLOT-25: the payload lies in the slot's mapping, and run_records placed the records inside it.
            unsafe {
                let bytes = std::slice::from_raw_parts(payload_base as *const u8, payload_len);
                voidstar::check_records_in_place(bytes, records, count, elem_schema, vol_idx_hint, origin)?;
            }
            let off = records as usize - payload_base as usize;
            (
                shm_types_crate::Array { size: count, data: morloc_runtime_types::shm_types::encode_relptr(vol_idx_hint as usize, off) },
                voidstar::MorlocSpace { base: payload_base as *const u8, len: payload_len },
            )
        }
        SubpacketSrc::Shm { .. } => (
            shm_types_crate::Array { size: count, data: shm::abs2rel(records as AbsPtr)? },
            voidstar::MorlocSpace::SHM,
        ),
    };
    Ok(decode(&hdr as *const shm_types_crate::Array as *const u8, space))
}

// SLOT-25
pub(super) fn drop_mapped_range(local: &ProcessLocalSlot, lo: u64, hi: u64) {
    let page = crate::shm::page_size() as u64;
    let lo = lo.div_ceil(page) * page;
    let hi = (hi.min(local.mmap_size) / page) * page;
    if local.mmap_ptr.is_null() || hi <= lo {
        return;
    }
    #[cfg(target_os = "linux")]
    // SAFETY: SLOT-25: the range lies in the slot's private read-only file mapping, whose dropped pages fault back in from the file.
    unsafe {
        libc::madvise((local.mmap_ptr as *mut u8).add(lo as usize) as *mut libc::c_void, (hi - lo) as usize, libc::MADV_DONTNEED);
    }
}

/// Allocate one block holding an `Array` header followed by `data_size`
/// bytes of element data, and return `(block, data)`.
///
/// A value handed back to a pool is released by a single `shfree` of the
/// pointer it was given -- that is the only release a pool performs, and it
/// frees one block. So a value must BE one block. Giving the header a block
/// of its own hands the pool a pointer to the header and no way ever to
/// reach the data again, which loses the whole payload on every call.
///
/// The data keeps the alignment it had when it was a block of its own: an
/// `Array` header is exactly one `BLOCK_ALIGN`, and every block begins on
/// that boundary, so putting the header in front moves the data by a whole
/// multiple of its old alignment.
pub(crate) fn alloc_array_block(data_size: usize) -> Result<(AbsPtr, *mut u8), MorlocError> {
    let hdr = std::mem::size_of::<shm_types_crate::Array>();
    debug_assert_eq!(hdr % morloc_runtime_types::shm_types::BLOCK_ALIGN, 0);
    let block = shm::shmalloc(hdr + data_size)?;
    // SAFETY: the block owns `hdr + data_size` bytes, so the data region
    // beginning one header in lies inside it.
    let data = unsafe { (block as *mut u8).add(hdr) };
    Ok((block, data))
}

/// The contiguous runs `(sub_k, first, count)` of a unit-step slice,
/// concatenated into one self-contained SHM `Array` block laid out
/// `[records of every run][variable bytes of run 1][run 2]...`.
///
/// A flat element type is one memcpy of records per run. Otherwise each
/// run's records are copied together with the byte range their live
/// pointers address -- found by walking those pointers, never assumed from
/// where the writer usually places sub-allocations -- and relocated by one
/// rebase bounded by that run's own region.
pub(super) fn slice_runs(
    local: &mut ProcessLocalSlot,
    runs: &[(usize, usize, usize)],
) -> Result<AbsPtr, MorlocError> {
    let elem_schema = local.elem_schema.clone();
    if voidstar::schema_holds(&elem_schema, SerialType::Table) {
        return Err(MorlocError::Other(
            "IFile slice over elements holding an Arrow table is not supported".into(),
        ));
    }
    let mut sources: Vec<SubpacketSrc> = Vec::with_capacity(runs.len());
    let mut located = Ok(());
    let ends = slice_ends(runs.iter().map(|r| r.0));
    for &(sub_k, _, _) in runs {
        match slice_source(local, sub_k, ends) {
            Ok(src) => sources.push(src),
            Err(e) => {
                located = Err(e);
                break;
            }
        }
    }
    let r = located.and_then(|()| {
        let plans = runs
            .iter()
            .zip(&sources)
            .map(|(&(_, first, count), src)| plan_run(src, &elem_schema, first, count))
            .collect::<Result<Vec<_>, _>>()?;
        copy_runs(&plans, &elem_schema)
    });
    for src in sources {
        src.release();
    }
    r
}

/// Where one run's bytes are in its sub-packet, and how its relptrs map
/// back to payload offsets.
pub(super) struct RunPlan<'s> {
    pub(super) src: &'s SubpacketSrc,
    pub(super) records: *const u8,
    pub(super) count: usize,
    /// `(offset, len)` in the payload of the bytes the run's live pointers
    /// address, starting 8-aligned; `None` when none is live.
    pub(super) var: Option<(usize, usize)>,
}

/// The byte length of a sub-packet source's payload.
pub(super) fn src_payload_len(src: &SubpacketSrc) -> Result<usize, MorlocError> {
    match *src {
        SubpacketSrc::File { payload_len, .. } => Ok(payload_len as usize),
        SubpacketSrc::Shm { arr_base, .. } => unsafe { shm::shm_block_size(arr_base) }
            .ok_or_else(|| MorlocError::Shm("sub-packet block has no size".into())),
    }
}

pub(super) fn run_records(src: &SubpacketSrc, width: usize, first: usize, count: usize) -> Result<*const u8, MorlocError> {
    let payload = src.arr_base() as *const u8;
    let arr = unsafe { &*(payload as *const shm_types_crate::Array) };
    if first.checked_add(count).map_or(true, |end| end > arr.size) {
        return Err(MorlocError::Other(format!(
            "IFile slice [{first}, +{count}) exceeds the sub-packet's {} elements",
            arr.size
        )));
    }
    // Every byte the run copies must lie inside its payload: counts and
    // relptrs come from the file, so a truncated or corrupt one must fail
    // here rather than copy whatever follows the payload.
    let payload_end = payload as usize + src_payload_len(src)?;
    let records = src.space().resolve(arr.data, voidstar::region_len(first + count, width)?)? as *const u8;
    let records_end = (count + first)
        .checked_mul(width)
        .and_then(|n| (records as usize).checked_add(n));
    if records_end.map_or(true, |end| end > payload_end) {
        return Err(MorlocError::Other(
            "IFile slice: the sub-packet's records extend past its payload".into(),
        ));
    }
    Ok(unsafe { records.add(first * width) })
}

pub(super) fn plan_run<'s>(
    src: &'s SubpacketSrc,
    elem_schema: &Schema,
    first: usize,
    count: usize,
) -> Result<RunPlan<'s>, MorlocError> {
    let payload = src.arr_base() as *const u8;
    let payload_end = payload as usize + src_payload_len(src)?;
    let space = src.space();
    let records = run_records(src, elem_schema.width, first, count)?;
    let span = if elem_schema.is_fixed_width() {
        None
    } else {
        let bound = (payload as usize, payload_end);
        unsafe { voidstar::pointer_span(records, count, elem_schema, &space, bound)? }
    };
    // Starting on an 8-byte boundary of the payload keeps every value's
    // alignment in the destination, whose variable regions also start
    // 8-aligned (records of a pointer-bearing type are a multiple of 8
    // wide, and each region is rounded up to 8).
    let var = span.map(|(lo, hi)| {
        let lo_off = (lo - payload as usize) & !7;
        (lo_off, hi - payload as usize - lo_off)
    });
    Ok(RunPlan { src, records, count, var })
}

pub(super) fn copy_runs(plans: &[RunPlan<'_>], elem_schema: &Schema) -> Result<AbsPtr, MorlocError> {
    let w = elem_schema.width;
    let total: usize = plans.iter().map(|p| p.count).sum();
    let records_size = total * w;
    let var_total: usize = plans.iter().map(|p| p.var.map_or(0, |(_, n)| n.next_multiple_of(8))).sum();

    let (block, buf) = alloc_array_block(records_size + var_total)?;
    let built = (|| -> Result<(), MorlocError> {
        let whole = voidstar::RelWindow::of_block(buf, records_size + var_total)?;
        let mut rec_at = 0usize;
        let mut var_at = records_size;
        for p in plans {
            let payload = p.src.arr_base() as *const u8;
            unsafe {
                std::ptr::copy_nonoverlapping(p.records, buf.add(rec_at), p.count * w);
                if let Some((lo_off, n)) = p.var {
                    std::ptr::copy_nonoverlapping(payload.add(lo_off), buf.add(var_at), n);
                    let producer = match *p.src {
                        SubpacketSrc::File { vol_idx_hint, .. } => {
                            morloc_runtime_types::shm_types::encode_relptr(vol_idx_hint as usize, lo_off)
                        }
                        SubpacketSrc::Shm { .. } => shm::abs2rel(payload.add(lo_off) as AbsPtr)?,
                    };
                    let dst = shm::abs2rel(buf.add(var_at) as AbsPtr)?;
                    let delta = (dst as i64).wrapping_sub(producer as i64) as RelPtr;
                    voidstar::adjust_records_within(
                        buf.add(rec_at) as AbsPtr, p.count, elem_schema, delta,
                        whole.narrow(var_at, n)?,
                    )?;
                    var_at += n.next_multiple_of(8);
                }
            }
            rec_at += p.count * w;
        }
        unsafe {
            let out = &mut *(block as *mut shm_types_crate::Array);
            out.size = total;
            out.data = shm::abs2rel(buf as AbsPtr)?;
        }
        Ok(())
    })();
    if let Err(e) = built {
        let _ = shm::shfree(block);
        return Err(e);
    }
    Ok(block)
}

// SLOT-38
pub(super) fn slice_bulk_pack_str(
    local: &mut ProcessLocalSlot,
    runs: &[(usize, usize, usize)],
    cut: &StridedCut,
) -> Result<AbsPtr, MorlocError> {
    let hdr_size = std::mem::size_of::<shm_types_crate::Array>();
    let mut tail = 0usize;
    walk_runs(local, runs, cut, &mut |src, at, stride, count| {
        if let SubpacketSrc::File { payload_base, payload_len, .. } = *src {
            unsafe {
                libc::madvise(payload_base as *mut libc::c_void, payload_len as usize, libc::MADV_WILLNEED);
            }
        }
        for j in 0..count {
            // SAFETY: SLOT-38: locate bounds the source records.
            let s = unsafe { &*(at.offset(j as isize * stride) as *const shm_types_crate::Array) };
            tail = tail
                .checked_add(s.size)
                .ok_or_else(|| MorlocError::Other("IFile slice: the result is too large".into()))?;
        }
        Ok(())
    })?;
    let too_large = || MorlocError::Other("IFile slice: the result is too large".into());
    let heads = cut.n_out.checked_mul(hdr_size).ok_or_else(too_large)?;
    let buf_size = heads.checked_add(tail).ok_or_else(too_large)?;
    let block = shm::shmalloc(hdr_size.checked_add(buf_size).ok_or_else(too_large)?)?;
    let buf = unsafe { (block as *mut u8).add(hdr_size) };
    let mut k = 0usize;
    let mut cursor = heads;
    let filled = shm::abs2rel(buf as AbsPtr).and_then(|buf_rel| {
        walk_runs(local, runs, cut, &mut |src, at, stride, count| {
            let space = src.space();
            if k + count > cut.n_out {
                return Err(MorlocError::Other("IFile slice: a run outgrew the result".into()));
            }
            for j in 0..count {
                // SAFETY: SLOT-38: locate bounds the source records; header slot k is inside the result.
                unsafe {
                    let s = &*(at.offset(j as isize * stride) as *const shm_types_crate::Array);
                    let slot = (buf as *mut shm_types_crate::Array).add(k);
                    (*slot).size = s.size;
                    (*slot).data = morloc_runtime_types::shm_types::RELNULL;
                    if s.size > 0 {
                        if s.size > buf_size - cursor {
                            return Err(MorlocError::Other(
                                "IFile slice: a sub-packet's strings changed between the passes over it".into(),
                            ));
                        }
                        let from = space.resolve(s.data, s.size)?;
                        std::ptr::copy_nonoverlapping(from as *const u8, buf.add(cursor), s.size);
                        (*slot).data = buf_rel + cursor as RelPtr;
                        cursor += s.size;
                    }
                }
                k += 1;
            }
            Ok(())
        })?;
        if k != cut.n_out || cursor != buf_size {
            return Err(MorlocError::Other(
                "IFile slice: a sub-packet's strings changed between the passes over it".into(),
            ));
        }
        let arr = unsafe { &mut *(block as *mut shm_types_crate::Array) };
        arr.size = k;
        arr.data = buf_rel;
        Ok(())
    });
    if let Err(e) = filled {
        let _ = shm::shfree(block);
        return Err(e);
    }
    Ok(block)
}
