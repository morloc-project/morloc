use super::*;

/// `@open IFile path` + pattern walk. Dispatches to root-bracket fast
/// paths or the general field walker, reading from the SHM slot's
/// process-local cache.
///
/// Path encoding mirrors `Morloc.CodeGenerator.IFile.walkStepsToPath`:
///
/// | Path                | Args                  | Dispatch                  |
/// |---------------------|-----------------------|---------------------------|
/// | `".[]"`             | `[idx]`               | root bracket-index (fast) |
/// | `".[:]"`            | `[start, stop, step]` | root bracket-slice (fast) |
/// | `".1.foo"` etc.     | `[]`                  | general walker            |
/// | `".(.x;.y)"`        | `[]`                  | general walker (group)    |
/// | `".(.0.[];.1)"`     | `[idx]`               | general walker (bracket-  |
/// |                     |                       | in-group; codegen does    |
/// |                     |                       | not yet emit this, but    |
/// |                     |                       | the design supports it)   |
///
/// Args flow in DFS order across the whole walk: every bracket step
/// consumes 1 (index) or 3 (slice) args from the front of the list.
pub fn ifile_walk(
    handle: i64,
    path: &str,
    args: &[crate::intrinsics::IFileWalkArg],
) -> Result<AbsPtr, MorlocError> {
    // Root-only `.[]` (single-index): shared bracket-index.
    if path == ".[]" {
        if args.len() != 1 {
            return Err(MorlocError::Other(format!(
                "ifile_walk: \".[]\" expects 1 runtime arg, got {}", args.len()
            )));
        }
        if args[0].has == 0 {
            return Err(MorlocError::Other(
                "ifile_walk: \".[]\" requires a present index (got None)".into(),
            ));
        }
        return ifile_bracket_index(handle, args[0].value);
    }
    // Root-only `.[:]` (slice) with optional field/key tail. The
    // fast path only fires when the tail is pure Field/Key steps
    // (parse_field_only_tail) AND the total arg count matches
    // exactly what the slice-with-field-tail path expects (3 for the
    // slice, none for the field tail). Any other shape (tail with
    // brackets, groups, or extra runtime args) falls through to the
    // general walker.
    if let Some(rest) = path.strip_prefix(".[:]") {
        if args.len() != 3 {
            return shared_ifile_general(handle, path, args);
        }
        let opt = |a: &crate::intrinsics::IFileWalkArg| {
            if a.has != 0 { Some(a.value) } else { None }
        };
        let tail_steps = if rest.is_empty() {
            Vec::new()
        } else {
            let parsed = parse_field_only_tail(rest)?;
            if parsed.is_none() {
                return shared_ifile_general(handle, path, args);
            }
            parsed.unwrap()
        };
        return ifile_bracket_slice_with_tail(
            handle, opt(&args[0]), opt(&args[1]), opt(&args[2]), &tail_steps,
        );
    }
    // General field-walk path.
    shared_ifile_general(handle, path, args)
}

pub(super) fn shared_ifile_general(
    handle: i64,
    path: &str,
    args: &[crate::intrinsics::IFileWalkArg],
) -> Result<AbsPtr, MorlocError> {
    let steps = parse_walk_path(path)?;
    with_process_local_slot(handle, |local, slot| {
        if slot.kind.get() != MLC_KIND_IFILE {
            return Err(MorlocError::Other(format!(
                "field access on non-IFile handle (kind = {})",
                handle_kind_name(slot.kind.get()),
            )));
        }
        if local.subpacket_entries_local.is_empty() {
            return Err(MorlocError::Other(
                "IFile has no sub-packets (empty file?)".into(),
            ));
        }
        let root = local.decode_root();
        let value_schema = &*root;
        let schema = crate::stream_walk::infer_chain_schema(value_schema, &steps)?;
        let r = if value_schema.serial_type == SerialType::Array {
            let dst = shm::shcalloc(1, schema.width)?;
            let mut cursor = ArgsCursor::new(args);
            let mut parts: Vec<AbsPtr> = Vec::new();
            let walked = walk_ifile_list(local, value_schema, &steps, &mut cursor, dst, &schema, &mut parts)
                .and_then(|()| cursor.finish());
            one_block(dst, &schema, parts, walked)
        } else if local.subpacket_entries_local.len() != 1 {
            Err(MorlocError::Other(format!(
                "IFile of a single value has {} sub-packets",
                local.subpacket_entries_local.len(),
            )))
        } else {
            let src = materialize_subpacket(local, 0)?;
            walk_into_fresh(&value_schema, &schema, &src, &steps, args)
        };
        r.and_then(|p| require_checked(p, &schema, local.origin))
    })
}

/// Walk `steps` from the root list of a list-valued IFile into `out`,
/// reading each element from the sub-packet that holds it.
pub(super) fn walk_ifile_list(
    local: &mut ProcessLocalSlot,
    value_schema: &Schema,
    steps: &[WalkStep],
    args: &mut ArgsCursor<'_>,
    out: AbsPtr,
    out_schema: &Schema,
    parts: &mut Vec<AbsPtr>,
) -> Result<(), MorlocError> {
    let elem_schema = &value_schema.parameters[0];
    match steps.first() {
        None => Err(MorlocError::Other("walk: empty chain".into())),
        Some(WalkStep::Field(_)) => Err(MorlocError::Other(
            "walk: a field step needs a record or tuple, but the IFile holds a list".into(),
        )),
        Some(WalkStep::BracketIndex) => {
            let idx = args.next_one()?;
            if idx.has == 0 {
                return Err(MorlocError::Other(
                    "walk: bracket-index requires a present index (got None)".into(),
                ));
            }
            let (sub_k, local_idx) = resolve_global_index(local, idx.value)?;
            let src = cache_get_or_materialize(local, sub_k)?;
            let elem = ifile_element_ptr(&src, elem_schema.width, local_idx)?;
            walk_into(&src, elem, elem_schema, &steps[1..], args, out, out_schema, parts)
        }
        Some(WalkStep::BracketSlice) => {
            let (start, stop, step) = args.next_three()?;
            ensure_elem_cum(local)?;
            let plan: Vec<(usize, u64)> = {
                let cum = local
                    .subpacket_elem_cum
                    .as_ref()
                    .expect("ensure_elem_cum populates subpacket_elem_cum");
                slice::Slice::new(*cum.last().unwrap_or(&0u64), start, stop, step)?
                    .indices()
                    .map(|i| locate_elem(cum, i))
                    .collect()
            };
            let out_elem = &out_schema.parameters[0];
            let buf = if plan.is_empty() {
                std::ptr::null_mut()
            } else {
                let b = shm::shcalloc(plan.len(), out_elem.width)?;
                parts.push(b);
                b
            };
            let tail = &steps[1..];
            let ends = slice_ends(plan.iter().map(|p| p.0));
            let mut held: Option<(usize, SubpacketSrc)> = None;
            for_each_broadcast(args, tail, plan.len(), |i, args| {
                let (sub_k, local_idx) = plan[i];
                if held.as_ref().map(|h| h.0) != Some(sub_k) {
                    held = None;
                    held = Some((sub_k, slice_source(local, sub_k, ends)?));
                }
                let src = &held.as_ref().expect("held was just set").1;
                let elem = ifile_element_ptr(src, elem_schema.width, local_idx)?;
                let dst = unsafe { (buf as *mut u8).add(i * out_elem.width) as AbsPtr };
                walk_into(src, elem, elem_schema, tail, args, dst, out_elem, parts)
            })?;
            drop(held);
            write_array_header(out, plan.len(), buf)
        }
        Some(WalkStep::Group(chains)) => {
            for (i, chain) in chains.iter().enumerate() {
                let dst = unsafe { (out as *mut u8).add(out_schema.offsets[i]) as AbsPtr };
                walk_ifile_list(local, value_schema, chain, args, dst, &out_schema.parameters[i], parts)?;
            }
            Ok(())
        }
    }
}

/// The address of element `local_idx` of a sub-packet's root list.
pub(super) fn ifile_element_ptr(src: &SubpacketSrc, elem_width: usize, local_idx: u64) -> Result<AbsPtr, MorlocError> {
    let (n, records) = src.records(elem_width)?;
    let idx = width::usize_from_u64(local_idx);
    if idx >= n {
        return Err(MorlocError::Other(format!(
            "local element index {} out of bounds for sub-packet of size {}",
            local_idx, n,
        )));
    }
    Ok(unsafe { (records as *const u8).add(idx * elem_width) as AbsPtr })
}

pub(crate) fn ifile_bracket_index(handle: i64, index: i64) -> Result<AbsPtr, MorlocError> {
    with_process_local_slot(handle, |local, slot| {
        ifile_bracket_index_against_slot(local, slot, index)
    })
}

/// `.[s:e:p]` on an IFile handle, then `tail_steps` on each element.
/// Each bound is optional with Python semantics: step defaults to 1;
/// with step > 0 start defaults to 0 and stop to len, with step < 0
/// start defaults to len-1 and stop to -1; step 0 is an error. Negative
/// bounds wrap from the end.
pub(crate) fn ifile_bracket_slice_with_tail(
    handle: i64,
    start: Option<i64>,
    stop: Option<i64>,
    step: Option<i64>,
    tail_steps: &[WalkStep],
) -> Result<AbsPtr, MorlocError> {
    with_process_local_slot(handle, |local, slot| {
        ifile_bracket_slice_against_slot(
            local, slot, start, stop, step, tail_steps,
        )
    })
}

/// Inner body of `ifile_bracket_index`. Operates on the SHM slot's
/// process-local cache directly; `local.cache` and
/// `local.subpacket_elem_cum` persist across bracket accesses so the
/// decompression LRU and the cumulative element-count index survive.
pub(super) fn ifile_bracket_index_against_slot(
    local: &mut ProcessLocalSlot,
    slot: &RegistrySlot,
    index: i64,
) -> Result<AbsPtr, MorlocError> {
    if slot.kind.get() != MLC_KIND_IFILE {
        return Err(MorlocError::Other(format!(
            "bracket index on non-IFile handle (kind = {})",
            handle_kind_name(slot.kind.get()),
        )));
    }
    let (sub_k, local_idx) = resolve_global_index(local, index)?;
    let src = cache_get_or_materialize(local, sub_k)?;
    let result = ifile_extract_element(&local.elem_schema, &src, local_idx);
    src.release();
    result.and_then(|p| require_checked(p, &local.elem_schema, local.origin))
}

pub(super) fn cache_hit(local: &mut ProcessLocalSlot, sub_k: usize) -> Result<Option<SubpacketSrc>, MorlocError> {
    for ce in local.cache.entries.iter_mut() {
        if ce.subpacket_idx == sub_k as u64 {
            ce.clock_bit = 1;
            // SAFETY: SLOT-23: a cached entry holds a live SHM packet.
            unsafe { shm::shincref(ce.shm_packet) }?;
            return Ok(Some(SubpacketSrc::Shm { arr_base: ce.shm_packet, acquired: true }));
        }
    }
    Ok(None)
}

// FMT-10, WIRE-10, WIRE-15
pub(super) fn require_checked(p: AbsPtr, schema: &Schema, origin: crate::origin::Origin) -> Result<AbsPtr, MorlocError> {
    let Some(origin) = origin.checked() else { return Ok(p) };
    if !holds_fixed_length(schema)
        && ![SerialType::String, SerialType::Enum, SerialType::Alphabet].iter().any(|&k| voidstar::schema_holds(schema, k))
    {
        return Ok(p);
    }
    // SAFETY: FMT-10: `p` is the live SHM block of `schema` just built.
    match unsafe { voidstar::check_text_in_block(p, schema, origin) } {
        Ok(()) => Ok(p),
        Err(e) => {
            let _ = shm::shfree(p);
            Err(e)
        }
    }
}

fn holds_fixed_length(s: &Schema) -> bool {
    s.array_dim().is_some() || s.parameters.iter().any(holds_fixed_length)
}

/// Given an SHM-resident Array, copy element `local_idx` into a fresh
/// SHM block sized to `elem_schema.width`. Sub-allocations (Array
/// data, String data, BigInt limbs, Optional inners) are deep-copied
/// into their own fresh SHM blocks.
pub(super) fn ifile_extract_element(
    elem_schema: &Schema,
    src: &SubpacketSrc,
    local_idx: u64,
) -> Result<AbsPtr, MorlocError> {
    let elem_width = elem_schema.width;
    let (n, records) = src.records(elem_width)?;
    let idx = width::usize_from_u64(local_idx);
    if idx >= n {
        return Err(MorlocError::Other(format!(
            "local element index {} out of bounds for sub-packet of size {}",
            local_idx, n,
        )));
    }
    let dst = shm::shcalloc(1, elem_width)?;
    let mut parts = Vec::new();
    // SAFETY: the records were resolved as one region of `n` elements, and
    // dst is a fresh block of one element's width.
    let copied = unsafe {
        let elem_src = (records as *const u8).add(idx * elem_width);
        crate::stream_walk::deep_copy_one(src, elem_src as AbsPtr, elem_schema, dst, &mut parts)
    };
    crate::stream_walk::one_block(dst, elem_schema, parts, copied)
}

/// Inner body of `ifile_bracket_slice_with_tail`. Operates on the
/// SHM slot's process-local cache directly; the decompression LRU
/// and cumulative element-count index live on `ProcessLocalSlot`
/// so they survive across slice accesses.
pub(super) fn ifile_bracket_slice_against_slot(
    local: &mut ProcessLocalSlot,
    slot: &RegistrySlot,
    start: Option<i64>,
    stop: Option<i64>,
    step: Option<i64>,
    tail_steps: &[WalkStep],
) -> Result<AbsPtr, MorlocError> {
    if slot.kind.get() != MLC_KIND_IFILE {
        return Err(MorlocError::Other(format!(
            "bracket slice on non-IFile handle (kind = {})",
            handle_kind_name(slot.kind.get()),
        )));
    }
    ensure_elem_cum(local)?;
    let (slice, runs) = {
        let cum = local
            .subpacket_elem_cum
            .as_ref()
            .expect("ensure_elem_cum populates subpacket_elem_cum");
        let slice = slice::Slice::new(
            *cum.last().unwrap_or(&0u64), start, stop, step,
        )?;
        // A forward, unit-step slice with no field tail is one contiguous
        // run in each sub-packet it touches. The runs follow from the cumulative
        // counts by two binary searches, whatever the slice's length.
        let runs = match slice.unit_range() {
            Some((lo, hi)) if tail_steps.is_empty() => Some(unit_runs(cum, lo, hi)),
            _ => None,
        };
        (slice, runs)
    };
    if let Some(runs) = runs {
        let schema = array_schema(&local.elem_schema);
        return slice_runs(local, &runs).and_then(|p| require_checked(p, &schema, local.origin));
    }

    let (proj_offset, proj_schema) = navigate_static_field_offset(&local.elem_schema, tail_steps)?;
    let step = step.unwrap_or(1);
    let runs = {
        let cum = local
            .subpacket_elem_cum
            .as_ref()
            .expect("ensure_elem_cum populates subpacket_elem_cum");
        strided_runs(cum, &slice, step)
    };
    let n_out = width::usize_from_u64(slice.len());
    if n_out == 0 {
        return empty_shm_array();
    }
    let cut = StridedCut { elem_width: local.elem_schema.width, proj_offset, step, n_out };
    if proj_schema.is_fixed_width() {
        return slice_strided_flat(local, &runs, &cut, proj_schema.width)
            .and_then(|p| require_checked(p, &array_schema(&proj_schema), local.origin));
    }
    if proj_schema.serial_type == SerialType::String {
        return slice_bulk_pack_str(local, &runs, &cut).and_then(|p| require_checked(p, &array_schema(&proj_schema), local.origin));
    }
    slice_strided_deep(local, &runs, &cut, &proj_schema)
}
