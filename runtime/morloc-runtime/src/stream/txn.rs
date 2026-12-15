use super::*;
use morloc_runtime_types::schema::SymbolScan;

// SLOT-36
#[repr(C)]
#[derive(Clone, Copy, Debug)]
pub struct MlcRoom {
    pub slot: *mut u8,
    pub data: *mut u8,
    pub end: *mut u8,
    pub base: *mut u8,
    pub origin: *mut u8,
}

// SLOT-36
pub enum Begun {
    Open,
    Fallback,
}

// SLOT-36
pub(super) struct Txn {
    pub(super) guard: SlotGuard<'static>,
    pub(super) claim: LocalClaim,
    pub(super) discards: Discards,
    pub(super) local: ProcessLocalSlot,
    pub(super) batch: Batch,
    pub(super) buf_size: usize,
    pub(super) expect: Option<(*mut u8, *mut u8)>,
    pub(super) ints: Option<(*const u8, usize)>,
    pub(super) fork_epoch: u64,
}

// SLOT-36
pub(super) enum Ending {
    Discard(i64),
    Close(i64, u8),
}

// SLOT-36
pub(super) struct Discards(pub(super) Vec<Ending>);

impl Drop for Discards {
    fn drop(&mut self) {
        // SLOT-14, SLOT-13
        if std::thread::panicking() {
            return;
        }
        for ending in self.0.drain(..) {
            let (h, ended) = match ending {
                Ending::Discard(h) => (h, shared_discard_handle(h)),
                Ending::Close(h, s) => (h, shared_close_handle_with_status(h, s)),
            };
            if let Err(e) = ended {
                eprintln!("morloc: ending stream {h:#x} after a @write batch: {e}");
            }
        }
    }
}

// SLOT-36
pub(super) struct OpenTxn(pub(super) std::cell::RefCell<Option<Txn>>);

impl Drop for OpenTxn {
    fn drop(&mut self) {
        if let Some(t) = self.0.get_mut().take() {
            let child = t.fork_epoch != fork_epoch();
            std::mem::forget(t);
            if !child {
                panic!("a thread ended inside an open @write transaction");
            }
        }
    }
}

thread_local! {
    static TXN: OpenTxn = const { OpenTxn(std::cell::RefCell::new(None)) };
}

// SLOT-36, FORK-1
pub(super) fn forget_inherited(t: &mut Option<Txn>) {
    if t.as_ref().is_some_and(|t| t.fork_epoch != fork_epoch()) {
        if let Some(Txn { guard, claim, local, discards, .. }) = t.take() {
            std::mem::forget(guard);
            std::mem::forget(discards);
            leave_local(claim.handle, claim, local);
        }
    }
}

// SLOT-36
pub(super) fn with_txn_cell<R>(f: impl FnOnce(&mut Option<Txn>) -> R) -> Result<Option<R>, ()> {
    TXN.try_with(|c| {
        let mut t = c.0.try_borrow_mut().map_err(|_| ())?;
        forget_inherited(&mut t);
        Ok(f(&mut t))
    })
    .map_or(Ok(None), |r| r.map(Some))
}

pub(super) fn with_live_txn<R>(f: impl FnOnce(&mut Txn) -> R) -> Result<Option<R>, ()> {
    with_txn_cell(|t| t.as_mut().map(f)).map(Option::flatten)
}

pub fn write_open() -> bool {
    with_live_txn(|_| ()).map_or(true, |t| t.is_some())
}

pub(super) fn refuse_inside_txn() -> Result<(), MorlocError> {
    if write_open() {
        return Err(MorlocError::Other("a stream operation was attempted while this thread is encoding a @write batch".into()));
    }
    Ok(())
}

pub(super) fn take_txn() -> Option<Txn> {
    with_txn_cell(Option::take).ok().flatten().flatten()
}

// SLOT-36
pub fn write_begin(handle: i64, level: crate::compression::CompressionLevel, nowait: bool) -> Result<Begun, MorlocError> {
    refuse_inside_txn()
        .map_err(|_| MorlocError::Other("@write: a batch is already open on this thread".into()))?;
    let (gen_claim, _) = unpack_handle(handle);
    let (claim, local, slot) = enter_local(handle)?;
    let fallback = slot.kind.get() != MLC_KIND_OSTREAM
        || slot.staged.get() != 0
        || local.elem_schema.serial_type == SerialType::Table
        || crate::handle_scan::holds_stream_fields(&local.elem_schema);
    if fallback {
        leave_local(handle, claim, local);
        return Ok(Begun::Fallback);
    }
    let opened = (|| {
        let guard = lock_for_write(slot, gen_claim, "the stream was closed, or its reader stopped")?;
        let level = written_level(slot.is_stdio.get() != 0, slot.stdio_kind.get(), level.raw());
        let mut batch = Batch::begin(slot, level)?;
        batch.pending = Some(Pending::default());
        batch.nowait = nowait;
        let buf_size = write_buffer_capacity(slot)?;
        Ok((guard, batch, buf_size))
    })();
    let (guard, batch, buf_size) = match opened {
        Ok(o) => o,
        Err(e) => {
            leave_local(handle, claim, local);
            return Err(e);
        }
    };
    forget_write_room();
    let txn = Txn { guard, claim, discards: Discards(Vec::new()), local, batch, buf_size, expect: None, ints: None, fork_epoch: fork_epoch() };
    TXN.with(|t| *t.0.borrow_mut() = Some(txn));
    Ok(Begun::Open)
}

pub(super) fn no_txn() -> MorlocError {
    MorlocError::Other("@write: no batch is open on this thread".into())
}

// SLOT-36
pub(super) fn with_txn<R>(reached: *const u8, f: impl FnOnce(&mut Txn) -> Result<R, MorlocError>) -> Result<Option<R>, MorlocError> {
    TXN.with(|c| {
        let _unwinding = DropOnUnwind(c);
        let mut cell = c.0.borrow_mut();
        forget_inherited(&mut cell);
        let t = cell.as_mut().ok_or_else(no_txn)?;
        if let Err(what) = t.reached(reached) {
            let t = cell.take();
            drop(cell);
            overrun(t, what);
        }
        t.expect = None;
        t.ints = None;
        let placed = t.batch.placed;
        let r = f(t);
        if r.is_err() && std::mem::take(&mut t.batch.blocked) {
            t.batch.placed = placed;
            return Ok(None);
        }
        if r.is_err() {
            let mut t = cell.take().ok_or_else(no_txn)?;
            drop(cell);
            t.batch.abort_pending(&t.guard);
            t.end();
        }
        r.map(Some)
    })
}

// SLOT-36, SLOT-14
pub(super) struct DropOnUnwind<'a>(pub(super) &'a OpenTxn);

impl Drop for DropOnUnwind<'_> {
    fn drop(&mut self) {
        if std::thread::panicking() {
            let t = self.0 .0.try_borrow_mut().ok().and_then(|mut t| t.take());
            drop(t);
        }
    }
}

// SLOT-36, SLOT-14
pub(super) fn overrun(t: Option<Txn>, what: String) -> ! {
    let _t = t;
    panic!("@write: {what}");
}

impl Txn {
    pub(super) fn end(self) {
        let Txn { guard, claim, local, discards, .. } = self;
        drop(guard);
        leave_local(claim.handle, claim, local);
        drop(discards);
    }

    // SLOT-36
    pub(super) fn reached(&self, reached: *const u8) -> Result<(), String> {
        let w = self.local.elem_schema.width;
        if let Some((slots, n)) = self.ints {
            // SAFETY: SLOT-36: the `n` slots of width `w` are the slot's.
            if let Some(j) = (0..n).find(|&j| unsafe { std::ptr::read_unaligned(slots.add(j * w) as *const u64) } != 1) {
                return Err(format!("the Int in slot {j} of a run or single-slot room was not written inline"));
            }
        }
        match self.expect {
            Some((data, end)) if !(data as *const u8 <= reached && reached <= end as *const u8) => Err(format!(
                "an element's encoding ended {} bytes from the end of its room, outside it",
                (reached as isize).wrapping_sub(end as isize),
            )),
            _ => Ok(()),
        }
    }
}

// SLOT-20, SLOT-36
pub(super) fn flat_route(elem: &Schema, buf_size: usize, inline_int: bool, data_used: u64) -> bool {
    let w = elem.width;
    w > 0 && record_at(w, 1) <= buf_size && (elem.is_fixed_width() || (inline_int && data_used == 0))
}

// SLOT-36
pub fn write_place(size: usize, reached: *const u8) -> Result<Option<MlcRoom>, MorlocError> {
    with_txn(reached, |t| place_room(t, size))
}

pub(super) fn place_room(t: &mut Txn, size: usize) -> Result<MlcRoom, MorlocError> {
    let w = t.local.elem_schema.width;
    if t.local.elem_schema.is_fixed_width() && size != w {
        return Err(MorlocError::Other(format!("@write: a fixed-width element of {w} bytes was given size {size}")));
    }
    let int = t.local.elem_schema.serial_type == SerialType::Int && size == w;
    let flat = flat_route(&t.local.elem_schema, t.buf_size, int, t.guard.slot().write_buffer_data_used.get());
    let (g, local, batch, buf_size) = (&t.guard, &mut t.local, &mut t.batch, t.buf_size);
    let slot = g.slot();
    let room = if flat {
        let (at, _) = place_flat(g, local, batch, 1, buf_size)?;
        let buf = crate::shm::rel2abs(slot.write_buffer.get())?;
        // SAFETY: SLOT-20: the block holds the slot at `at`.
        unsafe {
            std::ptr::write_bytes(buf.add(at), 0, w);
            let end = buf.add(at + w);
            MlcRoom { slot: buf.add(at), data: end, end, base: buf, origin: buf.add(at) }
        }
    } else {
        match place_one(g, local, batch, size, buf_size)? {
            Placement::Buffer { slot_at, data_at, var, .. } => {
                let buf = crate::shm::rel2abs(slot.write_buffer.get())?;
                // SAFETY: SLOT-20: the block holds the slot and `var` bytes at `data_at`.
                unsafe {
                    std::ptr::write_bytes(buf.add(slot_at), 0, w);
                    std::ptr::write_bytes(buf.add(data_at), 0, var);
                    MlcRoom {
                        slot: buf.add(slot_at),
                        data: buf.add(data_at),
                        end: buf.add(data_at + size - w),
                        base: buf,
                        origin: buf.add(data_at - w),
                    }
                }
            }
            Placement::Oversize { len } => {
                let block = batch.hold_oversize(len)?;
                // SAFETY: SLOT-20: the block holds `len = HDR + size` bytes.
                unsafe {
                    MlcRoom {
                        slot: block.add(HDR),
                        data: block.add(record_at(w, 1)),
                        end: block.add(len),
                        base: block,
                        origin: block.add(HDR),
                    }
                }
            }
        }
    };
    t.expect = Some((room.data, room.end));
    t.ints = int.then_some((room.slot as *const u8, 1));
    Ok(room)
}

// SLOT-36
pub fn write_place_run(k: usize, reached: *const u8) -> Result<Option<(*mut u8, usize)>, MorlocError> {
    with_txn(reached, |t| {
        let w = t.local.elem_schema.width;
        let int = t.local.elem_schema.serial_type == SerialType::Int;
        if !t.local.elem_schema.is_fixed_width() && !int {
            return Err(MorlocError::Other("@write: a run of elements needs a fixed-width or Int element type".into()));
        }
        if k == 0 {
            return Ok((std::ptr::null_mut(), 0));
        }
        if !flat_route(&t.local.elem_schema, t.buf_size, int, t.guard.slot().write_buffer_data_used.get()) {
            let room = place_room(t, w)?;
            // SAFETY: SLOT-20: the room holds the slot's `w` bytes.
            let end = unsafe { room.slot.add(w) };
            t.expect = Some((end, end));
            return Ok((room.slot, 1));
        }
        let (at, n) = place_flat(&t.guard, &mut t.local, &mut t.batch, k, t.buf_size)?;
        let buf = crate::shm::rel2abs(t.guard.slot().write_buffer.get())?;
        // SAFETY: SLOT-20: the block holds `n` slots at `at`.
        let slots = unsafe { buf.add(at) };
        // SAFETY: SLOT-20: as above.
        unsafe { std::ptr::write_bytes(slots, 0, n * w) };
        // SAFETY: SLOT-20: as above.
        let end = unsafe { slots.add(n * w) };
        t.expect = Some((end, end));
        t.ints = int.then_some((slots as *const u8, n));
        Ok((slots, n))
    })
}

// SLOT-36
pub(crate) struct LeafShape {
    pub width: usize,
    pub elem: usize,
    pub head: usize,
    pub slack: usize,
    pub text: bool,
    pub symbols: Option<morloc_runtime_types::schema::SymbolSet>,
}

/// SLOT-36: where a leaf's bytes were refused, and whether as an alphabet's
/// (WIRE-15) or as text (FMT-10).
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Fault {
    pub at: usize,
    pub symbol: bool,
}

impl LeafShape {
    fn check(&self, valid_text: bool, scan: Option<SymbolScan>) -> crate::leaf_copy::Check {
        use crate::leaf_copy::Check;
        if let Some(set) = self.symbols {
            Check::Symbols(scan.filter(|s| s.set() == set).unwrap_or_else(|| set.scan()))
        } else if self.text && (!valid_text || crate::packet::code_checks()) && !morloc_runtime_types::utf8::skip_utf8_check() {
            Check::Text
        } else {
            Check::None
        }
    }

    fn refused(&self, at: usize, n: usize, src: *const u8, leaf: Option<usize>) -> (Fault, MorlocError) {
        let in_leaf = leaf.map_or(String::new(), |j| format!(", in leaf {j}"));
        if self.symbols.is_some() {
            // SAFETY: SLOT-36: `at` is within the `n` bytes at `src` the copy read.
            let b = unsafe { *src.add(at) };
            let what = format!("byte 0x{b:02X} (element {at} of {n}{in_leaf}) is not a symbol of its alphabet");
            (Fault { at, symbol: true }, MorlocError::Serialization(what))
        } else {
            let what = format!("a Str that is not valid UTF-8 (byte {at} of {n}{in_leaf})");
            (Fault { at, symbol: false }, MorlocError::Serialization(what))
        }
    }
}

// SLOT-36
pub(crate) fn leaf_scan(s: &Schema) -> Option<SymbolScan> {
    let leaf = if s.serial_type == SerialType::Array && pieces_shape(s).is_some() { &s.parameters[0] } else { s };
    leaf_shape(leaf)?.symbols.map(|set| set.scan())
}

// SLOT-36
pub(crate) fn leaf_shape(s: &Schema) -> Option<LeafShape> {
    let w = std::mem::size_of::<shm_types_crate::Array>();
    if s.width != w {
        return None;
    }
    match s.serial_type {
        SerialType::String => Some(LeafShape { width: w, elem: 1, head: 0, slack: 0, text: true, symbols: None }),
        SerialType::Array => {
            let e = s.parameters.first()?;
            let alphabet = e.serial_type == SerialType::Alphabet && e.width == 1;
            if !(e.is_primitive_numeric() || alphabet) || !s.array_data_is_flat() {
                return None;
            }
            let a = e.array_data_alignment();
            let symbols = alphabet.then(|| e.alphabet_set());
            Some(LeafShape { width: w, elem: e.width, head: shm_types_crate::align_up(w, a) - w, slack: a - 1, text: false, symbols })
        }
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64
        | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64
        | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur
        | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => None,
    }
}

// SLOT-36
pub fn write_place_bytes(
    src: *const u8,
    n: usize,
    flags: u32,
    reached: *const u8,
    bad: &mut Option<Fault>,
) -> Result<Option<*const u8>, MorlocError> {
    with_txn(reached, |t| place_bytes(t, src, n, flags, bad))
}

pub(super) fn place_bytes(t: &mut Txn, src: *const u8, n: usize, flags: u32, bad: &mut Option<Fault>) -> Result<*const u8, MorlocError> {
    let schema = &t.local.elem_schema;
    let named = || t.local.root.text();
    let shape = leaf_shape(schema)
        .ok_or_else(|| MorlocError::Other(format!("@write: an element of a stream of schema '{}' is not a leaf", named())))?;
    let valid_text = flags & morloc_runtime_types::MLC_PLACE_VALID_TEXT != 0;
    if flags & !morloc_runtime_types::MLC_PLACE_VALID_TEXT != 0 {
        return Err(MorlocError::Other(format!("@write: unknown leaf flags {flags:#x} for a stream of schema '{}'", named())));
    }
    if valid_text && !shape.text {
        return Err(MorlocError::Other(format!("@write: an element of a stream of schema '{}' is not text", named())));
    }
    if src.is_null() && n > 0 {
        return Err(MorlocError::Other(format!("@write: a leaf of a stream of schema '{}' has no bytes", named())));
    }
    if let Some(&len) = schema.offsets.first().filter(|_| schema.serial_type == SerialType::Array) {
        if n != len {
            return Err(MorlocError::Other(format!("@write: a leaf of a stream of schema '{}' has length {n}, not {len}", named())));
        }
    }
    let too_big = || MorlocError::Other(format!("@write: a leaf of a stream of schema '{}' with {n} elements is too large", named()));
    let body = n.checked_mul(shape.elem).ok_or_else(too_big)?;
    let raw = if n == 0 { 0 } else { body.checked_add(shape.slack).ok_or_else(too_big)? };
    let flat_len = raw.checked_add(shape.width).ok_or_else(too_big)?;
    let check = shape.check(valid_text, t.local.leaf_scan);
    let (g, local, batch, buf_size) = (&t.guard, &mut t.local, &mut t.batch, t.buf_size);
    let level = batch.level;
    let (base, slot_at, data_at, var) = match place_one(g, local, batch, flat_len, buf_size)? {
        Placement::Buffer { slot_at, data_at, var, .. } => (crate::shm::rel2abs(g.slot().write_buffer.get())?, slot_at, data_at, var),
        Placement::Oversize { len } => (batch.hold_oversize(len)?, HDR, record_at(shape.width, 1), len - record_at(shape.width, 1)),
    };
    let body_at = data_at + if n == 0 { 0 } else { shape.head };
    let data = if n == 0 { 0 } else { body_at as RelPtr };
    // SAFETY: SLOT-36: the block holds the slot at `slot_at` and `var` bytes at `data_at`, and `body_at + body <= data_at + var`.
    unsafe {
        std::ptr::write_unaligned(base.add(slot_at) as *mut shm_types_crate::Array, shm_types_crate::Array { size: n, data });
        std::ptr::write_bytes(base.add(data_at), 0, body_at - data_at);
        if let Err(i) = crate::leaf_copy::copy_leaf(base.add(body_at), src, body, check, level == 0) {
            let (fault, e) = shape.refused(i, n, src, None);
            *bad = Some(fault);
            return Err(e);
        }
        std::ptr::write_bytes(base.add(body_at + body), 0, data_at + var - body_at - body);
        let end = base.add(data_at + var);
        t.expect = Some((end, end));
        Ok(end as *const u8)
    }
}

// SLOT-36
pub fn write_place_pieces(
    pieces: &[(*const u8, usize)],
    flags: u32,
    reached: *const u8,
    bad: &mut Option<(usize, Fault)>,
) -> Result<Option<*const u8>, MorlocError> {
    with_txn(reached, |t| place_pieces(t, pieces, flags, bad))
}

// SLOT-36
pub(crate) fn pieces_shape(s: &Schema) -> Option<(LeafShape, usize)> {
    if s.serial_type != SerialType::Array || s.width != std::mem::size_of::<shm_types_crate::Array>() || s.array_data_is_flat() {
        return None;
    }
    let inner = s.parameters.first()?;
    Some((leaf_shape(inner)?, inner.array_data_alignment()))
}

pub(super) fn fixed_len(s: &Schema) -> Option<usize> {
    s.offsets.first().copied().filter(|_| s.serial_type == SerialType::Array)
}

pub(super) fn place_pieces(
    t: &mut Txn,
    pieces: &[(*const u8, usize)],
    flags: u32,
    bad: &mut Option<(usize, Fault)>,
) -> Result<*const u8, MorlocError> {
    let schema = &t.local.elem_schema;
    let named = || t.local.root.text();
    let (shape, head_align) = pieces_shape(schema)
        .ok_or_else(|| MorlocError::Other(format!("@write: an element of a stream of schema '{}' is not a list of leaves", named())))?;
    let valid_text = flags & morloc_runtime_types::MLC_PLACE_VALID_TEXT != 0;
    if flags & !morloc_runtime_types::MLC_PLACE_VALID_TEXT != 0 {
        return Err(MorlocError::Other(format!("@write: unknown leaf flags {flags:#x} for a stream of schema '{}'", named())));
    }
    if valid_text && !shape.text {
        return Err(MorlocError::Other(format!("@write: an element of a stream of schema '{}' is not text", named())));
    }
    let k = pieces.len();
    if let Some(len) = fixed_len(schema) {
        if k != len {
            return Err(MorlocError::Other(format!("@write: a list in a stream of schema '{}' has length {k}, not {len}", named())));
        }
    }
    let inner_len = fixed_len(&schema.parameters[0]);
    let head = std::mem::size_of::<shm_types_crate::Array>();
    let too_big = || MorlocError::Other(format!("@write: a list in a stream of schema '{}' with {k} leaves is too large", named()));
    let mut raw = if k == 0 { 0 } else { k.checked_mul(head).and_then(|h| h.checked_add(head_align - 1)).ok_or_else(too_big)? };
    for (j, &(src, n)) in pieces.iter().enumerate() {
        if src.is_null() && n > 0 {
            return Err(MorlocError::Other(format!("@write: leaf {j} has no bytes in a list in a stream of schema '{}'", named())));
        }
        if let Some(len) = inner_len.filter(|&len| len != n) {
            return Err(MorlocError::Other(format!("@write: leaf {j} has length {n}, not {len}, in a list in a stream of schema '{}'", named())));
        }
        if n > 0 {
            let body = n.checked_mul(shape.elem).and_then(|b| b.checked_add(shape.slack)).ok_or_else(too_big)?;
            raw = raw.checked_add(body).ok_or_else(too_big)?;
        }
    }
    let flat_len = raw.checked_add(shape.width).ok_or_else(too_big)?;
    let check = shape.check(valid_text, t.local.leaf_scan);
    let (g, local, batch, buf_size) = (&t.guard, &mut t.local, &mut t.batch, t.buf_size);
    let level = batch.level;
    let (base, slot_at, data_at, var) = match place_one(g, local, batch, flat_len, buf_size)? {
        Placement::Buffer { slot_at, data_at, var, .. } => (crate::shm::rel2abs(g.slot().write_buffer.get())?, slot_at, data_at, var),
        Placement::Oversize { len } => (batch.hold_oversize(len)?, HDR, record_at(shape.width, 1), len - record_at(shape.width, 1)),
    };
    let origin = data_at - shape.width;
    let end = data_at + var;
    let aligned = |at: usize, a: usize| origin + shm_types_crate::align_up(at - origin, a);
    let heads = if k == 0 { data_at } else { aligned(data_at, head_align) };
    // SAFETY: SLOT-36: the block holds the slot at `slot_at` and `var` bytes at `data_at`; the
    // headers, pads and bodies laid out below end within `raw <= var` bytes of `data_at`.
    unsafe {
        let slot = shm_types_crate::Array { size: k, data: if k == 0 { 0 } else { heads as RelPtr } };
        std::ptr::write_unaligned(base.add(slot_at) as *mut shm_types_crate::Array, slot);
        std::ptr::write_bytes(base.add(data_at), 0, heads - data_at);
        let mut at = heads + k * head;
        for (j, &(src, n)) in pieces.iter().enumerate() {
            let h = base.add(heads + j * head) as *mut shm_types_crate::Array;
            if n == 0 {
                std::ptr::write_unaligned(h, shm_types_crate::Array { size: 0, data: 0 });
                continue;
            }
            let body_at = aligned(at, shape.slack + 1);
            std::ptr::write_bytes(base.add(at), 0, body_at - at);
            let body = n * shape.elem;
            if let Err(i) = crate::leaf_copy::copy_leaf(base.add(body_at), src, body, check, level == 0) {
                let (fault, e) = shape.refused(i, n, src, Some(j));
                *bad = Some((j, fault));
                return Err(e);
            }
            std::ptr::write_unaligned(h, shm_types_crate::Array { size: n, data: body_at as RelPtr });
            at = body_at + body;
        }
        debug_assert!(at <= end);
        std::ptr::write_bytes(base.add(at), 0, end - at);
        let e = base.add(end);
        t.expect = Some((e, e));
        Ok(e as *const u8)
    }
}

// SLOT-37
pub fn write_wait(reached: *const u8) -> Result<(), MorlocError> {
    with_txn(reached, |t| {
        let depth = t.batch.wait_depth.take();
        t.batch.output_queue().wait_room_for(depth)
    })
    .map(|_| ())
}

// SLOT-36
pub fn write_commit(reached: *const u8) -> Result<(), MorlocError> {
    let mut t = take_txn().ok_or_else(no_txn)?;
    if let Err(what) = t.reached(reached) {
        overrun(Some(t), what);
    }
    let committed = t.batch.commit_pending(&t.guard);
    if committed.is_ok() {
        t.guard.slot().element_count.set(t.guard.slot().element_count.get() + t.batch.placed);
    }
    t.end();
    committed
}

// SLOT-36, PANIC-1
pub(super) fn abort_leaked_txn() {
    if let Some(mut t) = take_txn() {
        t.batch.abort_pending(&t.guard);
        t.end();
        panic!("a @write batch was still open when its call ended");
    }
}

// SLOT-36
pub fn write_abort() {
    if let Some(mut t) = take_txn() {
        t.batch.abort_pending(&t.guard);
        t.end();
    }
}
