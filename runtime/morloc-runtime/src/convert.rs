//! The check `@narrow` makes of a value before it is read as its target
//! type (INTR-11). The value is laid out as its source schema describes;
//! the target schema has the same layout and differs only in its leaves,
//! where an alphabet may hold fewer symbols than the source leaf.
use crate::error::MorlocError;
use crate::recur::Resolver;
use crate::schema::{Schema, SerialType};
use crate::shm;
use crate::walk::{self, Frame, Stack, Walker};
use morloc_runtime_types::slots::{self, VARIANT_PAYLOAD_OFFSET};

/// Ok when every byte of `data` that lands in an alphabet of `dst` is one of
/// its symbols; otherwise an error naming the first that is not.
pub(crate) fn check_narrow(data: *const u8, src: &Schema, dst: &Schema) -> Result<(), MorlocError> {
    let mut w = NarrowWalk { src: Resolver::new(src), dst: Resolver::new(dst), path: Vec::new() };
    let mut st = Stack::new();
    st.enter(src, data, Node { dst, depth: 0, step: Step::Root });
    walk::run(&mut w, &mut st)
}

/// How a node is reached from its parent: an element of a list, or a field
/// of a tuple or record (the record's schema names it).
#[derive(Clone, Copy)]
enum Step {
    Root,
    Index(usize),
    Field(usize, *const Schema),
}

/// A frame's target node, with its depth and the step that reached it, so
/// a failure can say where in the value it is.
#[derive(Clone, Copy)]
struct Node {
    dst: *const Schema,
    depth: usize,
    step: Step,
}

struct NarrowWalk<'r> {
    src: Resolver<'r>,
    dst: Resolver<'r>,
    path: Vec<Step>,
}

impl<'r> NarrowWalk<'r> {
    fn place(&self, last: Option<usize>) -> String {
        let mut out = String::new();
        for step in self.path.iter().copied().chain(last.map(Step::Index)) {
            match step {
                Step::Root => {}
                Step::Index(i) => out.push_str(&format!("[{i}]")),
                // SAFETY: the parent schema outlives the walk that stored it.
                Step::Field(i, parent) => match unsafe { &*parent }.keys.get(i) {
                    Some(k) => out.push_str(&format!(".{k}")),
                    None => out.push_str(&format!(".{i}")),
                },
            }
        }
        if out.is_empty() { out } else { format!(" at {out}") }
    }

    fn not_a_symbol(&self, b: u8, last: Option<usize>, dst: &Schema) -> MorlocError {
        let shown = if (0x21..0x7F).contains(&b) { format!(" '{}'", b as char) } else { String::new() };
        MorlocError::UserThrow(format!(
            "@narrow: byte 0x{b:02X}{shown}{} is not a symbol of the alphabet {}",
            self.place(last),
            dst.alphabet_spelling()
        ))
    }

    fn check_run(&self, xs: &[u8], dst: &Schema) -> Result<(), MorlocError> {
        let mut member = [false; 256];
        for b in dst.alphabet_symbols() {
            member[b as usize] = true;
        }
        if xs.iter().all(|b| member[*b as usize]) {
            return Ok(());
        }
        match xs.iter().position(|b| !member[*b as usize]) {
            Some(i) => Err(self.not_a_symbol(xs[i], Some(i), dst)),
            None => Ok(()),
        }
    }
}

unsafe fn read<T: Copy>(p: *const u8) -> T {
    std::ptr::read_unaligned(p as *const T)
}

unsafe fn bytes<'a>(p: *const u8) -> Result<&'a [u8], MorlocError> {
    let arr = read::<shm::Array>(p);
    if arr.size == 0 {
        return Ok(&[]);
    }
    Ok(std::slice::from_raw_parts(shm::rel2abs(arr.data)?, arr.size))
}

unsafe fn present(p: *const u8) -> Result<Option<*const u8>, MorlocError> {
    let rel = read::<shm::RelPtr>(p);
    if rel == shm::RELNULL {
        Ok(None)
    } else {
        Ok(Some(shm::rel2abs(rel)? as *const u8))
    }
}

/// Whether a target subtree can hold an alphabet, and so needs checking. A
/// back-reference may lead to one.
fn needs_check(s: &Schema) -> bool {
    match s.serial_type {
        SerialType::Alphabet | SerialType::Recur => true,
        SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Variant => {
            s.parameters.iter().any(needs_check)
        }
        SerialType::Nil
        | SerialType::Bool
        | SerialType::Sint8
        | SerialType::Sint16
        | SerialType::Sint32
        | SerialType::Sint64
        | SerialType::Uint8
        | SerialType::Uint16
        | SerialType::Uint32
        | SerialType::Uint64
        | SerialType::Float32
        | SerialType::Float64
        | SerialType::Int
        | SerialType::String
        | SerialType::Enum
        | SerialType::Table
        | SerialType::IFile
        | SerialType::OStream
        | SerialType::IStream => false,
    }
}

impl<'r> NarrowWalk<'r> {
    #[allow(clippy::too_many_arguments)]
    fn child(
        &mut self,
        st: &mut Stack<Node>,
        f: &Frame<Node>,
        idx: usize,
        step: Step,
        s: &'r Schema,
        d: &'r Schema,
        data: *const u8,
    ) -> Result<bool, MorlocError> {
        if !needs_check(d) {
            return Ok(true);
        }
        let node = Node { dst: d, depth: f.x.depth + 1, step };
        if self.src.flat(s) && self.dst.flat(d) {
            self.step(st, Frame::new(s, data, node))?;
            Ok(true)
        } else {
            walk::defer(self, st, f, idx, s, data, node);
            Ok(false)
        }
    }
}

impl<'r> Walker<Node> for NarrowWalk<'r> {
    fn step(&mut self, st: &mut Stack<Node>, f: Frame<Node>) -> Result<(), MorlocError> {
        // SAFETY: frames hold nodes of the two trees the resolvers were
        // built from; `data` points at a value laid out as the source node
        // describes, which has the target node's layout (INTR-11), and every
        // read is within the bounds its headers give.
        let sw: &'r Schema = unsafe { &*f.schema };
        let dw: &'r Schema = unsafe { &*f.x.dst };
        self.path.truncate(f.x.depth.saturating_sub(1));
        if f.x.depth > 0 {
            self.path.push(f.x.step);
        }
        let s = if sw.serial_type == SerialType::Recur { self.src.resolve(sw)? } else { sw };
        let d = if dw.serial_type == SerialType::Recur { self.dst.resolve(dw)? } else { dw };
        let p = f.data;
        unsafe {
            match d.serial_type {
                SerialType::Alphabet => {
                    let b = read::<u8>(p);
                    if !d.alphabet_has(b) {
                        return Err(self.not_a_symbol(b, None, d));
                    }
                }
                SerialType::Array => {
                    let de = &d.parameters[0];
                    if de.serial_type == SerialType::Alphabet && (s.serial_type == SerialType::String || s.parameters[0].width == 1) {
                        return self.check_run(bytes(p)?, de);
                    }
                    let se = &s.parameters[0];
                    let xs = read::<shm::Array>(p);
                    if xs.size > 0 {
                        let base = shm::rel2abs(xs.data)?;
                        for i in f.idx..xs.size {
                            if !self.child(st, &f, i, Step::Index(i), se, de, base.add(i * se.width))? {
                                return Ok(());
                            }
                        }
                    }
                }
                SerialType::Tuple | SerialType::Map => {
                    for i in f.idx..d.parameters.len() {
                        if !self.child(st, &f, i, Step::Field(i, s), &s.parameters[i], &d.parameters[i], p.add(s.offsets[i]))? {
                            return Ok(());
                        }
                    }
                }
                SerialType::Optional => {
                    if f.idx == 0 {
                        if let Some(q) = present(p)? {
                            self.child(st, &f, 0, Step::Root, &s.parameters[0], &d.parameters[0], q)?;
                        }
                    }
                }
                SerialType::Variant => {
                    if f.idx == 0 {
                        let tag = read::<u8>(p);
                        let (sa, da) = (slots::variant_arm(s, tag)?, slots::variant_arm(d, tag)?);
                        if let Some(q) = present(p.add(VARIANT_PAYLOAD_OFFSET))? {
                            self.child(st, &f, 0, Step::Root, sa, da, q)?;
                        }
                    }
                }
                SerialType::Recur => {
                    return Err(MorlocError::Schema("back-reference resolves to a back-reference".to_string()));
                }
                SerialType::Nil
                | SerialType::Bool
                | SerialType::Sint8
                | SerialType::Sint16
                | SerialType::Sint32
                | SerialType::Sint64
                | SerialType::Uint8
                | SerialType::Uint16
                | SerialType::Uint32
                | SerialType::Uint64
                | SerialType::Float32
                | SerialType::Float64
                | SerialType::Int
                | SerialType::String
                | SerialType::Enum
                | SerialType::Table
                | SerialType::IFile
                | SerialType::OStream
                | SerialType::IStream => {}
            }
        }
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::json;
    use crate::schema::parse_schema;

    fn narrow(v: &str, src: &str, dst: &str) -> Result<(), String> {
        let (s, d) = (parse_schema(src).unwrap(), parse_schema(dst).unwrap());
        let p = json::read_json_with_schema(v, &s).unwrap();
        check_narrow(p as *const u8, &s, &d).map_err(|e| e.to_string())
    }

    #[test]
    fn a_sequence_narrows_when_every_byte_is_a_symbol() {
        let _shm = crate::init_test_shm();
        assert!(narrow("\"GATTACA\"", "aA5ACGNT", "aA4ACGT").is_ok());
        let e = narrow("\"GATNACA\"", "aA5ACGNT", "aA4ACGT").unwrap_err();
        assert!(e.contains("0x4E 'N' at [3] "), "{e}");
    }

    #[test]
    fn text_and_bytes_narrow_to_a_sequence() {
        let _shm = crate::init_test_shm();
        assert!(narrow("\"GAT\"", "s", "aA4ACGT").is_ok());
        assert!(narrow("\"GAx\"", "s", "aA4ACGT").unwrap_err().contains("at [2] "));
        assert!(narrow("[71,65]", "au1", "aA4ACGT").is_ok());
        assert!(narrow("[71,0]", "au1", "aA4ACGT").unwrap_err().contains("0x00"));
    }

    #[test]
    fn a_single_symbol_and_nested_values_are_checked() {
        let _shm = crate::init_test_shm();
        assert!(narrow("\"N\"", "A5ACGNT", "A4ACGT").unwrap_err().contains("0x4E"));
        assert!(narrow("[\"AC\",[\"G\",\"T\"]]", "t2aA5ACGNTaaA5ACGNT", "t2aA4ACGTaaA4ACGT").is_ok());
        let e = narrow("[\"AC\",[\"G\",\"TN\"]]", "t2aA5ACGNTaaA5ACGNT", "t2aA4ACGTaaA4ACGT").unwrap_err();
        assert!(e.contains(" at .1[1][1] "), "{e}");
        assert!(narrow("null", "?aA5ACGNT", "?aA4ACGT").is_ok());
        assert!(narrow("\"N\"", "?aA5ACGNT", "?aA4ACGT").is_err());
    }

    #[test]
    fn a_failure_names_its_place_past_earlier_deep_values() {
        let _shm = crate::init_test_shm();
        let s = "aaaA5ACGNT";
        let d = "aaaA4ACGT";
        let e = narrow("[[\"A\",\"CC\"],[\"G\"],[\"T\",\"AN\"]]", s, d).unwrap_err();
        assert!(e.contains(" at [2][1][1] "), "{e}");
        let e = narrow("{\"x\":1,\"seq\":\"AN\"}", "m21xi43seqaA5ACGNT", "m21xi43seqaA4ACGT").unwrap_err();
        assert!(e.contains(" at .seq[1] "), "{e}");
    }

    #[test]
    fn leaves_that_are_not_alphabets_are_not_checked() {
        let _shm = crate::init_test_shm();
        assert!(narrow("[1,\"AN\"]", "t2i4aA5ACGNT", "t2i4aA5ACGNT").is_ok());
    }
}
