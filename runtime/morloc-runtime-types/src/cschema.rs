//! C-compatible Schema type for FFI. Lives in the types crate so both
//! libmorloc.so and morloc-nexus reference the same canonical layout.

use std::ffi::{c_char, CStr, CString};
use std::ptr;

use crate::error::MorlocError;
use crate::publish_once::PublishOnce;
use std::sync::Arc;

use crate::schema::{schema_to_string, Schema, SchemaRoot, SerialType};

/// C-compatible Schema struct matching the C `Schema` layout.
///
/// `name` is appended at the end of the struct so older C consumers that
/// only memcpy/sizeof a header up through `keys` keep working; the only
/// callers that need it are the new recursive-schema paths. The C
/// `Schema` definition in morloc.h must keep the same field order.
#[repr(C)]
pub struct CSchema {
    pub serial_type: u32,
    pub size: usize,
    pub width: usize,
    pub offsets: *mut usize,
    pub hint: *mut c_char,
    pub parameters: *mut *mut CSchema,
    pub keys: *mut *mut c_char,
    /// Named-schema declaration name (set on the outer node of a
    /// `&<klen><name>X` form) or back-reference target name (set on
    /// every Recur node). NULL on all other schemas.
    pub name: *mut c_char,
    /// Layout facts, computed here once so no language recomputes them.
    pub alignment: usize,
    pub data_alignment: usize,
    pub fixed_width: bool,
    /// The runtime's own forms of this schema, built on first use (INIT-3).
    pub converted: PublishOnce<Converted>,
}

/// A schema as the runtime reads it, and as packet metadata writes it.
pub struct Converted {
    form: Form,
    text: PublishOnce<Result<String, String>>,
}

enum Form {
    /// A copy of a mirror the runtime did not build from a root.
    Owned(Schema),
    /// A node of `root`'s tree.
    View { root: Arc<SchemaRoot>, node: *const Schema },
}

impl Converted {
    pub fn schema(&self) -> &Schema {
        match &self.form {
            Form::Owned(s) => s,
            // SAFETY: `node` is a node of the tree of the `root` held beside it.
            Form::View { node, .. } => unsafe { &**node },
        }
    }

    /// The root this node is the top of, if any.
    pub fn root(&self) -> Option<&Arc<SchemaRoot>> {
        match &self.form {
            Form::View { root, node } if std::ptr::eq(*node, root.tree()) => Some(root),
            Form::View { .. } | Form::Owned(_) => None,
        }
    }

    /// The text a writer writes for this schema: a root's stored text, or
    /// for any other node its rendering, built on first use (INIT-3).
    pub fn text(&self) -> Result<&str, MorlocError> {
        if let Some(root) = self.root() {
            return Ok(root.text());
        }
        match self.text.get_or_init(|| schema_to_string(self.schema()).map_err(|e| e.to_string())) {
            Ok(t) => Ok(t),
            Err(e) => Err(MorlocError::Schema(e.clone())),
        }
    }
}

/// Parse a pool's compiled table: one root per `(concrete, general)`
/// entry, each with its C mirror. With `check`, an entry whose written
/// text is not the rendering of its tree is refused.
pub fn schema_table(entries: &[(&str, Option<&str>)], check: bool) -> Result<Vec<*mut CSchema>, MorlocError> {
    let mut out = Vec::with_capacity(entries.len());
    for (i, (concrete, general)) in entries.iter().enumerate() {
        match SchemaRoot::compiled(concrete, *general).and_then(|root| checked(root, check)) {
            Ok(root) => out.push(CSchema::from_root(&root)),
            Err(e) => {
                // SAFETY: each pointer came from `from_root` above.
                out.into_iter().for_each(|cs| unsafe { CSchema::free(cs) });
                return Err(MorlocError::Schema(format!("schema table entry {i}: {e}")));
            }
        }
    }
    Ok(out)
}

/// The release check's switch, read where a pool's table is built
/// (FORK-11: the pool writes no environment, so the read races no writer).
pub fn check_schema_text() -> Result<bool, MorlocError> {
    crate::env::TEST_CHECK_SCHEMA_TEXT.get().map_err(|e| MorlocError::Schema(e.to_string()))
}

fn checked(root: Arc<SchemaRoot>, check: bool) -> Result<Arc<SchemaRoot>, MorlocError> {
    if check {
        let rendered = schema_to_string(root.tree())?;
        if rendered != root.text() {
            return Err(MorlocError::Schema(format!(
                "stored schema text {:?} is not the rendering {rendered:?} of its tree",
                root.text()
            )));
        }
    }
    Ok(root)
}

impl CSchema {
    pub fn from_rust(schema: &Schema) -> *mut CSchema {
        CSchema::mirror(schema, None)
    }

    /// The C mirror of `root`, every node holding its view of the root's
    /// tree.
    pub fn from_root(root: &Arc<SchemaRoot>) -> *mut CSchema {
        CSchema::mirror(root.tree(), Some(root))
    }

    fn mirror(schema: &Schema, root: Option<&Arc<SchemaRoot>>) -> *mut CSchema {
        let cs = Box::new(CSchema {
            serial_type: schema.serial_type as u32,
            size: schema.size,
            width: schema.width,
            offsets: if schema.offsets.is_empty() {
                ptr::null_mut()
            } else {
                let mut v = schema.offsets.clone().into_boxed_slice();
                let p = v.as_mut_ptr();
                std::mem::forget(v);
                p
            },
            hint: match &schema.hint {
                Some(s) => CString::new(s.as_str()).unwrap_or_default().into_raw(),
                None => ptr::null_mut(),
            },
            parameters: if schema.parameters.is_empty() {
                ptr::null_mut()
            } else {
                let mut ptrs: Vec<*mut CSchema> = schema
                    .parameters
                    .iter()
                    .map(|p| CSchema::mirror(p, root))
                    .collect();
                let p = ptrs.as_mut_ptr();
                std::mem::forget(ptrs);
                p
            },
            keys: if schema.keys.is_empty() {
                ptr::null_mut()
            } else {
                let mut ptrs: Vec<*mut c_char> = schema
                    .keys
                    .iter()
                    .map(|k| CString::new(k.as_str()).unwrap_or_default().into_raw())
                    .collect();
                let p = ptrs.as_mut_ptr();
                std::mem::forget(ptrs);
                p
            },
            name: match &schema.name {
                Some(s) => CString::new(s.as_str()).unwrap_or_default().into_raw(),
                None => ptr::null_mut(),
            },
            alignment: schema.alignment(),
            data_alignment: schema.array_data_alignment(),
            fixed_width: schema.is_fixed_width(),
            converted: PublishOnce::new(),
        });
        if let Some(root) = root {
            cs.converted.get_or_init(|| Converted {
                form: Form::View { root: root.clone(), node: schema },
                text: PublishOnce::new(),
            });
        } else if schema.storage.is_some() {
            cs.converted.get_or_init(|| Converted { form: Form::Owned(schema.clone()), text: PublishOnce::new() });
        }
        Box::into_raw(cs)
    }

    /// The runtime's forms of a schema, converted once per schema node and
    /// freed with it.
    ///
    /// # Safety
    /// `cs` must be a valid, non-null pointer returned by `from_rust`, and
    /// the result must not be used after `cs` is freed.
    pub unsafe fn converted<'a>(cs: *const CSchema) -> &'a Converted {
        (*cs).converted.get_or_init(|| Converted { form: Form::Owned(CSchema::to_rust(cs)), text: PublishOnce::new() })
    }

    /// The runtime's tree of a schema node.
    ///
    /// # Safety
    /// As for `converted`.
    pub unsafe fn tree<'a>(cs: *const CSchema) -> &'a Schema {
        CSchema::converted(cs).schema()
    }

    /// The root `cs` is the top of, or `None` for a part or a mirror not
    /// built from a root.
    ///
    /// # Safety
    /// As for `converted`.
    pub unsafe fn root<'a>(cs: *const CSchema) -> Option<&'a Arc<SchemaRoot>> {
        (*cs).converted.get().and_then(Converted::root)
    }

    /// Convert a C-allocated CSchema to a Rust Schema by deep-copying all data.
    ///
    /// # Safety
    /// `cs` must be null or a valid pointer to a CSchema allocated by `from_rust`
    /// or equivalent C code. All child pointers must be valid for `cs.size` entries.
    pub unsafe fn to_rust(cs: *const CSchema) -> Schema {
        if cs.is_null() {
            return Schema::primitive(SerialType::Nil);
        }
        let cs = &*cs;
        if let Some(converted) = cs.converted.get() {
            return converted.schema().clone();
        }
        // SAFETY: SerialType is #[repr(u32)] and cs.serial_type was set from a valid SerialType.
        let serial_type = SerialType::from_u32(cs.serial_type)
            .unwrap_or_else(|| panic!("C schema has unknown kind tag {}", cs.serial_type));
        // FMT-12: `mirror` gives every handle node its converted form, which holds its storage.
        if matches!(serial_type, SerialType::IFile | SerialType::OStream | SerialType::IStream) {
            crate::panic::fatal("a stream handle schema node has no storage root");
        }

        let offsets = if cs.offsets.is_null() || cs.size == 0 {
            Vec::new()
        } else {
            let n = match serial_type {
                SerialType::Tuple | SerialType::Map => cs.size,
                // An array has one offset iff it has a fixed length.
                SerialType::Array => 1,
                SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum => 0,
            };
            if n > 0 {
                std::slice::from_raw_parts(cs.offsets, n).to_vec()
            } else {
                Vec::new()
            }
        };

        let parameters = if cs.parameters.is_null() || cs.size == 0 {
            Vec::new()
        } else {
            (0..cs.size)
                .map(|i| CSchema::to_rust(*cs.parameters.add(i)))
                .collect()
        };

        let keys = if cs.keys.is_null() || cs.size == 0 {
            Vec::new()
        } else {
            (0..cs.size)
                .filter_map(|i| {
                    let p = *cs.keys.add(i);
                    if p.is_null() { None }
                    else { Some(CStr::from_ptr(p).to_string_lossy().into_owned()) }
                })
                .collect()
        };

        let hint = if cs.hint.is_null() {
            None
        } else {
            Some(CStr::from_ptr(cs.hint).to_string_lossy().into_owned())
        };

        let name = if cs.name.is_null() {
            None
        } else {
            Some(CStr::from_ptr(cs.name).to_string_lossy().into_owned())
        };

        Schema {
            serial_type,
            size: cs.size,
            width: cs.width,
            offsets,
            hint,
            parameters,
            keys,
            name,
            storage: None,
        }
    }

    /// Free a CSchema and all its children (same logic as ffi::free_schema).
    ///
    /// # Safety
    /// `schema` must be null or a valid pointer previously returned by `from_rust`.
    pub unsafe fn free(schema: *mut CSchema) {
        if schema.is_null() { return; }
        let cs = Box::from_raw(schema);
        // SAFETY: cs.serial_type was set from a valid SerialType in from_rust.
        let st = SerialType::from_u32(cs.serial_type)
            .unwrap_or_else(|| panic!("C schema has unknown kind tag {}", cs.serial_type));
        if !cs.offsets.is_null() {
            let n = match st {
                SerialType::Tuple | SerialType::Map => cs.size,
                // An array has one offset iff it has a fixed length.
                SerialType::Array => 1,
                SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum => 0,
            };
            if n > 0 { let _ = Vec::from_raw_parts(cs.offsets, n, n); }
        }
        if !cs.hint.is_null() { let _ = CString::from_raw(cs.hint); }
        if !cs.parameters.is_null() && cs.size > 0 {
            let ptrs = Vec::from_raw_parts(cs.parameters, cs.size, cs.size);
            for p in ptrs { CSchema::free(p); }
        }
        if !cs.keys.is_null() && cs.size > 0 {
            let ptrs = Vec::from_raw_parts(cs.keys, cs.size, cs.size);
            for p in ptrs { if !p.is_null() { let _ = CString::from_raw(p); } }
        }
        if !cs.name.is_null() { let _ = CString::from_raw(cs.name); }
    }
}

/// True when the top-level wire value under `ptr` is "null-ish": either
/// Unit (Nil) or an Optional whose leading RelPtr is RELNULL. Reads two
/// values total (the schema discriminant and, for Optional, one RelPtr);
/// no tree walk, no allocation. Nested null inside a container is not
/// detected -- that would lose structural information.
///
/// # Safety
/// `schema` must be a valid CSchema pointer. `ptr` must point at the
/// voidstar wire form for that schema (only read for Optional).
pub unsafe fn is_top_null(schema: *const CSchema, ptr: *const u8) -> bool {
    if schema.is_null() {
        return false;
    }
    match SerialType::from_u32((*schema).serial_type) {
        Some(SerialType::Nil) => true,
        Some(SerialType::Optional) => {
            let relptr = *(ptr as *const crate::shm_types::RelPtr);
            relptr == crate::shm_types::RELNULL
        }
        Some(
            SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32
            | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32
            | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String
            | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Int
            | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream
            | SerialType::IStream | SerialType::Enum | SerialType::Variant,
        )
        | None => false,
    }
}

#[cfg(test)]
mod layout_field_tests {
    use super::*;
    use crate::schema::{parse_schema, SchemaRoot};
    use std::sync::Arc;

    /// FMT-12: a handle node's copy keeps the root of its storage rather
    /// than parsing the storage text again.
    #[test]
    fn a_handle_copied_from_its_mirror_keeps_its_storage_root() {
        let rs = parse_schema("t2F3ai4s").unwrap();
        let stored = crate::schema::handle_storage(&rs.parameters[0]).unwrap();
        let root = SchemaRoot::parse("t2F3ai4s").unwrap();
        unsafe {
            let owned = CSchema::from_rust(&rs);
            let copy = CSchema::to_rust(owned);
            assert!(Arc::ptr_eq(crate::schema::handle_storage(&copy.parameters[0]).unwrap(), stored));
            let node = *(*owned).parameters;
            let part = CSchema::to_rust(node);
            assert!(Arc::ptr_eq(crate::schema::handle_storage(&part).unwrap(), stored));
            CSchema::free(owned);
            let viewed = CSchema::from_root(&root);
            let part = CSchema::to_rust(*(*viewed).parameters);
            let in_root = crate::schema::handle_storage(&root.tree().parameters[0]).unwrap();
            assert!(Arc::ptr_eq(crate::schema::handle_storage(&part).unwrap(), in_root));
            CSchema::free(viewed);
        }
    }

    #[test]
    fn a_schema_node_is_converted_once_and_freed_with_it() {
        for s in ["s", "ai8", "aai8", "t2t2i8i8ai8"] {
            let rs = parse_schema(s).unwrap();
            let cs = CSchema::from_rust(&rs);
            unsafe {
                let a = CSchema::converted(cs) as *const Converted;
                let b = CSchema::converted(cs) as *const Converted;
                assert_eq!(a, b, "{s}: converted twice");
                assert_eq!((*a).text().unwrap(), schema_to_string(&rs).unwrap(), "{s}: text");
                assert_eq!((*a).text().unwrap().as_ptr(), (*b).text().unwrap().as_ptr(), "{s}: text built twice");
                assert_eq!(schema_to_string((*a).schema()).unwrap(), schema_to_string(&rs).unwrap(), "{s}: schema");
                CSchema::free(cs);
            }
        }
    }

    /// A mirror of a root is built with every node's runtime form in place,
    /// each a view into the root's one tree: nothing is converted or copied
    /// on use, and only the mirror's top node has the root's text.
    #[test]
    fn a_root_mirror_views_the_root_tree_at_every_node() {
        unsafe fn check(cs: *const CSchema, node: &Schema, s: &str) {
            assert!((*cs).converted.get().is_some(), "{s}: a node is converted lazily");
            assert!(std::ptr::eq(CSchema::tree(cs), node), "{s}: a node is not a view of the root tree");
            assert!(CSchema::root(cs).is_none(), "{s}: a part has a root");
            for (i, p) in node.parameters.iter().enumerate() {
                check(*(*cs).parameters.add(i), p, s);
            }
        }
        for (s, written) in [
            ("i8", "i8"),
            ("m24names1xi4", "m24names1xi4"),
            ("<x>&4Rose<list>a^4Rose", "&11a^11"),
            ("&4Treev24Leaf04Node3i8^4Tree^4Tree", "&4Treev24Leaf04Node3i8^4Tree^4Tree"),
            ("aai8", "aai8"),
        ] {
            let root = SchemaRoot::compiled(s, Some(written)).unwrap();
            let cs = CSchema::from_root(&root);
            unsafe {
                assert!((*cs).converted.get().is_some(), "{s}: the root is converted lazily");
                assert!(std::ptr::eq(CSchema::tree(cs), root.tree()), "{s}: the root is not a view");
                assert!(CSchema::root(cs).is_some_and(|r| Arc::ptr_eq(r, &root)), "{s}: no root");
                assert_eq!(CSchema::converted(cs).text().unwrap(), written, "{s}: written text");
                for (i, p) in root.tree().parameters.iter().enumerate() {
                    check(*(*cs).parameters.add(i), p, s);
                }
                CSchema::free(cs);
            }
            assert_eq!(Arc::strong_count(&root), 1, "{s}: the mirror outlives its free");
        }
    }

    #[test]
    fn a_table_entry_writes_its_hint_free_text() {
        let table = schema_table(&[("<x>&4Rose<list>a^4Rose", Some("&11a^11")), ("i4", None)], false).unwrap();
        assert_eq!(table.len(), 2);
        unsafe {
            assert_eq!(CSchema::converted(table[0]).text().unwrap(), "&11a^11");
            assert_eq!(CSchema::converted(table[1]).text().unwrap(), "i4");
            assert_eq!((*table[0]).hint.is_null(), false, "the tree is the hinted one");
            let again = CSchema::tree(table[0]) as *const Schema;
            assert!(std::ptr::eq(CSchema::tree(table[0]), again));
            for cs in table { CSchema::free(cs) }
        }
        assert!(schema_table(&[("i4", Some("i8"))], false).is_err());
    }

    /// With the release check, a table whose written text is not the
    /// rendering of its tree is refused when it is built.
    #[test]
    fn the_text_check_refuses_a_table_whose_text_is_not_the_rendering() {
        let entry = [("a&4Rose<list>aa^4Rose", Some("a&4Roseaa^4Rose"))];
        let table = schema_table(&entry, false).unwrap();
        unsafe {
            assert_eq!(CSchema::converted(table[0]).text().unwrap(), "a&4Roseaa^4Rose");
            CSchema::free(table[0]);
        }
        assert!(schema_table(&entry, true).is_err());
        for cs in schema_table(&[("&11<list>a^11", Some("&11a^11"))], true).unwrap() {
            unsafe { CSchema::free(cs) }
        }
    }

    /// Asking a mirror not built from a root for its root converts nothing.
    #[test]
    fn a_mirror_not_built_from_a_root_has_no_root_and_stays_unconverted() {
        let cs = CSchema::from_rust(&parse_schema("m11xi4").unwrap());
        unsafe {
            assert!(CSchema::root(cs).is_none());
            assert!((*cs).converted.get().is_none(), "root() converted the mirror");
            CSchema::free(cs);
        }
    }

    /// The layout facts a C schema carries are the runtime's own, at every
    /// node, so no language needs rules of its own to lay values out.
    #[test]
    fn layout_fields_match_the_runtime_at_every_node() {
        fn check(cs: *const CSchema, rs: &Schema, s: &str) {
            unsafe {
                assert_eq!((*cs).alignment, rs.alignment(), "{s}: alignment");
                assert_eq!((*cs).data_alignment, rs.array_data_alignment(), "{s}: data alignment");
                assert_eq!((*cs).fixed_width, rs.is_fixed_width(), "{s}: fixed width");
                for (i, p) in rs.parameters.iter().enumerate() {
                    check(*(*cs).parameters.add(i), p, s);
                }
            }
        }
        for s in [
            "b", "u1", "i2", "i4", "f4", "i8", "f8", "j", "s", "z", "?b", "?i4", "e22E02E1",
            "m11ab", "m21ab1bu1", "t2bb", "t2b?b", "t2si4", "v21A1b1B0", "v21A2b?b1B0",
            "ab", "a?i4", "at2b?b", "F2aj", "at2u1f8", "&4Treev24Leaf04Node3i8^4Tree^4Tree",
        ] {
            let rs = parse_schema(s).unwrap();
            let cs = CSchema::from_rust(&rs);
            check(cs, &rs, s);
            unsafe { CSchema::free(cs) };
        }
    }
}
