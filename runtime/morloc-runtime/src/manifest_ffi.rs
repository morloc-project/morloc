//! C ABI wrappers for manifest parsing and discovery JSON.
//!
//! This file mirrors the manifest data model into raw `#[repr(C)]`
//! structs that the daemon and slurm subsystems read via FFI from C
//! code. It is **not** the canonical Rust deserializer of the manifest
//! schema -- that lives in
//! `runtime/morloc-nexus/src/manifest.rs`, which has full doc
//! comments describing the v2 manifest schema, every field's purpose,
//! and which slots are reserved for future expansion.
//!
//! The split exists for two reasons:
//!
//! 1. **C ABI stability.** The C structs here have the original v1
//!    field layout (flat `arg_schemas`, `return_schema`, `return_type`,
//!    `return_desc`, `build_dir`, `version`) so that downstream C
//!    callers (the daemon, the slurm bridge, any third-party FFI
//!    consumers) don't break when the JSON schema evolves. The
//!    `parse_manifest` function below reads the new v2 JSON shape and
//!    populates these legacy C struct fields, acting as a translation
//!    layer.
//!
//! 2. **Build-time decoupling.** The morloc-runtime crate needs to
//!    consume manifests without depending on the morloc-nexus crate.
//!    Sharing a Rust-level data model would create a circular
//!    dependency between the two crates.
//!
//! When the v2 schema gains new fields (constraints, metadata, etc.),
//! the canonical Rust model in `morloc-nexus/src/manifest.rs` is
//! updated first. This file gets new C struct fields only when a C-side
//! consumer needs them; otherwise the new JSON keys are silently
//! ignored here, which is the correct forward-compatible behavior.

use crate::ffi::c_root;
use std::ffi::{c_char, c_void, CStr, CString};
use std::ptr;

use crate::cschema::CSchema;
use crate::error::{clear_errmsg, set_errmsg, MorlocError};

// -- C-compatible types matching eval.h ---------------------------------------

#[repr(C)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum MorlocExpressionType {
    Dat = 0,
    App = 1,
    Lam = 2,
    Bnd = 3,
    Pat = 4,
    Fmt = 5,
    Show = 6,
    Read = 7,
    Hash = 8,
    Save = 9,
    Load = 10,
    Map = 11,
    // IFile/IStream/OStream handle intrinsics.
    Open = 12,        // path -> handle (i64). Kind byte selects IFile/IStream/OStream.
    Close = 13,       // handle -> () (just bumps registry generation).
    FSchema = 14,     // path -> schema string.
    FLength = 15,     // handle -> Int total element count.
    IFileWalk = 16,   // handle + path string + DFS-ordered runtime args -> value.
                      // Unified IFile pattern walker; the path encodes the
                      // walk chain (".[]", ".[:]", ".1.foo", etc.) and the
                      // args list carries bracket bounds.
    Next = 17,        // IStream handle -> [a]. Materialise current sub-packet
                      // and advance the cursor; empty list at EOF.
    Stream = 18,      // IFile handle -> IStream handle. Derive a forward-only
                      // IStream bound to the same path.
    OpenOStream = 19, // schema_str + path -> OStream handle (typed open).
    Write = 20,       // (level, value, handle) -> (). Emit one sub-packet
                      // of element-list type [a] to the OStream.
    Append = 21,      // schema_str + path -> OStream handle (append mode).
    Concat = 22,      // [paths] + dest -> (). Byte-level stream concat.
    Flush = 23,       // handle -> (). Force buffered writes out as a sub-packet.
    Stdin = 24,       // schema_str -> IStream handle bound to fd 0 (nexus-owned).
    Stdout = 25,      // schema_str -> OStream handle bound to fd 1 (nexus-owned).
    Stderr = 26,      // schema_str -> OStream handle bound to fd 2 (nexus-owned).
    Throw = 27,       // msg (Str expr) -> raises MorlocError with the message.
                      // Never returns; the return schema is a sentinel "z".
    Try = 28,         // body -> Try Str a. Evaluate the body; a user throw
                      // becomes the Err arm, anything else propagates.
    If = 29,          // (cond, then, else) -> value. Evaluate cond (a Bool);
                      // materialize the taken branch into the caller's dest.
    StreamLayout = 30, // IFile handle -> [(U64,U64,U64)]. Per-sub-packet layout
                       // (element_offset, element_count, uncompressed_size);
                       // DATA packet -> single triple; empty stream -> [].
    TagTest = 31,      // (subject) + a tag -> Bool. Answered in the nexus:
                       // the tag is a byte it already holds, so a pattern
                       // match needs no pool dispatch.
    CtorField = 32,    // (subject) + a tag and index -> field. Reads one field
                       // out of a `data` value whose arm a guarding tag test
                       // has established.
    CtorMake = 33,     // fields + a tag -> a `data` value. Builds the
                       // tagged-pointer form from the arm's field values.
    ListLenTest = 34,  // (list) + a length -> Bool. Answered in the nexus,
                       // like TagTest, from the Array header it already holds.
    Equal = 35,        // (a, b) -> Bool: the two values are equal (@eq).
    LessEq = 36,       // (a, b) -> Bool: a orders before or with b (@le).
    Cond = 37,         // n (test, value) arms + else -> value: the value of
                       // the first arm whose test holds (EMIT-5).
    Chain = 38,        // n operands -> Bool: `&&` or `||` over them, each
                       // evaluated only while the chain is undecided (EMIT-5).
    Lets = 39,         // n lets + body -> value: a run of lets (EMIT-5).
    Widen = 40,        // (value) -> the value read as a type of its layout (INTR-10).
    Narrow = 41,       // (value) -> the same, once each alphabet byte is checked (INTR-11).
}

#[repr(C)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum MorlocAppExpressionType {
    Pattern = 0,
    Lambda = 1,
    Format = 2,
}

#[repr(C)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum MorlocPatternType {
    ByKey = 0,
    ByIndex = 1,
    End = 2,
    // Bracket patterns: leaf pattern types whose meaning is entirely
    // determined by the variant. The pattern node carries no selectors
    // or field indices; arity is decided by the surrounding App node
    // (BracketIndex = 2 args, BracketSlice = 4 args).
    BracketIndex = 3,
    BracketSlice = 4,
}

#[repr(C)]
pub union PatternFields {
    pub indices: *mut usize,
    pub keys: *mut *mut c_char,
}

#[repr(C)]
pub struct MorlocPattern {
    pub ptype: MorlocPatternType,
    pub size: usize,
    pub fields: PatternFields,
    pub selectors: *mut *mut MorlocPattern,
}

// Length-aware string literal payload. The `data` buffer is NOT
// NUL-terminated and may contain interior NULs. Mirrors C
// `morloc_string_t` in runtime/include/morloc.h.
#[repr(C)]
pub struct MorlocString {
    pub data: *mut c_char,
    pub size: usize,
}

#[repr(C)]
pub union Primitive {
    // BigInt "j" decimal-string only (no interior NUL, plain C-string).
    pub s: *mut c_char,
    // Str literals carry length explicitly to preserve interior NULs.
    pub str: *mut MorlocString,
    pub z: u8,
    pub b: bool,
    pub i1: i8,
    pub i2: i16,
    pub i4: i32,
    pub i8_: i64,
    pub u1: u8,
    pub u2: u16,
    pub u4: u32,
    pub u8_: u64,
    pub f4: f32,
    pub f8: f64,
}

#[repr(C)]
pub struct MorlocDataArray {
    pub schema: *mut CSchema,
    pub size: usize,
    pub values: *mut *mut MorlocExpression,
}

// Primitive contains a pointer (s: *mut c_char), so DataUnion uses ManuallyDrop
#[repr(C)]
pub union DataUnion {
    pub lit_val: std::mem::ManuallyDrop<Primitive>,
    pub tuple_val: *mut *mut MorlocExpression,
    pub array_val: *mut MorlocDataArray,
    pub voidstar: *mut c_void,
}

#[repr(C)]
pub struct MorlocData {
    pub is_voidstar: bool,
    pub data: DataUnion,
}

#[repr(C)]
pub union AppFunction {
    pub pattern: *mut MorlocPattern,
    pub lambda: *mut MorlocLamExpression,
    // Length-aware literal pieces for string interpolation. Aliases
    // ExprUnion.interpolation, which carries the same MorlocString**
    // layout from the Fmt expression node.
    pub fmt: *mut *mut MorlocString,
}

#[repr(C)]
pub struct MorlocAppExpression {
    pub atype: MorlocAppExpressionType,
    pub function: AppFunction,
    pub args: *mut *mut MorlocExpression,
    pub nargs: usize,
}

#[repr(C)]
pub struct MorlocLamExpression {
    pub nargs: usize,
    pub args: *mut *mut c_char,
    pub body: *mut MorlocExpression,
}

#[repr(C)]
pub struct MorlocSaveExpression {
    pub format: *mut c_char,
    // zstd compression-level expression (0-9). Only consulted when
    // `format` is "voidstar"; codegen emits a literal 0 for the other
    // formats so the layout stays uniform.
    pub level: *mut MorlocExpression,
    pub value: *mut MorlocExpression,
    pub path: *mut MorlocExpression,
}

// Pure-morloc list map. `func` is a MorlocExpression with etype == Lam and
// exactly one parameter; `list` is an expression evaluating to an Array.
// The evaluator allocates an output Array sized by list.size * b_width,
// where b_width comes from the surrounding Map node's schema.parameters[0].
#[repr(C)]
pub struct MorlocMapExpression {
    pub func: *mut MorlocExpression,
    pub list: *mut MorlocExpression,
}

// A constructor-pattern tag test: a `data` value and the tag it must
// carry. The tag is DATA rather than a second expression, because a
// payload-bearing constructor is a function into its type and so has no
// value to materialize and compare against.
// See MorlocExpressionType::TagTest.
#[repr(C)]
pub struct MorlocTagTestExpression {
    pub subject: *mut MorlocExpression,
    pub tag: u8,
}

// @catch: two-child expression carrying a fallible and a fallback.
// The eval handler runs the fallible into a scratch buffer, memcpy's
// on success, evaluates fallback into dest on failure.
// A constructor-field projection: the value, the arm its tag selects, and
// which field of that arm to read. Emitted only under a passing tag test.
#[repr(C)]
pub struct MorlocCtorFieldExpression {
    pub subject: *mut MorlocExpression,
    pub tag: u8,
    pub index: u32,
}

// A list-pattern length test: a list and the length it must have.
// See MorlocExpressionType::ListLenTest.
#[repr(C)]
pub struct MorlocListLenTestExpression {
    pub subject: *mut MorlocExpression,
    pub length: usize,
}

// Constructing a payload-bearing `data` value: the arm's tag and one
// expression per field. The arm's schema describes the fields as a tuple,
// which is what the payload is written as.
#[repr(C)]
pub struct MorlocCtorMakeExpression {
    pub fields: *mut *mut MorlocExpression,
    pub nfields: usize,
    pub tag: u8,
}

// Pure-nexus conditional: evaluate `cond` (a Bool) and materialize the taken
// branch into the caller's dest. `then_branch` and `else_branch` share the
// result type (and schema) with the If node.
#[repr(C)]
pub struct MorlocIfExpression {
    pub cond: *mut MorlocExpression,
    pub then_branch: *mut MorlocExpression,
    pub else_branch: *mut MorlocExpression,
}

// IFile-family handle intrinsics.
#[repr(C)]
pub struct MorlocOpenExpression {
    pub kind: u8,
    pub path: *mut MorlocExpression,
}

#[repr(C)]
pub struct MorlocIFileWalkExpression {
    pub handle: *mut MorlocExpression,
    // Compile-time-resolved walk-step path (".[]", ".[:]", ".1.foo", etc.).
    // Owned by the expression; freed at expression destruction.
    pub path: *mut c_char,
    // DFS-ordered runtime args (bracket-index consumes 1, bracket-slice
    // consumes 3). Each arg is itself a MorlocExpression that evaluates
    // to an `?Int64`-shaped value (presence flag + i64 value).
    pub args: *mut *mut MorlocExpression,
    pub n_args: u64,
}

// A zeroed array of `n` pointers (at least one slot).
unsafe fn ptr_array<T>(n: usize) -> Result<*mut *mut T, MorlocError> {
    let arr = libc::calloc(n.max(1), std::mem::size_of::<*mut T>()) as *mut *mut T;
    if arr.is_null() {
        return Err(MorlocError::Other("out of memory building an expression".into()));
    }
    Ok(arr)
}

// The lets of a JSON "binds" array; null when there are none.
unsafe fn build_binds(je: Option<&serde_json::Value>) -> Result<*mut MorlocBinds, MorlocError> {
    let binds = match je.and_then(|v| v.as_array()) {
        Some(bs) if !bs.is_empty() => bs,
        _ => return Ok(ptr::null_mut()),
    };
    let n = binds.len();
    let names = ptr_array::<c_char>(n)?;
    let values = ptr_array::<MorlocExpression>(n)?;
    for (i, b) in binds.iter().enumerate() {
        let name = b.get("name").and_then(|v| v.as_str()).ok_or_else(|| {
            MorlocError::Other("a let is missing its name".into())
        })?;
        *names.add(i) = CString::new(name)
            .map_err(|_| MorlocError::Other("a let name holds a NUL".into()))?
            .into_raw();
        *values.add(i) = build_expr(b.get("value").unwrap_or(&serde_json::Value::Null))?;
    }
    let bx = libc::calloc(1, std::mem::size_of::<MorlocBinds>()) as *mut MorlocBinds;
    if bx.is_null() {
        return Err(MorlocError::Other("out of memory building an expression".into()));
    }
    (*bx).names = names;
    (*bx).values = values;
    (*bx).n = n as u64;
    Ok(bx)
}

// Lets in order: `values[i]` is bound to `names[i]` (EMIT-5).
#[repr(C)]
pub struct MorlocBinds {
    pub names: *mut *mut c_char,
    pub values: *mut *mut MorlocExpression,
    pub n: u64,
}

// A chain of guards (EMIT-5): `binds[i]`, `conds[i]` and `thens[i]` are one
// arm; an arm's lets scope over the rest of the chain.
#[repr(C)]
pub struct MorlocCondExpression {
    pub binds: *mut *mut MorlocBinds,
    pub conds: *mut *mut MorlocExpression,
    pub thens: *mut *mut MorlocExpression,
    pub n: u64,
    pub else_branch: *mut MorlocExpression,
}

// A chain of `&&` (is_and = 1) or `||` operands, each after its lets (EMIT-5).
#[repr(C)]
pub struct MorlocChainExpression {
    pub binds: *mut *mut MorlocBinds,
    pub args: *mut *mut MorlocExpression,
    pub n: u64,
    pub is_and: u8,
}

// A run of lets and the body they scope over (EMIT-5).
#[repr(C)]
pub struct MorlocLetsExpression {
    pub binds: *mut MorlocBinds,
    pub body: *mut MorlocExpression,
}

#[repr(C)]
pub union ExprUnion {
    pub app_expr: *mut MorlocAppExpression,
    pub lam_expr: *mut MorlocLamExpression,
    pub bnd_expr: *mut c_char,
    // Length-aware literal pieces for string interpolation.
    pub interpolation: *mut *mut MorlocString,
    pub pattern_expr: *mut MorlocPattern,
    pub data_expr: *mut MorlocData,
    pub unary_expr: *mut MorlocExpression,
    pub save_expr: *mut MorlocSaveExpression,
    pub map_expr: *mut MorlocMapExpression,
    pub tag_test_expr: *mut MorlocTagTestExpression,
    pub ctor_field_expr: *mut MorlocCtorFieldExpression,
    pub ctor_make_expr: *mut MorlocCtorMakeExpression,
    pub list_len_test_expr: *mut MorlocListLenTestExpression,
    pub if_expr: *mut MorlocIfExpression,
    // IFile-family expressions.
    pub open_expr: *mut MorlocOpenExpression,
    pub ifile_walk_expr: *mut MorlocIFileWalkExpression,
    pub cond_expr: *mut MorlocCondExpression,
    pub chain_expr: *mut MorlocChainExpression,
    pub lets_expr: *mut MorlocLetsExpression,
}

#[repr(C)]
pub struct MorlocExpression {
    pub etype: MorlocExpressionType,
    pub schema: *mut CSchema,
    pub expr: ExprUnion,
}

// -- C-ABI mirror of morloc-manifest v2 ---------------------------------------
//
// These #[repr(C)] structs are the in-memory layout that daemon_ffi /
// router_ffi / slurm_ffi consume via raw pointers. They mirror the
// shape of morloc_manifest's Rust types one-for-one (modulo C-string
// encoding) -- when the Rust schema gains a new field, it's added here
// too as a parallel C field. There is no longer any "translation" or
// reshape layer; parse_manifest below is a near-1:1 walker.
//
// Conventions:
// - C-string fields are owned by the manifest and freed by free_manifest.
// - Array fields use a (pointer, count) pair (e.g. desc + n_desc).
// - The "constraints" and "metadata" extension slots described in
//   morloc-manifest's docs are mirrored here so daemon-side constraint
//   enforcement can later read them without another C ABI break.
// - metadata is serialized as JSON text (`metadata_json`) because the
//   C side has no natural map type and the slot is reserved for now.

#[repr(C)]
pub struct ManifestBuild {
    pub path: *mut c_char,
    pub time: i64,
    pub morloc_version: *mut c_char,
}

#[repr(C)]
pub struct ManifestConstraint {
    /// Constraint discriminator (e.g. "kind", "min", "regex").
    pub ctype: *mut c_char,
    /// JSON-encoded payload for the constraint, or NULL when the
    /// constraint type carries no value (e.g. "non_empty").
    pub value_json: *mut c_char,
}

#[repr(C)]
pub struct ManifestPool {
    pub lang: *mut c_char,
    pub exec: *mut *mut c_char, // NULL-terminated
    pub socket: *mut c_char,
    /// JSON-encoded pool-level metadata. Reserved.
    pub metadata_json: *mut c_char,
    /// Whether this pool's language can carry a Str with interior NUL
    /// bytes. False means the runtime rejects NUL-bearing Strs at the
    /// boundary into this pool with a clear error. See lang.yaml's
    /// `allow_string_null` field for the canonical source.
    pub allow_string_null: bool,
}

#[repr(C)]
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ManifestArgKind {
    Pos = 0,
    Opt = 1,
    Flag = 2,
    Grp = 3,
}

#[repr(C)]
pub struct ManifestGrpEntry {
    pub key: *mut c_char,
    pub arg: *mut ManifestArg,
}

#[repr(C)]
pub struct ManifestArg {
    pub kind: ManifestArgKind,
    /// The root a value of this arg is read and written with (`b` for a
    /// flag, including a flag entry of a group), built once at load
    /// (FMT-12). NULL only for an option entry of a group, which has no
    /// schema of its own (the group's schema covers it).
    pub schema: *mut CSchema,
    /// User-facing type name. NULL for flags.
    pub type_desc: *mut c_char,
    pub metavar: *mut c_char,
    pub quoted: bool,
    pub short_opt: c_char,
    pub long_opt: *mut c_char,
    pub long_rev: *mut c_char,
    /// Short option flipping the flag the other way, or 0 when the
    /// reverse spelling declares no short name. Mirrors `short_opt`.
    pub short_rev: c_char,
    pub default_val: *mut c_char,
    /// NULL-terminated array of description lines.
    pub desc: *mut *mut c_char,
    pub n_desc: usize,
    /// Array of ManifestConstraint owned by this arg.
    pub constraints: *mut ManifestConstraint,
    pub n_constraints: usize,
    /// Group sub-fields (only meaningful when kind == Grp).
    pub grp_short: c_char,
    pub grp_long: *mut c_char,
    pub entries: *mut ManifestGrpEntry,
    pub n_entries: usize,
    /// JSON-encoded per-arg metadata. Reserved.
    pub metadata_json: *mut c_char,
}

#[repr(C)]
pub struct ManifestReturn {
    /// The root of the return value, built once at load (FMT-12).
    pub schema: *mut CSchema,
    pub type_desc: *mut c_char,
    pub desc: *mut *mut c_char,
    pub n_desc: usize,
    pub constraints: *mut ManifestConstraint,
    pub n_constraints: usize,
    pub metadata_json: *mut c_char,
    /// Media type of the return value (RFC 6838, e.g. `image/png`), from a
    /// `@mime` return type; null when untyped. Lets the daemon set an HTTP
    /// `Content-Type` and return raw bytes instead of JSON.
    pub mime: *mut c_char,
    /// The writer schema (WIRE-13) JSON writers write the value with; null
    /// when no `@encoding` reaches it.
    pub writer_schema: *mut c_char,
}

#[repr(C)]
pub struct ManifestCmdGroup {
    pub name: *mut c_char,
    pub desc: *mut *mut c_char,
    pub n_desc: usize,
    pub metadata_json: *mut c_char,
}

/// One terminal-action flag (`@render`/`@with`) on a parent command. Threaded
/// through so the daemon can resolve `?render=<flag>` (and the `@default`
/// terminal) to the synthesized entry command, and advertise the options in
/// `/discover`.
#[repr(C)]
pub struct ManifestTerminal {
    /// Short flag char, or `0` when there is none.
    pub short: c_char,
    /// Long flag name (e.g. `"png"`).
    pub long: *mut c_char,
    /// Name of the synthesized internal command carrying out this action.
    pub entry: *mut c_char,
    pub description: *mut c_char,
    pub render: bool,
    pub default: bool,
    /// How the handler consumes the output: 0 value, 1 gather, 2 stream,
    /// 3 fold (`morloc_manifest::ActionKind`).
    pub kind: u8,
}

#[repr(C)]
pub struct ManifestCommand {
    pub name: *mut c_char,
    pub is_pure: bool,
    pub mid: u32,
    pub pool_index: usize,
    pub needed_pools: *mut usize,
    pub n_needed_pools: usize,
    pub desc: *mut *mut c_char,
    pub n_desc: usize,
    pub args: *mut ManifestArg,
    pub n_args: usize,
    /// Return-value descriptor as a sub-struct (replaces v1's flat
    /// return_schema/return_type/return_desc fields).
    pub ret: ManifestReturn,
    pub constraints: *mut ManifestConstraint,
    pub n_constraints: usize,
    pub expr: *mut MorlocExpression,
    pub group: *mut c_char,
    pub metadata_json: *mut c_char,
    /// Terminal-action flags on this command. Empty for internal / synthesized
    /// entries and commands with no `@render`/`@with` atoms.
    pub terminals: *mut ManifestTerminal,
    pub n_terminals: usize,
    /// True for synthesized internal commands (e.g. `@render` entries): hidden
    /// from `/discover` but still callable by name.
    pub internal: bool,
    /// True when the command streams its output: a known stream type, or an
    /// action that consumes a stream.
    pub streams: bool,
}

#[repr(C)]
pub struct ManifestService {
    pub stype: *mut c_char,
    pub host: *mut c_char,
    pub port: i32,
    pub socket: *mut c_char,
    pub metadata_json: *mut c_char,
}

#[repr(C)]
pub struct Manifest {
    pub name: *mut c_char,
    pub build: ManifestBuild,
    pub pools: *mut ManifestPool,
    pub n_pools: usize,
    pub commands: *mut ManifestCommand,
    pub n_commands: usize,
    pub groups: *mut ManifestCmdGroup,
    pub n_groups: usize,
    pub service: *mut ManifestService,
    pub metadata_json: *mut c_char,
    /// When true, skip the runtime NUL-in-Str scan at cross-pool
    /// boundaries. Set by `morloc make --unsafe-skip-null-check`.
    pub unsafe_skip_null_check: bool,
    /// The parsed manifest this one was built from.
    pub rust: *mut morloc_manifest::Manifest,
}

impl Manifest {
    /// The parsed manifest, for what the C view leaves out (argument keys,
    /// shapes, defaults). None for a manifest not built by `parse_manifest`.
    pub unsafe fn parsed(&self) -> Option<&morloc_manifest::Manifest> {
        self.rust.as_ref()
    }

    /// Find a command by name (linear scan; manifests are small). Skips
    /// null-named entries defensively. Single source for the by-name lookups
    /// the daemon dispatch, render resolution, and discovery all need.
    pub unsafe fn command_by_name(&self, name: &CStr) -> Option<&ManifestCommand> {
        for i in 0..self.n_commands {
            let c = &*self.commands.add(i);
            if !c.name.is_null() && CStr::from_ptr(c.name) == name {
                return Some(c);
            }
        }
        None
    }
}


// -- Helpers ------------------------------------------------------------------

unsafe fn c_strdup(s: &str) -> *mut c_char {
    match CString::new(s) {
        Ok(cs) => libc::strdup(cs.as_ptr()),
        Err(_) => ptr::null_mut(),
    }
}

// Allocate a length-aware MorlocString carrying a copy of `s`. Unlike
// c_strdup this does not stop at interior NULs: every byte of the &str is
// copied verbatim and the size is recorded explicitly. The buffer is
// libc-malloc'd; the caller (eventually the MorlocExpression teardown path)
// owns it.
unsafe fn alloc_morloc_string(s: &str) -> *mut MorlocString {
    let bytes = s.as_bytes();
    let n = bytes.len();
    let ms = libc::malloc(std::mem::size_of::<MorlocString>()) as *mut MorlocString;
    if ms.is_null() {
        return ptr::null_mut();
    }
    // libc::malloc(0) is implementation-defined; route empty strings to
    // a non-null sentinel so consumers can always read `data` (size 0
    // means "do not dereference").
    let buf = if n == 0 {
        libc::malloc(1) as *mut c_char
    } else {
        let b = libc::malloc(n) as *mut c_char;
        if !b.is_null() {
            ptr::copy_nonoverlapping(bytes.as_ptr(), b as *mut u8, n);
        }
        b
    };
    if buf.is_null() {
        libc::free(ms as *mut c_void);
        return ptr::null_mut();
    }
    (*ms).data = buf;
    (*ms).size = n;
    ms
}

unsafe fn nullable_strdup(s: Option<&str>) -> *mut c_char {
    match s {
        Some(s) => c_strdup(s),
        None => ptr::null_mut(),
    }
}

// -- Expression builder (using serde_json::Value) -----------------------------

unsafe fn build_pattern(jp: &serde_json::Value) -> Result<*mut MorlocPattern, MorlocError> {
    let ptype = jp.get("type").and_then(|v| v.as_str()).ok_or_else(|| MorlocError::Other("Pattern missing 'type' field".into()))?;

    if ptype == "end" {
        // make_morloc_pattern_end - call C function
        use crate::eval_ffi::make_morloc_pattern_end;
        return Ok(make_morloc_pattern_end());
    }

    if ptype == "bracket_index" {
        // Two modes:
        //   * Leaf (no "sub" field): used as a standalone PatCall
        //     PatternBracketIndex; the evaluator dispatches on the
        //     surrounding App's args directly (index + receiver).
        //   * Chain step ("sub" present): the bracket lives INSIDE a
        //     unified Selector chain; selectors[0] is the inner
        //     sub-Selector applied to the bracketed element.
        let pat = libc::calloc(1, std::mem::size_of::<MorlocPattern>()) as *mut MorlocPattern;
        (*pat).ptype = MorlocPatternType::BracketIndex;
        (*pat).fields = PatternFields { indices: ptr::null_mut() };
        match jp.get("sub") {
            Some(sub_json) => {
                (*pat).size = 1;
                (*pat).selectors = libc::calloc(
                    1, std::mem::size_of::<*mut MorlocPattern>()
                ) as *mut *mut MorlocPattern;
                *(*pat).selectors.add(0) = build_pattern(sub_json)?;
            }
            None => {
                (*pat).size = 0;
                (*pat).selectors = ptr::null_mut();
            }
        }
        return Ok(pat);
    }
    if ptype == "bracket_slice" {
        // Bracket-slice is always terminal: the slice returns a list,
        // and any further per-element walk is morloc's IntrMap
        // territory rather than a selector continuation.
        let pat = libc::calloc(1, std::mem::size_of::<MorlocPattern>()) as *mut MorlocPattern;
        (*pat).ptype = MorlocPatternType::BracketSlice;
        (*pat).size = 0;
        (*pat).fields = PatternFields { indices: ptr::null_mut() };
        (*pat).selectors = ptr::null_mut();
        return Ok(pat);
    }

    let sels = jp.get("selectors").and_then(|v| v.as_array());
    let n = sels.map(|a| a.len()).unwrap_or(0);

    let pat = libc::calloc(1, std::mem::size_of::<MorlocPattern>()) as *mut MorlocPattern;
    (*pat).size = n;
    (*pat).selectors = libc::calloc(n, std::mem::size_of::<*mut MorlocPattern>()) as *mut *mut MorlocPattern;

    if ptype == "idx" {
        (*pat).ptype = MorlocPatternType::ByIndex;
        (*pat).fields.indices = libc::calloc(n, std::mem::size_of::<usize>()) as *mut usize;
        if let Some(sels) = sels {
            for (i, sel) in sels.iter().enumerate() {
                *(*pat).fields.indices.add(i) = sel.get("index").and_then(|v| v.as_f64()).unwrap_or(0.0) as usize;
                *(*pat).selectors.add(i) = build_pattern(sel.get("sub").unwrap_or(&serde_json::Value::Null))?;
            }
        }
    } else if ptype == "key" {
        (*pat).ptype = MorlocPatternType::ByKey;
        (*pat).fields.keys = libc::calloc(n, std::mem::size_of::<*mut c_char>()) as *mut *mut c_char;
        if let Some(sels) = sels {
            for (i, sel) in sels.iter().enumerate() {
                let key = sel.get("key").and_then(|v| v.as_str()).unwrap_or("");
                *(*pat).fields.keys.add(i) = c_strdup(key);
                *(*pat).selectors.add(i) = build_pattern(sel.get("sub").unwrap_or(&serde_json::Value::Null))?;
            }
        }
    } else {
        return Err(MorlocError::Other(format!("Unknown pattern type: {}", ptype)));
    }

    Ok(pat)
}

thread_local! {
    // The named functions of the command whose expression is being built
    // (a "named" node is only ever a command's root).
    static NAMED_FUNCTIONS: std::cell::RefCell<std::collections::HashMap<String, *mut MorlocLamExpression>> =
        std::cell::RefCell::new(std::collections::HashMap::new());
}

// Empties the table when a "named" node is built, whether or not its body
// built.
struct NamedScope;

impl Drop for NamedScope {
    fn drop(&mut self) {
        NAMED_FUNCTIONS.with(|n| n.borrow_mut().clear());
    }
}

// An application node: its schema, its arguments, and a function slot filled
// by `set_function`.
unsafe fn build_app(
    je: &serde_json::Value,
    set_function: impl FnOnce(*mut MorlocAppExpression) -> Result<(), MorlocError>,
) -> Result<*mut MorlocExpression, MorlocError> {
    let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
    let jargs = je.get("args").and_then(|v| v.as_array());
    let n = jargs.map(|a| a.len()).unwrap_or(0);

    let schema = c_root(schema_str)?;

    let args = libc::calloc(n, std::mem::size_of::<*mut MorlocExpression>()) as *mut *mut MorlocExpression;
    if let Some(jargs) = jargs {
        for (i, a) in jargs.iter().enumerate() {
            *args.add(i) = build_expr(a)?;
        }
    }

    let app = libc::calloc(1, std::mem::size_of::<MorlocAppExpression>()) as *mut MorlocAppExpression;
    set_function(app)?;
    (*app).args = args;
    (*app).nargs = n;

    let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
    (*expr).etype = MorlocExpressionType::App;
    (*expr).schema = schema;
    (*expr).expr.app_expr = app;
    Ok(expr)
}

unsafe fn build_expr(je: &serde_json::Value) -> Result<*mut MorlocExpression, MorlocError> {
    let tag = je.get("tag").and_then(|v| v.as_str()).ok_or_else(|| MorlocError::Other("Expression missing 'tag' field".into()))?;

    use crate::eval_ffi::make_morloc_literal;
    use crate::eval_ffi::make_morloc_bound_var;
    use crate::eval_ffi::make_morloc_pattern;

    let mut err: *mut c_char = ptr::null_mut();

    match tag {
        "lit" => {
            let schema = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let lt = je.get("lit_type").and_then(|v| v.as_str()).unwrap_or("");
            let val = je.get("value").and_then(|v| v.as_str()).ok_or_else(|| {
                MorlocError::Other(format!("manifest literal of type '{lt}' has no value"))
            })?;
            // A literal that does not parse as its declared type is a malformed
            // manifest, never a zero.
            fn num<T: std::str::FromStr>(lt: &str, val: &str) -> Result<T, MorlocError> {
                val.parse::<T>().map_err(|_| {
                    MorlocError::Other(format!("manifest literal '{val}' is not a valid '{lt}'"))
                })
            }
            let mut prim: Primitive = std::mem::zeroed();

            match lt {
                "f4" => prim.f4 = num(lt, val)?,
                "f8" => prim.f8 = num(lt, val)?,
                "i1" => prim.i1 = num(lt, val)?,
                "i2" => prim.i2 = num(lt, val)?,
                "i4" => prim.i4 = num(lt, val)?,
                "i8" => prim.i8_ = num(lt, val)?,
                "u1" => prim.u1 = num(lt, val)?,
                "u2" => prim.u2 = num(lt, val)?,
                "u4" => prim.u4 = num(lt, val)?,
                "u8" => prim.u8_ = num(lt, val)?,
                "j" => {
                    prim.s = CString::new(val)
                        .map_err(|_| MorlocError::Other("manifest bignum literal holds a NUL byte".into()))?
                        .into_raw()
                }
                "b" => prim.b = val != "0",
                "z" => prim.z = 0,
                _ => return Err(MorlocError::Other(format!("Unknown lit_type: {}", lt))),
            }

            let schema_c = CString::new(schema).unwrap_or_default();
            let result = make_morloc_literal(schema_c.as_ptr(), prim, &mut err);
            if !err.is_null() {
                let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
                libc::free(err as *mut c_void);
                return Err(MorlocError::Other(msg));
            }
            Ok(result)
        }

        "str" => {
            let schema = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let val = je.get("value").and_then(|v| v.as_str()).unwrap_or("");
            // Use a length-aware MorlocString so interior NUL bytes survive.
            // c_strdup (used by other lit tags) silently drops NUL strings.
            let mut prim: Primitive = std::mem::zeroed();
            prim.str = alloc_morloc_string(val);
            if prim.str.is_null() {
                return Err(MorlocError::Other(
                    "Failed to allocate string literal".into(),
                ));
            }
            let schema_c = CString::new(schema).unwrap_or_default();
            let result = make_morloc_literal(schema_c.as_ptr(), prim, &mut err);
            if !err.is_null() {
                let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
                libc::free(err as *mut c_void);
                return Err(MorlocError::Other(msg));
            }
            Ok(result)
        }

        "container" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let elems = je.get("elements").and_then(|v| v.as_array());
            let n = elems.map(|a| a.len()).unwrap_or(0);

            let schema = c_root(schema_str)?;

            let values = libc::calloc(n, std::mem::size_of::<*mut MorlocExpression>()) as *mut *mut MorlocExpression;
            if let Some(elems) = elems {
                for (i, elem) in elems.iter().enumerate() {
                    *values.add(i) = build_expr(elem)?;
                }
            }

            let data = libc::calloc(1, std::mem::size_of::<MorlocData>()) as *mut MorlocData;
            (*data).is_voidstar = false;

            let schema_type = (*schema).serial_type;
            // MORLOC_ARRAY = 14, MORLOC_TUPLE = 15, MORLOC_MAP = 16, MORLOC_OPTIONAL = 17
            if schema_type == 14 { // Array
                let arr = libc::calloc(1, std::mem::size_of::<MorlocDataArray>()) as *mut MorlocDataArray;
                (*arr).schema = if (*schema).size > 0 && !(*schema).parameters.is_null() { *(*schema).parameters } else { ptr::null_mut() };
                (*arr).size = n;
                (*arr).values = values;
                (*data).data.array_val = arr;
            } else if schema_type == 15 || schema_type == 16 { // Tuple or Map
                (*data).data.tuple_val = values;
            } else if schema_type == 17 { // Optional
                // Two shapes for an Optional container:
                //   elements = [child]  -> Just-coerce: one inner element
                //   elements = []       -> Nothing: tuple_val left null so the
                //                          eval path knows to write tag=0 and
                //                          skip the inner-value recursion.
                if n == 0 {
                    if !values.is_null() { libc::free(values as *mut c_void); }
                    (*data).data.tuple_val = ptr::null_mut();
                } else {
                    (*data).data.tuple_val = values;
                }
            } else {
                libc::free(values as *mut c_void);
                libc::free(data as *mut c_void);
                CSchema::free(schema);
                return Err(MorlocError::Other("Container schema is not a container type".into()));
            }

            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Dat;
            (*expr).schema = schema;
            (*expr).expr.data_expr = data;
            Ok(expr)
        }

        "app" => {
            let func = build_expr(je.get("func").unwrap_or(&serde_json::Value::Null))?;
            build_app(je, |app| {
                match (*func).etype {
                    MorlocExpressionType::Pat => {
                        (*app).atype = MorlocAppExpressionType::Pattern;
                        (*app).function.pattern = (*func).expr.pattern_expr;
                    }
                    MorlocExpressionType::Lam => {
                        (*app).atype = MorlocAppExpressionType::Lambda;
                        (*app).function.lambda = (*func).expr.lam_expr;
                    }
                    MorlocExpressionType::Fmt => {
                        (*app).atype = MorlocAppExpressionType::Format;
                        (*app).function.fmt = (*func).expr.interpolation;
                    }
                    _ => {
                        return Err(MorlocError::Other(format!("Invalid function in app expression (type={:?})", (*func).etype)));
                    }
                }
                Ok(())
            })
        }

        // A command's shared functions, then its body. Each function is a
        // lambda built once; a "call" of it in the body (or in a later
        // function) is an application of that one lambda.
        "named" => {
            NAMED_FUNCTIONS.with(|n| n.borrow_mut().clear());
            let _scope = NamedScope;
            if let Some(fs) = je.get("functions").and_then(|v| v.as_array()) {
                for f in fs {
                    let name = f.get("name").and_then(|v| v.as_str()).unwrap_or("").to_string();
                    let lam = build_expr(f.get("expr").unwrap_or(&serde_json::Value::Null))?;
                    if (*lam).etype != MorlocExpressionType::Lam {
                        return Err(MorlocError::Other(format!("Named function {} is not a lambda", name)));
                    }
                    let lam_ptr = (*lam).expr.lam_expr;
                    NAMED_FUNCTIONS.with(|n| n.borrow_mut().insert(name, lam_ptr));
                }
            }
            build_expr(je.get("body").unwrap_or(&serde_json::Value::Null))
        }

        "call" => {
            let name = je.get("name").and_then(|v| v.as_str()).unwrap_or("");
            let n = je.get("args").and_then(|v| v.as_array()).map(|a| a.len()).unwrap_or(0);
            let lam = match NAMED_FUNCTIONS.with(|t| t.borrow().get(name).copied()) {
                Some(p) => p,
                None => return Err(MorlocError::Other(format!("Call of unknown named function {}", name))),
            };
            if n != (*lam).nargs {
                return Err(MorlocError::Other(format!(
                    "Named function {} takes {} arguments, called with {}", name, (*lam).nargs, n
                )));
            }
            build_app(je, |app| {
                (*app).atype = MorlocAppExpressionType::Lambda;
                (*app).function.lambda = lam;
                Ok(())
            })
        }

        "lambda" => {
            let jvars = je.get("vars").and_then(|v| v.as_array());
            let n = jvars.map(|a| a.len()).unwrap_or(0);

            let body = build_expr(je.get("body").unwrap_or(&serde_json::Value::Null))?;
            let vars = libc::calloc(n, std::mem::size_of::<*mut c_char>()) as *mut *mut c_char;
            if let Some(jvars) = jvars {
                for (i, v) in jvars.iter().enumerate() {
                    *vars.add(i) = c_strdup(v.as_str().unwrap_or(""));
                }
            }

            let lam = libc::calloc(1, std::mem::size_of::<MorlocLamExpression>()) as *mut MorlocLamExpression;
            (*lam).nargs = n;
            (*lam).args = vars;
            (*lam).body = body;

            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Lam;
            (*expr).schema = ptr::null_mut();
            (*expr).expr.lam_expr = lam;
            Ok(expr)
        }

        "bound" => {
            let schema = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let var = je.get("var").and_then(|v| v.as_str()).unwrap_or("");
            let schema_c = CString::new(schema).unwrap_or_default();
            let c_var = c_strdup(var);
            let result = make_morloc_bound_var(schema_c.as_ptr(), c_var, &mut err);
            if !err.is_null() {
                let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
                libc::free(err as *mut c_void);
                return Err(MorlocError::Other(msg));
            }
            Ok(result)
        }

        "show" | "read" | "hash" | "load" | "eq" | "le" | "widen" | "narrow" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let child = build_expr(je.get("child").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = match tag {
                "show" => MorlocExpressionType::Show,
                "read" => MorlocExpressionType::Read,
                "hash" => MorlocExpressionType::Hash,
                "load" => MorlocExpressionType::Load,
                "eq" => MorlocExpressionType::Equal,
                "le" => MorlocExpressionType::LessEq,
                "widen" => MorlocExpressionType::Widen,
                "narrow" => MorlocExpressionType::Narrow,
                _ => unreachable!(),
            };
            (*expr).schema = schema;
            (*expr).expr.unary_expr = child;
            Ok(expr)
        }

        "save" => {
            // @save returns `<IO> ()` (Unit). Use the sentinel "z" (Nil)
            // schema for the expression slot so `morloc_eval_r`'s width
            // check matches the Unit dest the caller allocates. The
            // value's own schema travels on `value_expr.schema` and is
            // read by the Save handler from there.
            let schema = c_root("z")?;
            let fmt_str = match je.get("format").and_then(|v| v.as_str()) {
                Some(f @ ("voidstar" | "json")) => f,
                other => {
                    return Err(MorlocError::Other(format!(
                        "manifest: save node has format {:?}; expected \"voidstar\" or \"json\"",
                        other
                    )))
                }
            };
            let c_fmt = CString::new(fmt_str).unwrap_or_default();
            let level = build_expr(je.get("level").unwrap_or(&serde_json::Value::Null))?;
            let value = build_expr(je.get("value").unwrap_or(&serde_json::Value::Null))?;
            let path = build_expr(je.get("path").unwrap_or(&serde_json::Value::Null))?;
            let save = libc::calloc(1, std::mem::size_of::<MorlocSaveExpression>()) as *mut MorlocSaveExpression;
            (*save).format = c_fmt.into_raw();
            (*save).level = level;
            (*save).value = value;
            (*save).path = path;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Save;
            (*expr).schema = schema;
            (*expr).expr.save_expr = save;
            Ok(expr)
        }

        "map" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let func = build_expr(je.get("func").unwrap_or(&serde_json::Value::Null))?;
            let list = build_expr(je.get("list").unwrap_or(&serde_json::Value::Null))?;
            let me = libc::calloc(1, std::mem::size_of::<MorlocMapExpression>()) as *mut MorlocMapExpression;
            (*me).func = func;
            (*me).list = list;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Map;
            (*expr).schema = schema;
            (*expr).expr.map_expr = me;
            Ok(expr)
        }

        "tagtest" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let subject = build_expr(je.get("subject").unwrap_or(&serde_json::Value::Null))?;
            let tag = je
                .get("tag_ordinal")
                .and_then(|v| v.as_u64())
                .unwrap_or(0) as u8;
            let te = libc::calloc(1, std::mem::size_of::<MorlocTagTestExpression>())
                as *mut MorlocTagTestExpression;
            (*te).subject = subject;
            (*te).tag = tag;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::TagTest;
            (*expr).schema = schema;
            (*expr).expr.tag_test_expr = te;
            Ok(expr)
        }

        "ctormake" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let tag = je.get("tag_ordinal").and_then(|v| v.as_u64()).unwrap_or(0) as u8;
            let jfields = je.get("fields").and_then(|v| v.as_array());
            let n = jfields.map_or(0, |a| a.len());
            let arr = libc::calloc(n.max(1), std::mem::size_of::<*mut MorlocExpression>())
                as *mut *mut MorlocExpression;
            if let Some(fs) = jfields {
                for (i, f) in fs.iter().enumerate() {
                    *arr.add(i) = build_expr(f)?;
                }
            }
            let me = libc::calloc(1, std::mem::size_of::<MorlocCtorMakeExpression>())
                as *mut MorlocCtorMakeExpression;
            (*me).fields = arr;
            (*me).nfields = n;
            (*me).tag = tag;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::CtorMake;
            (*expr).schema = schema;
            (*expr).expr.ctor_make_expr = me;
            Ok(expr)
        }

        "ctorfield" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let subject = build_expr(je.get("subject").unwrap_or(&serde_json::Value::Null))?;
            let tag = je.get("tag_ordinal").and_then(|v| v.as_u64()).unwrap_or(0) as u8;
            let index = je.get("field_index").and_then(|v| v.as_u64()).unwrap_or(0) as u32;
            let fe = libc::calloc(1, std::mem::size_of::<MorlocCtorFieldExpression>())
                as *mut MorlocCtorFieldExpression;
            (*fe).subject = subject;
            (*fe).tag = tag;
            (*fe).index = index;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::CtorField;
            (*expr).schema = schema;
            (*expr).expr.ctor_field_expr = fe;
            Ok(expr)
        }

        "listlentest" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let subject = build_expr(je.get("subject").unwrap_or(&serde_json::Value::Null))?;
            let length = je
                .get("length")
                .and_then(|v| v.as_u64())
                .ok_or_else(|| MorlocError::Other("listlentest: missing length".into()))?
                as usize;
            let le = libc::calloc(1, std::mem::size_of::<MorlocListLenTestExpression>())
                as *mut MorlocListLenTestExpression;
            (*le).subject = subject;
            (*le).length = length;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::ListLenTest;
            (*expr).schema = schema;
            (*expr).expr.list_len_test_expr = le;
            Ok(expr)
        }

        "interpolation" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let jstrs = je.get("strings").and_then(|v| v.as_array());
            let n = jstrs.map(|a| a.len()).unwrap_or(0);

            let schema = c_root(schema_str)?;

            // Length-aware literal pieces: each entry preserves interior
            // NULs that c_strdup would have silently dropped.
            let strings = libc::calloc(
                n + 1,
                std::mem::size_of::<*mut MorlocString>(),
            ) as *mut *mut MorlocString;
            if let Some(jstrs) = jstrs {
                for (i, s) in jstrs.iter().enumerate() {
                    *strings.add(i) = alloc_morloc_string(s.as_str().unwrap_or(""));
                }
            }

            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Fmt;
            (*expr).schema = schema;
            (*expr).expr.interpolation = strings;
            Ok(expr)
        }

        "pattern" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let pat = build_pattern(je.get("pattern").unwrap_or(&serde_json::Value::Null))?;
            let schema_c = CString::new(schema_str).unwrap_or_default();
            let result = make_morloc_pattern(schema_c.as_ptr(), pat, &mut err);
            if !err.is_null() {
                let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
                libc::free(err as *mut c_void);
                return Err(MorlocError::Other(msg));
            }
            Ok(result)
        }

        // IFile/IStream/OStream handle intrinsics. Each
        // builds a MorlocExpression that the evaluator dispatches
        // through eval_ffi.rs to the corresponding libmorloc.so
        // mlc_* function.
        "open" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let kind = je.get("kind").and_then(|v| v.as_u64()).unwrap_or(0) as u8;
            let path = build_expr(je.get("path").unwrap_or(&serde_json::Value::Null))?;
            let open = libc::calloc(1, std::mem::size_of::<MorlocOpenExpression>()) as *mut MorlocOpenExpression;
            (*open).kind = kind;
            (*open).path = path;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Open;
            (*expr).schema = schema;
            (*expr).expr.open_expr = open;
            Ok(expr)
        }

        "close" => {
            // close has no return-typed schema (returns unit); parse a
            // sentinel "z" schema so the schema slot is non-null.
            let schema = c_root("z")?;
            let handle = build_expr(je.get("handle").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Close;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = handle;
            Ok(expr)
        }

        "fschema" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let path = build_expr(je.get("path").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::FSchema;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = path;
            Ok(expr)
        }

        "flen" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let handle = build_expr(je.get("handle").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::FLength;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = handle;
            Ok(expr)
        }

        "ifile_walk" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let handle = build_expr(je.get("handle").unwrap_or(&serde_json::Value::Null))?;
            let path_str = je.get("path").and_then(|v| v.as_str()).unwrap_or("");
            let c_path = CString::new(path_str).unwrap_or_default();
            // Build the runtime-arg list. JSON shape: "args": [expr, expr, ...]
            // where each expr evaluates to an ?Int64 value. Field steps in the
            // path contribute no args; bracket-index contributes 1, bracket-
            // slice contributes 3 (start, stop, step).
            let args_vec = match je.get("args") {
                Some(serde_json::Value::Array(arr)) => {
                    let mut v: Vec<*mut MorlocExpression> = Vec::with_capacity(arr.len());
                    for a in arr {
                        v.push(build_expr(a)?);
                    }
                    v
                }
                _ => Vec::new(),
            };
            let n_args = args_vec.len() as u64;
            let args_ptr: *mut *mut MorlocExpression = if args_vec.is_empty() {
                std::ptr::null_mut()
            } else {
                let boxed = args_vec.into_boxed_slice();
                Box::into_raw(boxed) as *mut *mut MorlocExpression
            };
            let w = libc::calloc(1, std::mem::size_of::<MorlocIFileWalkExpression>()) as *mut MorlocIFileWalkExpression;
            (*w).handle = handle;
            (*w).path = c_path.into_raw();
            (*w).args = args_ptr;
            (*w).n_args = n_args;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::IFileWalk;
            (*expr).schema = schema;
            (*expr).expr.ifile_walk_expr = w;
            Ok(expr)
        }

        "next" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let handle = build_expr(je.get("handle").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Next;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = handle;
            Ok(expr)
        }

        "streamlayout" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let handle = build_expr(je.get("handle").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::StreamLayout;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = handle;
            Ok(expr)
        }

        "stream" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let handle = build_expr(je.get("handle").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Stream;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = handle;
            Ok(expr)
        }

        "open_ostream" => {
            // OStream typed-open: the root it writes in expr.schema, the
            // path expression in open_expr.
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let path = build_expr(je.get("path").unwrap_or(&serde_json::Value::Null))?;
            let oe = libc::calloc(1, std::mem::size_of::<MorlocOpenExpression>()) as *mut MorlocOpenExpression;
            (*oe).kind = 2; // MLC_KIND_OSTREAM
            (*oe).path = path;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::OpenOStream;
            (*expr).schema = schema;
            (*expr).expr.open_expr = oe;
            Ok(expr)
        }

        "write" => {
            // The morloc-level return is `<IO> ()` (Unit); the schema slot
            // must still be non-null because `morloc_eval_r`'s entry reads
            // `(*schema).width` to size the dest buffer. Sentinel "z" (Nil)
            // mirrors the Close/Concat handlers. The value's own type
            // schema travels on `value_expr.schema`, set by `build_expr`.
            //
            // The JSON's "schema" field carries the value's type for
            // tooling and is intentionally ignored here.
            let schema = c_root("z")?;
            let level = build_expr(je.get("level").unwrap_or(&serde_json::Value::Null))?;
            let value = build_expr(je.get("value").unwrap_or(&serde_json::Value::Null))?;
            let handle = build_expr(je.get("handle").unwrap_or(&serde_json::Value::Null))?;
            let args_vec: Vec<*mut MorlocExpression> = vec![level, value];
            let n_args = args_vec.len() as u64;
            let boxed = args_vec.into_boxed_slice();
            let args_ptr = Box::into_raw(boxed) as *mut *mut MorlocExpression;
            let w = libc::calloc(1, std::mem::size_of::<MorlocIFileWalkExpression>()) as *mut MorlocIFileWalkExpression;
            (*w).handle = handle;
            (*w).path = ptr::null_mut();
            (*w).args = args_ptr;
            (*w).n_args = n_args;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Write;
            (*expr).schema = schema;
            (*expr).expr.ifile_walk_expr = w;
            Ok(expr)
        }

        "append" => {
            // Mirror of open_ostream: schema in expr.schema, path in open_expr.
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let path = build_expr(je.get("path").unwrap_or(&serde_json::Value::Null))?;
            let oe = libc::calloc(1, std::mem::size_of::<MorlocOpenExpression>()) as *mut MorlocOpenExpression;
            (*oe).kind = 2; // MLC_KIND_OSTREAM (append always opens as OSTREAM)
            (*oe).path = path;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Append;
            (*expr).schema = schema;
            (*expr).expr.open_expr = oe;
            Ok(expr)
        }

        "concat" => {
            // paths + dest. We piggyback on ifile_walk_expr: handle slot
            // holds the paths expression, args[0] holds the dest expression.
            // The morloc-level return is `<IO> ()` (Unit); the schema slot
            // must still be non-null because `morloc_eval_r`'s entry reads
            // `(*schema).width` to size the dest buffer. Sentinel "z" (Nil)
            // mirrors the Close handler.
            let schema = c_root("z")?;
            let paths = build_expr(je.get("paths").unwrap_or(&serde_json::Value::Null))?;
            let dest = build_expr(je.get("dest").unwrap_or(&serde_json::Value::Null))?;
            let args_vec: Vec<*mut MorlocExpression> = vec![dest];
            let boxed = args_vec.into_boxed_slice();
            let args_ptr = Box::into_raw(boxed) as *mut *mut MorlocExpression;
            let w = libc::calloc(1, std::mem::size_of::<MorlocIFileWalkExpression>()) as *mut MorlocIFileWalkExpression;
            (*w).handle = paths;
            (*w).path = ptr::null_mut();
            (*w).args = args_ptr;
            (*w).n_args = 1;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Concat;
            (*expr).schema = schema;
            (*expr).expr.ifile_walk_expr = w;
            Ok(expr)
        }

        "stdin" | "stdout" | "stderr" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let schema = c_root(schema_str)?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = match tag {
                "stdin" => MorlocExpressionType::Stdin,
                "stdout" => MorlocExpressionType::Stdout,
                _ => MorlocExpressionType::Stderr,
            };
            (*expr).schema = schema;
            Ok(expr)
        }

        "flush" => {
            // Mirrors `close` but lowers to MorlocExpressionType::Flush.
            // Returns Unit; sentinel "z" schema slot.
            let schema = c_root("z")?;
            let handle = build_expr(je.get("handle").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Flush;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = handle;
            Ok(expr)
        }

        "throw" => {
            let schema = c_root("z")?;
            let msg = build_expr(je.get("msg").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Throw;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = msg;
            Ok(expr)
        }

        "try" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).ok_or_else(|| {
                MorlocError::Other("try expression is missing its result schema".into())
            })?;
            let schema = c_root(schema_str)?;
            let body = build_expr(je.get("body").unwrap_or(&serde_json::Value::Null))?;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Try;
            (*expr).schema = schema;
            (*expr).expr.unary_expr = body;
            Ok(expr)
        }

        "if" => {
            let cond = build_expr(je.get("cond").unwrap_or(&serde_json::Value::Null))?;
            let then_branch = build_expr(je.get("then").unwrap_or(&serde_json::Value::Null))?;
            let else_branch = build_expr(je.get("else").unwrap_or(&serde_json::Value::Null))?;
            let ifx = libc::calloc(1, std::mem::size_of::<MorlocIfExpression>()) as *mut MorlocIfExpression;
            (*ifx).cond = cond;
            (*ifx).then_branch = then_branch;
            (*ifx).else_branch = else_branch;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::If;
            // Parse the result schema from the If node's own "schema" field.
            // Do NOT reuse a branch's schema: a @throw arm carries a Unit "z"
            // sentinel (width 0), so if it is the then-branch (throw-first
            // guard) reusing it would size the If result at 0. The If node is
            // evaluated against its own schema width by its caller, so the
            // value arm would then trip the eval width check.
            let schema_str = je.get("schema").and_then(|v| v.as_str()).unwrap_or("");
            let sc = c_root(schema_str)?;
            (*expr).schema = sc;
            (*expr).expr.if_expr = ifx;
            Ok(expr)
        }

        "cond" => {
            let cases = je.get("cases").and_then(|v| v.as_array()).ok_or_else(|| {
                MorlocError::Other("cond expression is missing its cases".into())
            })?;
            let schema_str = je.get("schema").and_then(|v| v.as_str()).ok_or_else(|| {
                MorlocError::Other("cond expression is missing its result schema".into())
            })?;
            let n = cases.len();
            let binds = ptr_array::<MorlocBinds>(n)?;
            let conds = ptr_array::<MorlocExpression>(n)?;
            let thens = ptr_array::<MorlocExpression>(n)?;
            for (i, case) in cases.iter().enumerate() {
                *binds.add(i) = build_binds(case.get("binds"))?;
                *conds.add(i) = build_expr(case.get("cond").unwrap_or(&serde_json::Value::Null))?;
                *thens.add(i) = build_expr(case.get("then").unwrap_or(&serde_json::Value::Null))?;
            }
            let else_branch = build_expr(je.get("else").unwrap_or(&serde_json::Value::Null))?;
            let cx = libc::calloc(1, std::mem::size_of::<MorlocCondExpression>()) as *mut MorlocCondExpression;
            (*cx).binds = binds;
            (*cx).conds = conds;
            (*cx).thens = thens;
            (*cx).n = n as u64;
            (*cx).else_branch = else_branch;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Cond;
            // The node's own schema, as for "if": an arm that throws has a
            // width-0 schema.
            (*expr).schema = c_root(schema_str)?;
            (*expr).expr.cond_expr = cx;
            Ok(expr)
        }

        "chain" => {
            let args = je.get("args").and_then(|v| v.as_array()).ok_or_else(|| {
                MorlocError::Other("chain expression is missing its operands".into())
            })?;
            let is_and = je.get("and").and_then(|v| v.as_bool()).ok_or_else(|| {
                MorlocError::Other("chain expression is missing its operator".into())
            })?;
            let schema_str = je.get("schema").and_then(|v| v.as_str()).ok_or_else(|| {
                MorlocError::Other("chain expression is missing its result schema".into())
            })?;
            let n = args.len();
            let binds = ptr_array::<MorlocBinds>(n)?;
            let arr = ptr_array::<MorlocExpression>(n)?;
            for (i, a) in args.iter().enumerate() {
                *binds.add(i) = build_binds(a.get("binds"))?;
                *arr.add(i) = build_expr(a.get("arg").unwrap_or(&serde_json::Value::Null))?;
            }
            let chx = libc::calloc(1, std::mem::size_of::<MorlocChainExpression>()) as *mut MorlocChainExpression;
            (*chx).binds = binds;
            (*chx).args = arr;
            (*chx).n = n as u64;
            (*chx).is_and = u8::from(is_and);
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Chain;
            (*expr).schema = c_root(schema_str)?;
            (*expr).expr.chain_expr = chx;
            Ok(expr)
        }

        "lets" => {
            let schema_str = je.get("schema").and_then(|v| v.as_str()).ok_or_else(|| {
                MorlocError::Other("lets expression is missing its result schema".into())
            })?;
            let binds = build_binds(je.get("binds"))?;
            let body = build_expr(je.get("body").unwrap_or(&serde_json::Value::Null))?;
            let lx = libc::calloc(1, std::mem::size_of::<MorlocLetsExpression>()) as *mut MorlocLetsExpression;
            (*lx).binds = binds;
            (*lx).body = body;
            let expr = libc::calloc(1, std::mem::size_of::<MorlocExpression>()) as *mut MorlocExpression;
            (*expr).etype = MorlocExpressionType::Lets;
            (*expr).schema = c_root(schema_str)?;
            (*expr).expr.lets_expr = lx;
            Ok(expr)
        }

        _ => Err(MorlocError::Other(format!("Unknown expression tag: {}", tag))),
    }
}

// -- build_manifest_expr ------------------------------------------------------

pub(crate) unsafe fn build_manifest_expr(
    json_str: *const c_char,
    errmsg: *mut *mut c_char,
) -> *mut MorlocExpression {
    clear_errmsg(errmsg);
    let s = CStr::from_ptr(json_str).to_string_lossy();
    let jv: serde_json::Value = match serde_json::from_str(&s) {
        Ok(v) => v,
        Err(e) => {
            set_errmsg(errmsg, &MorlocError::Other(format!("Failed to parse expression JSON: {}", e)));
            return ptr::null_mut();
        }
    };
    match build_expr(&jv) {
        Ok(expr) => expr,
        Err(e) => {
            set_errmsg(errmsg, &e);
            ptr::null_mut()
        }
    }
}

// -- C-ABI population from morloc-manifest Rust types -------------------------
//
// parse_manifest is now a thin shell over morloc_manifest::parse_manifest
// (which does all the JSON parsing, version checking, and serde
// validation). The walker functions below convert the Rust-native
// structs into owned C structs, mirroring the v2 schema field-for-field.

unsafe fn populate_constraint(dst: *mut ManifestConstraint, src: &morloc_manifest::Constraint) {
    (*dst).ctype = c_strdup(&src.ctype);
    (*dst).value_json = match &src.value {
        Some(v) => c_strdup(&v.to_string()),
        None => ptr::null_mut(),
    };
}

unsafe fn populate_constraints(
    src: &[morloc_manifest::Constraint],
) -> (*mut ManifestConstraint, usize) {
    if src.is_empty() {
        return (ptr::null_mut(), 0);
    }
    let arr =
        libc::calloc(src.len(), std::mem::size_of::<ManifestConstraint>()) as *mut ManifestConstraint;
    for (i, c) in src.iter().enumerate() {
        populate_constraint(arr.add(i), c);
    }
    (arr, src.len())
}

unsafe fn populate_metadata(src: &morloc_manifest::Metadata) -> *mut c_char {
    if src.is_empty() {
        c_strdup("{}")
    } else {
        let s = serde_json::to_string(src).unwrap_or_else(|_| "{}".into());
        c_strdup(&s)
    }
}

/// Convert a Vec<String> to a NULL-terminated array of C strings,
/// and return (pointer, count). Caller owns the allocation.
unsafe fn populate_str_vec(src: &[String]) -> (*mut *mut c_char, usize) {
    let n = src.len();
    let arr = libc::calloc(n + 1, std::mem::size_of::<*mut c_char>()) as *mut *mut c_char;
    for (i, s) in src.iter().enumerate() {
        *arr.add(i) = c_strdup(s);
    }
    *arr.add(n) = ptr::null_mut();
    (arr, n)
}

unsafe fn populate_arg(dst: *mut ManifestArg, src: &morloc_manifest::Arg) -> Result<(), MorlocError> {
    use morloc_manifest::Arg;
    (*dst).schema = match src {
        Arg::Flag { .. } => arg_root(src)?,
        _ if src.schema_str().is_some() => arg_root(src)?,
        _ => ptr::null_mut(),
    };
    match src {
        Arg::Positional {
            type_desc,
            metavar,
            quoted,
            desc,
            constraints,
            ..
        } => {
            (*dst).kind = ManifestArgKind::Pos;
            (*dst).type_desc = nullable_strdup(type_desc.as_deref());
            (*dst).metavar = nullable_strdup(metavar.as_deref());
            (*dst).quoted = *quoted;
            let (d, n) = populate_str_vec(desc);
            (*dst).desc = d;
            (*dst).n_desc = n;
            let (cs, nc) = populate_constraints(constraints);
            (*dst).constraints = cs;
            (*dst).n_constraints = nc;
            (*dst).metadata_json = c_strdup("{}");
        }
        Arg::Optional {
            type_desc,
            metavar,
            quoted,
            short_opt,
            long_opt,
            default_val,
            desc,
            constraints,
            ..
        } => {
            (*dst).kind = ManifestArgKind::Opt;
            (*dst).type_desc = nullable_strdup(type_desc.as_deref());
            (*dst).metavar = nullable_strdup(metavar.as_deref());
            (*dst).quoted = *quoted;
            (*dst).short_opt = short_opt
                .as_ref()
                .and_then(|s| s.as_bytes().first().copied())
                .map(|b| b as c_char)
                .unwrap_or(0);
            (*dst).long_opt = nullable_strdup(long_opt.as_deref());
            (*dst).default_val = nullable_strdup(default_val.as_deref());
            let (d, n) = populate_str_vec(desc);
            (*dst).desc = d;
            (*dst).n_desc = n;
            let (cs, nc) = populate_constraints(constraints);
            (*dst).constraints = cs;
            (*dst).n_constraints = nc;
            (*dst).metadata_json = c_strdup("{}");
        }
        Arg::Flag {
            short_opt,
            long_opt,
            long_rev,
            short_rev,
            default_val,
            desc,
            ..
        } => {
            (*dst).kind = ManifestArgKind::Flag;
            (*dst).short_opt = short_opt
                .as_ref()
                .and_then(|s| s.as_bytes().first().copied())
                .map(|b| b as c_char)
                .unwrap_or(0);
            (*dst).long_opt = nullable_strdup(long_opt.as_deref());
            (*dst).long_rev = nullable_strdup(long_rev.as_deref());
            (*dst).short_rev = short_rev
                .as_ref()
                .and_then(|s| s.as_bytes().first().copied())
                .map(|b| b as c_char)
                .unwrap_or(0);
            (*dst).default_val = nullable_strdup(default_val.as_deref());
            let (d, n) = populate_str_vec(desc);
            (*dst).desc = d;
            (*dst).n_desc = n;
            (*dst).metadata_json = c_strdup("{}");
        }
        Arg::Group {
            type_desc,
            metavar,
            desc,
            group_opt,
            entries,
            constraints,
            ..
        } => {
            (*dst).kind = ManifestArgKind::Grp;
            (*dst).type_desc = nullable_strdup(type_desc.as_deref());
            (*dst).metavar = nullable_strdup(metavar.as_deref());
            let (d, n) = populate_str_vec(desc);
            (*dst).desc = d;
            (*dst).n_desc = n;
            if let Some(g) = group_opt {
                (*dst).grp_short = g
                    .short_opt
                    .as_ref()
                    .and_then(|s| s.as_bytes().first().copied())
                    .map(|b| b as c_char)
                    .unwrap_or(0);
                (*dst).grp_long = nullable_strdup(g.long_opt.as_deref());
            }
            if !entries.is_empty() {
                (*dst).n_entries = entries.len();
                (*dst).entries = libc::calloc(
                    entries.len(),
                    std::mem::size_of::<ManifestGrpEntry>(),
                ) as *mut ManifestGrpEntry;
                for (i, ge) in entries.iter().enumerate() {
                    let ge_dst = &mut *(*dst).entries.add(i);
                    ge_dst.key = c_strdup(&ge.key);
                    let sub_arg = libc::calloc(1, std::mem::size_of::<ManifestArg>())
                        as *mut ManifestArg;
                    ge_dst.arg = sub_arg;
                    populate_arg(sub_arg, &ge.arg)?;
                }
            }
            let (cs, nc) = populate_constraints(constraints);
            (*dst).constraints = cs;
            (*dst).n_constraints = nc;
            (*dst).metadata_json = c_strdup("{}");
        }
        // The per-constructor options are a command-line convenience; to
        // every other caller the argument is one value of its type's wire
        // form, which is what a positional is.
        Arg::Alt {
            type_desc,
            metavar,
            desc,
            ..
        } => {
            (*dst).kind = ManifestArgKind::Pos;
            (*dst).type_desc = nullable_strdup(type_desc.as_deref());
            (*dst).metavar = nullable_strdup(metavar.as_deref());
            (*dst).quoted = false;
            let (d, n) = populate_str_vec(desc);
            (*dst).desc = d;
            (*dst).n_desc = n;
            (*dst).metadata_json = c_strdup("{}");
        }
    }
    Ok(())
}

/// The C mirror of an argument's root (FMT-12).
unsafe fn arg_root(src: &morloc_manifest::Arg) -> Result<*mut CSchema, MorlocError> {
    src.root().map(CSchema::from_root).map_err(MorlocError::Schema)
}

unsafe fn populate_return(dst: *mut ManifestReturn, src: &morloc_manifest::Return) -> Result<(), MorlocError> {
    (*dst).schema = CSchema::from_root(src.root().map_err(MorlocError::Schema)?);
    (*dst).type_desc = c_strdup(&src.type_desc);
    let (d, n) = populate_str_vec(&src.desc);
    (*dst).desc = d;
    (*dst).n_desc = n;
    let (cs, nc) = populate_constraints(&src.constraints);
    (*dst).constraints = cs;
    (*dst).n_constraints = nc;
    (*dst).metadata_json = populate_metadata(&src.metadata);
    (*dst).mime = match &src.mime {
        Some(m) => c_strdup(m),
        None => ptr::null_mut(),
    };
    (*dst).writer_schema = match &src.writer_schema {
        Some(w) => {
            let root = src.root().map_err(MorlocError::Schema)?;
            crate::schema::WriterSchema::parse(w, root.tree())?;
            c_strdup(w)
        }
        None => ptr::null_mut(),
    };
    Ok(())
}

unsafe fn populate_terminal(dst: *mut ManifestTerminal, src: &morloc_manifest::Terminal) {
    (*dst).short = match src.short {
        Some(c) => c as c_char,
        None => 0,
    };
    (*dst).long = c_strdup(&src.long);
    // Null when the action runs only on its command's saved output.
    (*dst).entry = match &src.entry {
        Some(e) => c_strdup(e),
        None => std::ptr::null_mut(),
    };
    (*dst).description = c_strdup(&src.description);
    (*dst).render = src.render;
    (*dst).default = src.default;
    (*dst).kind = match src.kind {
        morloc_manifest::ActionKind::Value => 0,
        morloc_manifest::ActionKind::Gather => 1,
        morloc_manifest::ActionKind::Stream => 2,
        morloc_manifest::ActionKind::Fold => 3,
    };
}

unsafe fn populate_command(dst: *mut ManifestCommand, src: &morloc_manifest::Command) -> Result<(), MorlocError> {
    (*dst).name = c_strdup(&src.name);
    (*dst).is_pure = src.is_pure();
    (*dst).internal = src.internal;
    (*dst).streams = src.stream.is_some()
        || src.terminals.iter().any(|t| t.kind.of_streaming_command());
    (*dst).mid = src.mid;
    (*dst).pool_index = src.pool_index;
    if !src.needed_pools.is_empty() {
        (*dst).n_needed_pools = src.needed_pools.len();
        (*dst).needed_pools = libc::calloc(
            src.needed_pools.len(),
            std::mem::size_of::<usize>(),
        ) as *mut usize;
        for (i, p) in src.needed_pools.iter().enumerate() {
            *(*dst).needed_pools.add(i) = *p;
        }
    }
    let (d, n) = populate_str_vec(&src.desc);
    (*dst).desc = d;
    (*dst).n_desc = n;

    if !src.args.is_empty() {
        (*dst).n_args = src.args.len();
        (*dst).args = libc::calloc(
            src.args.len(),
            std::mem::size_of::<ManifestArg>(),
        ) as *mut ManifestArg;
        for (i, a) in src.args.iter().enumerate() {
            populate_arg((*dst).args.add(i), a)?;
        }
    }

    populate_return(&mut (*dst).ret, &src.ret)?;

    let (cs, nc) = populate_constraints(&src.constraints);
    (*dst).constraints = cs;
    (*dst).n_constraints = nc;

    (*dst).metadata_json = populate_metadata(&src.metadata);

    if src.is_pure() {
        if let Some(expr_val) = &src.expr {
            match build_expr(expr_val) {
                Ok(e) => (*dst).expr = e,
                Err(e) => return Err(e),
            }
        }
    }

    (*dst).group = match &src.group {
        Some(g) => c_strdup(g),
        None => ptr::null_mut(),
    };

    if !src.terminals.is_empty() {
        (*dst).n_terminals = src.terminals.len();
        (*dst).terminals = libc::calloc(
            src.terminals.len(),
            std::mem::size_of::<ManifestTerminal>(),
        ) as *mut ManifestTerminal;
        for (i, t) in src.terminals.iter().enumerate() {
            populate_terminal((*dst).terminals.add(i), t);
        }
    }

    Ok(())
}

unsafe fn populate_pool(dst: *mut ManifestPool, src: &morloc_manifest::Pool) {
    (*dst).lang = c_strdup(&src.lang);
    let n = src.exec.len();
    (*dst).exec = libc::calloc(n + 1, std::mem::size_of::<*mut c_char>()) as *mut *mut c_char;
    for (i, e) in src.exec.iter().enumerate() {
        *(*dst).exec.add(i) = c_strdup(e);
    }
    *(*dst).exec.add(n) = ptr::null_mut();
    (*dst).socket = c_strdup(&src.socket);
    (*dst).metadata_json = populate_metadata(&src.metadata);
    (*dst).allow_string_null = src.allow_string_null;
}

unsafe fn populate_cmd_group(dst: *mut ManifestCmdGroup, src: &morloc_manifest::CmdGroup) {
    (*dst).name = c_strdup(&src.name);
    let (d, n) = populate_str_vec(&src.desc);
    (*dst).desc = d;
    (*dst).n_desc = n;
    (*dst).metadata_json = populate_metadata(&src.metadata);
}

unsafe fn populate_service(dst: *mut ManifestService, src: &morloc_manifest::Service) {
    (*dst).stype = nullable_strdup(src.service_type.as_deref());
    (*dst).host = nullable_strdup(src.host.as_deref());
    (*dst).port = src.port.unwrap_or(0);
    (*dst).socket = nullable_strdup(src.socket.as_deref());
    (*dst).metadata_json = populate_metadata(&src.metadata);
}

// -- parse_manifest -----------------------------------------------------------
//
// Reads a manifest JSON string, parses it via the canonical
// morloc-manifest crate (which performs the version staleness check),
// and converts the resulting Rust struct into owned C structs for
// daemon-side consumers. There is no separate JSON walker here -- the
// shape and validation rules live in one place (the morloc-manifest
// crate).

pub(crate) unsafe fn parse_manifest(
    text: *const c_char,
    errmsg: *mut *mut c_char,
) -> *mut Manifest {
    clear_errmsg(errmsg);
    let s = CStr::from_ptr(text).to_string_lossy();

    let parsed = match morloc_manifest::parse_manifest(&s) {
        Ok(p) => p,
        Err(e) => {
            set_errmsg(errmsg, &MorlocError::Other(e));
            return ptr::null_mut();
        }
    };

    let m = libc::calloc(1, std::mem::size_of::<Manifest>()) as *mut Manifest;
    (*m).name = c_strdup(&parsed.name);

    // build sub-object
    (*m).build.path = c_strdup(&parsed.build.path);
    (*m).build.time = parsed.build.time;
    (*m).build.morloc_version = c_strdup(&parsed.build.morloc_version);

    // pools
    if !parsed.pools.is_empty() {
        (*m).n_pools = parsed.pools.len();
        (*m).pools = libc::calloc(
            parsed.pools.len(),
            std::mem::size_of::<ManifestPool>(),
        ) as *mut ManifestPool;
        for (i, p) in parsed.pools.iter().enumerate() {
            populate_pool((*m).pools.add(i), p);
        }
    }

    // commands
    if !parsed.commands.is_empty() {
        (*m).n_commands = parsed.commands.len();
        (*m).commands = libc::calloc(
            parsed.commands.len(),
            std::mem::size_of::<ManifestCommand>(),
        ) as *mut ManifestCommand;
        for (i, c) in parsed.commands.iter().enumerate() {
            if let Err(e) = populate_command((*m).commands.add(i), c) {
                set_errmsg(errmsg, &e);
                free_manifest(m);
                return ptr::null_mut();
            }
        }
    }

    // groups
    if !parsed.groups.is_empty() {
        (*m).n_groups = parsed.groups.len();
        (*m).groups = libc::calloc(
            parsed.groups.len(),
            std::mem::size_of::<ManifestCmdGroup>(),
        ) as *mut ManifestCmdGroup;
        for (i, g) in parsed.groups.iter().enumerate() {
            populate_cmd_group((*m).groups.add(i), g);
        }
    }

    // service
    if let Some(svc) = &parsed.service {
        (*m).service =
            libc::calloc(1, std::mem::size_of::<ManifestService>()) as *mut ManifestService;
        populate_service((*m).service, svc);
    }

    (*m).metadata_json = populate_metadata(&parsed.metadata);
    (*m).unsafe_skip_null_check = parsed.unsafe_skip_null_check;
    (*m).rust = Box::into_raw(Box::new(parsed));

    m
}

// -- read_manifest ------------------------------------------------------------

pub(crate) unsafe fn read_manifest(
    path: *const c_char,
    errmsg: *mut *mut c_char,
) -> *mut Manifest {
    clear_errmsg(errmsg);
    let path_str = CStr::from_ptr(path).to_string_lossy();
    match std::fs::read_to_string(path_str.as_ref()) {
        Ok(text) => {
            // Pool exec paths are relative to the manifest's own directory.
            // The router spawns pools straight from this parsed C manifest,
            // so resolve them to absolute here (dirname of the manifest
            // file). The single-program daemon spawns pools from the Rust
            // manifest and does not depend on this.
            let resolved = resolve_pool_paths(&text, path_str.as_ref());
            let c_text = CString::new(resolved).unwrap_or_default();
            parse_manifest(c_text.as_ptr(), errmsg)
        }
        Err(e) => {
            set_errmsg(errmsg, &MorlocError::Io(e));
            ptr::null_mut()
        }
    }
}

/// Rewrite each pool's executable path (the last `exec` element) to an
/// absolute path resolved against the manifest file's directory, leaving
/// the interpreter token and any already-absolute path untouched. Returns
/// the original text unchanged if it cannot be parsed as JSON.
fn resolve_pool_paths(text: &str, manifest_path: &str) -> String {
    let dir = match std::path::Path::new(manifest_path)
        .canonicalize()
        .ok()
        .and_then(|p| p.parent().map(|d| d.to_path_buf()))
    {
        Some(d) => d,
        None => return text.to_string(),
    };
    let mut v: serde_json::Value = match serde_json::from_str(text) {
        Ok(v) => v,
        Err(_) => return text.to_string(),
    };
    if let Some(pools) = v.get_mut("pools").and_then(|p| p.as_array_mut()) {
        for pool in pools {
            if let Some(exec) = pool.get_mut("exec").and_then(|e| e.as_array_mut()) {
                if let Some(last) = exec.last_mut() {
                    if let Some(s) = last.as_str() {
                        if std::path::Path::new(s).is_relative() {
                            let abs = dir.join(s).to_string_lossy().into_owned();
                            *last = serde_json::Value::String(abs);
                        }
                    }
                }
            }
        }
    }
    serde_json::to_string(&v).unwrap_or_else(|_| text.to_string())
}

// -- free_manifest ------------------------------------------------------------
//
// Walks the v2 C structs and releases every owned C string + sub-allocation.
// Helper functions mirror the populate_* helpers above for symmetry.

unsafe fn free_str_array(arr: *mut *mut c_char) {
    if arr.is_null() {
        return;
    }
    let mut j = 0;
    while !(*arr.add(j)).is_null() {
        libc::free(*arr.add(j) as *mut c_void);
        j += 1;
    }
    libc::free(arr as *mut c_void);
}

unsafe fn free_constraints(ptr: *mut ManifestConstraint, n: usize) {
    if ptr.is_null() {
        return;
    }
    for i in 0..n {
        let c = &*ptr.add(i);
        if !c.ctype.is_null() {
            libc::free(c.ctype as *mut c_void);
        }
        if !c.value_json.is_null() {
            libc::free(c.value_json as *mut c_void);
        }
    }
    libc::free(ptr as *mut c_void);
}

unsafe fn free_arg(arg: &ManifestArg) {
    if !arg.schema.is_null() {
        CSchema::free(arg.schema);
    }
    if !arg.type_desc.is_null() {
        libc::free(arg.type_desc as *mut c_void);
    }
    if !arg.metavar.is_null() {
        libc::free(arg.metavar as *mut c_void);
    }
    if !arg.long_opt.is_null() {
        libc::free(arg.long_opt as *mut c_void);
    }
    if !arg.long_rev.is_null() {
        libc::free(arg.long_rev as *mut c_void);
    }
    if !arg.default_val.is_null() {
        libc::free(arg.default_val as *mut c_void);
    }
    free_str_array(arg.desc);
    free_constraints(arg.constraints, arg.n_constraints);
    if !arg.grp_long.is_null() {
        libc::free(arg.grp_long as *mut c_void);
    }
    if !arg.entries.is_null() {
        for i in 0..arg.n_entries {
            let ge = &*arg.entries.add(i);
            if !ge.key.is_null() {
                libc::free(ge.key as *mut c_void);
            }
            if !ge.arg.is_null() {
                free_arg(&*ge.arg);
                libc::free(ge.arg as *mut c_void);
            }
        }
        libc::free(arg.entries as *mut c_void);
    }
    if !arg.metadata_json.is_null() {
        libc::free(arg.metadata_json as *mut c_void);
    }
}

unsafe fn free_return(ret: &ManifestReturn) {
    if !ret.schema.is_null() {
        CSchema::free(ret.schema);
    }
    if !ret.type_desc.is_null() {
        libc::free(ret.type_desc as *mut c_void);
    }
    free_str_array(ret.desc);
    free_constraints(ret.constraints, ret.n_constraints);
    if !ret.metadata_json.is_null() {
        libc::free(ret.metadata_json as *mut c_void);
    }
    if !ret.mime.is_null() {
        libc::free(ret.mime as *mut c_void);
    }
    if !ret.writer_schema.is_null() {
        libc::free(ret.writer_schema as *mut c_void);
    }
}

unsafe fn free_terminal(t: &ManifestTerminal) {
    if !t.long.is_null() {
        libc::free(t.long as *mut c_void);
    }
    if !t.entry.is_null() {
        libc::free(t.entry as *mut c_void);
    }
    if !t.description.is_null() {
        libc::free(t.description as *mut c_void);
    }
}

pub(crate) unsafe fn free_manifest(manifest: *mut Manifest) {
    if manifest.is_null() {
        return;
    }
    let m = &*manifest;
    if !m.rust.is_null() {
        drop(Box::from_raw(m.rust));
    }
    if !m.name.is_null() {
        libc::free(m.name as *mut c_void);
    }
    // build sub-object
    if !m.build.path.is_null() {
        libc::free(m.build.path as *mut c_void);
    }
    if !m.build.morloc_version.is_null() {
        libc::free(m.build.morloc_version as *mut c_void);
    }
    // pools
    for i in 0..m.n_pools {
        let pool = &*m.pools.add(i);
        if !pool.lang.is_null() {
            libc::free(pool.lang as *mut c_void);
        }
        free_str_array(pool.exec);
        if !pool.socket.is_null() {
            libc::free(pool.socket as *mut c_void);
        }
        if !pool.metadata_json.is_null() {
            libc::free(pool.metadata_json as *mut c_void);
        }
    }
    if !m.pools.is_null() {
        libc::free(m.pools as *mut c_void);
    }
    // commands
    for i in 0..m.n_commands {
        let cmd = &*m.commands.add(i);
        if !cmd.name.is_null() {
            libc::free(cmd.name as *mut c_void);
        }
        if !cmd.needed_pools.is_null() {
            libc::free(cmd.needed_pools as *mut c_void);
        }
        free_str_array(cmd.desc);
        for j in 0..cmd.n_args {
            free_arg(&*cmd.args.add(j));
        }
        if !cmd.args.is_null() {
            libc::free(cmd.args as *mut c_void);
        }
        free_return(&cmd.ret);
        free_constraints(cmd.constraints, cmd.n_constraints);
        if !cmd.group.is_null() {
            libc::free(cmd.group as *mut c_void);
        }
        if !cmd.metadata_json.is_null() {
            libc::free(cmd.metadata_json as *mut c_void);
        }
        for j in 0..cmd.n_terminals {
            free_terminal(&*cmd.terminals.add(j));
        }
        if !cmd.terminals.is_null() {
            libc::free(cmd.terminals as *mut c_void);
        }
        // Note: cmd.expr is owned by the C side and freed by its own
        // free function in eval_ffi.rs (not in scope here).
    }
    if !m.commands.is_null() {
        libc::free(m.commands as *mut c_void);
    }
    // groups
    for i in 0..m.n_groups {
        let g = &*m.groups.add(i);
        if !g.name.is_null() {
            libc::free(g.name as *mut c_void);
        }
        free_str_array(g.desc);
        if !g.metadata_json.is_null() {
            libc::free(g.metadata_json as *mut c_void);
        }
    }
    if !m.groups.is_null() {
        libc::free(m.groups as *mut c_void);
    }
    // service
    if !m.service.is_null() {
        let svc = &*m.service;
        if !svc.stype.is_null() {
            libc::free(svc.stype as *mut c_void);
        }
        if !svc.host.is_null() {
            libc::free(svc.host as *mut c_void);
        }
        if !svc.socket.is_null() {
            libc::free(svc.socket as *mut c_void);
        }
        if !svc.metadata_json.is_null() {
            libc::free(svc.metadata_json as *mut c_void);
        }
        libc::free(m.service as *mut c_void);
    }
    if !m.metadata_json.is_null() {
        libc::free(m.metadata_json as *mut c_void);
    }
    libc::free(manifest as *mut c_void);
}

// -- manifest_to_discovery_json -----------------------------------------------
//
// Emits a v2-shape JSON describing the manifest's commands. Used by the
// daemon/router code for discovery RPC. The output mirrors the morloc
// compiler's manifest format closely (no v1 legacy field names).

// A manifest's schemas are roots built at load.
unsafe fn manifest_root<'a>(cs: *const CSchema) -> &'a std::sync::Arc<morloc_runtime_types::schema::SchemaRoot> {
    CSchema::root(cs).unwrap_or_else(|e| morloc_runtime_types::panic::fatal(&e.to_string()))
}

pub(crate) unsafe fn manifest_to_discovery_json(manifest: *const Manifest) -> *mut c_char {
    if manifest.is_null() {
        return ptr::null_mut();
    }
    let m = &*manifest;

    use crate::json_ffi::json_buf_new;
    use crate::json_ffi::json_buf_finish;
    use crate::json_ffi::json_write_obj_start;
    use crate::json_ffi::json_write_obj_end;
    use crate::json_ffi::json_write_arr_start;
    use crate::json_ffi::json_write_arr_end;
    use crate::json_ffi::json_write_key;
    use crate::json_ffi::json_write_string;
    use crate::json_ffi::json_write_bool;

    let jb = json_buf_new();
    json_write_obj_start(jb);

    let name_key = b"name\0".as_ptr() as *const c_char;
    let type_key = b"type\0".as_ptr() as *const c_char;
    let kind_key = b"kind\0".as_ptr() as *const c_char;
    let schema_key = b"schema\0".as_ptr() as *const c_char;

    json_write_key(jb, name_key);
    json_write_string(
        jb,
        if m.name.is_null() {
            b"unknown\0".as_ptr() as *const c_char
        } else {
            m.name
        },
    );

    // Surface the morloc compiler version that built this manifest.
    if !m.build.morloc_version.is_null() {
        let mv_key = b"morloc_version\0".as_ptr() as *const c_char;
        json_write_key(jb, mv_key);
        json_write_string(jb, m.build.morloc_version);
    }

    let commands_key = b"commands\0".as_ptr() as *const c_char;
    json_write_key(jb, commands_key);
    json_write_arr_start(jb);

    for i in 0..m.n_commands {
        let cmd = &*m.commands.add(i);
        // Internal (synthesized) commands -- e.g. `@render` entries -- are hidden
        // from discovery; a client selects them via `?render=<flag>` on the
        // parent (see the `renders` metadata below).
        if cmd.internal {
            continue;
        }
        json_write_obj_start(jb);

        json_write_key(jb, name_key);
        json_write_string(jb, cmd.name);

        json_write_key(jb, type_key);
        json_write_string(
            jb,
            if cmd.is_pure {
                b"pure\0".as_ptr() as *const c_char
            } else {
                b"remote\0".as_ptr() as *const c_char
            },
        );

        // Return descriptor (nested return object).
        if !cmd.ret.type_desc.is_null() || !cmd.ret.schema.is_null() {
            let ret_key = b"return\0".as_ptr() as *const c_char;
            json_write_key(jb, ret_key);
            json_write_obj_start(jb);
            if !cmd.ret.type_desc.is_null() {
                json_write_key(jb, type_key);
                json_write_string(jb, cmd.ret.type_desc);
            }
            if let Some(root) = (!cmd.ret.schema.is_null()).then(|| manifest_root(cmd.ret.schema)) {
                json_write_key(jb, schema_key);
                json_write_string(jb, root.c_text().as_ptr());
            }
            json_write_obj_end(jb);
        }

        // Args. Each arg's schema (if any) is on the arg itself; no
        // parallel array, no flag-skipping bug.
        let args_key = b"args\0".as_ptr() as *const c_char;
        json_write_key(jb, args_key);
        json_write_arr_start(jb);
        for a in 0..cmd.n_args {
            let arg = &*cmd.args.add(a);
            json_write_obj_start(jb);

            json_write_key(jb, kind_key);
            match arg.kind {
                ManifestArgKind::Pos => json_write_string(jb, b"pos\0".as_ptr() as *const c_char),
                ManifestArgKind::Opt => json_write_string(jb, b"opt\0".as_ptr() as *const c_char),
                ManifestArgKind::Flag => json_write_string(jb, b"flag\0".as_ptr() as *const c_char),
                ManifestArgKind::Grp => json_write_string(jb, b"grp\0".as_ptr() as *const c_char),
            }

            if !arg.metavar.is_null() {
                json_write_key(jb, b"metavar\0".as_ptr() as *const c_char);
                json_write_string(jb, arg.metavar);
            }
            if !arg.type_desc.is_null() {
                json_write_key(jb, type_key);
                json_write_string(jb, arg.type_desc);
            }
            if let Some(root) = (!arg.schema.is_null() && arg.kind != ManifestArgKind::Flag).then(|| manifest_root(arg.schema)) {
                json_write_key(jb, schema_key);
                json_write_string(jb, root.c_text().as_ptr());
            }
            if !arg.default_val.is_null() {
                json_write_key(jb, b"default\0".as_ptr() as *const c_char);
                json_write_string(jb, arg.default_val);
            }
            if !arg.long_opt.is_null() {
                json_write_key(jb, b"long\0".as_ptr() as *const c_char);
                json_write_string(jb, arg.long_opt);
            }
            if arg.short_opt != 0 {
                let short_str = [arg.short_opt as u8, 0];
                json_write_key(jb, b"short\0".as_ptr() as *const c_char);
                json_write_string(jb, short_str.as_ptr() as *const c_char);
            }
            if arg.n_desc > 0 && !arg.desc.is_null() && !(*arg.desc).is_null() {
                let first = *arg.desc;
                if *first != 0 {
                    let desc_key = b"desc\0".as_ptr() as *const c_char;
                    json_write_key(jb, desc_key);
                    json_write_string(jb, first);
                }
            }

            json_write_obj_end(jb);
        }
        json_write_arr_end(jb);

        // Render/format projections: the `?render=<flag>` options, each flag's
        // media type (from the entry command's `@mime`), and whether it is the
        // `@default` (fired when `?render` is omitted). `?render=raw` always
        // yields the command's own typed value.
        if cmd.n_terminals > 0 {
            let renders_key = b"renders\0".as_ptr() as *const c_char;
            let flag_key = b"flag\0".as_ptr() as *const c_char;
            let default_flag_key = b"default\0".as_ptr() as *const c_char;
            let mime_key = b"mime\0".as_ptr() as *const c_char;
            json_write_key(jb, renders_key);
            json_write_arr_start(jb);
            for j in 0..cmd.n_terminals {
                let t = &*cmd.terminals.add(j);
                // An action with no entry runs only from the command line.
                if t.entry.is_null() {
                    continue;
                }
                json_write_obj_start(jb);
                if !t.long.is_null() {
                    json_write_key(jb, flag_key);
                    json_write_string(jb, t.long);
                }
                json_write_key(jb, default_flag_key);
                json_write_bool(jb, t.default);
                // The entry command's media type, if any.
                if !t.entry.is_null() {
                    if let Some(ec) = m.command_by_name(CStr::from_ptr(t.entry)) {
                        if !ec.ret.mime.is_null() {
                            json_write_key(jb, mime_key);
                            json_write_string(jb, ec.ret.mime);
                        }
                    }
                }
                json_write_obj_end(jb);
            }
            json_write_arr_end(jb);
        }

        if cmd.n_desc > 0 && !cmd.desc.is_null() && !(*cmd.desc).is_null() {
            let first = *cmd.desc;
            if *first != 0 {
                json_write_key(jb, b"desc\0".as_ptr() as *const c_char);
                json_write_string(jb, first);
            }
        }

        if !cmd.group.is_null() {
            json_write_key(jb, b"group\0".as_ptr() as *const c_char);
            json_write_string(jb, cmd.group);
        }

        json_write_obj_end(jb);
    }

    json_write_arr_end(jb);

    if m.n_groups > 0 {
        let groups_key = b"groups\0".as_ptr() as *const c_char;
        json_write_key(jb, groups_key);
        json_write_arr_start(jb);
        for i in 0..m.n_groups {
            let g = &*m.groups.add(i);
            json_write_obj_start(jb);
            json_write_key(jb, name_key);
            json_write_string(jb, g.name);
            if g.n_desc > 0 && !g.desc.is_null() && !(*g.desc).is_null() {
                json_write_key(jb, b"desc\0".as_ptr() as *const c_char);
                json_write_string(jb, *g.desc);
            }
            json_write_obj_end(jb);
        }
        json_write_arr_end(jb);
    }

    json_write_obj_end(jb);
    json_buf_finish(jb)
}

#[cfg(test)]
mod literal_tests {
    use super::*;

    #[test]
    fn malformed_literals_are_errors() {
        let _shm = crate::init_test_shm();
        let lit = |lt: &str, v: Option<&str>| {
            let mut j = serde_json::json!({"tag": "lit", "schema": lt, "lit_type": lt});
            if let Some(v) = v {
                j["value"] = serde_json::json!(v);
            }
            unsafe { build_expr(&j) }
        };
        assert!(lit("u1", Some("300")).is_err(), "out-of-range u1 became a value");
        assert!(lit("i4", Some("twelve")).is_err());
        assert!(lit("f8", None).is_err(), "a missing value became a value");
        assert!(lit("u1", Some("200")).is_ok());
    }

    // FMT-12: an expression's schema is the hint-free text of a general
    // type; a hinted one is refused, not written.
    #[test]
    fn an_expression_schema_with_hints_is_refused() {
        let _shm = crate::init_test_shm();
        let j = serde_json::json!({"tag": "show", "schema": "<Name>s",
            "child": {"tag": "lit", "schema": "u1", "lit_type": "u1", "value": "1"}});
        let e = unsafe { build_expr(&j) }.err().expect("a hinted expression schema was read");
        assert!(e.to_string().contains("<Name>s"), "{e}");
    }
}

#[cfg(test)]
mod root_tests {
    use super::*;

    fn manifest(args: &str, ret: &str) -> String {
        format!(
            r#"{{"name": "main",
                "build": {{"path": "/tmp/x", "time": 0, "morloc_version": "{}"}},
                "pools": [{{"lang": "py", "exec": ["python3", "pool.py"], "socket": "sock-py", "metadata": {{}}}}],
                "commands": [{{"name": "f", "type": "remote", "mid": 1, "pool": 0, "needed_pools": [0],
                               "args": {args}, "return": {ret}}}],
                "groups": [], "metadata": {{}}}}"#,
            env!("CARGO_PKG_VERSION")
        )
    }

    // FMT-12
    #[test]
    fn a_manifest_gives_each_schema_a_root_writing_its_hint_free_text() {
        let text = manifest(
            r#"[{"kind": "pos", "key": "_1", "schema": "a<dict>m21xi41ys", "general_schema": "am21xi41ys"},
                {"kind": "flag", "key": "v", "long": "v"}]"#,
            r#"{"schema": "<dict>m21xi41ys", "general_schema": "m21xi41ys"}"#,
        );
        let c = CString::new(text).unwrap();
        let mut err: *mut c_char = ptr::null_mut();
        unsafe {
            let m = parse_manifest(c.as_ptr(), &mut err);
            assert!(!m.is_null() && err.is_null());
            let cmd = &*(*m).commands;
            let text_of = |s: *mut CSchema| CSchema::root(s).expect("not a root").text().to_string();
            assert_eq!(text_of((*cmd.args).schema), "am21xi41ys");
            assert!(CSchema::tree((*cmd.args).schema).parameters[0].hint.is_some());
            assert_eq!(text_of((*cmd.args.add(1)).schema), "b");
            assert_eq!(text_of(cmd.ret.schema), "m21xi41ys");
            free_manifest(m);
        }
    }

    // FMT-12
    #[test]
    fn a_manifest_schema_with_hints_and_no_hint_free_text_is_refused() {
        let text = manifest(r#"[]"#, r#"{"schema": "<dict>m21xi41ys"}"#);
        let c = CString::new(text).unwrap();
        let mut err: *mut c_char = ptr::null_mut();
        unsafe {
            let m = parse_manifest(c.as_ptr(), &mut err);
            assert!(m.is_null() && !err.is_null());
            let msg = CStr::from_ptr(err).to_string_lossy().into_owned();
            libc::free(err as *mut c_void);
            assert!(msg.contains("<dict>m21xi41ys") && msg.contains("hints"), "{msg}");
        }
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn build_manifest_expr(json_str: *const c_char, errmsg: *mut *mut c_char) -> *mut MorlocExpression {
        super::build_manifest_expr(json_str, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn parse_manifest(text: *const c_char, errmsg: *mut *mut c_char) -> *mut Manifest {
        super::parse_manifest(text, errmsg)
    }

}
