use crate::error::MorlocError;

/// Declares `SerialType` and `SerialType::ALL` from one list of variants,
/// so no kind can be declared without being listed.
macro_rules! serial_types {
    ($($(#[$meta:meta])* $name:ident = $tag:expr,)*) => {
        /// Morloc serial type identifiers, matching the C enum morloc_serial_type.
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        #[repr(u32)]
        pub enum SerialType {
            $($(#[$meta])* $name = $tag,)*
        }

        impl SerialType {
            /// Every kind.
            pub const ALL: &'static [SerialType] = &[$(SerialType::$name,)*];
        }
    };
}

serial_types! {
    Nil = 0,
    Bool = 1,
    Sint8 = 2,
    Sint16 = 3,
    Sint32 = 4,
    Sint64 = 5,
    Uint8 = 6,
    Uint16 = 7,
    Uint32 = 8,
    Uint64 = 9,
    Float32 = 10,
    Float64 = 11,
    String = 13,
    Array = 14,
    Tuple = 15,
    Map = 16,
    Optional = 17,
    Int = 18,       // variable-width integer
    Table = 19,     // Arrow IPC primitive. Schema entries (if any) are open
                    // constraints on the buffer's actual schema; the binary
                    // layout is fully described by the Arrow buffer itself.
    Recur = 20,     // Back-reference to a named schema declared by `&<klen><name>`
    IFile = 21,     // Random-access stream-file handle (read-only).
    OStream = 22,   // Sequential stream-file writer handle.
    IStream = 23,   // Sequential stream-file reader handle.
    Alphabet = 24,  // A `data` type whose constructors are spelled by byte
                    // symbols (FMT-14). One byte: the symbol itself. The
                    // symbol set is a 256-bit bitmap in `offsets`.
    Variant = 26,   // A `data` type with at least one constructor that takes
                    // arguments. Sixteen bytes: a tag byte, padding, and a
                    // relative pointer to the payload.
                    // Tag == declaration ordinal, as for Enum.
    Enum = 25,      // A `data` type whose constructors take no arguments. One
                    // byte: the constructor's 0-based position in the
                    // declaration, which is the wire tag.
                    //
                    // Tag 12 is retired and must not be reused.
                    //
                    // Declaration order is part of the type's wire contract:
                    // appending a constructor keeps every existing value
                    // byte-identical, reordering does not.
}

impl SerialType {
    /// The kind a C schema's `u32` tag names, or `None` for an unknown tag.
    pub fn from_u32(tag: u32) -> Option<SerialType> {
        SerialType::ALL.iter().copied().find(|k| *k as u32 == tag)
    }
}

/// Schema character codes for parsing schema strings.
const SCHEMA_NIL: u8 = b'z';
const SCHEMA_BOOL: u8 = b'b';
const SCHEMA_SINT: u8 = b'i';
const SCHEMA_UINT: u8 = b'u';
const SCHEMA_FLOAT: u8 = b'f';
const SCHEMA_STRING: u8 = b's';
const SCHEMA_ARRAY: u8 = b'a';
const SCHEMA_TUPLE: u8 = b't';
const SCHEMA_MAP: u8 = b'm';
const SCHEMA_OPTIONAL: u8 = b'?';
const SCHEMA_INT: u8 = b'j';
const SCHEMA_TABLE: u8 = b'T';
const SCHEMA_IFILE: u8 = b'F';
const SCHEMA_OSTREAM: u8 = b'O';
const SCHEMA_ISTREAM: u8 = b'I';
const SCHEMA_ENUM: u8 = b'e';
const SCHEMA_VARIANT: u8 = b'v';
const SCHEMA_ALPHABET: u8 = b'A';

/// Words in an alphabet's symbol bitmap.
pub const ALPHABET_WORDS: usize = 4;

/// The symbols of an alphabet as its 256-bit bitmap.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SymbolSet([usize; ALPHABET_WORDS]);

impl SymbolSet {
    /// Whether `b` is a symbol.
    #[inline]
    pub fn has(&self, b: u8) -> bool {
        (self.0[usize::from(b >> 6)] >> (b & 63)) & 1 == 1
    }

    /// The tables that check many bytes against this set at once.
    pub fn scan(&self) -> SymbolScan {
        let mut low = [0u8; 16];
        let mut high = [0u8; 16];
        for b in (0u8..=255).filter(|b| self.has(*b)) {
            let (lo, hi) = (usize::from(b & 15), b >> 4);
            if hi < 8 {
                low[lo] |= 1 << hi;
            } else {
                high[lo] |= 1 << (hi - 8);
            }
        }
        SymbolScan { set: *self, low, high }
    }
}

/// An alphabet's symbols as nibble tables: `low[l]` has bit `h` set when
/// the byte `h << 4 | l` is a symbol, for `h` below 8, and `high[l]` bit
/// `h - 8` for the rest. A byte is a symbol when its table row holds the
/// bit its high nibble picks, so a vector of bytes is checked with three
/// byte shuffles, or two when every symbol is ASCII and `high` is empty.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct SymbolScan {
    set: SymbolSet,
    low: [u8; 16],
    high: [u8; 16],
}

#[cfg(target_arch = "x86_64")]
const NIBBLE_BIT: [u8; 16] = [1, 2, 4, 8, 16, 32, 64, 128, 1, 2, 4, 8, 16, 32, 64, 128];

impl SymbolScan {
    /// The set these tables check.
    pub fn set(&self) -> SymbolSet {
        self.set
    }

    /// Whether every symbol is below 0x80.
    pub fn is_ascii(&self) -> bool {
        self.high == [0; 16]
    }

    /// The offset of the first byte of `bytes` that is not a symbol.
    pub fn first_outside(&self, bytes: &[u8]) -> Option<usize> {
        #[cfg(target_arch = "x86_64")]
        if bytes.len() >= 16 {
            if bytes.len() >= 32 && std::arch::is_x86_feature_detected!("avx2") {
                // SAFETY: the CPU has AVX2.
                return unsafe { self.first_outside_avx2(bytes) };
            }
            if std::arch::is_x86_feature_detected!("ssse3") {
                // SAFETY: the CPU has SSSE3.
                return unsafe { self.first_outside_ssse3(bytes) };
            }
        }
        self.first_outside_scalar(bytes)
    }

    fn first_outside_scalar(&self, bytes: &[u8]) -> Option<usize> {
        bytes.iter().position(|&b| !self.set.has(b))
    }

    /// # Safety
    /// The CPU has SSSE3, and `bytes` holds at least 16 bytes.
    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "ssse3")]
    unsafe fn first_outside_ssse3(&self, bytes: &[u8]) -> Option<usize> {
        if self.is_ascii() {
            self.first_outside_ssse3_as::<true>(bytes)
        } else {
            self.first_outside_ssse3_as::<false>(bytes)
        }
    }

    /// # Safety
    /// As `first_outside_ssse3`.
    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "ssse3")]
    unsafe fn first_outside_ssse3_as<const ASCII: bool>(&self, bytes: &[u8]) -> Option<usize> {
        let n = bytes.len();
        debug_assert!(n >= 16);
        let mut at = 0;
        while at + 16 <= n {
            let miss = self.misses16::<ASCII>(bytes.as_ptr().add(at));
            if miss != 0 {
                return Some(at + miss.trailing_zeros() as usize);
            }
            at += 16;
        }
        if at < n {
            let last = n - 16;
            let miss = self.misses16::<ASCII>(bytes.as_ptr().add(last));
            if miss != 0 {
                return Some(last + miss.trailing_zeros() as usize);
            }
        }
        None
    }

    /// # Safety
    /// The CPU has AVX2, and `bytes` holds at least 32 bytes.
    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    unsafe fn first_outside_avx2(&self, bytes: &[u8]) -> Option<usize> {
        if self.is_ascii() {
            self.first_outside_avx2_as::<true>(bytes)
        } else {
            self.first_outside_avx2_as::<false>(bytes)
        }
    }

    /// # Safety
    /// As `first_outside_avx2`.
    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    unsafe fn first_outside_avx2_as<const ASCII: bool>(&self, bytes: &[u8]) -> Option<usize> {
        let n = bytes.len();
        debug_assert!(n >= 32);
        let mut at = 0;
        while at + 32 <= n {
            let miss = self.misses32::<ASCII>(bytes.as_ptr().add(at));
            if miss != 0 {
                return Some(at + miss.trailing_zeros() as usize);
            }
            at += 32;
        }
        if at < n {
            let last = n - 32;
            let miss = self.misses32::<ASCII>(bytes.as_ptr().add(last));
            if miss != 0 {
                return Some(last + miss.trailing_zeros() as usize);
            }
        }
        None
    }

    /// One bit per byte of the 16 at `p` that is not a symbol.
    ///
    /// # Safety
    /// The CPU has SSSE3, and `p` addresses 16 readable bytes.
    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "ssse3")]
    #[inline]
    unsafe fn misses16<const ASCII: bool>(&self, p: *const u8) -> u32 {
        use std::arch::x86_64::*;
        let low = _mm_loadu_si128(self.low.as_ptr().cast());
        let high = _mm_loadu_si128(self.high.as_ptr().cast());
        let bit = _mm_loadu_si128(NIBBLE_BIT.as_ptr().cast());
        let v = _mm_loadu_si128(p.cast());
        let row = if ASCII {
            _mm_shuffle_epi8(low, v)
        } else {
            _mm_or_si128(_mm_shuffle_epi8(low, v), _mm_shuffle_epi8(high, _mm_xor_si128(v, _mm_set1_epi8(i8::MIN))))
        };
        let hi = _mm_and_si128(_mm_srli_epi16::<4>(v), _mm_set1_epi8(0x0f));
        let hit = _mm_and_si128(row, _mm_shuffle_epi8(bit, hi));
        _mm_movemask_epi8(_mm_cmpeq_epi8(hit, _mm_setzero_si128())) as u32
    }

    /// One bit per byte of the 32 at `p` that is not a symbol.
    ///
    /// # Safety
    /// The CPU has AVX2, and `p` addresses 32 readable bytes.
    #[cfg(target_arch = "x86_64")]
    #[target_feature(enable = "avx2")]
    #[inline]
    unsafe fn misses32<const ASCII: bool>(&self, p: *const u8) -> u32 {
        use std::arch::x86_64::*;
        let low = _mm256_broadcastsi128_si256(_mm_loadu_si128(self.low.as_ptr().cast()));
        let high = _mm256_broadcastsi128_si256(_mm_loadu_si128(self.high.as_ptr().cast()));
        let bit = _mm256_broadcastsi128_si256(_mm_loadu_si128(NIBBLE_BIT.as_ptr().cast()));
        let v = _mm256_loadu_si256(p.cast());
        let row = if ASCII {
            _mm256_shuffle_epi8(low, v)
        } else {
            _mm256_or_si256(
                _mm256_shuffle_epi8(low, v),
                _mm256_shuffle_epi8(high, _mm256_xor_si256(v, _mm256_set1_epi8(i8::MIN))),
            )
        };
        let hi = _mm256_and_si256(_mm256_srli_epi16::<4>(v), _mm256_set1_epi8(0x0f));
        let hit = _mm256_and_si256(row, _mm256_shuffle_epi8(bit, hi));
        _mm256_movemask_epi8(_mm256_cmpeq_epi8(hit, _mm256_setzero_si256())) as u32
    }
}
const _: () = assert!(usize::BITS == 64, "an alphabet's bitmap is four 64-bit words");

/// Recursive schema definition, mirroring the C Schema struct.
#[derive(Debug, Clone)]
pub struct Schema {
    pub serial_type: SerialType,
    /// Number of parameters, or of constructors for an enum.
    pub size: usize,
    /// Inline byte width of a value of this type.
    pub width: usize,
    /// Field offsets of a tuple or record; an array's fixed length, if any.
    pub offsets: Vec<usize>,
    /// Optional type hint string.
    pub hint: Option<String>,
    /// Child schemas (element type for arrays, field types for tuples, etc.).
    pub parameters: Vec<Schema>,
    /// Record field, table column or constructor names.
    pub keys: Vec<String>,
    /// The declared name on the outer node of a `&<klen><name>` declaration,
    /// or the referenced name on a `Recur` node; otherwise `None`.
    pub name: Option<String>,
    /// What the file of an `F`, `O` or `I` handle stores; `None` otherwise.
    pub storage: Option<std::sync::Arc<SchemaRoot>>,
}

impl Schema {
    /// A table schema declaring the given columns (none for the bare
    /// `T` form).
    pub fn table(params: Vec<Schema>, keys: Vec<String>) -> Self {
        make_table_schema(params, keys)
    }

    /// The fixed length of an array schema (`a:<n>`), if it has one.
    pub fn array_dim(&self) -> Option<usize> {
        if self.serial_type == SerialType::Array {
            self.offsets.first().copied()
        } else {
            None
        }
    }

    /// A list read and written as one item (CLI-21): `-f jsonl` writes it on
    /// one line, and `@form list` reads one per line, never its elements.
    pub fn is_byte_list(&self) -> bool {
        self.serial_type == SerialType::Array
            && self.parameters.first().is_some_and(|e| e.serial_type == SerialType::Uint8)
    }

    /// A list of fixed-width integers, `[I8]` to `[U64]`.
    pub fn is_fixed_int_list(&self) -> bool {
        self.serial_type == SerialType::Array
            && self.parameters.first().is_some_and(|e| match e.serial_type {
                SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64
                | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 => true,
                SerialType::Nil | SerialType::Bool | SerialType::Float32 | SerialType::Float64
                | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map
                | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur
                | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant
                | SerialType::Enum | SerialType::Alphabet => false,
            })
    }

    /// A value `-f raw` writes as its bytes (CLI-5): a `Str`, a list of
    /// fixed-width integers or an alphabet sequence, or an optional of one.
    pub fn is_raw_value(&self) -> bool {
        let value = if self.serial_type == SerialType::Optional {
            match self.parameters.first() {
                Some(inner) => inner,
                None => return false,
            }
        } else {
            self
        };
        value.serial_type == SerialType::String || value.is_fixed_int_list() || value.is_one_item_sequence()
    }

    /// A sequence `-f jsonl` writes on one line, as `@form list` reads one
    /// item (CLI-21): a byte list or an alphabet sequence.
    pub fn is_one_item_sequence(&self) -> bool {
        self.is_byte_list()
            || (self.serial_type == SerialType::Array
                && self.parameters.first().is_some_and(|e| e.serial_type == SerialType::Alphabet))
    }

    /// An array of `n` elements against this schema's fixed length, if any
    /// (DIM-3): every decoder of input checks it.
    pub fn check_len(&self, n: usize) -> Result<(), crate::error::MorlocError> {
        match self.array_dim() {
            Some(d) if d != n => Err(crate::error::MorlocError::Other(format!(
                "Array length mismatch: expected {}, got {}", d, n
            ))),
            _ => Ok(()),
        }
    }

    /// A list of `elem` with no fixed length (FMT-6).
    pub fn array(elem: Schema) -> Self {
        make_array_schema_with_dim(None, elem)
    }

    /// A tuple of `params` (FMT-6).
    pub fn tuple(params: Vec<Schema>) -> Self {
        make_tuple_schema(params)
    }

    /// A record of `params` named by `keys` (FMT-6).
    pub fn record(params: Vec<Schema>, keys: Vec<String>) -> Self {
        make_map_schema(params, keys)
    }

    pub fn primitive(serial_type: SerialType) -> Self {
        use crate::shm_types as shm;
        let width = match serial_type {
            SerialType::Nil => 0,
            SerialType::Bool | SerialType::Sint8 | SerialType::Uint8 | SerialType::Enum | SerialType::Alphabet => 1,
            SerialType::Sint16 | SerialType::Uint16 => 2,
            SerialType::Sint32 | SerialType::Uint32 | SerialType::Float32 => 4,
            SerialType::Sint64 | SerialType::Uint64 | SerialType::Float64 => 8,
            SerialType::Int => crate::slots::INT_SLOT_WIDTH,
            SerialType::String | SerialType::IFile
            | SerialType::OStream | SerialType::IStream
                => std::mem::size_of::<shm::Array>(),
            SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Table | SerialType::Recur | SerialType::Variant => 0,
        };
        Schema {
            serial_type,
            size: 0,
            width,
            offsets: Vec::new(),
            hint: None,
            parameters: Vec::new(),
            keys: Vec::new(),
            name: None,
            storage: None,
        }
    }

    /// Returns true if this type has a fixed byte width (no variable-length data).
    pub fn is_fixed_width(&self) -> bool {
        match self.serial_type {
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
            | SerialType::Float64 => true,
            // Records share tuple layout. Treating them as fixed-width means the
            // padding between fields is copied and hashed with the value, which
            // relies on SHM-6 (a new block reads as zero).
            SerialType::Tuple | SerialType::Map => {
                self.parameters.iter().all(|p| p.is_fixed_width())
            }
            SerialType::Enum | SerialType::Alphabet => true,
            SerialType::Optional => false,
            SerialType::Recur => false,
            SerialType::String | SerialType::Array | SerialType::Int | SerialType::Table | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant => false,
        }
    }

    /// True when this String/Array schema's data is one contiguous block of
    /// `size * elem_width` bytes that can be copied or hashed in bulk.
    /// Not `is_fixed_width()`, which is false for every Array.
    pub fn array_data_is_flat(&self) -> bool {
        match self.serial_type {
            SerialType::String => true,
            SerialType::Array => self.parameters.first().map_or(false, |e| e.is_fixed_width()),
            SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => false,
        }
    }

    /// Alignment requirement for this type.
    pub fn alignment(&self) -> usize {
        match self.serial_type {
            SerialType::Nil => 1,
            SerialType::Bool | SerialType::Sint8 | SerialType::Uint8 | SerialType::Enum | SerialType::Alphabet => 1,
            SerialType::Sint16 | SerialType::Uint16 => 2,
            SerialType::Sint32 | SerialType::Uint32 | SerialType::Float32 => 4,
            SerialType::Sint64 | SerialType::Uint64 | SerialType::Float64 => 8,
            SerialType::String | SerialType::Array | SerialType::Map
            | SerialType::Int | SerialType::Table | SerialType::IFile
            | SerialType::OStream | SerialType::IStream => {
                std::mem::size_of::<usize>() // pointer-sized alignment
            }
            SerialType::Recur => std::mem::size_of::<usize>(),
            SerialType::Tuple => {
                self.parameters
                    .iter()
                    .map(|p| p.alignment())
                    .max()
                    .unwrap_or(1)
            }
            SerialType::Optional | SerialType::Variant => {
                std::mem::size_of::<usize>()
            }
        }
    }

    /// The alignment the flat writers place the block a slot of `kind`
    /// points at on (FMT-6): an Int's limbs and a stream handle's path take
    /// none from `pointee`; a String's or Array's elements, an Optional's
    /// value and a Variant's arm are `pointee`. A sizer reserves
    /// `tail_slack` of it before the block.
    #[inline]
    pub fn tail_align(kind: SerialType, pointee: Option<&Schema>) -> usize {
        match (kind, pointee) {
            (SerialType::Int | SerialType::IFile | SerialType::OStream | SerialType::IStream, _) => std::mem::align_of::<u64>(),
            (SerialType::String, Some(e)) => e.alignment(),
            (SerialType::Array, Some(e)) => e.array_data_alignment(),
            (SerialType::Optional | SerialType::Variant, Some(p)) => p.alignment().max(1),
            (SerialType::String | SerialType::Array | SerialType::Optional | SerialType::Variant, None) => {
                debug_assert!(false, "tail_align: {kind:?} needs its pointee");
                1
            }
            (SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::Tuple | SerialType::Map | SerialType::Table | SerialType::Recur | SerialType::Enum | SerialType::Alphabet, _) => 1,
        }
    }

    /// The most padding placing a block at alignment `align` can insert.
    #[inline]
    pub const fn tail_slack(align: usize) -> usize {
        align.saturating_sub(1)
    }

    /// True if this schema is a primitive numeric type.
    pub fn is_primitive_numeric(&self) -> bool {
        match self.serial_type {
            SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64
            | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64
            | SerialType::Float32 | SerialType::Float64 => true,
            SerialType::Nil | SerialType::Bool | SerialType::String | SerialType::Array | SerialType::Tuple
            | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::Recur
            | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Enum
            | SerialType::Variant | SerialType::Alphabet => false,
        }
    }

    /// Alignment of an Array's element data buffer: 64 bytes for primitive
    /// numerics and alphabets, which share a byte vector's layout,
    /// otherwise the natural alignment.
    pub fn array_data_alignment(&self) -> usize {
        const MORLOC_ARRAY_DATA_ALIGN: usize = 64;
        let natural = self.alignment();
        if self.is_primitive_numeric() || self.serial_type == SerialType::Alphabet {
            std::cmp::max(MORLOC_ARRAY_DATA_ALIGN, natural)
        } else {
            natural
        }
    }
}

/// Parse a schema string into a Schema tree.
///
/// Grammar (positional, no separators):
/// - `z` Nil, `b` Bool, `s` String, `j` Int (arbitrary width)
/// - `i<n>`, `u<n>` signed, unsigned integer of n bytes (1, 2, 4, 8); `f4`, `f8`
/// - `a<s>` array of `s`; `a:<n><s>` with fixed length n (decimal)
/// - `?<s>` optional
/// - `t<c><s>...` tuple of c fields
/// - `m<c>(<k><key><s>)...` record of c named fields
/// - `e<c>(<k><name>)...` enum of c constructors
/// - `v<c>(<k><name><a><s>...)...` variant of c arms, each of arity a
/// - `T` table with no declared columns; `T:<c>(<k><key><s>)...` with c
/// - `F`, `O`, `I` IFile, OStream, IStream handles
/// - `&<k><name><s>` declares `name` for `s`; `^<k><name>` refers back to it
/// - `<hint><s>` attaches a language type hint
///
/// Counts c, a and key lengths k are one digit from `0-9a-zA-Z+/` (0-63), or
/// an escape for 64 or more (see `read_count`). Key lengths count UTF-8 bytes.
/// Example: `m24names1xi4` is a record {name: String, x: Sint32}.
pub fn parse_schema(input: &str) -> Result<Schema, MorlocError> {
    let bytes = input.as_bytes();
    let mut declared = Decls::default();
    let (mut schema, consumed) = parse_schema_r(bytes, 0, &mut declared, 0)?;
    if consumed != bytes.len() {
        return Err(MorlocError::Schema(format!(
            "trailing characters after schema at position {consumed}"
        )));
    }
    drop_unreferenced_names(&mut schema);
    close_declared_containers(&mut schema);
    Ok(schema)
}

/// A parsed schema and the text a writer writes for it (FMT-12). Only a
/// root has text; its parts are plain `Schema`s.
#[derive(Debug)]
pub struct SchemaRoot {
    tree: Schema,
    text: std::ffi::CString,
}

impl SchemaRoot {
    /// Text read where it enters, such as a header: the root writes the
    /// text it was parsed from, so text with hints is refused (FMT-12).
    pub fn parse(text: &str) -> Result<std::sync::Arc<SchemaRoot>, MorlocError> {
        let tree = parse_schema(text)?;
        if has_hints(&tree) {
            return Err(MorlocError::Schema(format!(
                "schema text {text:?} has language hints, and no writer writes hints"
            )));
        }
        Ok(std::sync::Arc::new(SchemaRoot { tree, text: c_text(text)? }))
    }

    /// The schema text of a header read from `source` (e.g. `file 'x'`).
    /// Only older builds wrote hints into headers; such a header is
    /// refused by name.
    pub fn read_header(text: &str, source: &str) -> Result<std::sync::Arc<SchemaRoot>, MorlocError> {
        let tree = parse_schema(text)
            .map_err(|e| MorlocError::Schema(format!("{source} has unparseable schema '{text}': {e}")))?;
        if has_hints(&tree) {
            return Err(MorlocError::Schema(format!(
                "{source} has the schema '{text}', which holds language hints: an older build of morloc \
                 wrote it, and this build does not read it. Regenerate the data from its source."
            )));
        }
        Ok(std::sync::Arc::new(SchemaRoot { tree, text: c_text(text)? }))
    }

    /// A compiled table entry: the tree is read from `concrete`, whose hints
    /// the language readers use, and the root writes `general`, the
    /// hint-free text of the same type (`None` when it is `concrete`).
    pub fn compiled(concrete: &str, general: Option<&str>) -> Result<std::sync::Arc<SchemaRoot>, MorlocError> {
        let tree = parse_schema(concrete)?;
        let text = match general {
            None => {
                if has_hints(&tree) {
                    return Err(MorlocError::Schema(format!(
                        "the compiled schema {concrete:?} has language hints and no hint-free text"
                    )));
                }
                concrete
            }
            Some(g) => {
                let written = parse_schema(g)?;
                if has_hints(&written) {
                    return Err(MorlocError::Schema(format!(
                        "the hint-free text {g:?} of the compiled schema {concrete:?} has language hints"
                    )));
                }
                if !schemas_equivalent(&tree, &written) {
                    return Err(MorlocError::Schema(format!(
                        "the compiled schema {concrete:?} and its hint-free text {g:?} mean different types"
                    )));
                }
                g
            }
        };
        Ok(std::sync::Arc::new(SchemaRoot { tree, text: c_text(text)? }))
    }

    pub fn tree(&self) -> &Schema {
        &self.tree
    }

    pub fn text(&self) -> &str {
        // SAFETY: `text` was built from a `&str` by `c_text`.
        unsafe { std::str::from_utf8_unchecked(self.text.to_bytes()) }
    }

    pub fn c_text(&self) -> &std::ffi::CStr {
        &self.text
    }
}

/// The tree a JSON writer walks to write a value in the forms its
/// `@encoding` directives chose (WIRE-13): the value's type with a `base64`
/// hint on each byte list written as base64, and no other hint.
#[derive(Debug)]
pub struct WriterSchema {
    tree: Schema,
}

impl WriterSchema {
    /// Read `text` as a writer schema of values of type `of`.
    pub fn parse(text: &str, of: &Schema) -> Result<WriterSchema, MorlocError> {
        let tree = parse_schema(text)?;
        if !writer_hints_only(&tree) {
            return Err(MorlocError::Schema(format!(
                "writer schema {text:?} has a hint other than `base64` on a byte list"
            )));
        }
        if !schemas_equivalent(&tree, of) {
            return Err(MorlocError::Schema(format!(
                "writer schema {text:?} does not describe the value it is to write"
            )));
        }
        Ok(WriterSchema { tree })
    }

    pub fn tree(&self) -> &Schema {
        &self.tree
    }
}

fn writer_hints_only(s: &Schema) -> bool {
    let hint_ok = match s.hint.as_deref() {
        None => true,
        Some("base64") => s.is_byte_list(),
        Some(_) => false,
    };
    hint_ok && s.parameters.iter().all(writer_hints_only)
}

fn has_hints(s: &Schema) -> bool {
    s.hint.is_some() || s.parameters.iter().any(has_hints)
}

fn c_text(text: &str) -> Result<std::ffi::CString, MorlocError> {
    std::ffi::CString::new(text).map_err(|_| MorlocError::Schema(format!("schema text {text:?} holds a NUL byte")))
}

/// Readers take the element schema of a list or optional on its own, so no
/// list or optional stays declared with an element that refers back to it:
/// the declaration moves into the element, the cycle entered one node later
/// (`&11am11x^11` reads as `a&11m11xa^11`). A cycle of lists and optionals
/// alone (`&11a^11`) has no other node to move it to and is unrolled once.
fn close_declared_containers(schema: &mut Schema) {
    if matches!(schema.serial_type, SerialType::Array | SerialType::Optional) {
        if let Some(name) = schema.name.clone() {
            if refers_to(&schema.parameters[0], &name) {
                if containers_only_cycle(&schema.parameters[0], &name) {
                    let element = reroot_under(schema, &schema.parameters[0]);
                    schema.parameters[0] = element;
                    schema.name = None;
                    return;
                }
                let inner = schema.parameters[0].name.clone().unwrap_or_else(|| format!("{name}e"));
                let mut wrapper = schema.clone();
                wrapper.name = None;
                wrapper.parameters = vec![make_recur_schema(inner.clone())];
                let mut body = splice(&name, &wrapper, &schema.parameters[0]);
                body.name = Some(inner.clone());
                settle_recur_widths(&mut body, &inner);
                schema.parameters[0] = body;
                schema.name = None;
            }
        }
    }
    for p in &mut schema.parameters {
        close_declared_containers(p);
    }
}

/// A declaration nothing refers back to is no declaration.
fn drop_unreferenced_names(s: &mut Schema) {
    if s.serial_type != SerialType::Recur {
        if let Some(n) = s.name.as_deref() {
            if !s.parameters.iter().any(|p| refers_to(p, n)) {
                s.name = None;
            }
        }
    }
    for p in &mut s.parameters {
        drop_unreferenced_names(p);
    }
}

/// True when the path from `s` down through lists and optionals reaches a
/// back-reference to `name`.
fn containers_only_cycle(s: &Schema, name: &str) -> bool {
    match s.serial_type {
        SerialType::Recur => s.name.as_deref() == Some(name),
        SerialType::Array | SerialType::Optional => containers_only_cycle(&s.parameters[0], name),
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Tuple | SerialType::Map | SerialType::Int | SerialType::Table | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => false,
    }
}

/// Give every back-reference to `name` the declaration's width; enclosing
/// Tuple/Map widths depend on it, so repeat until the width settles.
fn settle_recur_widths(body: &mut Schema, name: &str) {
    for _ in 0..16 {
        let prev = body.width;
        patch_recur_widths_in(body, name, prev);
        recalculate_container_widths(body);
        if body.width == prev {
            break;
        }
    }
}

/// Deepest nesting a schema string may have. Every walk over a schema
/// recurses once per level, so the depth is bounded on the way in.
pub const MAX_SCHEMA_DEPTH: usize = 128;

/// The enclosing `&` declarations, each with the name the parsed schema
/// gives it: a number unique in the schema, so that a back-reference names
/// one node however a walk reaches it.
#[derive(Default)]
struct Decls {
    stack: Vec<(String, String)>,
    next: usize,
}

/// `declared` holds the enclosing `&` declarations, so a back-reference can
/// name only an enclosing declaration.
///
/// The container arms are `#[inline(never)]` so that one nesting level
/// costs this frame plus one arm's frame, not every arm's temporaries.
fn parse_schema_r(
    bytes: &[u8],
    pos: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    if pos >= bytes.len() {
        return Err(MorlocError::Schema("unexpected end of schema".into()));
    }
    if depth > MAX_SCHEMA_DEPTH {
        return Err(MorlocError::Schema(format!(
            "schema nesting exceeds {MAX_SCHEMA_DEPTH} levels"
        )));
    }

    let c = bytes[pos];
    let cur = pos + 1;

    match c {
        b'<' => parse_hint_arm(bytes, cur, declared, depth),
        b'&' => parse_declaration_arm(bytes, cur, declared, depth),
        b'^' => parse_back_reference_arm(bytes, cur, declared),
        SCHEMA_NIL => Ok((Schema::primitive(SerialType::Nil), cur)),
        SCHEMA_BOOL => Ok((Schema::primitive(SerialType::Bool), cur)),
        SCHEMA_STRING => Ok((make_string_schema(), cur)),
        SCHEMA_IFILE => parse_stream_handle_arm(bytes, cur, SerialType::IFile, depth),
        SCHEMA_OSTREAM => parse_stream_handle_arm(bytes, cur, SerialType::OStream, depth),
        SCHEMA_ISTREAM => parse_stream_handle_arm(bytes, cur, SerialType::IStream, depth),
        SCHEMA_SINT => parse_sized_int(bytes, cur, true),
        SCHEMA_UINT => parse_sized_int(bytes, cur, false),
        SCHEMA_FLOAT => parse_sized_float(bytes, cur),
        SCHEMA_ARRAY => parse_array_arm(bytes, cur, declared, depth),
        SCHEMA_INT => Ok((Schema::primitive(SerialType::Int), cur)),
        SCHEMA_OPTIONAL => parse_optional_arm(bytes, cur, declared, depth),
        SCHEMA_TUPLE => parse_tuple_arm(bytes, cur, declared, depth),
        SCHEMA_MAP => parse_map_arm(bytes, cur, declared, depth),
        SCHEMA_ENUM => parse_enum_arm(bytes, cur),
        SCHEMA_ALPHABET => parse_alphabet_arm(bytes, cur),
        SCHEMA_VARIANT => parse_variant_arm(bytes, cur, declared, depth),
        SCHEMA_TABLE => parse_table_arm(bytes, cur, declared, depth),
        _ => Err(MorlocError::Schema(format!(
            "unknown schema character '{}' at position {pos}",
            c as char
        ))),
    }
}

fn make_string_schema() -> Schema {
    Schema {
        serial_type: SerialType::String,
        size: 1,
        width: std::mem::size_of::<crate::shm_types::Array>(),
        offsets: Vec::new(),
        hint: None,
        parameters: vec![Schema::primitive(SerialType::Uint8)],
        keys: Vec::new(),
        name: None,
        storage: None,
    }
}

/// A handle's one key is the canonical schema of what its file stores.
fn make_stream_handle_schema(st: SerialType, storage: std::sync::Arc<SchemaRoot>) -> Schema {
    Schema {
        serial_type: st,
        size: 1,
        width: std::mem::size_of::<crate::shm_types::Array>(),
        offsets: Vec::new(),
        hint: None,
        parameters: vec![Schema::primitive(SerialType::Uint8)],
        keys: vec![storage.text().to_string()],
        name: None,
        storage: Some(storage),
    }
}

/// `F`, `O` or `I`, then the counted schema the handle's file stores. That
/// schema is closed: it is parsed on its own, with no enclosing declarations,
/// into the root a writer of the file writes (FMT-12).
#[inline(never)]
fn parse_stream_handle_arm(
    bytes: &[u8],
    cur: usize,
    st: SerialType,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    let (storage, end) = parse_named_key(bytes, cur).map_err(|e| {
        MorlocError::Schema(format!("a stream handle schema must name what its file stores: {e}"))
    })?;
    let mut declared = Decls::default();
    let (mut tree, used) = parse_schema_r(storage.as_bytes(), 0, &mut declared, depth + 1)?;
    if used != storage.len() {
        return Err(MorlocError::Schema(format!(
            "trailing characters in stream handle storage schema '{storage}'"
        )));
    }
    drop_unreferenced_names(&mut tree);
    close_declared_containers(&mut tree);
    if has_hints(&tree) {
        return Err(MorlocError::Schema(format!(
            "stream handle storage schema '{storage}' has language hints, and no writer writes hints"
        )));
    }
    let root = std::sync::Arc::new(SchemaRoot { tree, text: c_text(&storage)? });
    Ok((make_stream_handle_schema(st, root), end))
}

/// The root a handle's file stores, or None for a schema that is not a
/// handle.
pub fn handle_storage(schema: &Schema) -> Option<&std::sync::Arc<SchemaRoot>> {
    schema.storage.as_ref()
}

/// Hint: `<...>` with nesting support, then the actual type.
#[inline(never)]
fn parse_hint_arm(
    bytes: &[u8],
    cur: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    let (hint, after_hint) = parse_hint(bytes, cur)?;
    let (mut schema, end) = parse_schema_r(bytes, after_hint, declared, depth + 1)?;
    // A record keeps its own hint under an outer one (a Packable whose
    // unpacked form is the record): a record's hint names the class its
    // values are built as, which the outer type's hint does not.
    if !(schema.serial_type == SerialType::Map && schema.hint.is_some()) {
        schema.hint = Some(hint);
    }
    Ok((schema, end))
}

/// Named-schema declaration: `&<klen><name>X`. Every `^<klen><name>`
/// back-reference in the body gets the declaration's width, since an
/// array of `Recur(T)` strides by T's width.
#[inline(never)]
fn parse_declaration_arm(
    bytes: &[u8],
    cur: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    let (written, after_name) = parse_named_key(bytes, cur)?;
    declared.next += 1;
    let unique = declared.next.to_string();
    declared.stack.push((written.clone(), unique.clone()));
    let parsed = parse_schema_r(bytes, after_name, declared, depth + 1);
    declared.stack.pop();
    let (mut body, end) = parsed?;
    if body.serial_type == SerialType::Recur {
        return Err(MorlocError::Schema(format!(
            "declaration '{written}' is only a back-reference"
        )));
    }
    // A node declared twice keeps one name, which its back-references share.
    let name = match body.name.clone() {
        Some(inner) => {
            rename_recur(&mut body, &unique, &inner);
            inner
        }
        None => unique,
    };
    // A back-reference reachable through tuple/record fields alone would put
    // the value inside itself. Arrays, optionals and variant payloads sit
    // behind a pointer.
    if reaches_inline_recur(&body, &name) {
        return Err(MorlocError::Schema(format!(
            "declaration '{written}' contains itself inline (a back-reference \
             reachable through tuple or record fields only)"
        )));
    }
    settle_recur_widths(&mut body, &name);
    body.name = Some(name);
    Ok((body, end))
}

fn rename_recur(schema: &mut Schema, from: &str, to: &str) {
    if schema.serial_type == SerialType::Recur && schema.name.as_deref() == Some(from) {
        schema.name = Some(to.to_string());
    }
    for p in &mut schema.parameters {
        rename_recur(p, from, to);
    }
}

/// Back-reference: `^<klen><name>`, naming an enclosing declaration.
#[inline(never)]
fn parse_back_reference_arm(
    bytes: &[u8],
    cur: usize,
    declared: &mut Decls,
) -> Result<(Schema, usize), MorlocError> {
    let (name, after_name) = parse_named_key(bytes, cur)?;
    match declared.stack.iter().rev().find(|(w, _)| *w == name) {
        Some((_, unique)) => Ok((make_recur_schema(unique.clone()), after_name)),
        None => Err(MorlocError::Schema(format!(
            "back-reference to undeclared name '{name}'"
        ))),
    }
}

/// Array: optional dimension constraint (`:N` in decimal), then the child
/// schema.
#[inline(never)]
fn parse_array_arm(
    bytes: &[u8],
    mut cur: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    let expected_len = if cur < bytes.len() && bytes[cur] == b':' {
        cur += 1;
        let (n, after) = parse_decimal(bytes, cur)?;
        cur = after;
        Some(n)
    } else {
        None
    };
    let (child, end) = parse_schema_r(bytes, cur, declared, depth + 1)?;
    Ok((make_array_schema_with_dim(expected_len, child), end))
}

/// Optional: one child schema follows immediately.
#[inline(never)]
fn parse_optional_arm(
    bytes: &[u8],
    cur: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    let (child, end) = parse_schema_r(bytes, cur, declared, depth + 1)?;
    Ok((make_optional_schema(child), end))
}

/// Tuple: count, then N child schemas.
#[inline(never)]
fn parse_tuple_arm(
    bytes: &[u8],
    cur: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    if cur >= bytes.len() {
        return Err(MorlocError::Schema("expected tuple size".into()));
    }
    let (n, mut p) = read_count(bytes, cur)?;
    let mut params = Vec::with_capacity(n);
    for _ in 0..n {
        let (child, end) = parse_schema_r(bytes, p, declared, depth + 1)?;
        params.push(child);
        p = end;
    }
    Ok((make_tuple_schema(params), p))
}

/// Read a count-prefixed key at `p`, returning it and the position just
/// past it. `what` names the key kind in error messages.
fn read_prefixed_key(bytes: &[u8], p: usize, what: &str) -> Result<(String, usize), MorlocError> {
    if p >= bytes.len() {
        return Err(MorlocError::Schema(format!("expected {what} length")));
    }
    let (klen, kp) = read_count(bytes, p)?;
    if kp + klen > bytes.len() {
        return Err(MorlocError::Schema(format!("{what} extends past end")));
    }
    let key = std::str::from_utf8(&bytes[kp..kp + klen])
        .map_err(|_| MorlocError::Schema(format!("invalid UTF-8 in {what}")))?
        .to_string();
    Ok((key, kp + klen))
}

/// Map/record: count, then N (key length, key bytes, value schema).
#[inline(never)]
fn parse_map_arm(
    bytes: &[u8],
    cur: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    if cur >= bytes.len() {
        return Err(MorlocError::Schema("expected map size".into()));
    }
    let (n, mut p) = read_count(bytes, cur)?;
    let mut params = Vec::with_capacity(n);
    let mut keys = Vec::with_capacity(n);
    for _ in 0..n {
        let (key, kp) = read_prefixed_key(bytes, p, "map key")?;
        keys.push(key);
        let (child, end) = parse_schema_r(bytes, kp, declared, depth + 1)?;
        params.push(child);
        p = end;
    }
    Ok((make_map_schema(params, keys), p))
}

/// Enum: count, then N (key_len + constructor name). No child schemas: an
/// argument-free constructor carries no payload.
#[inline(never)]
fn parse_enum_arm(bytes: &[u8], cur: usize) -> Result<(Schema, usize), MorlocError> {
    let (n, mut p) = read_count(bytes, cur)?;
    let mut keys = Vec::with_capacity(n);
    for _ in 0..n {
        let (key, kp) = read_prefixed_key(bytes, p, "enum constructor name")?;
        keys.push(key);
        p = kp;
    }
    if keys.len() > 256 {
        return Err(MorlocError::Schema(format!(
            "enum has {} constructors; the limit is 256 so a tag fits in one byte",
            keys.len()
        )));
    }
    Ok((make_enum_schema(keys), p))
}

/// Alphabet: count, then the symbols in strictly ascending byte order, each
/// a literal `[0-9A-Za-z]` or `%XX` with uppercase hex for any other byte.
fn parse_alphabet_arm(bytes: &[u8], cur: usize) -> Result<(Schema, usize), MorlocError> {
    let (n, mut p) = read_count(bytes, cur)?;
    if n == 0 || n > 256 {
        return Err(MorlocError::Schema(format!(
            "an alphabet has 1 to 256 symbols, not {n}"
        )));
    }
    let mut bits = [0usize; ALPHABET_WORDS];
    let mut last: Option<u8> = None;
    for _ in 0..n {
        let (b, np) = read_alphabet_symbol(bytes, p)?;
        if last.map_or(false, |l| b <= l) {
            return Err(MorlocError::Schema(
                "an alphabet's symbols are written once each, in ascending byte order".into(),
            ));
        }
        bits[(b >> 6) as usize] |= 1usize << (b & 63);
        last = Some(b);
        p = np;
    }
    Ok((make_alphabet_schema(bits), p))
}

fn read_alphabet_symbol(bytes: &[u8], p: usize) -> Result<(u8, usize), MorlocError> {
    let hex = |c: u8| match c {
        b'0'..=b'9' => Some(c - b'0'),
        b'A'..=b'F' => Some(c - b'A' + 10),
        _ => None,
    };
    match bytes.get(p) {
        Some(&c) if c.is_ascii_alphanumeric() => Ok((c, p + 1)),
        Some(b'%') => match (bytes.get(p + 1).copied().and_then(hex), bytes.get(p + 2).copied().and_then(hex)) {
            (Some(h), Some(l)) => {
                let b = h * 16 + l;
                if b.is_ascii_alphanumeric() {
                    Err(MorlocError::Schema(format!(
                        "the alphabet symbol '{}' is written as itself, not %{:02X}",
                        b as char, b
                    )))
                } else {
                    Ok((b, p + 3))
                }
            }
            _ => Err(MorlocError::Schema(
                "an escaped alphabet symbol is % and two uppercase hex digits".into(),
            )),
        },
        _ => Err(MorlocError::Schema("expected an alphabet symbol".into())),
    }
}

/// An Alphabet schema over the symbols set in `bits`.
pub fn make_alphabet_schema(bits: [usize; ALPHABET_WORDS]) -> Schema {
    Schema {
        serial_type: SerialType::Alphabet,
        size: 0,
        width: 1,
        offsets: bits.to_vec(),
        hint: None,
        parameters: Vec::new(),
        keys: Vec::new(),
        name: None,
        storage: None,
    }
}

impl Schema {
    /// Whether `b` is a symbol of this Alphabet schema.
    #[inline]
    pub fn alphabet_has(&self, b: u8) -> bool {
        self.offsets
            .get((b >> 6) as usize)
            .map_or(false, |w| w & (1usize << (b & 63)) != 0)
    }

    /// The symbols of this Alphabet schema, in ascending order.
    pub fn alphabet_symbols(&self) -> impl Iterator<Item = u8> + '_ {
        (0u8..=255).filter(move |b| self.alphabet_has(*b))
    }

    /// The symbols of this Alphabet schema as schema text writes them
    /// after the count (FMT-14).
    pub fn alphabet_spelling(&self) -> String {
        let mut out = String::new();
        for b in self.alphabet_symbols() {
            if b.is_ascii_alphanumeric() {
                out.push(char::from(b));
            } else {
                out.push_str(&format!("%{b:02X}"));
            }
        }
        out
    }

    /// The symbols of this Alphabet schema as a person reads them:
    /// printable ASCII as itself, any other byte as `\xHH`.
    pub fn alphabet_shown(&self) -> Vec<String> {
        self.alphabet_symbols()
            .map(|b| if b.is_ascii_graphic() { char::from(b).to_string() } else { format!("\\x{b:02X}") })
            .collect()
    }

    /// The symbol set of this Alphabet schema, for testing many bytes.
    pub fn alphabet_set(&self) -> SymbolSet {
        let mut words = [0usize; ALPHABET_WORDS];
        for (w, o) in words.iter_mut().zip(&self.offsets) {
            *w = *o;
        }
        SymbolSet(words)
    }
}

/// Variant: count, then N (key_len + name + arity + arity schemas). Each
/// arm becomes a Tuple of its field schemas, so an argument-free arm is the
/// empty tuple.
#[inline(never)]
fn parse_variant_arm(
    bytes: &[u8],
    cur: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    let (n, mut p) = read_count(bytes, cur)?;
    let mut keys = Vec::with_capacity(n);
    let mut params = Vec::with_capacity(n);
    for _ in 0..n {
        let (key, kp) = read_prefixed_key(bytes, p, "variant arm name")?;
        let (arity, ap) = read_count(bytes, kp)?;
        p = ap;
        let mut fields = Vec::with_capacity(arity);
        for _ in 0..arity {
            let (child, end) = parse_schema_r(bytes, p, declared, depth + 1)?;
            fields.push(child);
            p = end;
        }
        keys.push(key);
        params.push(make_tuple_schema(fields));
    }
    if keys.len() > 256 {
        return Err(MorlocError::Schema(format!(
            "variant has {} arms; the limit is 256 so a tag fits in one byte",
            keys.len()
        )));
    }
    Ok((make_variant_schema(params, keys), p))
}

/// Table (Arrow IPC): bare `T` declares no columns and accepts any buffer;
/// `T:K<entries>` declares K columns, with entries as in `m`. Declared
/// columns are minimum constraints; the buffer may carry more.
#[inline(never)]
fn parse_table_arm(
    bytes: &[u8],
    mut cur: usize,
    declared: &mut Decls,
    depth: usize,
) -> Result<(Schema, usize), MorlocError> {
    if cur < bytes.len() && bytes[cur] == b':' {
        cur += 1;
        if cur >= bytes.len() {
            return Err(MorlocError::Schema("expected table column count after ':'".into()));
        }
        let (n, mut p) = read_count(bytes, cur)?;
        let mut params = Vec::with_capacity(n);
        let mut keys = Vec::with_capacity(n);
        for _ in 0..n {
            let (key, kp) = read_prefixed_key(bytes, p, "table column key")?;
            keys.push(key);
            let (child, end) = parse_schema_r(bytes, kp, declared, depth + 1)?;
            params.push(child);
            p = end;
        }
        Ok((make_table_schema(params, keys), p))
    } else {
        Ok((make_table_schema(Vec::new(), Vec::new()), cur))
    }
}

/// Parse a `<klen><name>` length-prefixed identifier, the same syntax used
/// for record keys but in the slots after `&` and `^` markers. Returns the
/// name string and the position just past its last byte.
fn parse_named_key(bytes: &[u8], pos: usize) -> Result<(String, usize), MorlocError> {
    if pos >= bytes.len() {
        return Err(MorlocError::Schema("expected name length".into()));
    }
    let (klen, start) = read_count(bytes, pos)?;
    let end = match start.checked_add(klen) {
        Some(end) if end <= bytes.len() => end,
        _ => return Err(MorlocError::Schema("schema name extends past end".into())),
    };
    let name = std::str::from_utf8(&bytes[start..end])
        .map_err(|_| MorlocError::Schema("invalid UTF-8 in schema name".into()))?
        .to_string();
    Ok((name, end))
}

fn parse_hint(bytes: &[u8], pos: usize) -> Result<(String, usize), MorlocError> {
    let mut depth: usize = 1;
    let start = pos;
    let mut cur = pos;
    while cur < bytes.len() {
        match bytes[cur] {
            b'<' => depth += 1,
            b'>' => {
                depth -= 1;
                if depth == 0 {
                    let hint = std::str::from_utf8(&bytes[start..cur])
                        .unwrap_or("")
                        .to_string();
                    return Ok((hint, cur + 1)); // skip closing '>'
                }
            }
            _ => {}
        }
        cur += 1;
    }
    Err(MorlocError::Schema("unclosed '<' in hint".into()))
}

fn parse_sized_int(
    bytes: &[u8],
    pos: usize,
    signed: bool,
) -> Result<(Schema, usize), MorlocError> {
    if pos >= bytes.len() {
        return Err(MorlocError::Schema("expected size after 'i'/'u'".into()));
    }
    let size = decode_base62(bytes[pos])?;
    let next = pos + 1;
    let st = match (signed, size) {
        (true, 1) => SerialType::Sint8,
        (true, 2) => SerialType::Sint16,
        (true, 4) => SerialType::Sint32,
        (true, 8) => SerialType::Sint64,
        (false, 1) => SerialType::Uint8,
        (false, 2) => SerialType::Uint16,
        (false, 4) => SerialType::Uint32,
        (false, 8) => SerialType::Uint64,
        _ => return Err(MorlocError::Schema(format!("invalid integer size {size}"))),
    };
    Ok((Schema::primitive(st), next))
}

fn parse_sized_float(bytes: &[u8], pos: usize) -> Result<(Schema, usize), MorlocError> {
    if pos >= bytes.len() {
        return Err(MorlocError::Schema("expected size after 'f'".into()));
    }
    let size = decode_base62(bytes[pos])?;
    let next = pos + 1;
    let st = match size {
        4 => SerialType::Float32,
        8 => SerialType::Float64,
        _ => return Err(MorlocError::Schema(format!("invalid float size {size}"))),
    };
    Ok((Schema::primitive(st), next))
}

/// Decode a single base-62 character to a number (0-63).
/// 0-9 -> 0-9, a-z -> 10-35, A-Z -> 36-61, + -> 62, / -> 63
fn decode_base62(c: u8) -> Result<usize, MorlocError> {
    match c {
        b'0'..=b'9' => Ok((c - b'0') as usize),
        b'a'..=b'z' => Ok((c - b'a') as usize + 10),
        b'A'..=b'Z' => Ok((c - b'A') as usize + 36),
        b'+' => Ok(62),
        b'/' => Ok(63),
        _ => Err(MorlocError::Schema(format!(
            "invalid base-62 size character '{}'",
            c as char
        ))),
    }
}

#[cfg(test)]
fn encode_base62(n: usize) -> char {
    match n {
        0..=9 => (b'0' + n as u8) as char,
        10..=35 => (b'a' + (n - 10) as u8) as char,
        36..=61 => (b'A' + (n - 36) as u8) as char,
        62 => '+',
        63 => '/',
        _ => unreachable!("base-62 digit out of range: {n}"),
    }
}

/// Read a count or key length, which the compiler encodes as one base-62
/// digit or, for values of 64 or more, as an escape.
///
/// `Morloc.CodeGenerator.Serial.encode64` is the other side:
///
/// ```text
/// encode64 i | i < 64    = <one base-62 digit>
///            | otherwise = '=' : encode64 (i `mod` 64) ++ encode64 (i `div` 64)
/// ```
///
/// so an escaped value is a little-endian base-64 numeral: a run of
/// `'=' <digit>` limbs followed by a bare final digit. Written iteratively
/// rather than recursively because the byte stream can come off the wire,
/// and a long run of `=` must not become a deep call stack.
///
/// Returns the value and the position just past the last byte consumed.
fn read_count(bytes: &[u8], pos: usize) -> Result<(usize, usize), MorlocError> {
    let mut limbs: Vec<usize> = Vec::new();
    let mut cur = pos;
    loop {
        if cur >= bytes.len() {
            return Err(MorlocError::Schema("expected a count".into()));
        }
        if bytes[cur] == b'=' {
            cur += 1;
            if cur >= bytes.len() {
                return Err(MorlocError::Schema(
                    "truncated escaped count: '=' with no digit".into(),
                ));
            }
            limbs.push(decode_base62(bytes[cur])?);
            cur += 1;
        } else {
            limbs.push(decode_base62(bytes[cur])?);
            cur += 1;
            break;
        }
    }
    let mut value: usize = 0;
    for limb in limbs.iter().rev() {
        value = value
            .checked_mul(64)
            .and_then(|v| v.checked_add(*limb))
            .ok_or_else(|| MorlocError::Schema("count overflows a usize".into()))?;
    }
    Ok((value, cur))
}

/// Write a count or key length, mirroring `read_count`.
#[cfg(test)]
fn write_count(buf: &mut String, n: usize) {
    let mut rest = n;
    while rest >= 64 {
        buf.push('=');
        buf.push(encode_base62(rest % 64));
        rest /= 64;
    }
    buf.push(encode_base62(rest));
}

/// Parse a decimal integer from the byte stream. Returns (value, position after last digit).
fn parse_decimal(bytes: &[u8], pos: usize) -> Result<(usize, usize), MorlocError> {
    let mut cur = pos;
    let mut n: usize = 0;
    if cur >= bytes.len() || !bytes[cur].is_ascii_digit() {
        return Err(MorlocError::Schema("expected decimal digit".into()));
    }
    while cur < bytes.len() && bytes[cur].is_ascii_digit() {
        n = n * 10 + (bytes[cur] - b'0') as usize;
        cur += 1;
    }
    Ok((n, cur))
}

/// An array's fixed length, if it has one, is its only offset.
fn make_array_schema_with_dim(expected_len: Option<usize>, child: Schema) -> Schema {
    Schema {
        serial_type: SerialType::Array,
        size: 1,
        width: std::mem::size_of::<crate::shm_types::Array>(),
        offsets: expected_len.into_iter().collect(),
        hint: None,
        parameters: vec![child],
        keys: Vec::new(),
        name: None,
        storage: None,
    }
}

fn make_optional_schema(child: Schema) -> Schema {
    // One relative pointer, RELNULL when absent, so the slot width does not
    // depend on the child's and recursive widths terminate.
    Schema {
        serial_type: SerialType::Optional,
        size: 1,
        width: std::mem::size_of::<crate::shm_types::RelPtr>(),
        offsets: Vec::new(),
        hint: None,
        parameters: vec![child],
        keys: Vec::new(),
        name: None,
        storage: None,
    }
}

fn make_tuple_schema(params: Vec<Schema>) -> Schema {
    let (width, offsets) = calculate_tuple_layout(&params);
    let size = params.len();
    Schema {
        serial_type: SerialType::Tuple,
        size,
        width,
        offsets,
        hint: None,
        parameters: params,
        keys: Vec::new(),
        name: None,
        storage: None,
    }
}

fn make_map_schema(params: Vec<Schema>, keys: Vec<String>) -> Schema {
    let (width, offsets) = calculate_tuple_layout(&params);
    let size = params.len();
    Schema {
        serial_type: SerialType::Map,
        size,
        width,
        offsets,
        hint: None,
        parameters: params,
        keys,
        name: None,
        storage: None,
    }
}

/// Construct an Enum schema from its constructor names: one byte,
/// fixed-width.
fn make_enum_schema(keys: Vec<String>) -> Schema {
    Schema {
        serial_type: SerialType::Enum,
        size: keys.len(),
        width: 1,
        offsets: Vec::new(),
        hint: None,
        parameters: Vec::new(),
        keys,
        name: None,
        storage: None,
    }
}

/// Construct a Variant schema: a tag byte, padding and a relptr to the
/// payload, whatever the arms hold.
fn make_variant_schema(params: Vec<Schema>, keys: Vec<String>) -> Schema {
    Schema {
        serial_type: SerialType::Variant,
        size: params.len(),
        width: crate::slots::VARIANT_SLOT_WIDTH,
        offsets: Vec::new(),
        hint: None,
        parameters: params,
        keys,
        name: None,
        storage: None,
    }
}

fn make_table_schema(params: Vec<Schema>, keys: Vec<String>) -> Schema {
    Schema {
        serial_type: SerialType::Table,
        size: params.len(),
        width: std::mem::size_of::<crate::shm_types::Array>(),
        offsets: Vec::new(),
        hint: None,
        parameters: params,
        keys,
        name: None,
        storage: None,
    }
}

/// A `Recur` node naming `name`. Its width is a placeholder until
/// `parse_declaration_arm` patches it to the declaration's width.
fn make_recur_schema(name: String) -> Schema {
    Schema {
        serial_type: SerialType::Recur,
        size: 0,
        width: std::mem::size_of::<crate::shm_types::Array>(),
        offsets: Vec::new(),
        hint: None,
        parameters: Vec::new(),
        keys: Vec::new(),
        name: Some(name),
        storage: None,
    }
}

/// True when a `Recur(name)` node is reachable from `schema` through
/// Tuple/Map fields alone. A nested declaration of the same name shadows
/// the outer one, so the walk stops there; its own body was checked when
/// it was parsed.
fn reaches_inline_recur(schema: &Schema, name: &str) -> bool {
    match schema.serial_type {
        SerialType::Recur => schema.name.as_deref() == Some(name),
        SerialType::Tuple | SerialType::Map => schema.parameters.iter().any(|p| match p.serial_type {
            SerialType::Recur => p.name.as_deref() == Some(name),
            _ if p.name.as_deref() == Some(name) => false,
            SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => reaches_inline_recur(p, name),
        }),
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => false,
    }
}

/// Set the width of every `Recur(name)` under `schema`, not descending
/// into a nested declaration of the same name, which owns its own
/// back-references.
fn patch_recur_widths_in(schema: &mut Schema, name: &str, width: usize) {
    for p in &mut schema.parameters {
        match p.serial_type {
            SerialType::Recur => {
                if p.name.as_deref() == Some(name) {
                    p.width = width;
                }
            }
            _ if p.name.as_deref() == Some(name) => {}
            SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32 | SerialType::Sint64 | SerialType::Uint8 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32 | SerialType::Float64 | SerialType::String | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int | SerialType::Table | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet => patch_recur_widths_in(p, name, width),
        }
    }
}

/// Recompute Tuple and Map widths and offsets bottom-up.
fn recalculate_container_widths(schema: &mut Schema) {
    for p in &mut schema.parameters {
        recalculate_container_widths(p);
    }
    if matches!(schema.serial_type, SerialType::Tuple | SerialType::Map) {
        let (w, o) = calculate_tuple_layout(&schema.parameters);
        schema.width = w;
        schema.offsets = o;
    }
}

/// Calculate byte offsets for tuple fields (C struct layout with natural alignment).
fn calculate_tuple_layout(params: &[Schema]) -> (usize, Vec<usize>) {
    let mut offsets = Vec::with_capacity(params.len());
    let mut offset: usize = 0;
    let mut max_align: usize = 1;

    for param in params {
        let align = param.alignment();
        max_align = std::cmp::max(max_align, align);
        offset = (offset + align - 1) & !(align - 1);
        offsets.push(offset);
        offset += param.width;
    }

    let width = (offset + max_align - 1) & !(max_align - 1);
    (width, offsets)
}

/// Each back-reference in a tree with the declaration enclosing it.
fn bind_refs(root: &Schema) -> std::collections::HashMap<*const Schema, *const Schema> {
    fn go<'a>(s: &'a Schema, scope: &mut Vec<&'a Schema>, out: &mut std::collections::HashMap<*const Schema, *const Schema>) {
        if s.serial_type == SerialType::Recur {
            if let Some(d) = scope.iter().rev().find(|d| d.name == s.name) {
                out.insert(s as *const Schema, *d as *const Schema);
            }
            return;
        }
        if s.name.is_some() {
            scope.push(s);
        }
        for p in &s.parameters {
            go(p, scope, out);
        }
        if s.name.is_some() {
            scope.pop();
        }
    }
    let mut out = std::collections::HashMap::new();
    go(root, &mut Vec::new(), &mut out);
    out
}

/// Two schemas are compatible when the trees they unfold to are equal,
/// except that an array with no fixed length matches one of any length.
/// Hints, binder names and where a cycle is cut do not count.
pub fn schemas_compatible(a: &Schema, b: &Schema) -> bool {
    same_unfolding(a, b, false)
}

/// Two schemas are equivalent when the trees they unfold to are equal,
/// array lengths included: they describe one type, however each is spelled.
pub fn schemas_equivalent(a: &Schema, b: &Schema) -> bool {
    same_unfolding(a, b, true)
}

fn same_unfolding(a: &Schema, b: &Schema, equal_lengths: bool) -> bool {
    let (ra, rb) = (bind_refs(a), bind_refs(b));
    let mut seen = std::collections::HashSet::new();
    let mut work: Vec<(&Schema, &Schema)> = vec![(a, b)];
    while let Some((x, y)) = work.pop() {
        let resolve = |s: &Schema, refs: &std::collections::HashMap<*const Schema, *const Schema>| -> Option<*const Schema> {
            if s.serial_type == SerialType::Recur {
                refs.get(&(s as *const Schema)).copied()
            } else {
                Some(s as *const Schema)
            }
        };
        let (px, py) = match (resolve(x, &ra), resolve(y, &rb)) {
            (Some(px), Some(py)) => (px, py),
            _ => return false,
        };
        if !seen.insert((px, py)) {
            continue;
        }
        // SAFETY: both pointers are nodes of the trees borrowed above.
        let (x, y) = unsafe { (&*px, &*py) };
        if x.serial_type != y.serial_type || x.size != y.size || x.parameters.len() != y.parameters.len() {
            return false;
        }
        if matches!(x.serial_type, SerialType::IFile | SerialType::OStream | SerialType::IStream) {
            let (Some(sx), Some(sy)) = (handle_storage(x), handle_storage(y)) else {
                crate::panic::fatal("a stream handle schema has no storage root")
            };
            if !std::sync::Arc::ptr_eq(sx, sy) && !same_unfolding(sx.tree(), sy.tree(), equal_lengths) {
                return false;
            }
            continue;
        }
        if x.keys != y.keys {
            return false;
        }
        if x.serial_type == SerialType::Array {
            match (x.array_dim(), y.array_dim()) {
                (Some(lx), Some(ly)) if lx != ly => return false,
                (Some(_), None) | (None, Some(_)) if equal_lengths => return false,
                _ => {}
            }
        } else if x.offsets != y.offsets {
            return false;
        }
        work.extend(x.parameters.iter().zip(y.parameters.iter()));
    }
    true
}

/// Where and why a stored schema cannot be read as a requested one.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Mismatch {
    /// The path from the root to the first pair that differs, `.` for the root.
    pub at: String,
    pub stored: String,
    pub requested: String,
    pub why: Option<String>,
}

impl Mismatch {
    fn new(at: &str, stored: &Schema, requested: &Schema, why: Option<String>) -> Self {
        Mismatch {
            at: if at.is_empty() { ".".to_string() } else { at.to_string() },
            stored: describe_node(stored),
            requested: describe_node(requested),
            why,
        }
    }
}

impl std::fmt::Display for Mismatch {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "at {}: stored {} cannot be read as {}", self.at, self.stored, self.requested)?;
        if let Some(why) = &self.why {
            write!(f, " ({why})")?;
        }
        Ok(())
    }
}

fn describe_node(s: &Schema) -> String {
    match s.serial_type {
        SerialType::Alphabet => format!("alphabet {{{}}}", s.alphabet_shown().join(",")),
        SerialType::Uint8 => "U8".into(),
        SerialType::String => "Str".into(),
        SerialType::Array => match (s.parameters.first(), s.array_dim()) {
            (Some(e), Some(n)) => format!("vector of {n} {}", describe_node(e)),
            (Some(e), None) => format!("list of {}", describe_node(e)),
            (None, _) => "list".into(),
        },
        SerialType::Nil | SerialType::Bool | SerialType::Sint8 | SerialType::Sint16 | SerialType::Sint32
        | SerialType::Sint64 | SerialType::Uint16 | SerialType::Uint32 | SerialType::Uint64 | SerialType::Float32
        | SerialType::Float64 | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Int
        | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream
        | SerialType::Variant | SerialType::Enum => format!("{:?}", s.serial_type).to_lowercase(),
    }
}

fn is_byte_array(s: &Schema) -> bool {
    s.serial_type == SerialType::Array && s.parameters.first().is_some_and(|e| e.serial_type == SerialType::Uint8)
}

/// WIRE-16: whether the stored leaf `x` widens to the requested `y`, or
/// why it cannot when the pair is one of the widening shapes.
fn widens(x: &Schema, y: &Schema, at: &str) -> Result<bool, Mismatch> {
    match (x.serial_type, y.serial_type) {
        (SerialType::Alphabet, SerialType::Uint8) => Ok(true),
        (SerialType::Array, SerialType::String) => match x.parameters.first() {
            Some(e) if e.serial_type == SerialType::Alphabet => match e.alphabet_symbols().find(|b| *b >= 0x80) {
                None => Ok(true),
                Some(b) => Err(Mismatch::new(at, x, y, Some(format!("symbol 0x{b:02X} is not ASCII")))),
            },
            _ => Ok(false),
        },
        (SerialType::String, SerialType::Array) if is_byte_array(y) => match y.array_dim() {
            None => Ok(true),
            Some(_) => Err(Mismatch::new(at, x, y, Some("a Str has no fixed length".into()))),
        },
        _ => Ok(false),
    }
}

/// What `stored` is decoded as to be read at `requested` (WIRE-16).
/// `Ok(None)`: they are compatible as they are (`schemas_compatible`).
/// `Ok(Some(landing))`: some stored leaf widens; `landing` is `requested`
/// with each widened leaf replaced by the stored one, so decoding under it
/// checks lengths as `requested` asks, and symbols and text as `stored` holds.
/// An `IFile` or `IStream` storage reads as its storage does; an `OStream`
/// storage must be compatible.
pub fn reads_as(stored: &Schema, requested: &Schema) -> Result<Option<Schema>, Mismatch> {
    use std::collections::{hash_map::Entry, HashMap, HashSet};
    type Refs = HashMap<*const Schema, *const Schema>;
    let (rs, rr) = (bind_refs(stored), bind_refs(requested));
    let resolve = |s: &Schema, refs: &Refs| -> Option<*const Schema> {
        if s.serial_type == SerialType::Recur {
            refs.get(&(s as *const Schema)).copied()
        } else {
            Some(s as *const Schema)
        }
    };
    let mut seen = HashSet::new();
    let mut leaves: HashMap<*const Schema, Option<*const Schema>> = HashMap::new();
    let mut work: Vec<(&Schema, &Schema, String)> = vec![(stored, requested, String::new())];
    while let Some((x, y, at)) = work.pop() {
        let (px, py) = match (resolve(x, &rs), resolve(y, &rr)) {
            (Some(px), Some(py)) => (px, py),
            _ => return Err(Mismatch::new(&at, x, y, Some("a back-reference has no declaration".into()))),
        };
        if !seen.insert((px, py)) {
            continue;
        }
        // SAFETY: both pointers are nodes of the trees borrowed above.
        let (x, y) = unsafe { (&*px, &*py) };
        if matches!(y.serial_type, SerialType::Uint8 | SerialType::String) || is_byte_array(y) {
            let landing = if widens(x, y, &at)? { Some(px) } else { None };
            match leaves.entry(py) {
                Entry::Vacant(v) => {
                    v.insert(landing);
                }
                Entry::Occupied(o) => {
                    let same = match (*o.get(), landing) {
                        (None, None) => true,
                        // SAFETY: both are nodes of the stored tree borrowed above.
                        (Some(a), Some(b)) => schemas_equivalent(unsafe { &*a }, unsafe { &*b }),
                        _ => false,
                    };
                    if !same {
                        return Err(Mismatch::new(&at, x, y, Some("the stored type puts different leaves at one recursive position".into())));
                    }
                }
            }
            if landing.is_some() {
                continue;
            }
        }
        if x.serial_type != y.serial_type || x.size != y.size || x.parameters.len() != y.parameters.len() {
            return Err(Mismatch::new(&at, x, y, None));
        }
        if matches!(x.serial_type, SerialType::IFile | SerialType::OStream | SerialType::IStream) {
            let (Some(sx), Some(sy)) = (handle_storage(x), handle_storage(y)) else {
                crate::panic::fatal("a stream handle schema has no storage root")
            };
            if std::sync::Arc::ptr_eq(sx, sy) {
                continue;
            }
            if x.serial_type == SerialType::OStream {
                if !schemas_compatible(sx.tree(), sy.tree()) {
                    return Err(Mismatch::new(&at, x, y, Some("an output stream's storage must match".into())));
                }
            } else if let Err(m) = reads_as(sx.tree(), sy.tree()) {
                return Err(Mismatch { at: format!("{}<storage>{}", if at.is_empty() { "." } else { &at }, m.at.trim_start_matches('.')), ..m });
            }
            continue;
        }
        if x.keys != y.keys {
            return Err(Mismatch::new(&at, x, y, Some("the names differ".into())));
        }
        if x.serial_type == SerialType::Array {
            if let (Some(lx), Some(ly)) = (x.array_dim(), y.array_dim()) {
                if lx != ly {
                    return Err(Mismatch::new(&at, x, y, None));
                }
            }
        } else if x.offsets != y.offsets {
            return Err(Mismatch::new(&at, x, y, None));
        }
        for (i, (cx, cy)) in x.parameters.iter().zip(y.parameters.iter()).enumerate() {
            let step = match (y.keys.get(i), y.serial_type) {
                (Some(k), _) => format!(".{k}"),
                (None, SerialType::Array) => "[]".to_string(),
                (None, SerialType::Optional) => "?".to_string(),
                (None, _) => format!(".{i}"),
            };
            work.push((cx, cy, format!("{at}{step}")));
        }
    }
    if leaves.values().all(Option::is_none) {
        return Ok(None);
    }
    fn land(s: &Schema, leaves: &HashMap<*const Schema, Option<*const Schema>>) -> Schema {
        if let Some(Some(st)) = leaves.get(&(s as *const Schema)) {
            // SAFETY: the stored tree outlives this call of `reads_as`.
            let mut out = unsafe { (**st).clone() };
            out.name = None;
            out.hint = s.hint.clone();
            return out;
        }
        Schema {
            serial_type: s.serial_type,
            size: s.size,
            width: s.width,
            offsets: s.offsets.clone(),
            hint: s.hint.clone(),
            parameters: s.parameters.iter().map(|p| land(p, leaves)).collect(),
            keys: s.keys.clone(),
            name: s.name.clone(),
            storage: s.storage.clone(),
        }
    }
    Ok(Some(land(requested, &leaves)))
}

/// Make a sub-schema self-contained by replacing every back-reference to
/// `parent`'s declaration with `parent` itself. A field schema handed to a
/// reader on its own has no enclosing declaration to resolve against; with
/// the parent spliced in, the parent's own back-references then sit under
/// the declaration they need.
pub fn reroot_under(parent: &Schema, child: &Schema) -> Schema {
    match (parent.serial_type, parent.name.as_deref()) {
        (SerialType::Recur, _) | (_, None) => child.clone(),
        (_, Some(name)) => splice(name, parent, child),
    }
}

fn splice(name: &str, parent: &Schema, s: &Schema) -> Schema {
    if s.serial_type == SerialType::Recur && s.name.as_deref() == Some(name) {
        return parent.clone();
    }
    let mut out = s.clone();
    out.parameters = s.parameters.iter().map(|c| splice(name, parent, c)).collect();
    out
}

/// True when a back-reference to `name` occurs anywhere in `s`.
pub fn refers_to(s: &Schema, name: &str) -> bool {
    (s.serial_type == SerialType::Recur && s.name.as_deref() == Some(name))
        || s.parameters.iter().any(|c| refers_to(c, name))
}

/// `schemas_compatible` on the parses of two texts.
#[cfg(test)]
fn texts_compatible(a: &str, b: &str) -> bool {
    schemas_compatible(&parse_schema(a).unwrap(), &parse_schema(b).unwrap())
}

#[cfg(test)]
mod tests {
    #[test]
    fn an_alphabet_schema_holds_its_symbols() {
        let s = parse_schema("A4ACGT").unwrap();
        assert_eq!(s.serial_type, SerialType::Alphabet);
        assert_eq!((s.size, s.width, s.alignment()), (0, 1, 1));
        assert_eq!(s.alphabet_symbols().collect::<Vec<u8>>(), b"ACGT".to_vec());
        assert!(!s.alphabet_has(b'N'));
        for (text, syms) in [("A2%2DA", vec![b'-', b'A']), ("A1%00", vec![0]), ("A1%FF", vec![255])] {
            assert_eq!(parse_schema(text).unwrap().alphabet_symbols().collect::<Vec<u8>>(), syms, "{text}");
        }
        let all: String = std::iter::once("A=04".to_string())
            .chain((0u8..=255).map(|b| if b.is_ascii_alphanumeric() { (b as char).to_string() } else { format!("%{b:02X}") }))
            .collect();
        assert_eq!(parse_schema(&all).unwrap().alphabet_symbols().count(), 256);
    }

    #[test]
    fn an_alphabet_schema_is_canonical_or_refused() {
        for text in ["A2CA", "A2AA", "A1%41", "A1%2d", "A1%4", "A0", "A3AC", "A1-", "A1"] {
            assert!(parse_schema(text).is_err(), "{text}");
        }
    }

    #[test]
    fn an_alphabet_array_has_the_layout_of_a_byte_array() {
        let a = parse_schema("aA4ACGT").unwrap();
        let b = parse_schema("au1").unwrap();
        assert_eq!(a.width, b.width);
        assert_eq!(a.alignment(), b.alignment());
        assert_eq!(a.parameters[0].array_data_alignment(), b.parameters[0].array_data_alignment());
        assert_eq!(a.array_data_is_flat(), b.array_data_is_flat());
    }

    #[test]
    fn a_writer_schema_is_the_value_type_with_base64_on_byte_lists() {
        let of = parse_schema("m21x<numpy>au11yau1").unwrap();
        for t in ["m21x<base64>au11yau1", "m21x<base64>au11y<base64>au1", "m21xau11yau1"] {
            assert!(WriterSchema::parse(t, &of).is_ok(), "{t}");
        }
        let wrong = [
            "m21x<hex>au11yau1",
            "m21x<numpy>au11yau1",
            "m21xa<base64>u11yau1",
            "m21xau21yau1",
            "m21x<base64>au11zau1",
            "m21x<base64>au11yau1u1",
            "m2<base64>1xau11yau1",
        ];
        for t in wrong {
            assert!(WriterSchema::parse(t, &of).is_err(), "{t}");
        }
        let fixed = parse_schema("a:3u1").unwrap();
        assert!(WriterSchema::parse("<base64>a:3u1", &fixed).is_ok());
        assert!(WriterSchema::parse("<base64>a:4u1", &fixed).is_err());
        assert!(WriterSchema::parse("<base64>au1", &fixed).is_err());
        let nested = parse_schema("?au1").unwrap();
        assert!(WriterSchema::parse("?<base64>au1", &nested).is_ok());
        assert!(WriterSchema::parse("<base64>?au1", &nested).is_err());
    }

    #[test]
    fn from_u32_names_every_kind_and_nothing_else() {
        for &k in SerialType::ALL {
            assert_eq!(SerialType::from_u32(k as u32), Some(k));
        }
        let tags: std::collections::HashSet<u32> = SerialType::ALL.iter().map(|k| *k as u32).collect();
        assert_eq!(tags.len(), SerialType::ALL.len(), "a kind is listed twice");
        for t in 0..64u32 {
            if !tags.contains(&t) {
                assert_eq!(SerialType::from_u32(t), None, "tag {t}");
            }
        }
    }

    use super::*;

    #[test]
    fn test_parse_primitives() {
        assert_eq!(parse_schema("z").unwrap().serial_type, SerialType::Nil);
        assert_eq!(parse_schema("b").unwrap().serial_type, SerialType::Bool);
        assert_eq!(parse_schema("i4").unwrap().serial_type, SerialType::Sint32);
        assert_eq!(parse_schema("u8").unwrap().serial_type, SerialType::Uint64);
        assert_eq!(parse_schema("f8").unwrap().serial_type, SerialType::Float64);
        assert_eq!(parse_schema("s").unwrap().serial_type, SerialType::String);
    }

    #[test]
    fn test_parse_array() {
        let s = parse_schema("ai4").unwrap();
        assert_eq!(s.serial_type, SerialType::Array);
        assert_eq!(s.parameters.len(), 1);
        assert_eq!(s.parameters[0].serial_type, SerialType::Sint32);
    }

    #[test]
    fn test_parse_tuple() {
        let s = parse_schema("t3i4sf8").unwrap();
        assert_eq!(s.serial_type, SerialType::Tuple);
        assert_eq!(s.parameters.len(), 3);
    }

    #[test]
    fn test_parse_nested() {
        let s = parse_schema("at2i4s").unwrap();
        assert_eq!(s.serial_type, SerialType::Array);
        assert_eq!(s.parameters[0].serial_type, SerialType::Tuple);
        assert_eq!(s.parameters[0].parameters.len(), 2);
    }

    #[test]
    fn test_parse_map() {
        let s = parse_schema("m21as1bi4").unwrap();
        assert_eq!(s.serial_type, SerialType::Map);
        assert_eq!(s.parameters.len(), 2);
        assert_eq!(s.keys[0], "a");
        assert_eq!(s.keys[1], "b");
    }

    #[test]
    fn test_parse_optional() {
        let s = parse_schema("?f8").unwrap();
        assert_eq!(s.serial_type, SerialType::Optional);
        assert_eq!(s.parameters[0].serial_type, SerialType::Float64);
    }

    #[test]
    fn test_parse_with_hints() {
        let s = parse_schema("<float>f8").unwrap();
        assert_eq!(s.serial_type, SerialType::Float64);
        assert_eq!(s.hint.as_deref(), Some("float"));

        // Nested hints: <std::vector<$1>>
        let s = parse_schema("<std::vector<$1>>ai4").unwrap();
        assert_eq!(s.serial_type, SerialType::Array);
        assert_eq!(s.hint.as_deref(), Some("std::vector<$1>"));
    }

    #[test]
    fn record_keeps_its_own_hint_under_an_outer_one() {
        let s = parse_schema("<Outer><mlc_types.m.P>m11xi4").unwrap();
        assert_eq!(s.serial_type, SerialType::Map);
        assert_eq!(s.hint.as_deref(), Some("mlc_types.m.P"));
        let s = parse_schema("<Outer>m11xi4").unwrap();
        assert_eq!(s.hint.as_deref(), Some("Outer"));
        let s = parse_schema("<bytes><list>au1").unwrap();
        assert_eq!(s.hint.as_deref(), Some("bytes"));
    }

    #[test]
    fn compatible_ignores_concrete_type_hints() {
        assert!(texts_compatible("am24kinds2idj", "a<dict>m24kinds2idj"));
        assert!(texts_compatible("a<dict>m24kinds2idj", "am24kinds2idj"));
        // Hints are not a record-only concern: `type Tag = Str` gets one too.
        assert!(texts_compatible("as", "a<str>s"));
        // Nested hints (the C++ container forms) parse and are ignored.
        assert!(texts_compatible("ai4", "<std::vector<$1>>ai4"));
        // A hint on an inner node, not just the outer one.
        assert!(texts_compatible("am21xj1yj", "a<dict>m21x<int>j1yj"));
    }

    // Ignoring hints must not make the check vacuous.
    #[test]
    fn compatible_rejects_genuinely_different_types() {
        assert!(!texts_compatible("am24kinds2idj", "a<dict>m25alphas4betaj"));
        assert!(!texts_compatible("aj", "as"));
        assert!(!texts_compatible("aj", "j"));
        assert!(!texts_compatible("t2js", "t2sj"));
        assert!(!texts_compatible("t2js", "t3jss"));
    }

    // An array with no fixed length matches any fixed length.
    #[test]
    fn compatible_treats_array_length_zero_as_wildcard() {
        assert!(texts_compatible("a:5j", "aj"));
        assert!(texts_compatible("aj", "a:5j"));
        assert!(!texts_compatible("a:5j", "a:6j"));
    }

    #[test]
    fn test_roundtrip_map() {
        let input = "m24names4infoi4";
        let schema = parse_schema(input).unwrap();
        assert_eq!(schema.serial_type, SerialType::Map);
        assert_eq!(schema.keys, vec!["name", "info"]);
    }

    // Recursive schemas: `&<klen><name>` declares, `^<klen><name>` refers
    // back. A parsed declaration is named by a number unique in the schema,
    // and renders as canonical text (FMT-12).

    #[test]
    fn test_parse_recursive_tree_list() {
        let s = parse_schema("&4Treem25valuej8childrena^4Tree").unwrap();
        // Top is the named-schema declaration: Map with two fields.
        assert_eq!(s.serial_type, SerialType::Map);
        assert_eq!(s.size, 2);
        assert_eq!(s.keys, vec!["value", "children"]);
        assert_eq!(s.name.as_deref(), Some("1"));
        let children_arr = &s.parameters[1];
        assert_eq!(children_arr.serial_type, SerialType::Array);
        let elem = &children_arr.parameters[0];
        assert_eq!(elem.serial_type, SerialType::Recur);
        assert_eq!(elem.name.as_deref(), Some("1"));
    }

    #[test]
    fn test_parse_recursive_ll_optional() {
        // LL {head::Int, tail::?LL}
        //   &2LLm24headj4tail?^2LL
        let s = parse_schema("&2LLm24headj4tail?^2LL").unwrap();
        assert_eq!(s.serial_type, SerialType::Map);
        assert_eq!(s.keys, vec!["head", "tail"]);
        assert_eq!(s.name.as_deref(), Some("1"));
        let tail_opt = &s.parameters[1];
        assert_eq!(tail_opt.serial_type, SerialType::Optional);
        let inner = &tail_opt.parameters[0];
        assert_eq!(inner.serial_type, SerialType::Recur);
        assert_eq!(inner.name.as_deref(), Some("1"));
    }

    //   data Tree = Leaf | Node Tree Tree
    //     -> &4Treev24Leaf04Node2^4Tree^4Tree
    #[test]
    fn test_parse_recursive_variant() {
        let s = parse_schema("&4Treev24Leaf04Node2^4Tree^4Tree").unwrap();
        assert_eq!(s.serial_type, SerialType::Variant);
        assert_eq!(s.size, 2);
        assert_eq!(s.keys, vec!["Leaf", "Node"]);
        assert_eq!(s.name.as_deref(), Some("1"));
        // Tag plus pointer, independent of what the arms hold.
        assert_eq!(s.width, 16);
        assert_eq!(s.alignment(), 8);
        assert!(!s.is_fixed_width());

        let leaf = &s.parameters[0];
        assert_eq!(leaf.serial_type, SerialType::Tuple);
        assert_eq!(leaf.parameters.len(), 0);

        let node = &s.parameters[1];
        assert_eq!(node.serial_type, SerialType::Tuple);
        assert_eq!(node.parameters.len(), 2);
        for field in &node.parameters {
            assert_eq!(field.serial_type, SerialType::Recur);
            assert_eq!(field.name.as_deref(), Some("1"));
        }
    }

    #[test]
    fn test_recursive_variant_recur_width_patched() {
        // Back-references take the declaration's width.
        let s = parse_schema("&4Treev24Leaf04Node2^4Tree^4Tree").unwrap();
        let node = &s.parameters[1];
        for field in &node.parameters {
            assert_eq!(field.width, s.width, "back-reference width follows the declaration");
        }
        assert_eq!(node.width, 2 * s.width, "payload tuple holds two full Trees");
    }

    #[test]
    fn test_recursive_variant_without_declaration_is_rejected() {
        let err = parse_schema("v24Leaf04Node2^4Tree^4Tree");
        assert!(err.is_err(), "dangling back-reference must be refused");
    }

    #[test]
    fn test_parse_dangling_backref_rejected() {
        let result = parse_schema("^4Tree");
        assert!(result.is_err(), "dangling back-ref must be rejected");
    }

    // --- Wide-schema counts (>= 64) ------------------------------------
    //
    // `hs_encode64` transcribes `Morloc.CodeGenerator.Serial.encode64` as
    // an oracle, so these tests describe the compiler's encoding.

    fn hs_encode64(i: usize) -> String {
        match i {
            0..=9 => ((b'0' + i as u8) as char).to_string(),
            10..=35 => ((b'a' + (i - 10) as u8) as char).to_string(),
            36..=61 => ((b'A' + (i - 36) as u8) as char).to_string(),
            62 => "+".to_string(),
            63 => "/".to_string(),
            _ => format!("={}{}", hs_encode64(i % 64), hs_encode64(i / 64)),
        }
    }

    #[test]
    fn test_hs_encode64_oracle() {
        assert_eq!(hs_encode64(0), "0");
        assert_eq!(hs_encode64(63), "/");
        assert_eq!(hs_encode64(64), "=01");
        assert_eq!(hs_encode64(255), "=/3");
        assert_eq!(hs_encode64(256), "=04");
    }

    #[test]
    fn test_parse_wide_tuple() {
        for n in [63usize, 64, 255, 256] {
            let schema_str = format!("t{}{}", hs_encode64(n), "i4".repeat(n));
            let s = parse_schema(&schema_str)
                .unwrap_or_else(|e| panic!("tuple of {n} fields failed to parse: {e:?}"));
            assert_eq!(s.serial_type, SerialType::Tuple, "tuple of {n}");
            assert_eq!(s.parameters.len(), n, "tuple of {n} arity");
        }
    }

    #[test]
    fn test_parse_wide_map() {
        for n in [63usize, 64, 255, 256] {
            let mut schema_str = format!("m{}", hs_encode64(n));
            for i in 0..n {
                let key = format!("k{i}");
                schema_str.push_str(&hs_encode64(key.len()));
                schema_str.push_str(&key);
                schema_str.push_str("i4");
            }
            let s = parse_schema(&schema_str)
                .unwrap_or_else(|e| panic!("record of {n} fields failed to parse: {e:?}"));
            assert_eq!(s.parameters.len(), n, "record of {n} arity");
            assert_eq!(s.keys.len(), n, "record of {n} keys");
            assert_eq!(s.keys[n - 1], format!("k{}", n - 1));
        }
    }

    #[test]
    fn test_parse_long_record_key() {
        // A field name of 64 characters needs the escape in its length slot.
        for klen in [63usize, 64, 100] {
            let key = "k".repeat(klen);
            let schema_str = format!("m1{}{}i4", hs_encode64(klen), key);
            let s = parse_schema(&schema_str)
                .unwrap_or_else(|e| panic!("record key of {klen} chars failed to parse: {e:?}"));
            assert_eq!(s.keys[0], key, "key of {klen} chars");
        }
    }

    #[test]
    fn test_parse_long_recursive_name() {
        // `&<klen><name>` and `^<klen><name>` share the key-length encoding.
        let name = "N".repeat(70);
        let schema_str = format!(
            "&{}{}m1{}{}?^{}{}",
            hs_encode64(name.len()),
            name,
            hs_encode64(4),
            "next",
            hs_encode64(name.len()),
            name
        );
        let s = parse_schema(&schema_str)
            .unwrap_or_else(|e| panic!("long recursive name failed to parse: {e:?}"));
        assert_eq!(s.name.as_deref(), Some("1"));
    }

    #[test]
    fn a_wide_tuple_parses() {
        for n in [63usize, 64, 256] {
            let schema_str = format!("t{}{}", hs_encode64(n), "i4".repeat(n));
            let s = parse_schema(&schema_str).unwrap_or_else(|e| panic!("{n}-field tuple: {e:?}"));
            assert_eq!(s.parameters.len(), n);
        }
    }

    #[test]
    fn test_record_of_fixed_fields_is_fixed_width() {
        let rec = parse_schema("m21xi41yi4").unwrap();
        let tup = parse_schema("t2i4i4").unwrap();
        assert_eq!(rec.serial_type, SerialType::Map);
        assert_eq!(rec.width, tup.width, "record and tuple widths must agree");
        assert_eq!(rec.offsets, tup.offsets, "and so must their offsets");
        assert!(
            rec.is_fixed_width(),
            "a record of fixed-width fields is fixed-width, like the tuple it is laid out as"
        );
    }

    #[test]
    fn test_record_with_variable_field_is_not_fixed_width() {
        for schema_str in ["m21xi41ys", "m21xi41yai4", "m21xi41y?i4"] {
            let s = parse_schema(schema_str).unwrap();
            assert!(
                !s.is_fixed_width(),
                "{schema_str} has a variable-width field and must not be fixed-width"
            );
        }
    }

    #[test]
    fn test_array_of_fixed_records_is_flat() {
        let arr = parse_schema("am21xi41yi4").unwrap();
        assert!(
            arr.array_data_is_flat(),
            "[{{x::I32, y::I32}}] must take the bulk path"
        );
        let arr_var = parse_schema("am21xi41ys").unwrap();
        assert!(
            !arr_var.array_data_is_flat(),
            "a record with a Str field must still be walked"
        );
    }

    #[test]
    fn test_parse_variant() {
        // `data Shape = Circle Real | Rect Real Real | Dot`
        // v <count> ( <klen><name> <arity> <schema>*arity )*
        let s = parse_schema("v36Circle1f84Rect2f8f83Dot0").unwrap();
        assert_eq!(s.serial_type, SerialType::Variant);
        assert_eq!(s.size, 3);
        assert_eq!(s.keys, vec!["Circle", "Rect", "Dot"]);
        assert_eq!(s.parameters.len(), 3);
        assert_eq!(s.parameters[0].serial_type, SerialType::Tuple);
        assert_eq!(s.parameters[0].size, 1);
        assert_eq!(s.parameters[1].size, 2);
        assert_eq!(s.parameters[2].size, 0);
    }

    #[test]
    fn test_variant_slot_is_tag_plus_pointer() {
        let s = parse_schema("v36Circle1f84Rect2f8f83Dot0").unwrap();
        assert_eq!(s.width, 16, "tag byte plus padding plus a relptr");
        assert_eq!(s.alignment(), 8, "pointer-aligned");
        assert!(!s.is_fixed_width(), "the pointee is not fixed-width");

        // An arm whose fields are wider must not change the slot.
        let wide = parse_schema("v14Wide4f8f8f8f8").unwrap();
        assert_eq!(wide.width, s.width, "slot width is independent of the arms");
    }

    #[test]
    fn test_single_field_arm_is_byte_identical_to_its_field() {
        // A tuple has no header, so a 1-tuple is laid out as its field.
        let one = parse_schema("t1f8").unwrap();
        let bare = parse_schema("f8").unwrap();
        assert_eq!(one.width, bare.width);
        assert_eq!(one.offsets, vec![0]);
    }

    #[test]
    fn test_variant_over_256_arms_is_rejected() {
        let n = 257usize;
        let mut schema_str = format!("v{}", hs_encode64(n));
        for i in 0..n {
            let key = format!("C{i}");
            schema_str.push_str(&hs_encode64(key.len()));
            schema_str.push_str(&key);
            schema_str.push_str(&hs_encode64(0));
        }
        assert!(
            parse_schema(&schema_str).is_err(),
            "a variant past the one-byte tag limit must be rejected"
        );
    }

    #[test]
    fn test_parse_enum() {
        // `data DNA = A | C | G | T`
        let s = parse_schema("e41A1C1G1T").unwrap();
        assert_eq!(s.serial_type, SerialType::Enum);
        assert_eq!(s.size, 4);
        assert_eq!(s.keys, vec!["A", "C", "G", "T"]);
        assert!(s.parameters.is_empty(), "an enum constructor has no payload");
    }

    #[test]
    fn test_enum_is_one_byte_and_flat() {
        let s = parse_schema("e41A1C1G1T").unwrap();
        assert_eq!(s.width, 1, "enum width");
        assert_eq!(s.alignment(), 1, "enum alignment");
        assert!(s.is_fixed_width(), "enum must be fixed-width");

        let arr = parse_schema("ae41A1C1G1T").unwrap();
        assert!(arr.array_data_is_flat(), "[DNA] must take the flat path");
        let bytes = parse_schema("au1").unwrap();
        assert_eq!(
            arr.parameters[0].width, bytes.parameters[0].width,
            "[DNA] and [U8] must have the same element width"
        );
    }

    #[test]
    fn test_enum_at_the_count_boundary() {
        // 64 constructors needs the escaped count; 256 is the cap.
        for n in [63usize, 64, 256] {
            let mut schema_str = format!("e{}", hs_encode64(n));
            for i in 0..n {
                let key = format!("C{i}");
                schema_str.push_str(&hs_encode64(key.len()));
                schema_str.push_str(&key);
            }
            let s = parse_schema(&schema_str)
                .unwrap_or_else(|e| panic!("enum of {n} constructors failed: {e:?}"));
            assert_eq!(s.keys.len(), n);
            assert_eq!(s.width, 1, "width stays one byte at {n} constructors");
        }
    }

    #[test]
    fn test_enum_over_256_is_rejected() {
        let n = 257usize;
        let mut schema_str = format!("e{}", hs_encode64(n));
        for i in 0..n {
            let key = format!("C{i}");
            schema_str.push_str(&hs_encode64(key.len()));
            schema_str.push_str(&key);
        }
        assert!(
            parse_schema(&schema_str).is_err(),
            "an enum past the one-byte tag limit must be rejected"
        );
    }

    #[test]
    fn test_malformed_count_is_rejected() {
        // A truncated escape must be an error, never a silent zero.
        assert!(parse_schema("t=").is_err(), "bare '=' count");
        assert!(parse_schema("t=0").is_err(), "escape missing high digit");
    }

    #[test]
    fn test_inline_self_reference_is_rejected() {
        // A record holding itself with no pointer in between has no finite layout.
        let err = parse_schema("&1Am11a^1A").unwrap_err().to_string();
        assert!(err.contains("inline"), "{err}");
        // The same through a tuple field.
        let err = parse_schema("&1Am11at2j^1A").unwrap_err().to_string();
        assert!(err.contains("inline"), "{err}");
    }

    #[test]
    fn test_guarded_self_references_parse() {
        // Array, Optional and Variant payloads sit behind a pointer.
        assert!(parse_schema("&1Am11aa^1A").is_ok());
        assert!(parse_schema("&1Am11a?^1A").is_ok());
        assert!(parse_schema("&1Av21N01C1^1A").is_ok());
        // A back-reference inside an array of tuples is behind the array.
        assert!(parse_schema("&1Am11aat2s^1A").is_ok());
    }

    #[test]
    fn test_sibling_back_reference_is_rejected() {
        // The declaration's scope ends with its body; a later sibling
        // cannot refer to it.
        let err = parse_schema("t2&1Am11x?^1A^1A").unwrap_err().to_string();
        assert!(err.contains("undeclared"), "{err}");
    }

    #[test]
    fn test_nesting_depth_is_capped() {
        let deep = format!("{}i4", "a".repeat(100_000));
        let err = parse_schema(&deep).unwrap_err().to_string();
        assert!(err.contains("nest"), "{err}");
        let ok = format!("{}i4", "a".repeat(MAX_SCHEMA_DEPTH - 1));
        assert!(parse_schema(&ok).is_ok());
        let just_over = format!("{}i4", "a".repeat(MAX_SCHEMA_DEPTH + 1));
        assert!(parse_schema(&just_over).is_err());
    }

    #[test]
    fn test_nested_same_name_declaration_keeps_its_own_width() {
        // An inner declaration reusing an outer name shadows it: the inner
        // back-reference resolves to the inner body, so its width must be
        // the inner width (24, a Str plus a pointer), not the outer (16).
        let s = parse_schema("&2T7m21vi44next?&2T7m21vs4next?^2T7").unwrap();
        let inner_decl = &s.parameters[1].parameters[0];
        assert_eq!(inner_decl.name.as_deref(), Some("2"));
        assert_eq!(inner_decl.width, 24);
        let inner_recur = &inner_decl.parameters[1].parameters[0];
        assert_eq!(inner_recur.serial_type, SerialType::Recur);
        assert_eq!(inner_recur.width, 24);
        assert_eq!(s.width, 16);
    }
}

#[cfg(test)]
mod name_tests {
    use super::*;

    fn declared_names(s: &Schema, out: &mut Vec<String>) {
        if s.serial_type != SerialType::Recur {
            if let Some(n) = &s.name {
                out.push(n.clone());
            }
        }
        for p in &s.parameters {
            declared_names(p, out);
        }
    }

    #[test]
    fn a_shadowed_name_is_parsed_as_two_names() {
        // A walk that binds a back-reference on its dynamic stack finds the
        // declaration the parser bound it to only if no two share a name.
        let s = parse_schema("&1Xm21f?&1Lm21g?&1Xm11h?^1X1r?^1L1si4").unwrap();
        let mut names = Vec::new();
        declared_names(&s, &mut names);
        let mut unique = names.clone();
        unique.sort();
        unique.dedup();
        assert_eq!(names.len(), 2);
        assert_eq!(unique.len(), 2, "{names:?}");
    }

    #[test]
    fn a_node_declared_twice_keeps_every_back_reference() {
        let s = parse_schema("&1A&1Bm21x?^1A1y?^1B").unwrap();
        let name = s.name.clone();
        for field in &s.parameters {
            assert_eq!(field.parameters[0].name, name);
            assert_eq!(field.parameters[0].width, s.width);
        }
        assert!(schemas_equivalent(&s, &parse_schema("&11m21x?^111y?^11").unwrap()));
    }

    #[test]
    fn a_list_elements_schema_is_closed_on_its_own() {
        let s = parse_schema("&11am24kids^111vj").unwrap();
        assert!(s.name.is_none());
        let elem = &s.parameters[0];
        assert!(closed(elem));
        assert!(schemas_equivalent(elem, &parse_schema("&11m24kidsa^111vj").unwrap()));
    }

    // Every list and optional in the tree, with its path.
    fn containers<'a>(s: &'a Schema, path: String, out: &mut Vec<(String, &'a Schema)>) {
        if matches!(s.serial_type, SerialType::Array | SerialType::Optional) {
            out.push((path.clone(), s));
        }
        for (i, p) in s.parameters.iter().enumerate() {
            containers(p, format!("{path}.{i}"), out);
        }
    }

    #[test]
    fn every_declared_list_has_an_element_closed_on_its_own() {
        // ([Tree], Int), Forest {trees :: [Tree]}, [[Tree]], ?Tree-like
        // optionals, and a list of itself, with Tree = {kids :: [Tree], v :: Int}.
        for text in [
            "t2&11am24kids^111vji4",
            "m15trees&11am14kids^11",
            "a&11am24kids^111vj",
            "t2&11?m14next^11j",
            "m11x&11a^11",
            "a&11a<list>a^11",
            "&11?a^11",
            "&11am21x^111y&12am11z^12",
        ] {
            let s = parse_schema(text).unwrap();
            let mut found = Vec::new();
            containers(&s, String::new(), &mut found);
            for (path, c) in found {
                if let Some(name) = c.name.as_deref().filter(|n| refers_to(&c.parameters[0], n)) {
                    // Only a cycle of lists and optionals keeps a declaration.
                    assert!(containers_only_cycle(&c.parameters[0], name), "{text} at {path}");
                    continue;
                }
                if c.parameters[0].serial_type == SerialType::Recur {
                    continue;
                }
                assert!(closed(&c.parameters[0]), "{text} at {path}");
            }
        }
    }

    // True when every back-reference in `s` has its declaration inside `s`.
    fn closed(s: &Schema) -> bool {
        fn go<'a>(s: &'a Schema, scope: &mut Vec<&'a str>) -> bool {
            if s.serial_type == SerialType::Recur {
                return s.name.as_deref().is_some_and(|n| scope.contains(&n));
            }
            let declared = s.name.as_deref();
            if let Some(n) = declared {
                scope.push(n);
            }
            let ok = s.parameters.iter().all(|p| go(p, scope));
            if declared.is_some() {
                scope.pop();
            }
            ok
        }
        go(s, &mut Vec::new())
    }

    #[test]
    fn a_text_deeper_than_a_parse_reads_is_refused() {
        // A binder opens a level: `?`x126 then `&11a^11` puts `^11` at 128.
        let text = format!("{}&11a^11", "?".repeat(MAX_SCHEMA_DEPTH - 2));
        parse_schema(&text).unwrap();
        assert!(parse_schema(&format!("?{text}")).is_err());
    }

    #[test]
    fn a_declaration_of_only_a_back_reference_is_refused() {
        assert!(parse_schema("&1Am11x?&1B^1A").is_err());
    }
}

#[cfg(test)]
mod handle_storage_tests {
    use super::*;

    fn handle(kind: char, stored: &str) -> String {
        let mut s = kind.to_string();
        write_count(&mut s, stored.len());
        s + stored
    }

    /// FMT-12: a handle's storage is parsed once, with the handle, into the
    /// root a writer of its file writes.
    #[test]
    fn a_handle_carries_the_root_of_what_its_file_stores() {
        for (kind, stored) in [('F', "ai4"), ('O', "a:3i4"), ('I', "&11am24kids^111vj"), ('F', "a&4Treem24kidsa^4Tree1vj")] {
            let text = format!("t2{}s", handle(kind, stored));
            let s = parse_schema(&text).unwrap();
            let root = handle_storage(&s.parameters[0]).unwrap_or_else(|| panic!("{text}: no storage"));
            assert_eq!(root.text(), stored);
            assert!(schemas_equivalent(root.tree(), &parse_schema(stored).unwrap()), "{text}");
        }
        assert!(handle_storage(&parse_schema("ai4").unwrap()).is_none());
    }

    #[test]
    fn a_handle_storage_with_hints_is_refused() {
        let e = parse_schema(&handle('F', "a<int>i4")).unwrap_err().to_string();
        assert!(e.contains("a<int>i4") && e.contains("hints"), "{e}");
    }

    /// FMT-12: two handles are one type when their storages mean one type,
    /// however each is spelled.
    #[test]
    fn handles_compare_by_the_meaning_of_their_storage() {
        let p = |kind, stored| parse_schema(&handle(kind, stored)).unwrap();
        assert!(schemas_equivalent(&p('F', "a&4Treem24kidsa^4Tree1vj"), &p('F', "&11am24kids^111vj")));
        assert!(!schemas_compatible(&p('F', "&11am24kids^111vj"), &p('F', "ai4")));
        assert!(schemas_compatible(&p('F', "a:3i4"), &p('F', "ai4")));
        assert!(!schemas_equivalent(&p('F', "a:3i4"), &p('F', "ai4")));
    }
}

#[cfg(test)]
mod compat_tests {
    use super::*;

    #[test]
    fn test_schema_compat_with_c() {
        let cases = vec![
            ("s", "type=13 size=1 width=16"),
            ("ai4", "type=14 size=1 width=16"),
            ("t2i4s", "type=15 size=2 width=24"),
            ("?i4", "type=17 size=1 width=8"),
            ("?s", "type=17 size=1 width=8"),
        ];
        for (input, expected_root) in &cases {
            let s = parse_schema(input).unwrap();
            let got = format!("type={} size={} width={}", s.serial_type as u32, s.size, s.width);
            assert_eq!(&got, *expected_root, "Schema '{}' mismatch", input);
        }

        let t = parse_schema("t2i4s").unwrap();
        assert_eq!(t.offsets, vec![0, 8], "t2i4s offsets");

        let o = parse_schema("?i4").unwrap();
        assert!(o.offsets.is_empty(), "?i4 offsets");
        let os = parse_schema("?s").unwrap();
        assert!(os.offsets.is_empty(), "?s offsets");

        let s = parse_schema("s").unwrap();
        assert_eq!(s.parameters.len(), 1);
        assert_eq!(s.parameters[0].serial_type, SerialType::Uint8);
        assert_eq!(s.parameters[0].width, 1);
    }

}

/// Canonical schema text (FMT-12), against the corpus the compiler's unit
/// tests also read (test-suite/unit/SchemaHintTests.hs). The runtime renders
/// without hints, so each text must canonicalize to the third column.
#[cfg(test)]
mod canonical_tests {
    use super::*;

    /// The accepted rows, and the texts of the refused ones.
    fn corpus_rows() -> (Vec<(String, String, String)>, Vec<String>) {
        let mut rows = Vec::new();
        let mut refused = Vec::new();
        for line in include_str!("../tests/schema-canonical.tsv").lines() {
            if line.is_empty() || line.starts_with('#') {
                continue;
            }
            let cols: Vec<&str> = line.split('\t').collect();
            assert_eq!(cols.len(), 3, "malformed corpus row {line:?}");
            if cols[1] == "refuse" || cols[2] == "refuse" {
                assert_eq!((cols[1], cols[2]), ("refuse", "refuse"), "malformed corpus row {line:?}");
                refused.push(cols[0].to_string());
                continue;
            }
            let canonical = if cols[1] == "=" { cols[0] } else { cols[1] };
            let general = if cols[2] == "=" { canonical } else { cols[2] };
            rows.push((cols[0].to_string(), canonical.to_string(), general.to_string()));
        }
        assert!(rows.len() > 40, "corpus has only {} rows", rows.len());
        assert!(refused.len() > 5, "corpus refuses only {} texts", refused.len());
        (rows, refused)
    }

    fn corpus() -> Vec<(String, String, String)> {
        corpus_rows().0
    }

    #[test]
    fn every_refused_corpus_text_is_refused() {
        for text in corpus_rows().1 {
            assert!(parse_schema(&text).is_err(), "{text:?} parses");
        }
    }

    fn declared_names<'a>(s: &'a Schema, out: &mut Vec<&'a str>) {
        if s.serial_type != SerialType::Recur {
            if let Some(n) = s.name.as_deref() {
                out.push(n);
            }
        }
        for p in &s.parameters {
            declared_names(p, out);
        }
    }

    #[test]
    fn every_parsed_declaration_has_its_own_name() {
        let mut texts: Vec<String> = corpus().into_iter().flat_map(|(a, b, c)| [a, b, c]).collect();
        texts.push("&1Aa?&1Ba^1A".into());
        texts.push("&1Aa&1Ba?^1A".into());
        for text in texts {
            let s = parse_schema(&text).unwrap();
            let mut names = Vec::new();
            declared_names(&s, &mut names);
            let mut unique = names.clone();
            unique.sort_unstable();
            unique.dedup();
            assert_eq!(unique.len(), names.len(), "{text:?} declares {names:?}");
        }
    }

    /// A root parsed from text writes that text, so text with hints, which
    /// no writer may write (FMT-12), is refused; a compiled entry reads
    /// its hints and writes its hint-free text.
    #[test]
    fn a_parse_keeps_its_text() {
        for (input, canonical, general) in corpus() {
            for text in [&input, &canonical, &general] {
                if text.contains('<') {
                    assert!(SchemaRoot::parse(text).is_err(), "hinted {text:?} parses as a root");
                } else {
                    assert_eq!(SchemaRoot::parse(text).unwrap().text(), text.as_str(), "text of {text:?}");
                }
            }
            let root = SchemaRoot::compiled(&canonical, Some(&general)).unwrap();
            assert_eq!(root.text(), general, "compiled text of {canonical:?}");
            assert!(schemas_compatible(root.tree(), &parse_schema(&input).unwrap()), "tree of {canonical:?}");
            assert_eq!(SchemaRoot::compiled(&general, None).unwrap().text(), general);
        }
    }

    #[test]
    fn a_compiled_entry_is_refused_unless_both_texts_mean_one_type() {
        for (concrete, general) in [
            ("i4", "i8"),
            ("<x>ai4", "ai8"),
            ("m11xi4", "m11yi4"),
            ("a:3i4", "ai4"),
            ("ai4", "a:3i4"),
            ("a:3i4", "a:4i4"),
            ("F3ai4", "F5a:3i4"),
        ] {
            assert!(SchemaRoot::compiled(concrete, Some(general)).is_err(), "{concrete:?} with {general:?}");
        }
        for text in corpus_rows().1 {
            assert!(SchemaRoot::compiled(&text, None).is_err(), "{text:?}");
            assert!(SchemaRoot::compiled("i4", Some(&text)).is_err(), "general {text:?}");
        }
        assert!(SchemaRoot::parse("m11\0i4").is_err(), "a text holding NUL has no C form");
        for (concrete, general) in [("<x>ai4", None), ("<x>ai4", Some("<x>ai4")), ("ai4", Some("a<int>i4"))] {
            assert!(SchemaRoot::compiled(concrete, general).is_err(), "{concrete:?} writing hinted {general:?}");
        }
    }

    #[test]
    fn equivalence_is_compatibility_with_equal_array_lengths() {
        for (input, canonical, general) in corpus() {
            let (a, g) = (parse_schema(&input).unwrap(), parse_schema(&general).unwrap());
            assert!(schemas_equivalent(&a, &g) && schemas_equivalent(&g, &a), "{input:?} and {general:?}");
            assert!(schemas_equivalent(&parse_schema(&canonical).unwrap(), &a), "{canonical:?} and {input:?}");
        }
        for (x, y) in [("a:3i4", "ai4"), ("F3ai4", "F5a:3i4"), ("m11xai4", "m11xa:2i4")] {
            let (a, b) = (parse_schema(x).unwrap(), parse_schema(y).unwrap());
            assert!(schemas_compatible(&a, &b), "{x:?} and {y:?} are not compatible");
            assert!(!schemas_equivalent(&a, &b) && !schemas_equivalent(&b, &a), "{x:?} and {y:?} are equivalent");
        }
        let (a, b) = (parse_schema("a:3i4").unwrap(), parse_schema("a:4i4").unwrap());
        assert!(!schemas_compatible(&a, &b) && !schemas_equivalent(&a, &b));
    }

    #[test]
    fn two_texts_of_one_type_are_compatible() {
        for (input, canonical, general) in corpus() {
            assert!(texts_compatible(&input, &general), "{input:?} and {general:?}");
            assert!(texts_compatible(&general, &input), "{general:?} and {input:?}");
            assert!(texts_compatible(&canonical, &input), "{canonical:?} and {input:?}");
        }
    }

    #[test]
    fn texts_of_different_types_are_not_compatible() {
        let rows = corpus();
        for (i, (a, _, ga)) in rows.iter().enumerate() {
            for (b, _, gb) in rows.iter().skip(i + 1) {
                // An array of no fixed length matches one of any length.
                if ga != gb && !ga.contains("a:") && !gb.contains("a:") {
                    assert!(!texts_compatible(a, b), "{a:?} and {b:?}");
                }
            }
        }
    }
}

#[cfg(test)]
mod symbol_scan_tests {
    use super::*;

    struct Rng(u64);
    impl Rng {
        fn next(&mut self) -> u64 {
            self.0 ^= self.0 << 13;
            self.0 ^= self.0 >> 7;
            self.0 ^= self.0 << 17;
            self.0
        }
        fn below(&mut self, n: usize) -> usize {
            (self.next() % n as u64) as usize
        }
    }

    fn set_of(bytes: &[u8]) -> SymbolSet {
        let mut w = [0usize; ALPHABET_WORDS];
        for &b in bytes {
            w[usize::from(b >> 6)] |= 1 << (b & 63);
        }
        SymbolSet(w)
    }

    fn sets(r: &mut Rng) -> Vec<Vec<u8>> {
        let mut out = vec![b"ACGT".to_vec(), b"ACDEFGHIKLMNPQRSTVWY".to_vec(), (0u8..=255).collect(), vec![0, 0x80, 0xff], vec![0x7f, 0x80]];
        for top in [256, 128] {
            for _ in 0..40 {
                let k = 1 + r.below(top - 1);
                let mut s: Vec<u8> = (0..k).map(|_| r.below(top) as u8).collect();
                s.sort_unstable();
                s.dedup();
                out.push(s);
            }
        }
        out
    }

    #[test]
    fn an_alphabet_is_ascii_exactly_when_every_symbol_is_below_0x80() {
        assert!(set_of(b"ACGT").scan().is_ascii());
        assert!(set_of(&[0, 0x7f]).scan().is_ascii());
        assert!(!set_of(&[b'A', 0x80]).scan().is_ascii());
        assert!(!set_of(&[0xff]).scan().is_ascii());
    }

    fn reference(set: &SymbolSet, bytes: &[u8]) -> Option<usize> {
        bytes.iter().position(|&b| !set.has(b))
    }

    fn lengths() -> Vec<usize> {
        (0..=100).chain([127, 128, 129, 255, 1000, 4099]).collect()
    }

    fn each_case(mut f: impl FnMut(&SymbolScan, &[u8], Option<usize>)) {
        let mut r = Rng(0x9e37_79b9_7f4a_7c15);
        for syms in sets(&mut r) {
            let set = set_of(&syms);
            let scan = set.scan();
            let outside: Vec<u8> = (0u8..=255).filter(|b| !set.has(*b)).collect();
            for n in lengths() {
                let mut bytes: Vec<u8> = (0..n).map(|_| syms[r.below(syms.len())]).collect();
                f(&scan, &bytes, reference(&set, &bytes));
                if outside.is_empty() || n == 0 {
                    continue;
                }
                let at = [0, n - 1, r.below(n)];
                for &i in &at {
                    let keep = bytes[i];
                    bytes[i] = outside[r.below(outside.len())];
                    f(&scan, &bytes, reference(&set, &bytes));
                    bytes[i] = keep;
                }
                if n > 1 {
                    let (i, j) = (r.below(n), r.below(n));
                    let (ki, kj) = (bytes[i], bytes[j]);
                    bytes[i] = outside[r.below(outside.len())];
                    bytes[j] = outside[r.below(outside.len())];
                    f(&scan, &bytes, reference(&set, &bytes));
                    bytes[i] = ki;
                    bytes[j] = kj;
                }
            }
        }
    }

    #[test]
    fn the_first_byte_outside_an_alphabet_is_found_whatever_the_set_and_length() {
        each_case(|scan, bytes, want| assert_eq!(scan.first_outside(bytes), want, "{} bytes", bytes.len()));
    }

    #[test]
    fn every_vector_width_finds_the_first_byte_outside_an_alphabet() {
        each_case(|scan, bytes, want| {
            assert_eq!(scan.first_outside_scalar(bytes), want);
            #[cfg(target_arch = "x86_64")]
            {
                if bytes.len() >= 16 && std::arch::is_x86_feature_detected!("ssse3") {
                    assert_eq!(unsafe { scan.first_outside_ssse3(bytes) }, want, "ssse3, {} bytes", bytes.len());
                }
                if bytes.len() >= 32 && std::arch::is_x86_feature_detected!("avx2") {
                    assert_eq!(unsafe { scan.first_outside_avx2(bytes) }, want, "avx2, {} bytes", bytes.len());
                }
            }
        });
    }
}

#[cfg(test)]
mod reads_as_tests {
    use super::*;

    fn p(text: &str) -> Schema {
        parse_schema(text).unwrap_or_else(|e| panic!("{text}: {e}"))
    }

    fn landing(stored: &str, requested: &str) -> Result<Option<Schema>, Mismatch> {
        reads_as(&p(stored), &p(requested))
    }

    fn handle(kind: char, stored: &str) -> String {
        let mut s = kind.to_string();
        write_count(&mut s, stored.len());
        s + stored
    }

    /// WIRE-16: each widening pair lands on the requested shape with the
    /// stored leaf.
    #[test]
    fn a_stored_alphabet_or_str_lands_on_the_stored_leaf() {
        let cases = [
            ("A4ACGT", "u1", "A4ACGT"),
            ("aA4ACGT", "au1", "aA4ACGT"),
            ("a:5A4ACGT", "a:5u1", "a:5A4ACGT"),
            ("a:5A4ACGT", "au1", "aA4ACGT"),
            ("aA4ACGT", "a:5u1", "a:5A4ACGT"),
            ("aA4ACGT", "s", "aA4ACGT"),
            ("a:5A4ACGT", "s", "a:5A4ACGT"),
            ("s", "au1", "s"),
            ("m25basesaA4ACGT1nj", "m25basesau11nj", "m25basesaA4ACGT1nj"),
            ("?aA4ACGT", "?au1", "?aA4ACGT"),
            ("t2A4ACGTs", "t2u1au1", "t2A4ACGTs"),
            ("v21X1aA4ACGT1Y0", "v21X1s1Y0", "v21X1aA4ACGT1Y0"),
            ("&11m21xA4ACGT4next?^11", "&11m21xu14next?^11", "&11m21xA4ACGT4next?^11"),
            ("&11m21xA4ACGT4next?m21xA4ACGT4next?^11", "&11m21xu14next?^11", "&11m21xA4ACGT4next?^11"),
        ];
        for (stored, requested, want) in cases {
            let got = landing(stored, requested).unwrap_or_else(|m| panic!("{stored} at {requested}: {m}"));
            let got = got.unwrap_or_else(|| panic!("{stored} at {requested}: no landing"));
            assert!(schemas_equivalent(&got, &p(want)), "{stored} at {requested}: {got:?}");
            assert_eq!(got.width, p(requested).width, "{stored} at {requested}");
        }
    }

    #[test]
    fn compatible_schemas_need_no_landing() {
        for (stored, requested) in [("ai4", "ai4"), ("a:3i4", "ai4"), ("ai4", "a:3i4"), ("au1", "au1"), ("s", "s"), ("aA4ACGT", "aA4ACGT")] {
            assert!(matches!(landing(stored, requested), Ok(None)), "{stored} at {requested}");
        }
    }

    #[test]
    fn only_the_widening_pairs_are_read_across_types() {
        for (stored, requested) in [
            ("e41A1C1G1T", "u1"),
            ("i1", "u1"),
            ("u1", "i1"),
            ("au1", "s"),
            ("u1", "A4ACGT"),
            ("au1", "aA4ACGT"),
            ("s", "aA4ACGT"),
            ("A4ACGT", "s"),
            ("A4ACGT", "A5ACGNT"),
            ("A5ACGNT", "A4ACGT"),
            ("s", "a:3u1"),
            ("aA2A%C3", "s"),
            ("a:4A4ACGT", "a:5u1"),
            ("aA4ACGT", "au2"),
            ("m25basesaA4ACGT1nj", "m25seqsau11nj"),
        ] {
            assert!(landing(stored, requested).is_err(), "{stored} at {requested}");
        }
    }

    #[test]
    fn one_requested_leaf_cannot_land_on_two_stored_leaves() {
        let m = landing("&11m21xA4ACGT4next?m21xu14next?^11", "&11m21xu14next?^11").unwrap_err();
        assert!(m.why.as_ref().is_some_and(|w| w.contains("recursive")), "{m}");
        assert!(landing("&11m21xu14next?m21xA4ACGT4next?^11", "&11m21xu14next?^11").is_err());
    }

    #[test]
    fn a_mismatch_names_its_path() {
        assert_eq!(landing("m15basesaA2A%C3", "m15basess").unwrap_err().at, ".bases");
        assert_eq!(landing("?t2u1aA2A%C3", "?t2u1s").unwrap_err().at, "?.1");
        assert_eq!(landing("e41A1C1G1T", "u1").unwrap_err().at, ".");
        assert_eq!(landing("aA4ACGT", "ai4").unwrap_err().at, "[]");
    }

    /// WIRE-16: a read handle's storage reads as storage does; an output
    /// stream's storage stays compatible.
    #[test]
    fn handle_storage_widens_only_for_reading() {
        let h = |kind, stored| handle(kind, stored);
        assert!(matches!(landing(&h('F', "aA4ACGT"), &h('F', "au1")), Ok(None)));
        assert!(matches!(landing(&h('I', "aA4ACGT"), &h('I', "s")), Ok(None)));
        assert!(matches!(landing(&h('O', "a:3i4"), &h('O', "ai4")), Ok(None)));
        assert!(landing(&h('O', "aA4ACGT"), &h('O', "au1")).is_err());
        assert!(landing(&h('F', "aA4ACGT"), &h('F', "ai4")).is_err());
        assert!(landing(&h('F', "au1"), &h('F', "aA4ACGT")).is_err());
    }
}
