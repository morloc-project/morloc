//! C ABI for Arrow tables: the C Data Interface bridge that language pools
//! call, validation against a declared morloc column schema, the nexus
//! printers, and JSON-to-table construction. The block layout and the
//! generic reader/writer live in `arrow_shm`.

use std::ffi::{c_char, c_void, CStr};
use std::io::Write;
use std::sync::Arc;

use arrow_array::cast::AsArray;
use arrow_array::ffi::{FFI_ArrowArray, FFI_ArrowSchema};
use arrow_array::types::*;
use arrow_array::{Array, ArrayRef, RecordBatch};
use arrow_schema::{DataType, Field, Schema as ArrowSchema};

use crate::arrow_shm::{self, ArrowShmHeader};
use crate::cschema::CSchema;
use crate::error::{clear_errmsg, set_errmsg, MorlocError};
use morloc_runtime_types::{PRINT_RESULT_ERR, PRINT_RESULT_OK, PRINT_RESULT_PIPE_CLOSED};
use crate::json::FloatText;
use crate::schema::{Schema, SerialType};
use crate::shm::{self, RelPtr};
use morloc_runtime_types::json_text::{parse_nonfinite, push_json_string};

pub use crate::arrow_shm::{ARROW_BUFFER_ALIGN, ARROW_SHM_MAGIC, ARROW_SHM_VERSION};

// -- C Data Interface bridge -------------------------------------------------

/// Move a C Data Interface struct array into a fresh SHM block and return
/// its relative pointer. Takes ownership of `array` (its release callback
/// is invoked once the copy is made); `schema` is only read. Returns
/// RELNULL with `errmsg` set on failure.
pub(crate) unsafe fn arrow_to_shm(
    array: *mut FFI_ArrowArray,
    schema: *const FFI_ArrowSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    arrow_to_shm_typed(array, schema, std::ptr::null(), errmsg)
}

/// As `arrow_to_shm`, additionally bringing the table into agreement with
/// the declared morloc column schema (`declared` may be NULL or a bare
/// table schema, in which case nothing is declared).
pub(crate) unsafe fn arrow_to_shm_typed(
    array: *mut FFI_ArrowArray,
    schema: *const FFI_ArrowSchema,
    declared: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    clear_errmsg(errmsg);
    arrow_to_shm_typed_impl(array, schema, declared, errmsg)
}

unsafe fn arrow_to_shm_typed_impl(
    array: *mut FFI_ArrowArray,
    schema: *const FFI_ArrowSchema,
    declared: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    let declared_rs = if declared.is_null() { None } else { Some(CSchema::to_rust(declared)) };
    // A table this pool received and is returning unchanged is passed
    // through with a fresh reference; the caller's structs are released
    // exactly as they would be after a copy.
    if let Some(rel) = arrow_shm::try_borrow(array, schema, declared_rs.as_ref()) {
        let raw = array as *mut arrow_shm::RawArray;
        if let Some(release) = (*raw).release {
            // PANIC-2: the producer's own code, never a catch scope's.
            morloc_runtime_types::panic::outside_scope(|| release(array));
        }
        if stats_enabled() {
            eprintln!("arrow_to_shm: borrowed");
        }
        return rel;
    }
    // PANIC-2
    let batch = match crate::error::decode("importing an arrow table", || {
        let batch = arrow_shm::drop_stale_offsets(arrow_shm::ffi_to_batch(array, schema)?)?;
        crate::arrow_ipc_reader::validate_batches(std::slice::from_ref(&batch), false)?;
        Ok(batch)
    }) {
        Ok(Ok(b)) => b,
        Ok(Err(e)) | Err(e) => {
            set_errmsg(errmsg, &e);
            return shm::RELNULL;
        }
    };
    let before = arrow_copied_bytes();
    match arrow_shm::write_batch(&batch, declared_rs.as_ref()) {
        Ok(r) => {
            if stats_enabled() {
                eprintln!("arrow_to_shm: copied {} bytes", arrow_copied_bytes() - before);
            }
            r
        }
        Err(e) => {
            set_errmsg(errmsg, &e);
            shm::RELNULL
        }
    }
}

fn stats_enabled() -> bool {
    crate::log::trace("arrow")
}

/// As `arrow_to_shm_typed` for a C stream interface producer: every batch
/// the stream yields is concatenated into one table. Takes ownership of
/// the stream, which is released once drained.
pub(crate) unsafe fn arrow_stream_to_shm_typed(
    stream: *mut arrow_array::ffi_stream::FFI_ArrowArrayStream,
    declared: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    clear_errmsg(errmsg);
    arrow_stream_to_shm_typed_impl(stream, declared, errmsg)
}

unsafe fn arrow_stream_to_shm_typed_impl(
    stream: *mut arrow_array::ffi_stream::FFI_ArrowArrayStream,
    declared: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    use arrow_array::ffi_stream::ArrowArrayStreamReader;
    if stream.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("NULL arrow stream".into()));
        return shm::RELNULL;
    }
    // PANIC-2
    let mut reader = match crate::error::decode("importing an arrow stream", || ArrowArrayStreamReader::from_raw(stream)) {
        Ok(Ok(r)) => r,
        Ok(Err(e)) => {
            set_errmsg(errmsg, &MorlocError::Other(format!("importing arrow stream: {}", e)));
            return shm::RELNULL;
        }
        Err(e) => {
            set_errmsg(errmsg, &e);
            return shm::RELNULL;
        }
    };
    let schema = arrow_array::RecordBatchReader::schema(&reader);
    // PANIC-2
    let read = crate::error::decode("reading an arrow stream", || {
        let invalid = |e: MorlocError| arrow_schema::ArrowError::InvalidArgumentError(e.to_string());
        let batches = reader
            .by_ref()
            .map(|b| arrow_shm::drop_stale_offsets(b?).map_err(invalid))
            .collect::<Result<Vec<RecordBatch>, _>>()?;
        crate::arrow_ipc_reader::validate_batches(&batches, false).map_err(invalid)?;
        Ok::<_, arrow_schema::ArrowError>(batches)
    });
    // PANIC-2: dropping the reader runs the producer's release.
    morloc_runtime_types::panic::outside_scope(|| drop(reader));
    let batches = match read {
        Ok(Ok(v)) => v,
        Ok(Err(e)) => {
            set_errmsg(errmsg, &MorlocError::Other(format!("reading arrow stream: {}", e)));
            return shm::RELNULL;
        }
        Err(e) => {
            set_errmsg(errmsg, &e);
            return shm::RELNULL;
        }
    };
    let batch = if batches.len() == 1 {
        batches.into_iter().next().unwrap()
    } else if batches.is_empty() {
        RecordBatch::new_empty(schema)
    } else {
        // PANIC-2
        match crate::error::decode("concatenating an arrow stream", || arrow_select::concat::concat_batches(&schema, &batches)) {
            Ok(Ok(b)) => b,
            Ok(Err(e)) => {
                set_errmsg(errmsg, &MorlocError::Other(format!("concatenating arrow stream: {}", e)));
                return shm::RELNULL;
            }
            Err(e) => {
                set_errmsg(errmsg, &e);
                return shm::RELNULL;
            }
        }
    };
    let declared_rs = if declared.is_null() { None } else { Some(CSchema::to_rust(declared)) };
    match arrow_shm::write_batch(&batch, declared_rs.as_ref()) {
        Ok(r) => r,
        Err(e) => {
            set_errmsg(errmsg, &e);
            shm::RELNULL
        }
    }
}

/// Build C Data Interface views over a block. Buffer pointers point into
/// the block, which must outlive the view. Returns 0 on success.
pub(crate) unsafe fn arrow_from_shm(
    header: *const ArrowShmHeader,
    out_schema: *mut FFI_ArrowSchema,
    out_array: *mut FFI_ArrowArray,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    arrow_from_shm_impl(header, out_schema, out_array, errmsg)
}

unsafe fn arrow_from_shm_impl(
    header: *const ArrowShmHeader,
    out_schema: *mut FFI_ArrowSchema,
    out_array: *mut FFI_ArrowArray,
    errmsg: *mut *mut c_char,
) -> i32 {
    match arrow_shm::shm_to_ffi(header, out_schema, out_array) {
        Ok(()) => 0,
        Err(e) => {
            set_errmsg(errmsg, &e);
            1
        }
    }
}

/// Check a block against the morloc column schema it is received under.
/// Returns 0 when every declared column is present with an acceptable
/// physical type and nullability, 1 otherwise with `errmsg` set.
pub(crate) unsafe fn arrow_validate(
    header: *const ArrowShmHeader,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    arrow_validate_impl(header, schema, errmsg)
}

unsafe fn arrow_validate_impl(
    header: *const ArrowShmHeader,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> i32 {
    if schema.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("NULL schema for arrow validation".into()));
        return 1;
    }
    let rs = CSchema::to_rust(schema);
    match arrow_shm::validate(header, &rs) {
        Ok(()) => 0,
        Err(e) => {
            set_errmsg(errmsg, &e);
            1
        }
    }
}

/// As `arrow_from_shm`, with the view holding the block for as long as the
/// language object built from it lives, and no longer. `acquire` takes a
/// reference of the view's own -- for a table that arrived by reference,
/// whose sender still holds one; pass 0 for a block this pool materialised
/// for itself, whose only reference the view adopts. Returns 0 on success;
/// on failure nothing is taken and an adopted reference is still the
/// caller's to release.
pub(crate) unsafe fn arrow_from_shm_owned(
    header: *const ArrowShmHeader,
    acquire: i32,
    out_schema: *mut FFI_ArrowSchema,
    out_array: *mut FFI_ArrowArray,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    match arrow_shm::shm_to_ffi_owned(header, acquire != 0, out_schema, out_array) {
        Ok(()) => 0,
        Err(e) => {
            set_errmsg(errmsg, &e);
            1
        }
    }
}

/// Bytes of shared memory held by this process's open table views. A
/// language whose garbage collector cannot see shared memory uses this to
/// decide when a collection is worth running: its own heap accounting puts
/// a batch at a few hundred bytes whatever the table behind it costs.
pub(crate) fn arrow_live_view_bytes() -> usize {
    arrow_shm::LIVE_VIEW_BYTES.load(std::sync::atomic::Ordering::Relaxed)
}

/// Bytes memcpy'd into SHM by table writes in this process so far.
pub(crate) fn arrow_copied_bytes() -> u64 {
    arrow_shm::COPIED_BYTES.load(std::sync::atomic::Ordering::Relaxed)
}

// -- Printers ----------------------------------------------------------------

/// A binary cell as a padded standard base64 string (WIRE-12).
fn base64_cell(bytes: &[u8], out: &mut String) {
    use base64::Engine;
    out.push('"');
    base64::engine::general_purpose::STANDARD.encode_string(bytes, out);
    out.push('"');
}

/// Render one cell as JSON. Numbers and text render natively; nested
/// lists and structs recurse; anything else renders as the quoted text
/// Arrow's own formatter gives it (timestamps as ISO 8601, and so on).
pub(crate) fn json_cell(col: &dyn Array, i: usize, out: &mut String) {
    if col.is_null(i) {
        out.push_str("null");
        return;
    }
    macro_rules! prim {
        ($t:ty) => {
            out.push_str(&col.as_primitive::<$t>().value(i).to_string())
        };
    }
    match col.data_type() {
        DataType::Boolean => out.push_str(if col.as_boolean().value(i) { "true" } else { "false" }),
        DataType::Int8 => prim!(Int8Type),
        DataType::Int16 => prim!(Int16Type),
        DataType::Int32 => prim!(Int32Type),
        DataType::Int64 => prim!(Int64Type),
        DataType::UInt8 => prim!(UInt8Type),
        DataType::UInt16 => prim!(UInt16Type),
        DataType::UInt32 => prim!(UInt32Type),
        DataType::UInt64 => prim!(UInt64Type),
        DataType::Float32 => out.push_str(FloatText::json(f64::from(col.as_primitive::<Float32Type>().value(i)), true).as_str()),
        DataType::Float64 => out.push_str(FloatText::json(col.as_primitive::<Float64Type>().value(i), false).as_str()),
        DataType::Utf8 => push_json_string(out, col.as_string::<i32>().value(i)),
        DataType::LargeUtf8 => push_json_string(out, col.as_string::<i64>().value(i)),
        DataType::Binary => base64_cell(col.as_binary::<i32>().value(i), out),
        DataType::LargeBinary => base64_cell(col.as_binary::<i64>().value(i), out),
        DataType::FixedSizeBinary(_) => base64_cell(col.as_fixed_size_binary().value(i), out),
        DataType::BinaryView => base64_cell(col.as_binary_view().value(i), out),
        DataType::List(_) => {
            let inner = col.as_list::<i32>().value(i);
            json_seq(inner.as_ref(), out);
        }
        DataType::LargeList(_) => {
            let inner = col.as_list::<i64>().value(i);
            json_seq(inner.as_ref(), out);
        }
        DataType::Struct(fields) => {
            let s = col.as_struct();
            out.push('{');
            for (j, f) in fields.iter().enumerate() {
                if j > 0 {
                    out.push(',');
                }
                push_json_string(out, f.name());
                out.push(':');
                json_cell(s.column(j).as_ref(), i, out);
            }
            out.push('}');
        }
        _ => {
            let opts = arrow_cast::display::FormatOptions::default();
            match arrow_cast::display::ArrayFormatter::try_new(col, &opts) {
                Ok(f) => push_json_string(out, &f.value(i).to_string()),
                Err(_) => out.push_str("null"),
            }
        }
    }
}

fn json_seq(arr: &dyn Array, out: &mut String) {
    out.push('[');
    for k in 0..arr.len() {
        if k > 0 {
            out.push(',');
        }
        json_cell(arr, k, out);
    }
    out.push(']');
}

/// Write a rendered block to stdout with the same result codes as
/// `print_voidstar`: a closed pipe is distinguished from other failures.
unsafe fn write_stdout(s: &str, errmsg: *mut *mut c_char) -> i32 {
    let mut w = std::io::stdout().lock();
    match w.write_all(s.as_bytes()).and_then(|_| w.flush()) {
        Ok(()) => PRINT_RESULT_OK,
        Err(e) if e.kind() == std::io::ErrorKind::BrokenPipe => PRINT_RESULT_PIPE_CLOSED,
        Err(e) => {
            set_errmsg(errmsg, &MorlocError::Serialization(e.to_string()));
            PRINT_RESULT_ERR
        }
    }
}

/// Print a block as a JSON array of row objects, one line.
pub(crate) unsafe fn print_arrow_as_json(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    print_arrow_as_json_impl(data, errmsg)
}

unsafe fn print_arrow_as_json_impl(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
    let batch = match arrow_shm::shm_to_batch(data as *const ArrowShmHeader) {
        Ok(b) => b,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return PRINT_RESULT_ERR;
        }
    };
    let mut out = String::new();
    out.push('[');
    for r in 0..batch.num_rows() {
        if r > 0 {
            out.push(',');
        }
        out.push('{');
        for (c, field) in batch.schema().fields().iter().enumerate() {
            if c > 0 {
                out.push(',');
            }
            push_json_string(&mut out, field.name());
            out.push(':');
            json_cell(batch.column(c).as_ref(), r, &mut out);
        }
        out.push('}');
    }
    out.push_str("]\n");
    write_stdout(&out, errmsg)
}

/// Render a block as a JSON array of row objects, returned as a
/// libc-allocated C string. Same shape `print_arrow_as_json` writes, but
/// handed back to the caller rather than printed: the served paths
/// (daemon, MCP) build a response body instead of writing to stdout, and
/// the generic voidstar serializer refuses a Table.
///
/// Returns null and sets `errmsg` on failure. The caller owns the string.
pub(crate) unsafe fn arrow_to_json_string(
    data: *const c_void,
    errmsg: *mut *mut c_char,
) -> *mut c_char {
    let batch = match arrow_shm::shm_to_batch(data as *const ArrowShmHeader) {
        Ok(b) => b,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return std::ptr::null_mut();
        }
    };
    let mut out = String::new();
    out.push('[');
    for r in 0..batch.num_rows() {
        if r > 0 {
            out.push(',');
        }
        out.push('{');
        for (c, field) in batch.schema().fields().iter().enumerate() {
            if c > 0 {
                out.push(',');
            }
            push_json_string(&mut out, field.name());
            out.push(':');
            json_cell(batch.column(c).as_ref(), r, &mut out);
        }
        out.push('}');
    }
    out.push(']');
    // libc-allocated so the caller can free it the same way it frees the
    // string voidstar_to_json_string returns.
    let bytes = out.as_bytes();
    let buf = libc::malloc(bytes.len() + 1) as *mut c_char;
    if buf.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("out of memory rendering table to JSON".into()));
        return std::ptr::null_mut();
    }
    std::ptr::copy_nonoverlapping(bytes.as_ptr() as *const c_char, buf, bytes.len());
    *buf.add(bytes.len()) = 0;
    buf
}

/// Print a block as JSON-lines: one row object per line. Each row is
/// written as it is built, so peak memory is one row's JSON body rather
/// than the whole table -- the same reason `print_voidstar_jsonl` streams.
pub(crate) unsafe fn print_arrow_as_jsonl(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    print_arrow_as_jsonl_impl(data, errmsg)
}

unsafe fn print_arrow_as_jsonl_impl(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
    let batch = match arrow_shm::shm_to_batch(data as *const ArrowShmHeader) {
        Ok(b) => b,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return PRINT_RESULT_ERR;
        }
    };
    let fields = batch.schema();
    let mut out = String::new();
    for r in 0..batch.num_rows() {
        out.clear();
        out.push('{');
        for (c, field) in fields.fields().iter().enumerate() {
            if c > 0 {
                out.push(',');
            }
            push_json_string(&mut out, field.name());
            out.push(':');
            json_cell(batch.column(c).as_ref(), r, &mut out);
        }
        out.push_str("}\n");
        let rc = write_stdout(&out, errmsg);
        if rc != PRINT_RESULT_OK {
            return rc;
        }
    }
    PRINT_RESULT_OK
}

/// Print a block as a tab-separated table: a header line of column names,
/// then one line per row with cells rendered as in the JSON form.
pub(crate) unsafe fn print_arrow_as_table(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
    clear_errmsg(errmsg);
    print_arrow_as_table_impl(data, errmsg)
}

unsafe fn print_arrow_as_table_impl(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
    let batch = match arrow_shm::shm_to_batch(data as *const ArrowShmHeader) {
        Ok(b) => b,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return PRINT_RESULT_ERR;
        }
    };
    let mut out = String::new();
    let schema = batch.schema();
    let names: Vec<String> = schema.fields().iter().map(|f| f.name().to_string()).collect();
    out.push_str(&names.join("\t"));
    out.push('\n');
    for r in 0..batch.num_rows() {
        for c in 0..batch.num_columns() {
            if c > 0 {
                out.push('\t');
            }
            json_cell(batch.column(c).as_ref(), r, &mut out);
        }
        out.push('\n');
    }
    write_stdout(&out, errmsg)
}

// -- Arrow detection / JSON -> table -----------------------------------------

/// True iff the schema represents an Arrow table.
pub fn is_arrow_table_schema(s: &Schema) -> bool {
    s.serial_type == SerialType::Table
}

/// One column's worth of inference state collected from JSON: the first
/// non-null sample (if any) and whether any null was seen.
struct JsonColInfo<'a> {
    sample: Option<&'a serde_json::Value>,
    has_null: bool,
}

/// Walk a JSON value (either row-oriented `[{...}, ...]` or column-
/// oriented `{"col": [...], ...}`) and collect the union of column names
/// in first-seen order, along with a sample value and a null indicator
/// per column.
fn discover_json_columns<'a>(
    value: &'a serde_json::Value,
) -> Result<(Vec<String>, std::collections::HashMap<String, JsonColInfo<'a>>), MorlocError> {
    use serde_json::Value;

    let mut order: Vec<String> = Vec::new();
    let mut info: std::collections::HashMap<String, JsonColInfo<'a>> = std::collections::HashMap::new();

    let see = |k: &str,
               v: &'a Value,
               order: &mut Vec<String>,
               info: &mut std::collections::HashMap<String, JsonColInfo<'a>>| {
        let entry = info.entry(k.to_string()).or_insert_with(|| {
            order.push(k.to_string());
            JsonColInfo { sample: None, has_null: false }
        });
        if v.is_null() {
            entry.has_null = true;
        } else if entry.sample.is_none() {
            entry.sample = Some(v);
        }
    };

    match value {
        Value::Array(rows) => {
            for (i, row) in rows.iter().enumerate() {
                let obj = row
                    .as_object()
                    .ok_or_else(|| MorlocError::Other(format!("Row {} is not a JSON object", i)))?;
                for (k, v) in obj {
                    see(k, v, &mut order, &mut info);
                }
            }
        }
        Value::Object(cols) => {
            for (k, v) in cols {
                let arr = v
                    .as_array()
                    .ok_or_else(|| MorlocError::Other(format!("Column '{}' must be a JSON array", k)))?;
                if arr.is_empty() {
                    info.entry(k.to_string()).or_insert_with(|| {
                        order.push(k.to_string());
                        JsonColInfo { sample: None, has_null: false }
                    });
                }
                for v in arr {
                    see(k, v, &mut order, &mut info);
                }
            }
        }
        _ => {
            return Err(MorlocError::Other(
                "Top-level JSON for an Arrow table must be array (row-oriented) or object (column-oriented)"
                    .into(),
            ))
        }
    }
    Ok((order, info))
}

fn sample_to_serial_type(sample: Option<&serde_json::Value>) -> SerialType {
    use serde_json::Value;
    match sample {
        Some(Value::Bool(_)) => SerialType::Bool,
        Some(Value::Number(n)) if n.is_i64() || n.is_u64() => SerialType::Sint64,
        Some(Value::Number(_)) => SerialType::Float64,
        Some(Value::String(_)) => SerialType::String,
        Some(_) | None => SerialType::String,
    }
}

/// Wrap a primitive 'Schema' in 'SerialType::Optional' if @nullable@.
pub fn maybe_optional(inner: Schema, nullable: bool) -> Schema {
    if !nullable {
        return inner;
    }
    Schema {
        serial_type: SerialType::Optional,
        size: 1,
        width: std::mem::size_of::<RelPtr>(),
        offsets: Vec::new(),
        hint: None,
        parameters: vec![inner],
        keys: Vec::new(),
        name: None,
        storage: None,
    }
}

/// Merge the declared morloc Table schema with the columns discovered in
/// a JSON value. Declared columns are authoritative for their types and
/// come first; undeclared columns flow through with inferred types, wrapped
/// in Optional iff the JSON held a null for them.
fn merge_table_schema_with_json(rs: &Schema, value: &serde_json::Value) -> Result<Schema, MorlocError> {
    let (discovered_order, info) = discover_json_columns(value)?;

    // A list of no rows names no columns: it is an empty table.
    let no_rows = value.as_array().is_some_and(|rows| rows.is_empty());
    for k in &rs.keys {
        if !no_rows && !info.contains_key(k) {
            return Err(MorlocError::Other(format!("Declared column '{}' missing from JSON input", k)));
        }
    }

    let declared: std::collections::HashSet<&str> = rs.keys.iter().map(|s| s.as_str()).collect();
    let mut keys: Vec<String> = Vec::with_capacity(rs.keys.len() + discovered_order.len());
    let mut params: Vec<Schema> = Vec::with_capacity(rs.keys.len() + discovered_order.len());
    for (i, k) in rs.keys.iter().enumerate() {
        keys.push(k.clone());
        params.push(rs.parameters[i].clone());
    }
    for k in discovered_order.iter() {
        if declared.contains(k.as_str()) {
            continue;
        }
        let col_info = info.get(k).expect("discovered key must be in info");
        let inner = Schema::primitive(sample_to_serial_type(col_info.sample));
        keys.push(k.clone());
        params.push(maybe_optional(inner, col_info.has_null));
    }

    Ok(Schema {
        serial_type: SerialType::Table,
        size: keys.len(),
        width: std::mem::size_of::<shm::Array>(),
        offsets: Vec::new(),
        hint: None,
        parameters: params,
        keys,
        name: None,
        storage: None,
    })
}

/// Parse JSON text into a fresh table block according to the given Table
/// schema. Accepts both row-oriented and column-oriented forms. Returns a
/// RelPtr to the new block or RELNULL on error.
///
/// # Safety
/// `json` must be a valid null-terminated UTF-8 string and `schema` a
/// valid CSchema pointer.
pub(crate) unsafe fn read_json_to_arrow_shm(
    json: *const c_char,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    clear_errmsg(errmsg);
    read_json_to_arrow_shm_impl(json, schema, errmsg)
}

unsafe fn read_json_to_arrow_shm_impl(
    json: *const c_char,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    if json.is_null() || schema.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("NULL json or schema".into()));
        return shm::RELNULL;
    }
    let rs = CSchema::to_rust(schema);
    if !is_arrow_table_schema(&rs) {
        set_errmsg(errmsg, &MorlocError::Other("JSON-to-table requires a Table schema".into()));
        return shm::RELNULL;
    }
    read_json_bytes_to_arrow_shm(CStr::from_ptr(json).to_bytes(), schema, errmsg)
}

/// As `read_json_to_arrow_shm` for JSON that is not already a C string --
/// a file read into memory, say.
///
/// # Safety
/// `schema` must be a valid CSchema pointer.
pub unsafe fn read_json_bytes_to_arrow_shm(
    json: &[u8],
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    let rs = CSchema::to_rust(schema);
    if !is_arrow_table_schema(&rs) {
        set_errmsg(errmsg, &MorlocError::Other("JSON-to-table requires a Table schema".into()));
        return shm::RELNULL;
    }
    let value: serde_json::Value = match serde_json::from_slice(json) {
        Ok(v) => v,
        Err(e) => {
            set_errmsg(errmsg, &MorlocError::Other(format!("JSON parse error: {}", e)));
            return shm::RELNULL;
        }
    };
    match json_value_to_batch(&value, &rs).and_then(|b| arrow_shm::write_batch(&b, Some(&rs))) {
        Ok(r) => r,
        Err(e) => {
            set_errmsg(errmsg, &e);
            shm::RELNULL
        }
    }
}

/// Build a record batch from parsed JSON under a Table schema, merging
/// declared and discovered columns as described in
/// `merge_table_schema_with_json`.
pub fn json_value_to_batch(value: &serde_json::Value, rs: &Schema) -> Result<RecordBatch, MorlocError> {
    use serde_json::Value;

    let merged = merge_table_schema_with_json(rs, value)?;
    let n_cols = merged.size;

    let mut columns: Vec<Vec<&Value>> = (0..n_cols).map(|_| Vec::new()).collect();
    match value {
        Value::Array(rows) => {
            for (row_idx, row) in rows.iter().enumerate() {
                let obj = row
                    .as_object()
                    .ok_or_else(|| MorlocError::Other(format!("Row {} is not a JSON object", row_idx)))?;
                for (col_idx, key) in merged.keys.iter().enumerate() {
                    let v = obj.get(key).ok_or_else(|| {
                        MorlocError::Other(format!("Row {} missing column '{}'", row_idx, key))
                    })?;
                    columns[col_idx].push(v);
                }
            }
        }
        Value::Object(obj) => {
            let mut row_count: Option<usize> = None;
            for (col_idx, key) in merged.keys.iter().enumerate() {
                match obj.get(key) {
                    Some(Value::Array(arr)) => {
                        match row_count {
                            None => row_count = Some(arr.len()),
                            Some(n) if n == arr.len() => {}
                            Some(n) => {
                                return Err(MorlocError::Other(format!(
                                    "Column '{}' has {} rows, expected {}",
                                    key,
                                    arr.len(),
                                    n
                                )))
                            }
                        }
                        columns[col_idx] = arr.iter().collect();
                    }
                    _ => return Err(MorlocError::Other(format!("Column '{}' must be a JSON array", key))),
                }
            }
        }
        _ => unreachable!("discover_json_columns rejects other shapes"),
    }

    let mut fields: Vec<Field> = Vec::with_capacity(n_cols);
    let mut arrays: Vec<ArrayRef> = Vec::with_capacity(n_cols);
    for (i, p) in merged.parameters.iter().enumerate() {
        let (inner, nullable) = if p.serial_type == SerialType::Optional {
            (p.parameters.first().map(|c| c.serial_type).unwrap_or(SerialType::Nil), true)
        } else {
            (p.serial_type, false)
        };
        let name = &merged.keys[i];
        let arr = json_column(inner, nullable, &columns[i], name)?;
        fields.push(Field::new(name, arr.data_type().clone(), nullable));
        arrays.push(arr);
    }
    RecordBatch::try_new(Arc::new(ArrowSchema::new(fields)), arrays)
        .map_err(|e| MorlocError::Other(format!("building table from JSON: {}", e)))
}

/// Build one typed Arrow array from JSON cells. A JSON null is a null cell
/// and is accepted only in a nullable column. A number is stored only when
/// the declared width holds it exactly; one that does not fit is an error
/// naming the column and row, never a truncated value.
fn json_column(
    st: SerialType,
    nullable: bool,
    values: &[&serde_json::Value],
    name: &str,
) -> Result<ArrayRef, MorlocError> {
    use arrow_array::*;

    fn bad(name: &str, row: usize, expected: &str) -> MorlocError {
        MorlocError::Other(format!("Expected {} in column '{}' row {}", expected, name, row))
    }
    fn overflow(name: &str, row: usize, v: &serde_json::Value, st: SerialType) -> MorlocError {
        MorlocError::Other(format!("Value {} in column '{}' row {} does not fit the declared {:?}", v, name, row, st))
    }
    /// Every cell as an exact integer, then narrowed by `TryFrom`.
    fn ints<T>(values: &[&serde_json::Value], nullable: bool, name: &str, st: SerialType) -> Result<Vec<Option<T>>, MorlocError>
    where
        T: TryFrom<i64> + TryFrom<u64>,
    {
        values
            .iter()
            .enumerate()
            .map(|(i, v)| {
                if v.is_null() {
                    return if nullable { Ok(None) } else { Err(bad(name, i, "integer")) };
                }
                let fitted = if let Some(x) = v.as_i64() {
                    T::try_from(x).ok()
                } else if let Some(x) = v.as_u64() {
                    T::try_from(x).ok()
                } else {
                    return Err(bad(name, i, "integer"));
                };
                fitted.map(Some).ok_or_else(|| overflow(name, i, v, st))
            })
            .collect()
    }
    fn nonfinite(v: &serde_json::Value) -> Option<f64> {
        v.as_str().and_then(parse_nonfinite)
    }
    fn floats(values: &[&serde_json::Value], nullable: bool, name: &str) -> Result<Vec<Option<f64>>, MorlocError> {
        values
            .iter()
            .enumerate()
            .map(|(i, v)| {
                if v.is_null() {
                    return if nullable { Ok(None) } else { Err(bad(name, i, "number")) };
                }
                v.as_f64().or_else(|| nonfinite(v)).map(Some).ok_or_else(|| bad(name, i, "number"))
            })
            .collect()
    }
    /// Each number read as the nearest single-precision value, rounded once
    /// from its text; a finite number beyond f32's range is an error.
    fn float32s(values: &[&serde_json::Value], nullable: bool, name: &str) -> Result<Vec<Option<f32>>, MorlocError> {
        values
            .iter()
            .enumerate()
            .map(|(i, v)| {
                if v.is_null() {
                    return if nullable { Ok(None) } else { Err(bad(name, i, "number")) };
                }
                if let Some(f) = nonfinite(v) {
                    #[allow(clippy::cast_possible_truncation)]
                    return Ok(Some(f as f32));
                }
                let n = v.as_number().ok_or_else(|| bad(name, i, "number"))?;
                let f = n.as_str().parse::<f32>().map_err(|_| bad(name, i, "number"))?;
                if f.is_finite() {
                    Ok(Some(f))
                } else {
                    Err(overflow(name, i, v, SerialType::Float32))
                }
            })
            .collect()
    }

    let arr: ArrayRef = match st {
        SerialType::Bool => {
            let v: Vec<Option<bool>> = values
                .iter()
                .enumerate()
                .map(|(i, v)| {
                    if v.is_null() {
                        return if nullable { Ok(None) } else { Err(bad(name, i, "bool")) };
                    }
                    v.as_bool().map(Some).ok_or_else(|| bad(name, i, "bool"))
                })
                .collect::<Result<_, _>>()?;
            Arc::new(BooleanArray::from(v))
        }
        SerialType::Sint8 => Arc::new(Int8Array::from(ints::<i8>(values, nullable, name, st)?)),
        SerialType::Sint16 => Arc::new(Int16Array::from(ints::<i16>(values, nullable, name, st)?)),
        SerialType::Sint32 => Arc::new(Int32Array::from(ints::<i32>(values, nullable, name, st)?)),
        SerialType::Sint64 | SerialType::Int => Arc::new(Int64Array::from(ints::<i64>(values, nullable, name, st)?)),
        SerialType::Uint8 => Arc::new(UInt8Array::from(ints::<u8>(values, nullable, name, st)?)),
        SerialType::Uint16 => Arc::new(UInt16Array::from(ints::<u16>(values, nullable, name, st)?)),
        SerialType::Uint32 => Arc::new(UInt32Array::from(ints::<u32>(values, nullable, name, st)?)),
        SerialType::Uint64 => Arc::new(UInt64Array::from(ints::<u64>(values, nullable, name, st)?)),
        SerialType::Float32 => Arc::new(Float32Array::from(float32s(values, nullable, name)?)),
        SerialType::Float64 => Arc::new(Float64Array::from(floats(values, nullable, name)?)),
        SerialType::String => {
            let v: Vec<Option<&str>> = values
                .iter()
                .enumerate()
                .map(|(i, v)| {
                    if v.is_null() {
                        return if nullable { Ok(None) } else { Err(bad(name, i, "string")) };
                    }
                    v.as_str().map(Some).ok_or_else(|| bad(name, i, "string"))
                })
                .collect::<Result<_, _>>()?;
            Arc::new(StringArray::from(v))
        }
        other @ (SerialType::Nil | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet) => {
            return Err(MorlocError::Other(format!(
                "Unsupported column type {:?} for '{}' when building a table from JSON",
                other, name
            )))
        }
    };
    Ok(arr)
}

#[cfg(test)]
mod tests {
    use super::*;

    /// WIRE-12: a binary cell is written as padded standard base64.
    #[test]
    fn binary_cells_print_as_base64() {
        use arrow_array::{BinaryArray, FixedSizeBinaryArray, LargeBinaryArray};
        let vals: [&[u8]; 3] = [b"hi", b"", &[251, 255]];
        let want = ["\"aGk=\"", "\"\"", "\"+/8=\""];
        let small = BinaryArray::from(vals.to_vec());
        let large = LargeBinaryArray::from(vals.to_vec());
        for (i, w) in want.iter().enumerate() {
            for col in [&small as &dyn Array, &large as &dyn Array] {
                let mut out = String::new();
                json_cell(col, i, &mut out);
                assert_eq!(out, *w, "{:?} cell {}", col.data_type(), i);
            }
        }
        let view = arrow_array::BinaryViewArray::from(vals.to_vec());
        for (i, w) in want.iter().enumerate() {
            let mut out = String::new();
            json_cell(&view, i, &mut out);
            assert_eq!(out, *w, "view cell {}", i);
        }
        let fixed = FixedSizeBinaryArray::try_from_iter([b"hi", &[251, 255]].into_iter()).unwrap();
        for (i, w) in ["\"aGk=\"", "\"+/8=\""].iter().enumerate() {
            let mut out = String::new();
            json_cell(&fixed, i, &mut out);
            assert_eq!(out, *w, "fixed cell {}", i);
        }
    }

    fn table(cols: &[(&str, SerialType)]) -> Schema {
        Schema::table(
            cols.iter().map(|(_, t)| Schema::primitive(*t)).collect(),
            cols.iter().map(|(k, _)| k.to_string()).collect(),
        )
    }

    fn column(st: SerialType, json: &str) -> Result<ArrayRef, MorlocError> {
        let v: serde_json::Value = serde_json::from_str(json).unwrap();
        let rs = table(&[("c", st)]);
        json_value_to_batch(&v, &rs).map(|b| b.column(0).clone())
    }

    #[test]
    fn table_json_reads_back_its_non_finite_floats() {
        use arrow_array::cast::AsArray;
        use arrow_array::types::{Float32Type, Float64Type};
        let a = column(SerialType::Float64, r#"[{"c":"nan"},{"c":"inf"},{"c":"-inf"},{"c":0.5}]"#).unwrap();
        let a = a.as_primitive::<Float64Type>();
        assert!(a.value(0).is_nan());
        assert_eq!((a.value(1), a.value(2), a.value(3)), (f64::INFINITY, f64::NEG_INFINITY, 0.5));
        let b = column(SerialType::Float32, r#"[{"c":"-inf"}]"#).unwrap();
        assert_eq!(b.as_primitive::<Float32Type>().value(0), f32::NEG_INFINITY);
        assert!(column(SerialType::Float64, r#"[{"c":"NaN"}]"#).is_err());
    }

    #[test]
    fn json_numbers_that_do_not_fit_the_declared_width_are_refused() {
        use arrow_array::*;
        let refused = [
            (SerialType::Uint8, "[{\"c\": 300}]"),
            (SerialType::Uint8, "[{\"c\": -1}]"),
            (SerialType::Sint8, "[{\"c\": 200}]"),
            (SerialType::Sint16, "[{\"c\": 70000}]"),
            (SerialType::Sint32, "[{\"c\": 2147483648}]"),
            (SerialType::Uint32, "[{\"c\": -7}]"),
            (SerialType::Sint64, "[{\"c\": 18446744073709551615}]"),
            (SerialType::Float32, "[{\"c\": 1e300}]"),
        ];
        for (st, json) in refused {
            let e = column(st, json).err().unwrap_or_else(|| panic!("{:?} accepted {}", st, json));
            let msg = format!("{}", e);
            assert!(msg.contains("column 'c' row 0"), "{}", msg);
        }
        // The edges of each width are kept exactly.
        let ok = column(SerialType::Uint8, "[{\"c\": 255}, {\"c\": 0}]").unwrap();
        assert_eq!(ok.as_any().downcast_ref::<UInt8Array>().unwrap().values(), &[255, 0]);
        let ok = column(SerialType::Sint8, "[{\"c\": -128}, {\"c\": 127}]").unwrap();
        assert_eq!(ok.as_any().downcast_ref::<Int8Array>().unwrap().values(), &[-128, 127]);
        let ok = column(SerialType::Uint64, "[{\"c\": 18446744073709551615}]").unwrap();
        assert_eq!(ok.as_any().downcast_ref::<UInt64Array>().unwrap().values(), &[u64::MAX]);
        let ok = column(SerialType::Sint64, "[{\"c\": -9223372036854775808}]").unwrap();
        assert_eq!(ok.as_any().downcast_ref::<Int64Array>().unwrap().values(), &[i64::MIN]);
        let ok = column(SerialType::Float32, "[{\"c\": 0.1}]").unwrap();
        assert_eq!(ok.as_any().downcast_ref::<Float32Array>().unwrap().values(), &[0.1f32]);
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn arrow_to_shm(array: *mut FFI_ArrowArray, schema: *const FFI_ArrowSchema, errmsg: *mut *mut c_char) -> RelPtr {
        super::arrow_to_shm(array, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn arrow_to_shm_typed(array: *mut FFI_ArrowArray, schema: *const FFI_ArrowSchema, declared: *const CSchema, errmsg: *mut *mut c_char) -> RelPtr {
        super::arrow_to_shm_typed(array, schema, declared, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn arrow_stream_to_shm_typed(stream: *mut arrow_array::ffi_stream::FFI_ArrowArrayStream, declared: *const CSchema, errmsg: *mut *mut c_char) -> RelPtr {
        super::arrow_stream_to_shm_typed(stream, declared, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn arrow_from_shm(header: *const ArrowShmHeader, out_schema: *mut FFI_ArrowSchema, out_array: *mut FFI_ArrowArray, errmsg: *mut *mut c_char) -> i32 {
        super::arrow_from_shm(header, out_schema, out_array, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn arrow_validate(header: *const ArrowShmHeader, schema: *const CSchema, errmsg: *mut *mut c_char) -> i32 {
        super::arrow_validate(header, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn arrow_from_shm_owned(header: *const ArrowShmHeader, acquire: i32, out_schema: *mut FFI_ArrowSchema, out_array: *mut FFI_ArrowArray, errmsg: *mut *mut c_char) -> i32 {
        super::arrow_from_shm_owned(header, acquire, out_schema, out_array, errmsg)
    }

    #[no_mangle]
    pub extern "C" fn arrow_live_view_bytes() -> usize {
        super::arrow_live_view_bytes()
    }

    #[no_mangle]
    pub unsafe extern "C" fn print_arrow_as_json(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
        super::print_arrow_as_json(data, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn arrow_to_json_string(data: *const c_void, errmsg: *mut *mut c_char) -> *mut c_char {
        super::arrow_to_json_string(data, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn print_arrow_as_jsonl(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
        super::print_arrow_as_jsonl(data, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn print_arrow_as_table(data: *const c_void, errmsg: *mut *mut c_char) -> i32 {
        super::print_arrow_as_table(data, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn read_json_to_arrow_shm(json: *const c_char, schema: *const CSchema, errmsg: *mut *mut c_char) -> RelPtr {
        super::read_json_to_arrow_shm(json, schema, errmsg)
    }
}
