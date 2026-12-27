//! Arrow IPC / Parquet / CSV readers and writers over the table block
//! layout. Readers decode a file into arrow-rs record batches, then hand
//! them to `arrow_shm::write_batch`, which aligns them with the declared
//! morloc column schema and lays them out; writers do the reverse through
//! `arrow_shm::shm_to_batch`.

use std::ffi::c_char;
use std::io::Cursor;
use std::ptr;
use std::sync::Arc;

use arrow_array::RecordBatch;
use arrow_schema::{DataType, Field, Schema as ArrowSchema, SchemaRef};

use crate::arrow_ffi::is_arrow_table_schema;
use crate::arrow_shm::{self, ArrowShmHeader};
use crate::cschema::CSchema;
use crate::error::{clear_errmsg, set_errmsg, MorlocError};
use crate::schema::{Schema, SerialType};
use crate::shm::{self, RelPtr};
use crate::delimited::{self, CellType, ColType, Expect, Value};

/// True iff `data` starts with the Arrow IPC file magic. The file format
/// places "ARROW1\0\0" at offset 0; the streaming format does not, so this
/// is a reliable way to distinguish the two.
pub fn is_arrow_file_magic(data: &[u8]) -> bool {
    data.len() >= 8 && &data[..6] == b"ARROW1"
}

/// True iff `data` is a Parquet file: 4-byte magic `PAR1` at both head and
/// tail. The dual-magic check rejects truncated files cheaply.
pub fn is_parquet_magic(data: &[u8]) -> bool {
    data.len() >= 8 && &data[..4] == b"PAR1" && &data[data.len() - 4..] == b"PAR1"
}

/// Concatenate a file's batches into one table and lay it out under the
/// declared schema. A file with a schema but no batches is a zero-row
/// table of that schema.
unsafe fn batches_to_shm(
    batches: Vec<RecordBatch>,
    file_schema: SchemaRef,
    rs: &Schema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    let names: Vec<String> = file_schema.fields().iter().map(|f| f.name().clone()).collect();
    if let Err(e) = delimited::check_names(&names) {
        set_errmsg(errmsg, &MorlocError::Other(e.replacen("line 1: ", "", 1)));
        return shm::RELNULL;
    }
    let batch = if batches.is_empty() {
        RecordBatch::new_empty(file_schema)
    } else if batches.len() == 1 {
        batches.into_iter().next().unwrap()
    } else {
        match arrow_select::concat::concat_batches(&file_schema, &batches) {
            Ok(b) => b,
            Err(e) => {
                set_errmsg(errmsg, &MorlocError::Other(format!("Failed to concatenate batches: {}", e)));
                return shm::RELNULL;
            }
        }
    };
    match arrow_shm::write_batch(&batch, Some(rs)) {
        Ok(r) => r,
        Err(e) => {
            set_errmsg(errmsg, &e);
            shm::RELNULL
        }
    }
}

/// Put `path` in front of the error a reader left in `errmsg`.
unsafe fn prefix_errmsg(errmsg: *mut *mut c_char, path: &str) {
    if errmsg.is_null() || (*errmsg).is_null() {
        return;
    }
    let e = morloc_runtime_types::error::take_reason(*errmsg);
    *errmsg = ptr::null_mut();
    set_errmsg(errmsg, &MorlocError::Other(format!("'{}': {}", path, e)));
}

/// Copy a byte vector into a libc-allocated buffer the caller frees.
unsafe fn hand_out(buf: Vec<u8>, out_buf: *mut *mut u8, out_len: *mut usize, errmsg: *mut *mut c_char) -> i32 {
    let len = buf.len();
    let mem = libc::malloc(len.max(1)) as *mut u8;
    if mem.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("malloc failed".into()));
        return 1;
    }
    ptr::copy_nonoverlapping(buf.as_ptr(), mem, len);
    *out_buf = mem;
    *out_len = len;
    0
}

/// Serialize a table block to Arrow IPC file bytes. On success `*out_buf`
/// is a libc-allocated buffer of `*out_len` bytes the caller must
/// `libc::free`; on error returns nonzero with `errmsg` set.
///
/// # Safety
/// `header` must be a live table block.
pub(crate) unsafe fn write_arrow_ipc_to_buffer(
    header: *const ArrowShmHeader,
    out_buf: *mut *mut u8,
    out_len: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    write_arrow_ipc_to_buffer_impl(header, out_buf, out_len, errmsg)
}

unsafe fn write_arrow_ipc_to_buffer_impl(
    header: *const ArrowShmHeader,
    out_buf: *mut *mut u8,
    out_len: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    use arrow_ipc::writer::FileWriter;
    *out_buf = ptr::null_mut();
    *out_len = 0;
    let batch = match arrow_shm::shm_to_batch(header) {
        Ok(b) => b,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return 1;
        }
    };
    let mut buf: Vec<u8> = Vec::new();
    {
        let mut writer = match FileWriter::try_new(&mut buf, &batch.schema()) {
            Ok(w) => w,
            Err(e) => {
                set_errmsg(errmsg, &MorlocError::Other(format!("FileWriter::try_new: {}", e)));
                return 1;
            }
        };
        if let Err(e) = writer.write(&batch) {
            set_errmsg(errmsg, &MorlocError::Other(format!("Arrow IPC write: {}", e)));
            return 1;
        }
        if let Err(e) = writer.finish() {
            set_errmsg(errmsg, &MorlocError::Other(format!("Arrow IPC finish: {}", e)));
            return 1;
        }
    }
    hand_out(buf, out_buf, out_len, errmsg)
}

/// Serialize a table block to Parquet bytes. See
/// `write_arrow_ipc_to_buffer` for the buffer ownership convention.
///
/// # Safety
/// `header` must be a live table block.
pub(crate) unsafe fn write_parquet_to_buffer(
    header: *const ArrowShmHeader,
    out_buf: *mut *mut u8,
    out_len: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    write_parquet_to_buffer_impl(header, out_buf, out_len, errmsg)
}

unsafe fn write_parquet_to_buffer_impl(
    header: *const ArrowShmHeader,
    out_buf: *mut *mut u8,
    out_len: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    use parquet::arrow::ArrowWriter;
    *out_buf = ptr::null_mut();
    *out_len = 0;
    let batch = match arrow_shm::shm_to_batch(header) {
        Ok(b) => b,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return 1;
        }
    };
    let mut buf: Vec<u8> = Vec::new();
    {
        let mut writer = match ArrowWriter::try_new(&mut buf, batch.schema(), None) {
            Ok(w) => w,
            Err(e) => {
                set_errmsg(errmsg, &MorlocError::Other(format!("ArrowWriter::try_new: {}", e)));
                return 1;
            }
        };
        if let Err(e) = writer.write(&batch) {
            set_errmsg(errmsg, &MorlocError::Other(format!("Parquet write: {}", e)));
            return 1;
        }
        if let Err(e) = writer.close() {
            set_errmsg(errmsg, &MorlocError::Other(format!("Parquet close: {}", e)));
            return 1;
        }
    }
    hand_out(buf, out_buf, out_len, errmsg)
}

/// Serialize a table block to delimited text with a header line. See
/// `write_arrow_ipc_to_buffer` for the buffer ownership convention.
///
/// # Safety
/// `header` must be a live table block.
pub(crate) unsafe fn write_csv_to_buffer(
    header: *const ArrowShmHeader,
    delimiter: u8,
    out_buf: *mut *mut u8,
    out_len: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    write_csv_to_buffer_impl(header, delimiter, out_buf, out_len, errmsg)
}

unsafe fn write_csv_to_buffer_impl(
    header: *const ArrowShmHeader,
    delimiter: u8,
    out_buf: *mut *mut u8,
    out_len: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    *out_buf = ptr::null_mut();
    *out_len = 0;
    let batch = match arrow_shm::shm_to_batch(header) {
        Ok(b) => b,
        Err(e) => {
            set_errmsg(errmsg, &e);
            return 1;
        }
    };
    match batch_to_delimited(&batch, delimiter) {
        Ok(buf) => hand_out(buf, out_buf, out_len, errmsg),
        Err(e) => {
            set_errmsg(errmsg, &e);
            1
        }
    }
}

/// A table as headed delimited text, in the cell spellings the reader
/// accepts (CLI-17).
fn batch_to_delimited(batch: &RecordBatch, delim: u8) -> Result<Vec<u8>, MorlocError> {
    use arrow_array::cast::AsArray;
    use arrow_array::types::*;
    use arrow_array::Array;
    use arrow_cast::display::{ArrayFormatter, FormatOptions};
    let mut out: Vec<u8> = Vec::new();
    for (i, f) in batch.schema().fields().iter().enumerate() {
        if i > 0 {
            out.push(delim);
        }
        delimited::push_text_cell(&mut out, f.name().as_bytes(), delim);
    }
    out.push(b'\n');
    let options = FormatOptions::default();
    let mut formatters = Vec::with_capacity(batch.num_columns());
    for col in batch.columns() {
        formatters.push(
            ArrayFormatter::try_new(col.as_ref(), &options)
                .map_err(|e| MorlocError::Other(format!("CSV write: {}", e)))?,
        );
    }
    for r in 0..batch.num_rows() {
        for (j, col) in batch.columns().iter().enumerate() {
            if j > 0 {
                out.push(delim);
            }
            if col.data_type() == &DataType::Null || col.is_null(r) {
                continue;
            }
            match col.data_type() {
                DataType::Utf8 => delimited::push_text_cell(&mut out, col.as_string::<i32>().value(r).as_bytes(), delim),
                DataType::LargeUtf8 => delimited::push_text_cell(&mut out, col.as_string::<i64>().value(r).as_bytes(), delim),
                DataType::Utf8View => delimited::push_text_cell(&mut out, col.as_string_view().value(r).as_bytes(), delim),
                DataType::Boolean => out.extend_from_slice(if col.as_boolean().value(r) { b"true" } else { b"false" }),
                DataType::Float32 => delimited::push_float_cell(&mut out, f64::from(col.as_primitive::<Float32Type>().value(r)), true),
                DataType::Float64 => delimited::push_float_cell(&mut out, col.as_primitive::<Float64Type>().value(r), false),
                _ => {
                    let text = formatters[j].value(r).to_string();
                    delimited::push_text_cell(&mut out, text.as_bytes(), delim);
                }
            }
        }
        out.push(b'\n');
    }
    Ok(out)
}

/// Write a list of records as a headed delimited table (CLI-17). The
/// buffer convention is `write_arrow_ipc_to_buffer`'s.
///
/// # Safety
/// `data` must be a live value laid out as `schema`, a list of records.
pub(crate) unsafe fn write_rows_csv_to_buffer(
    data: *const std::ffi::c_void,
    schema: *const CSchema,
    delimiter: u8,
    out_buf: *mut *mut u8,
    out_len: *mut usize,
    errmsg: *mut *mut c_char,
) -> i32 {
    clear_errmsg(errmsg);
    *out_buf = ptr::null_mut();
    *out_len = 0;
    if data.is_null() || schema.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("NULL data or schema".into()));
        return 1;
    }
    let rs = CSchema::to_rust(schema);
    let row = match rs.parameters.first() {
        Some(row) if rs.serial_type == SerialType::Array && row.serial_type == SerialType::Map => row,
        _ => {
            set_errmsg(errmsg, &MorlocError::Other(
                "--format=csv|tsv requires a Table or a list of records whose fields are table cells".into(),
            ));
            return 1;
        }
    };
    let written = crate::json::voidstar_to_json_string(data as shm::AbsPtr, &rs)
        .and_then(|json| delimited::rows_from_json(&json, row, delimiter).map_err(MorlocError::Other));
    match written {
        Ok(buf) => hand_out(buf, out_buf, out_len, errmsg),
        Err(e) => {
            set_errmsg(errmsg, &e);
            1
        }
    }
}

/// Read an Arrow IPC file (ARROW1 magic) or stream into a table block
/// under the declared schema.
///
/// # Safety
/// `data` must point to `data_len` valid bytes; `schema` must be a valid
/// CSchema pointer.
pub(crate) unsafe fn read_arrow_ipc_to_shm(
    data: *const u8,
    data_len: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    clear_errmsg(errmsg);
    read_arrow_ipc_to_shm_impl(data, data_len, schema, errmsg)
}

unsafe fn read_arrow_ipc_to_shm_impl(
    data: *const u8,
    data_len: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    if data.is_null() || schema.is_null() || data_len == 0 {
        set_errmsg(errmsg, &MorlocError::Other("NULL data or schema".into()));
        return shm::RELNULL;
    }
    let bytes = std::slice::from_raw_parts(data, data_len);
    let rs = CSchema::to_rust(schema);
    if !is_arrow_table_schema(&rs) {
        set_errmsg(errmsg, &MorlocError::Other("Arrow IPC reader requires a Table schema".into()));
        return shm::RELNULL;
    }

    // PANIC-2: the decoder trusts the buffers it was handed until checked here.
    let decoded = crate::error::decode("decoding Arrow IPC", || {
        let (schema, batches) = if is_arrow_file_magic(bytes) { read_ipc_file(bytes) } else { read_ipc_stream(bytes) }?;
        validate_schema(&schema)?;
        validate_batches(&batches, true)?;
        Ok((schema, batches))
    })
    .and_then(|r| r);
    match decoded {
        Ok((file_schema, batches)) => batches_to_shm(batches, file_schema, &rs, errmsg),
        Err(e) => {
            set_errmsg(errmsg, &e);
            shm::RELNULL
        }
    }
}

/// Check a decoded schema converts as the block writer will convert it (a
/// field name with an interior NUL does not).
pub(crate) fn validate_schema(schema: &ArrowSchema) -> Result<(), MorlocError> {
    arrow_schema::ffi::FFI_ArrowSchema::try_from(schema)
        .map(drop)
        .map_err(|e| MorlocError::Other(format!("malformed table schema: {e}")))
}

/// Check decoded batches' buffers against their arrays: their sizes and
/// offsets, and with `full` their contents (offsets in order, UTF-8 text,
/// dictionary keys in range).
pub(crate) fn validate_batches(batches: &[RecordBatch], full: bool) -> Result<(), MorlocError> {
    for b in batches {
        for c in b.columns() {
            let data = c.to_data();
            let checked = if full { data.validate_full() } else { data.validate() };
            checked.map_err(|e| MorlocError::Other(format!("malformed table data: {e}")))?;
        }
    }
    Ok(())
}

/// The table format a file holds, decided by its bytes alone: Arrow IPC
/// and Parquet by their magic numbers, JSON by a leading `[` or `{`, and
/// anything else is delimited text, whose delimiter its header decides
/// (CLI-15).
pub enum TableFormat {
    ArrowIpc,
    Parquet,
    Delimited,
    Json,
}

/// True iff `data` starts like an Arrow IPC stream: a continuation
/// marker, which is not valid UTF-8 and so cannot begin delimited text.
pub fn is_arrow_stream_start(data: &[u8]) -> bool {
    data.len() >= 4 && data[..4] == [0xFF, 0xFF, 0xFF, 0xFF]
}

/// Recognise a table file from its leading bytes and its last four.
pub fn sniff_table_format(head: &[u8], tail4: &[u8]) -> TableFormat {
    if is_arrow_file_magic(head) || is_arrow_stream_start(head) {
        return TableFormat::ArrowIpc;
    }
    if head.len() >= 4 && &head[..4] == b"PAR1" && tail4 == b"PAR1" {
        return TableFormat::Parquet;
    }
    if delimited::looks_like_json(head) {
        TableFormat::Json
    } else {
        TableFormat::Delimited
    }
}

/// Read a table file into a fresh block under the declared schema,
/// recognising its format from its own bytes where it has a say. This is
/// the pool-side entry: the nexus hands over a path rather than a decoded
/// table, so the bytes are read once, in the process that will hold them.
///
/// # Safety
/// `path` must be a valid null-terminated string and `schema` a valid
/// CSchema pointer.
pub(crate) unsafe fn read_table_file_to_shm(
    path: *const c_char,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    clear_errmsg(errmsg);
    read_table_file_to_shm_impl(path, schema, errmsg)
}

unsafe fn read_table_file_to_shm_impl(
    path: *const c_char,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    use std::io::Read;
    if path.is_null() || schema.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("NULL path or schema".into()));
        return shm::RELNULL;
    }
    let path_str = match std::ffi::CStr::from_ptr(path).to_str() {
        Ok(p) => p,
        Err(_) => {
            set_errmsg(errmsg, &MorlocError::Other("table path is not valid UTF-8".into()));
            return shm::RELNULL;
        }
    };
    let bad = |e: std::io::Error| MorlocError::Other(format!("reading table file '{}': {}", path_str, e));
    let mut bytes = Vec::new();
    if let Err(e) = std::fs::File::open(path_str).and_then(|mut f| f.read_to_end(&mut bytes)) {
        set_errmsg(errmsg, &bad(e));
        return shm::RELNULL;
    }
    let head = &bytes[..bytes.len().min(1024)];
    let tail4 = if bytes.len() >= 4 { &bytes[bytes.len() - 4..] } else { &[][..] };
    match sniff_table_format(head, tail4) {
        TableFormat::ArrowIpc => read_arrow_ipc_to_shm(bytes.as_ptr(), bytes.len(), schema, errmsg),
        TableFormat::Parquet => read_parquet_bytes_to_shm(bytes::Bytes::from(bytes), schema, errmsg),
        TableFormat::Delimited => {
            let r = read_csv_to_shm(bytes.as_ptr(), bytes.len(), schema, errmsg);
            prefix_errmsg(errmsg, path_str);
            r
        }
        TableFormat::Json => crate::arrow_ffi::read_json_bytes_to_arrow_shm(&bytes, schema, errmsg),
    }
}

/// Decode an Arrow IPC payload into a fresh block and return its absolute
/// address, or NULL with `errmsg` set: the shape a packet reader wants.
///
/// # Safety
/// As `read_arrow_ipc_to_shm`.
pub unsafe fn ipc_payload_to_block(
    data: *const u8,
    data_len: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> *mut std::ffi::c_void {
    let rel = read_arrow_ipc_to_shm(data, data_len, schema, errmsg);
    if rel == shm::RELNULL {
        return ptr::null_mut();
    }
    match shm::rel2abs(rel) {
        Ok(abs) => abs as *mut std::ffi::c_void,
        Err(e) => {
            set_errmsg(errmsg, &e);
            ptr::null_mut()
        }
    }
}

/// Largest decompressed size a compressed IPC buffer may announce. The
/// decoder allocates the announced size before it reads a byte, and an
/// allocation that fails ends the process, so the announcement is checked
/// against this bound first. Four gibibytes is the reach of the 32-bit
/// offsets most columns use and is allocatable wherever such a table
/// could be decoded at all.
const MAX_DECOMPRESSED_BUFFER: i64 = 1 << 32;

/// Refuse a compressed record batch whose buffers announce more than
/// `MAX_DECOMPRESSED_BUFFER` bytes each, before the decoder trusts them.
fn check_compressed_sizes(batch: &arrow_ipc::RecordBatch<'_>, body: &[u8]) -> Result<(), MorlocError> {
    if batch.compression().is_none() {
        return Ok(());
    }
    for b in batch.buffers().iter().flatten() {
        let off = usize::try_from(b.offset()).map_err(|_| MorlocError::Other("negative IPC buffer offset".into()))?;
        let len = usize::try_from(b.length()).map_err(|_| MorlocError::Other("negative IPC buffer length".into()))?;
        off.checked_add(len)
            .filter(|&e| e <= body.len())
            .ok_or_else(|| MorlocError::Other("IPC buffer lies outside the message body".into()))?;
        if len >= 8 {
            let announced = i64::from_le_bytes(body[off..off + 8].try_into().unwrap());
            if announced > MAX_DECOMPRESSED_BUFFER {
                return Err(MorlocError::Other(format!(
                    "IPC buffer announces {} decompressed bytes, more than the {} this reader accepts",
                    announced, MAX_DECOMPRESSED_BUFFER
                )));
            }
        }
    }
    Ok(())
}

/// The flatbuffer inside an encapsulated message: the optional
/// continuation marker and the length prefix stripped.
fn message_flatbuffer(meta: &[u8]) -> &[u8] {
    if meta.len() >= 8 && meta[..4] == [0xFF, 0xFF, 0xFF, 0xFF] {
        &meta[8..]
    } else if meta.len() >= 4 {
        &meta[4..]
    } else {
        &[]
    }
}

/// Check the compressed sizes a message's batch announces for its body.
fn check_message(message: &arrow_ipc::Message<'_>, body: &[u8]) -> Result<(), MorlocError> {
    if let Some(rb) = message.header_as_record_batch() {
        check_compressed_sizes(&rb, body)?;
    }
    if let Some(rb) = message.header_as_dictionary_batch().and_then(|d| d.data()) {
        check_compressed_sizes(&rb, body)?;
    }
    Ok(())
}

/// Decode an Arrow IPC file. Every block is bounds-checked against the
/// bytes in hand before the decoder sees it: the footer's block table is
/// what a damaged file lies about, and the stock reader allocates each
/// block's announced size before reading it.
fn read_ipc_file(bytes: &[u8]) -> Result<(SchemaRef, Vec<RecordBatch>), MorlocError> {
    use arrow_buffer::Buffer;
    use arrow_ipc::reader::{read_footer_length, FileDecoder};
    let bad = |what: String| MorlocError::Other(format!("Failed to open Arrow IPC file: {}", what));
    if bytes.len() < 10 {
        return Err(bad("file is shorter than its trailer".into()));
    }
    let trailer_start = bytes.len() - 10;
    let footer_len = read_footer_length(bytes[trailer_start..].try_into().unwrap()).map_err(|e| bad(e.to_string()))?;
    let footer_start = trailer_start
        .checked_sub(footer_len)
        .ok_or_else(|| bad("footer length exceeds the file".into()))?;
    let footer = arrow_ipc::root_as_footer(&bytes[footer_start..trailer_start]).map_err(|e| bad(format!("{:?}", e)))?;
    let schema = Arc::new(arrow_ipc::convert::fb_to_schema(
        footer.schema().ok_or_else(|| bad("footer carries no schema".into()))?,
    ));
    let buffer = Buffer::from(bytes);
    // A block's bytes, bounds-checked and with its announced compressed
    // sizes checked, before the decoder sees them.
    let checked_block = |block: &arrow_ipc::Block| -> Result<Buffer, MorlocError> {
        let off = usize::try_from(block.offset()).map_err(|_| bad("negative block offset".into()))?;
        let meta = usize::try_from(block.metaDataLength()).map_err(|_| bad("negative block metadata length".into()))?;
        let body = usize::try_from(block.bodyLength()).map_err(|_| bad("negative block body length".into()))?;
        let len = meta.checked_add(body).ok_or_else(|| bad("block length overflows".into()))?;
        let end = off.checked_add(len).ok_or_else(|| bad("block end overflows".into()))?;
        if end > bytes.len() {
            return Err(bad("a block lies outside the file".into()));
        }
        let data = buffer.slice_with_length(off, len);
        let (meta_bytes, body_bytes) = data.split_at(meta);
        if let Ok(message) = arrow_ipc::root_as_message(message_flatbuffer(meta_bytes)) {
            check_message(&message, body_bytes)?;
        }
        Ok(data)
    };
    let mut decoder = FileDecoder::new(schema.clone(), footer.version());
    for block in footer.dictionaries().iter().flatten() {
        let data = checked_block(block)?;
        decoder.read_dictionary(block, &data).map_err(|e| bad(format!("dictionary: {}", e)))?;
    }
    let mut batches = Vec::new();
    for block in footer.recordBatches().iter().flatten() {
        let data = checked_block(block)?;
        if let Some(b) = decoder
            .read_record_batch(block, &data)
            .map_err(|e| MorlocError::Other(format!("Failed to read Arrow IPC batches: {}", e)))?
        {
            batches.push(b);
        }
    }
    Ok((schema, batches))
}

/// Decode an Arrow IPC stream. The stream decoder only ever copies bytes
/// it has, so the one thing to check ahead of it is what compressed
/// buffers announce.
fn read_ipc_stream(bytes: &[u8]) -> Result<(SchemaRef, Vec<RecordBatch>), MorlocError> {
    use arrow_buffer::Buffer;
    use arrow_ipc::reader::StreamDecoder;
    let bad = |what: String| MorlocError::Other(format!("Failed to read Arrow IPC stream: {}", what));
    let mut pos = 0usize;
    let u32_at = |at: usize| -> Option<u32> { bytes.get(at..at + 4).map(|b| u32::from_le_bytes(b.try_into().unwrap())) };
    loop {
        let mut meta_len = match u32_at(pos) { Some(n) => n, None => break };
        pos += 4;
        if meta_len == 0xFFFF_FFFF {
            meta_len = match u32_at(pos) { Some(n) => n, None => break };
            pos += 4;
        }
        if meta_len == 0 {
            break;
        }
        let meta_end = match pos.checked_add(meta_len as usize).filter(|&e| e <= bytes.len()) { Some(e) => e, None => break };
        let message = match arrow_ipc::root_as_message(&bytes[pos..meta_end]) { Ok(m) => m, Err(_) => break };
        let body_end = match usize::try_from(message.bodyLength()).ok().and_then(|n| meta_end.checked_add(n)).filter(|&e| e <= bytes.len()) {
            Some(e) => e,
            None => break,
        };
        check_message(&message, &bytes[meta_end..body_end])?;
        pos = body_end;
    }
    let mut decoder = StreamDecoder::new();
    let mut buffer = Buffer::from(bytes);
    let mut batches = Vec::new();
    while let Some(b) = decoder.decode(&mut buffer).map_err(|e| bad(e.to_string()))? {
        batches.push(b);
    }
    decoder.finish().map_err(|e| bad(e.to_string()))?;
    let schema = decoder.schema().ok_or_else(|| bad("stream carries no schema".into()))?;
    Ok((schema, batches))
}

/// The Arrow type a declared morloc column parses as. CSV cells are
/// parsed straight into the declared type, so this is also the parser's
/// instruction.
fn declared_field(key: &str, p: &Schema) -> Result<Field, MorlocError> {
    let (inner, nullable) = if p.serial_type == SerialType::Optional {
        (p.parameters.first().map(|c| c.serial_type).unwrap_or(SerialType::Nil), true)
    } else {
        (p.serial_type, false)
    };
    let dt = match inner {
        SerialType::Bool => DataType::Boolean,
        SerialType::Sint8 => DataType::Int8,
        SerialType::Sint16 => DataType::Int16,
        SerialType::Sint32 => DataType::Int32,
        SerialType::Sint64 | SerialType::Int => DataType::Int64,
        SerialType::Uint8 => DataType::UInt8,
        SerialType::Uint16 => DataType::UInt16,
        SerialType::Uint32 => DataType::UInt32,
        SerialType::Uint64 => DataType::UInt64,
        SerialType::Float32 => DataType::Float32,
        SerialType::Float64 => DataType::Float64,
        SerialType::String => DataType::Utf8,
        other @ (SerialType::Nil | SerialType::Array | SerialType::Tuple | SerialType::Map | SerialType::Optional | SerialType::Table | SerialType::Recur | SerialType::IFile | SerialType::OStream | SerialType::IStream | SerialType::Variant | SerialType::Enum | SerialType::Alphabet) => {
            return Err(MorlocError::Other(format!(
                "Unsupported column type for '{}': {:?}",
                key, other
            )))
        }
    };
    Ok(Field::new(key, dt, nullable))
}

/// The sniff window for CSV type inference. Never `None`, which would scan
/// the whole input.
fn csv_sniff_rows() -> Option<usize> {
    use morloc_runtime_types::env;
    Some(env::CSV_SNIFF_ROWS.get().unwrap_or_else(|e| env::exit_on(e)) as usize)
}

/// Map an arrow DataType to the short category morloc-nexus's `file`
/// surface displays.
fn arrow_type_category(dt: &DataType) -> &'static str {
    use arrow_schema::DataType::*;
    match dt {
        Int8 | Int16 | Int32 | Int64 | UInt8 | UInt16 | UInt32 | UInt64 => "int",
        Float16 | Float32 | Float64 => "float",
        Utf8 | LargeUtf8 | Utf8View => "str",
        Boolean => "bool",
        Date32 | Date64 => "date",
        Time32(_) | Time64(_) | Timestamp(_, _) | Duration(_) | Interval(_) => "time",
        _ => "other",
    }
}

/// Dry-run CSV / TSV inference: confirms the bytes parse as a valid CSV
/// under the given delimiter and reports the inferred column schema as a
/// libc-allocated JSON string `{"columns":[{"name":..,"type":..}, ...]}`
/// the caller frees. Used by `morloc-nexus file` so a file it classifies
/// as CSV is one `view`/`run` can also read.
///
/// # Safety
/// `data` must point to `data_len` valid bytes; `out_info` and `errmsg`
/// must be writable.
pub(crate) unsafe fn morloc_csv_infer(
    data: *const u8,
    data_len: usize,
    delimiter: u8,
    out_info: *mut *mut c_char,
    errmsg: *mut *mut c_char,
) -> bool {
    clear_errmsg(errmsg);
    morloc_csv_infer_impl(data, data_len, delimiter, out_info, errmsg)
}

unsafe fn morloc_csv_infer_impl(
    data: *const u8,
    data_len: usize,
    delimiter: u8,
    out_info: *mut *mut c_char,
    errmsg: *mut *mut c_char,
) -> bool {
    *out_info = ptr::null_mut();
    if data.is_null() || data_len == 0 {
        set_errmsg(errmsg, &MorlocError::Other("empty input".into()));
        return false;
    }
    let bytes = std::slice::from_raw_parts(data, data_len);
    let format = arrow_csv::reader::Format::default().with_header(true).with_delimiter(delimiter);
    let mut cursor = Cursor::new(bytes);
    // PANIC-2
    let schema = match crate::error::decode("inferring CSV columns", || format.infer_schema(&mut cursor, csv_sniff_rows())) {
        Ok(Ok((s, _))) => s,
        Ok(Err(e)) => {
            set_errmsg(errmsg, &MorlocError::Other(format!("{}", e)));
            return false;
        }
        Err(e) => {
            set_errmsg(errmsg, &e);
            return false;
        }
    };
    let columns: Vec<serde_json::Value> = schema
        .fields()
        .iter()
        .map(|f| serde_json::json!({ "name": f.name(), "type": arrow_type_category(f.data_type()) }))
        .collect();
    let json = serde_json::json!({ "columns": columns }).to_string();
    let bytes = json.as_bytes();
    let buf = libc::malloc(bytes.len() + 1) as *mut u8;
    if buf.is_null() {
        set_errmsg(errmsg, &MorlocError::Other("malloc failed for csv info".into()));
        return false;
    }
    ptr::copy_nonoverlapping(bytes.as_ptr(), buf, bytes.len());
    *buf.add(bytes.len()) = 0;
    *out_info = buf as *mut c_char;
    true
}

/// Read a headed CSV / TSV table into a table block (CLI-13..CLI-16).
/// The delimiter comes from the header; declared columns are parsed as
/// declared and every other column is read as `?Str`.
///
/// # Safety
/// `data` must point to `data_len` valid bytes; `schema` must be a valid
/// CSchema pointer.
pub(crate) unsafe fn read_csv_to_shm(
    data: *const u8,
    data_len: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    clear_errmsg(errmsg);
    read_csv_to_shm_impl(data, data_len, schema, errmsg)
}

unsafe fn read_csv_to_shm_impl(
    data: *const u8,
    data_len: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    if schema.is_null() || (data.is_null() && data_len > 0) {
        set_errmsg(errmsg, &MorlocError::Other("NULL data or schema".into()));
        return shm::RELNULL;
    }
    let bytes: &[u8] = if data_len == 0 { &[] } else { std::slice::from_raw_parts(data, data_len) };
    let rs = CSchema::to_rust(schema);
    if !is_arrow_table_schema(&rs) {
        set_errmsg(errmsg, &MorlocError::Other("CSV reader requires a Table schema".into()));
        return shm::RELNULL;
    }
    // PANIC-2
    let parsed = crate::error::decode("parsing a delimited table", || delimited_batch(bytes, &rs))
        .and_then(|r| r);
    match parsed {
        Ok((file_schema, batch)) => batches_to_shm(vec![batch], file_schema, &rs, errmsg),
        Err(e) => {
            set_errmsg(errmsg, &e);
            shm::RELNULL
        }
    }
}

/// One column under construction.
enum ColumnBuilder {
    Bool(arrow_array::builder::BooleanBuilder),
    I8(arrow_array::builder::Int8Builder),
    I16(arrow_array::builder::Int16Builder),
    I32(arrow_array::builder::Int32Builder),
    I64(arrow_array::builder::Int64Builder),
    U8(arrow_array::builder::UInt8Builder),
    U16(arrow_array::builder::UInt16Builder),
    U32(arrow_array::builder::UInt32Builder),
    U64(arrow_array::builder::UInt64Builder),
    F32(arrow_array::builder::Float32Builder),
    F64(arrow_array::builder::Float64Builder),
    Str(arrow_array::builder::StringBuilder),
}

impl ColumnBuilder {
    fn for_type(t: &CellType) -> Option<ColumnBuilder> {
        use arrow_array::builder::*;
        Some(match t {
            CellType::Bool => ColumnBuilder::Bool(BooleanBuilder::new()),
            CellType::I8 => ColumnBuilder::I8(Int8Builder::new()),
            CellType::I16 => ColumnBuilder::I16(Int16Builder::new()),
            CellType::I32 => ColumnBuilder::I32(Int32Builder::new()),
            CellType::I64 | CellType::TableInt => ColumnBuilder::I64(Int64Builder::new()),
            CellType::U8 => ColumnBuilder::U8(UInt8Builder::new()),
            CellType::U16 => ColumnBuilder::U16(UInt16Builder::new()),
            CellType::U32 => ColumnBuilder::U32(UInt32Builder::new()),
            CellType::U64 => ColumnBuilder::U64(UInt64Builder::new()),
            CellType::F32 => ColumnBuilder::F32(Float32Builder::new()),
            CellType::F64 => ColumnBuilder::F64(Float64Builder::new()),
            CellType::Str => ColumnBuilder::Str(StringBuilder::new()),
            CellType::Int | CellType::Enum(_) | CellType::Alphabet(_) => return None,
        })
    }

    #[allow(clippy::cast_possible_truncation)]
    fn push(&mut self, v: Value<'_>) {
        match (self, v) {
            (ColumnBuilder::Bool(b), Value::Null) => b.append_null(),
            (ColumnBuilder::I8(b), Value::Null) => b.append_null(),
            (ColumnBuilder::I16(b), Value::Null) => b.append_null(),
            (ColumnBuilder::I32(b), Value::Null) => b.append_null(),
            (ColumnBuilder::I64(b), Value::Null) => b.append_null(),
            (ColumnBuilder::U8(b), Value::Null) => b.append_null(),
            (ColumnBuilder::U16(b), Value::Null) => b.append_null(),
            (ColumnBuilder::U32(b), Value::Null) => b.append_null(),
            (ColumnBuilder::U64(b), Value::Null) => b.append_null(),
            (ColumnBuilder::F32(b), Value::Null) => b.append_null(),
            (ColumnBuilder::F64(b), Value::Null) => b.append_null(),
            (ColumnBuilder::Str(b), Value::Null) => b.append_null(),
            (ColumnBuilder::Bool(b), Value::Bool(x)) => b.append_value(x),
            (ColumnBuilder::I8(b), Value::Signed(x)) => b.append_value(x as i8),
            (ColumnBuilder::I16(b), Value::Signed(x)) => b.append_value(x as i16),
            (ColumnBuilder::I32(b), Value::Signed(x)) => b.append_value(x as i32),
            (ColumnBuilder::I64(b), Value::Signed(x)) => b.append_value(x),
            (ColumnBuilder::U8(b), Value::Unsigned(x)) => b.append_value(x as u8),
            (ColumnBuilder::U16(b), Value::Unsigned(x)) => b.append_value(x as u16),
            (ColumnBuilder::U32(b), Value::Unsigned(x)) => b.append_value(x as u32),
            (ColumnBuilder::U64(b), Value::Unsigned(x)) => b.append_value(x),
            (ColumnBuilder::F32(b), Value::F32(x)) => b.append_value(x),
            (ColumnBuilder::F64(b), Value::F64(x)) => b.append_value(x),
            (ColumnBuilder::Str(b), Value::Str(x)) => b.append_value(x.as_ref()),
            (_, v) => unreachable!("parse_cell gave {:?} for this column's type", v),
        }
    }

    fn finish(self) -> arrow_array::ArrayRef {
        match self {
            ColumnBuilder::Bool(mut b) => Arc::new(b.finish()),
            ColumnBuilder::I8(mut b) => Arc::new(b.finish()),
            ColumnBuilder::I16(mut b) => Arc::new(b.finish()),
            ColumnBuilder::I32(mut b) => Arc::new(b.finish()),
            ColumnBuilder::I64(mut b) => Arc::new(b.finish()),
            ColumnBuilder::U8(mut b) => Arc::new(b.finish()),
            ColumnBuilder::U16(mut b) => Arc::new(b.finish()),
            ColumnBuilder::U32(mut b) => Arc::new(b.finish()),
            ColumnBuilder::U64(mut b) => Arc::new(b.finish()),
            ColumnBuilder::F32(mut b) => Arc::new(b.finish()),
            ColumnBuilder::F64(mut b) => Arc::new(b.finish()),
            ColumnBuilder::Str(mut b) => Arc::new(b.finish()),
        }
    }
}

/// The column types and Arrow fields of a delimited table's header: a
/// declared column as declared, any other as `?Str` (CLI-14).
fn delimited_columns(names: &[String], rs: &Schema) -> Result<(Vec<ColType>, Vec<Field>), MorlocError> {
    let declared: std::collections::HashMap<&str, usize> =
        rs.keys.iter().enumerate().map(|(i, k)| (k.as_str(), i)).collect();
    let mut types = Vec::with_capacity(names.len());
    let mut fields = Vec::with_capacity(names.len());
    for name in names {
        match declared.get(name.as_str()).copied() {
            Some(i) => {
                let p = &rs.parameters[i];
                fields.push(declared_field(name, p)?);
                let mut ct = ColType::from_schema(p).ok_or_else(|| {
                    MorlocError::Other(format!("column `{}` cannot be read from a table cell", name))
                })?;
                if ct.ty == CellType::Int {
                    ct.ty = CellType::TableInt;
                }
                types.push(ct);
            }
            None => {
                fields.push(Field::new(name, DataType::Utf8, true));
                types.push(ColType { ty: CellType::Str, optional: true });
            }
        }
    }
    Ok((types, fields))
}

fn delimited_batch(bytes: &[u8], rs: &Schema) -> Result<(SchemaRef, RecordBatch), MorlocError> {
    let expect = if rs.keys.is_empty() { Expect::Open } else { Expect::Contains(&rs.keys) };
    let header = delimited::read_header(bytes, expect).map_err(MorlocError::Other)?;
    let (types, fields) = delimited_columns(&header.names, rs)?;
    let mut builders: Vec<ColumnBuilder> = Vec::with_capacity(types.len());
    for (t, n) in types.iter().zip(header.names.iter()) {
        builders.push(ColumnBuilder::for_type(&t.ty).ok_or_else(|| {
            MorlocError::Other(format!("column `{}`: a table cannot hold {}", n, t.name()))
        })?);
    }
    let ncol = header.names.len();
    let mut tok = delimited::Tokenizer::new(bytes, header.body, header.body_line, header.delim);
    while let Some(rec) = tok.next_record().map_err(MorlocError::Other)? {
        if rec.cells.len() != ncol {
            return Err(MorlocError::Other(format!(
                "line {}: {}, but the header names {} columns",
                rec.line,
                delimited::count_cells(rec.cells.len()),
                ncol
            )));
        }
        for (j, c) in rec.cells.into_iter().enumerate() {
            let v = delimited::parse_cell(c, &types[j]).map_err(|e| {
                MorlocError::Other(format!("line {}, column `{}`: {}", rec.line, header.names[j], e))
            })?;
            builders[j].push(v);
        }
    }
    let file_schema: SchemaRef = Arc::new(ArrowSchema::new(fields));
    let columns: Vec<arrow_array::ArrayRef> = builders.into_iter().map(ColumnBuilder::finish).collect();
    let batch = RecordBatch::try_new(file_schema.clone(), columns)
        .map_err(|e| MorlocError::Other(format!("building the table: {}", e)))?;
    validate_schema(&file_schema)?;
    validate_batches(std::slice::from_ref(&batch), false)?;
    Ok((file_schema, batch))
}

/// Decode Arrow IPC (file or stream) or Parquet bytes into batches, or
/// `None` when the bytes are none of these.
fn decode_columnar(bytes: &[u8]) -> Result<Option<(SchemaRef, Vec<RecordBatch>)>, MorlocError> {
    use parquet::arrow::arrow_reader::ParquetRecordBatchReaderBuilder;
    let parquet = is_parquet_magic(bytes);
    if !(is_arrow_file_magic(bytes) || is_arrow_stream_start(bytes) || parquet) {
        return Ok(None);
    }
    // PANIC-2
    crate::error::decode("decoding a columnar table", || {
        let (schema, batches) = if parquet {
            let builder = ParquetRecordBatchReaderBuilder::try_new(bytes::Bytes::copy_from_slice(bytes))
                .map_err(|e| MorlocError::Other(format!("Failed to open Parquet file: {}", e)))?;
            let schema = builder.schema().clone();
            let reader = builder
                .build()
                .map_err(|e| MorlocError::Other(format!("Failed to build Parquet reader: {}", e)))?;
            let batches = reader
                .collect::<Result<Vec<RecordBatch>, _>>()
                .map_err(|e| MorlocError::Other(format!("Failed to read Parquet record batches: {}", e)))?;
            (schema, batches)
        } else if is_arrow_file_magic(bytes) {
            read_ipc_file(bytes)?
        } else {
            read_ipc_stream(bytes)?
        };
        validate_schema(&schema)?;
        validate_batches(&batches, true)?;
        Ok(Some((schema, batches)))
    })
    .and_then(|r| r)
}

/// Read Arrow IPC or Parquet bytes as a list of records `row`, written as
/// the JSON array the value loader reads; `None` when the bytes are
/// neither. Columns bind to fields by name, as a header does (CLI-14).
pub(crate) fn columnar_rows_json(bytes: &[u8], row: &Schema) -> Result<Option<String>, MorlocError> {
    let (file_schema, batches) = match decode_columnar(bytes)? {
        Some(x) => x,
        None => return Ok(None),
    };
    let names: Vec<String> = file_schema.fields().iter().map(|f| f.name().clone()).collect();
    let idx = delimited::field_index(&names, row).map_err(|e| MorlocError::Other(e.replacen("line 1: ", "", 1)))?;
    let types = delimited::field_types(row).map_err(MorlocError::Other)?;
    let mut parts: Vec<String> = vec!["null".to_string(); row.keys.len()];
    let mut out = String::from("[");
    let mut n = 0usize;
    for batch in &batches {
        let columns = batch
            .columns()
            .iter()
            .map(|c| match c.data_type() {
                DataType::Dictionary(_, value) => arrow_cast::cast::cast(c, value)
                    .map_err(|e| MorlocError::Other(format!("decoding a dictionary column: {}", e))),
                _ => Ok(c.clone()),
            })
            .collect::<Result<Vec<_>, _>>()?;
        for r in 0..batch.num_rows() {
            n += 1;
            for (j, col) in columns.iter().enumerate() {
                let f = idx[j];
                let v = columnar_cell(col, r, &types[f])
                    .map_err(|e| MorlocError::Other(format!("row {}, column `{}`: {}", n, names[j], e)))?;
                parts[f].clear();
                delimited::push_json(&mut parts[f], &v, &types[f]);
            }
            if n > 1 {
                out.push(',');
            }
            out.push('{');
            for (f, k) in row.keys.iter().enumerate() {
                if f > 0 {
                    out.push(',');
                }
                out.push_str(&serde_json::to_string(k).unwrap_or_else(|_| "\"\"".into()));
                out.push(':');
                out.push_str(&parts[f]);
            }
            out.push('}');
        }
    }
    out.push(']');
    Ok(Some(out))
}

fn columnar_int(col: &dyn arrow_array::Array, i: usize) -> Option<i128> {
    use arrow_array::cast::AsArray;
    use arrow_array::types::*;
    Some(match col.data_type() {
        DataType::Int8 => i128::from(col.as_primitive::<Int8Type>().value(i)),
        DataType::Int16 => i128::from(col.as_primitive::<Int16Type>().value(i)),
        DataType::Int32 => i128::from(col.as_primitive::<Int32Type>().value(i)),
        DataType::Int64 => i128::from(col.as_primitive::<Int64Type>().value(i)),
        DataType::UInt8 => i128::from(col.as_primitive::<UInt8Type>().value(i)),
        DataType::UInt16 => i128::from(col.as_primitive::<UInt16Type>().value(i)),
        DataType::UInt32 => i128::from(col.as_primitive::<UInt32Type>().value(i)),
        DataType::UInt64 => i128::from(col.as_primitive::<UInt64Type>().value(i)),
        _ => return None,
    })
}

fn columnar_str(col: &dyn arrow_array::Array, i: usize) -> Option<String> {
    use arrow_array::cast::AsArray;
    Some(match col.data_type() {
        DataType::Utf8 => col.as_string::<i32>().value(i).to_string(),
        DataType::LargeUtf8 => col.as_string::<i64>().value(i).to_string(),
        DataType::Utf8View => col.as_string_view().value(i).to_string(),
        _ => return None,
    })
}

/// One value of a columnar table as `ct`. Integers convert between widths
/// when the value fits; `F32` widens to `Real`; nothing else converts.
fn columnar_cell(col: &arrow_array::ArrayRef, i: usize, ct: &ColType) -> Result<Value<'static>, String> {
    use arrow_array::cast::AsArray;
    use arrow_array::types::*;
    let col: &dyn arrow_array::Array = col.as_ref();
    if col.data_type() == &DataType::Null || col.is_null(i) {
        return if ct.optional {
            Ok(Value::Null)
        } else {
            Err(format!("a null, but the column is {}, not optional", ct.name()))
        };
    }
    let mismatch = || format!("a {} column cannot be read as {}", col.data_type(), ct.name());
    let out_of_range = |v: i128| format!("{} is out of range for {}", v, ct.name());
    let signed = |lo: i128, hi: i128| -> Result<Value<'static>, String> {
        let v = columnar_int(col, i).ok_or_else(mismatch)?;
        if v < lo || v > hi {
            return Err(out_of_range(v));
        }
        #[allow(clippy::cast_possible_truncation)]
        Ok(Value::Signed(v as i64))
    };
    let unsigned = |hi: i128| -> Result<Value<'static>, String> {
        let v = columnar_int(col, i).ok_or_else(mismatch)?;
        if v < 0 || v > hi {
            return Err(out_of_range(v));
        }
        #[allow(clippy::cast_possible_truncation, clippy::cast_sign_loss)]
        Ok(Value::Unsigned(v as u64))
    };
    match &ct.ty {
        CellType::Str => {
            let s = columnar_str(col, i).ok_or_else(mismatch)?;
            if s.contains('\0') {
                return Err("the cell holds a NUL byte".into());
            }
            Ok(Value::Str(s.into()))
        }
        CellType::Alphabet(table) => {
            let s = columnar_str(col, i).ok_or_else(mismatch)?;
            crate::delimited::symbol_cell(&s, table)
                .map(Value::Symbol)
                .ok_or_else(|| format!("\"{}\" is not {}", s, ct.name()))
        }
        CellType::Enum(keys) => {
            let s = columnar_str(col, i).ok_or_else(mismatch)?;
            keys.iter()
                .position(|k| *k == s)
                .map(Value::Enum)
                .ok_or_else(|| format!("\"{}\" is not {}", s, ct.name()))
        }
        CellType::Bool => match col.data_type() {
            DataType::Boolean => Ok(Value::Bool(col.as_boolean().value(i))),
            _ => Err(mismatch()),
        },
        CellType::I8 => signed(i128::from(i8::MIN), i128::from(i8::MAX)),
        CellType::I16 => signed(i128::from(i16::MIN), i128::from(i16::MAX)),
        CellType::I32 => signed(i128::from(i32::MIN), i128::from(i32::MAX)),
        CellType::I64 | CellType::TableInt => signed(i128::from(i64::MIN), i128::from(i64::MAX)),
        CellType::U8 => unsigned(i128::from(u8::MAX)),
        CellType::U16 => unsigned(i128::from(u16::MAX)),
        CellType::U32 => unsigned(i128::from(u32::MAX)),
        CellType::U64 => unsigned(i128::from(u64::MAX)),
        CellType::Int => Ok(Value::Big(columnar_int(col, i).ok_or_else(mismatch)?.to_string())),
        CellType::F64 => match col.data_type() {
            DataType::Float64 => Ok(Value::F64(col.as_primitive::<Float64Type>().value(i))),
            DataType::Float32 => Ok(Value::F64(f64::from(col.as_primitive::<Float32Type>().value(i)))),
            _ => Err(mismatch()),
        },
        CellType::F32 => match col.data_type() {
            DataType::Float32 => Ok(Value::F32(col.as_primitive::<Float32Type>().value(i))),
            _ => Err(mismatch()),
        },
    }
}

/// Read a Parquet file into a table block under the declared schema.
///
/// # Safety
/// `data` must point to `data_len` valid bytes; `schema` must be a valid
/// CSchema pointer.
pub(crate) unsafe fn read_parquet_to_shm(
    data: *const u8,
    data_len: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    clear_errmsg(errmsg);
    read_parquet_to_shm_impl(data, data_len, schema, errmsg)
}

unsafe fn read_parquet_to_shm_impl(
    data: *const u8,
    data_len: usize,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    use bytes::Bytes;

    if data.is_null() || schema.is_null() || data_len == 0 {
        set_errmsg(errmsg, &MorlocError::Other("NULL data or schema".into()));
        return shm::RELNULL;
    }
    let bytes = std::slice::from_raw_parts(data, data_len);
    let rs = CSchema::to_rust(schema);
    if !is_arrow_table_schema(&rs) {
        set_errmsg(errmsg, &MorlocError::Other("Parquet reader requires a Table schema".into()));
        return shm::RELNULL;
    }

    read_parquet_bytes_to_shm(Bytes::copy_from_slice(bytes), schema, errmsg)
}

/// As `read_parquet_to_shm` for bytes the caller already owns, so a file
/// read straight from disk is not copied a second time to be decoded.
///
/// # Safety
/// `schema` must be a valid CSchema pointer.
pub unsafe fn read_parquet_bytes_to_shm(
    bytes: bytes::Bytes,
    schema: *const CSchema,
    errmsg: *mut *mut c_char,
) -> RelPtr {
    use parquet::arrow::arrow_reader::ParquetRecordBatchReaderBuilder;

    let rs = CSchema::to_rust(schema);
    if !is_arrow_table_schema(&rs) {
        set_errmsg(errmsg, &MorlocError::Other("Parquet reader requires a Table schema".into()));
        return shm::RELNULL;
    }
    // PANIC-2
    let parsed = crate::error::decode("decoding Parquet", || {
        let builder = ParquetRecordBatchReaderBuilder::try_new(bytes)
            .map_err(|e| MorlocError::Other(format!("Failed to open Parquet file: {}", e)))?;
        let file_schema = builder.schema().clone();
        let reader = builder
            .build()
            .map_err(|e| MorlocError::Other(format!("Failed to build Parquet reader: {}", e)))?;
        let batches = reader
            .collect::<Result<Vec<RecordBatch>, _>>()
            .map_err(|e| MorlocError::Other(format!("Failed to read Parquet record batches: {}", e)))?;
        validate_schema(&file_schema)?;
        validate_batches(&batches, true)?;
        Ok((file_schema, batches))
    })
    .and_then(|r| r);
    match parsed {
        Ok((file_schema, batches)) => batches_to_shm(batches, file_schema, &rs, errmsg),
        Err(e) => {
            set_errmsg(errmsg, &e);
            shm::RELNULL
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use arrow_array::{Int64Array, StringArray};
    use arrow_schema::Field;

    fn fixture() -> RecordBatch {
        let schema = ArrowSchema::new(vec![
            Field::new("x", DataType::Int64, true),
            Field::new("s", DataType::Utf8, true),
        ]);
        RecordBatch::try_new(
            Arc::new(schema),
            vec![
                Arc::new(Int64Array::from(vec![Some(1), None, Some(3)])),
                Arc::new(StringArray::from(vec![Some("a"), None, Some("ccc")])),
            ],
        )
        .unwrap()
    }

    /// A table schema declaring the given columns, as the C ABI takes it.
    fn declared(cols: &[(&str, SerialType)]) -> *mut CSchema {
        CSchema::from_rust(&Schema::table(
            cols.iter().map(|(_, t)| Schema::primitive(*t)).collect(),
            cols.iter().map(|(k, _)| k.to_string()).collect(),
        ))
    }

    fn ipc_bytes() -> Vec<u8> {
        let batch = fixture();
        let mut buf = Vec::new();
        let mut w = arrow_ipc::writer::FileWriter::try_new(&mut buf, &batch.schema()).unwrap();
        w.write(&batch).unwrap();
        w.finish().unwrap();
        buf
    }

    fn parquet_bytes() -> Vec<u8> {
        let batch = fixture();
        let mut buf = Vec::new();
        let mut w = parquet::arrow::ArrowWriter::try_new(&mut buf, batch.schema(), None).unwrap();
        w.write(&batch).unwrap();
        w.close().unwrap();
        buf
    }

    /// Every outcome of a reader over a damaged file is an error or a
    /// table, never an abort. The readers run under a C ABI where an
    /// unwinding panic ends the process, so this test is its own witness:
    /// an unguarded decoder panic kills the test binary.
    fn survives_mutations(name: &str, valid: &[u8], read: &dyn Fn(&[u8], *const CSchema, *mut *mut c_char) -> RelPtr) {
        let _guard = crate::init_test_shm();
        let schema = declared(&[]);
        let mut rng = crate::test_support::Rng(0x9E3779B97F4A7C15);
        let mut next = || rng.next();
        let mut errors = 0usize;
        let rounds: usize = morloc_runtime_types::env::TEST_MUTATIONS.get().unwrap() as usize;
        for _ in 0..rounds {
            let mut bytes = valid.to_vec();
            let flips = 1 + (next() % 3) as usize;
            for _ in 0..flips {
                let at = (next() as usize) % bytes.len();
                bytes[at] ^= (next() % 255 + 1) as u8;
            }
            let mut err: *mut c_char = ptr::null_mut();
            let rel = read(&bytes, schema, &mut err);
            if rel == shm::RELNULL {
                assert!(!err.is_null(), "{}: a refused file must carry a message", name);
                unsafe { libc::free(err as *mut libc::c_void) };
                errors += 1;
            } else {
                assert!(err.is_null());
                let base = shm::rel2abs(rel).unwrap();
                assert!(unsafe { arrow_shm::BlockView::open(base as *const ArrowShmHeader) }.is_ok());
                let _ = shm::shfree(base);
            }
        }
        assert!(errors > 0, "{}: no mutation was refused", name);
        unsafe { CSchema::free(schema) };
    }

    #[test]
    fn damaged_arrow_ipc_is_refused_not_fatal() {
        survives_mutations("arrow ipc", &ipc_bytes(), &|b, s, e| unsafe {
            read_arrow_ipc_to_shm(b.as_ptr(), b.len(), s, e)
        });
    }

    #[test]
    fn damaged_parquet_is_refused_not_fatal() {
        survives_mutations("parquet", &parquet_bytes(), &|b, s, e| unsafe {
            read_parquet_to_shm(b.as_ptr(), b.len(), s, e)
        });
    }

    fn read_csv(text: &[u8], schema: *mut CSchema) -> RecordBatch {
        let mut err: *mut c_char = ptr::null_mut();
        let rel = unsafe { read_csv_to_shm(text.as_ptr(), text.len(), schema, &mut err) };
        assert!(err.is_null(), "{}", unsafe { std::ffi::CStr::from_ptr(err) }.to_string_lossy());
        let base = shm::rel2abs(rel).unwrap();
        unsafe { arrow_shm::shm_to_batch(base as *const ArrowShmHeader) }.unwrap()
    }

    #[test]
    fn csv_columns_bind_by_header_name_not_position() {
        let _guard = crate::init_test_shm();
        // Header order opposite to the declaration.
        let schema = declared(&[("age", SerialType::Sint64), ("name", SerialType::String)]);
        let back = read_csv(b"name,age\nalice,30\nbob,41\n", schema);
        unsafe { CSchema::free(schema) };
        assert_eq!(back.schema().field(0).name(), "age");
        assert_eq!(back.schema().field(1).name(), "name");
        let age = back.column(0).as_any().downcast_ref::<Int64Array>().unwrap();
        assert_eq!(age.values(), &[30, 41]);
        let name = back.column(1).as_any().downcast_ref::<StringArray>().unwrap();
        assert_eq!(name.value(0), "alice");

        // Two same-typed columns: a positional binding would swap them
        // without an error.
        let schema = declared(&[("last", SerialType::String), ("first", SerialType::String)]);
        let back = read_csv(b"first,last\nada,lovelace\n", schema);
        unsafe { CSchema::free(schema) };
        assert_eq!(back.schema().field(0).name(), "last");
        let last = back.column(0).as_any().downcast_ref::<StringArray>().unwrap();
        assert_eq!(last.value(0), "lovelace");
        let first = back.column(1).as_any().downcast_ref::<StringArray>().unwrap();
        assert_eq!(first.value(0), "ada");

        // An undeclared column keeps its header position after the
        // declared ones.
        let schema = declared(&[("y", SerialType::Sint64)]);
        let back = read_csv(b"x,y,z\n1,2,3\n", schema);
        unsafe { CSchema::free(schema) };
        let schema_back = back.schema();
        let names: Vec<&str> = schema_back.fields().iter().map(|f| f.name().as_str()).collect();
        assert_eq!(names, ["y", "x", "z"]);
    }

    #[test]
    fn undeclared_columns_stay_text_and_written_tables_read_back() {
        let _guard = crate::init_test_shm();
        let schema = declared(&[("x", SerialType::Sint64)]);
        let back = read_csv(b"zip\tx\n02134\t1\n\t2\n\"\"\t3\n", schema);
        use arrow_array::Array;
        let zip = back.column_by_name("zip").unwrap().as_any().downcast_ref::<StringArray>().unwrap();
        assert_eq!(zip.value(0), "02134");
        assert!(zip.is_null(1));
        assert!(!zip.is_null(2) && zip.value(2).is_empty());
        let text = batch_to_delimited(&back, b',').unwrap();
        assert_eq!(text, b"x,zip\n1,02134\n2,\n3,\"\"\n".to_vec());
        let again = read_csv(&text, schema);
        unsafe { CSchema::free(schema) };
        assert_eq!(again, back);
    }

    #[test]
    fn delimited_table_errors_are_refusals() {
        let _guard = crate::init_test_shm();
        let schema = declared(&[("x", SerialType::Sint64)]);
        for bad in [&b""[..], b"y\n1\n", b"x\n1x\n", b"x\n\n", b"x,y\n1\n"] {
            let mut err: *mut c_char = ptr::null_mut();
            let rel = unsafe { read_csv_to_shm(bad.as_ptr(), bad.len(), schema, &mut err) };
            assert_eq!(rel, shm::RELNULL, "{:?}", String::from_utf8_lossy(bad));
            assert!(!err.is_null());
            unsafe { libc::free(err as *mut libc::c_void) };
        }
        unsafe { CSchema::free(schema) };
    }

    #[test]
    fn damaged_csv_is_refused_not_fatal() {
        let csv = b"x,s\n1,a\n2,\"b,b\"\n3,ccc\n";
        survives_mutations("csv", csv, &|b, s, e| unsafe {
            read_csv_to_shm(b.as_ptr(), b.len(), s, e)
        });
    }
}

mod c_abi {
    use super::*;

    #[no_mangle]
    pub unsafe extern "C" fn write_arrow_ipc_to_buffer(header: *const ArrowShmHeader, out_buf: *mut *mut u8, out_len: *mut usize, errmsg: *mut *mut c_char) -> i32 {
        super::write_arrow_ipc_to_buffer(header, out_buf, out_len, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn write_parquet_to_buffer(header: *const ArrowShmHeader, out_buf: *mut *mut u8, out_len: *mut usize, errmsg: *mut *mut c_char) -> i32 {
        super::write_parquet_to_buffer(header, out_buf, out_len, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn write_csv_to_buffer(header: *const ArrowShmHeader, delimiter: u8, out_buf: *mut *mut u8, out_len: *mut usize, errmsg: *mut *mut c_char) -> i32 {
        super::write_csv_to_buffer(header, delimiter, out_buf, out_len, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn write_rows_csv_to_buffer(data: *const std::ffi::c_void, schema: *const CSchema, delimiter: u8, out_buf: *mut *mut u8, out_len: *mut usize, errmsg: *mut *mut c_char) -> i32 {
        super::write_rows_csv_to_buffer(data, schema, delimiter, out_buf, out_len, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn read_arrow_ipc_to_shm(data: *const u8, data_len: usize, schema: *const CSchema, errmsg: *mut *mut c_char) -> RelPtr {
        super::read_arrow_ipc_to_shm(data, data_len, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn read_table_file_to_shm(path: *const c_char, schema: *const CSchema, errmsg: *mut *mut c_char) -> RelPtr {
        super::read_table_file_to_shm(path, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn morloc_csv_infer(data: *const u8, data_len: usize, delimiter: u8, out_info: *mut *mut c_char, errmsg: *mut *mut c_char) -> bool {
        super::morloc_csv_infer(data, data_len, delimiter, out_info, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn read_csv_to_shm(data: *const u8, data_len: usize, schema: *const CSchema, errmsg: *mut *mut c_char) -> RelPtr {
        super::read_csv_to_shm(data, data_len, schema, errmsg)
    }

    #[no_mangle]
    pub unsafe extern "C" fn read_parquet_to_shm(data: *const u8, data_len: usize, schema: *const CSchema, errmsg: *mut *mut c_char) -> RelPtr {
        super::read_parquet_to_shm(data, data_len, schema, errmsg)
    }
}
