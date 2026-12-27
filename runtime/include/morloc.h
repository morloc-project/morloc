// morloc.h -- C ABI contract for libmorloc.so
//
// This is the single public header for consumers of the morloc runtime library.
// It defines all types and function declarations exported by libmorloc.so.

#ifndef __MORLOC_H__
#define __MORLOC_H__

// MORLOC_ABI_VERSION: the ABI / wire-format contract version, distinct from the
// release version. Bump whenever the C ABI declared in this header or the wire
// packet format changes. The Rust runtime reads it from this header at build
// time (morloc_runtime_types::MORLOC_ABI_VERSION) and the Haskell compiler
// parses it from its embedded copy (Morloc.Abi); `morloc init` rebuilds a
// runtime whose nexus reports another value, and fails if the rebuilt one
// still does. Whether a built program runs on
// an installed runtime is decided by the morloc version (ART-5).
#define MORLOC_ABI_VERSION 16

// Atomic includes must sit outside any `extern "C"` block because the
// C++ <atomic> header pulls in <type_traits> et al., which use C++
// templates. We define the platform-neutral macros here, then open
// the extern "C" block once we are past the headers.
#if defined(__cplusplus)
#  include <atomic>
#  define MORLOC_ATOMIC_PTR(T)   std::atomic<T*>
#  define MORLOC_ATOMIC_SIZE     std::atomic<size_t>
#  define MORLOC_ATOMIC_LOAD_ACQ(x)  ((x).load(std::memory_order_acquire))
#  define MORLOC_ATOMIC_LOAD_RLX(x)  ((x).load(std::memory_order_relaxed))
#else
#  include <stdatomic.h>
#  define MORLOC_ATOMIC_PTR(T)   _Atomic(T*)
#  define MORLOC_ATOMIC_SIZE     _Atomic(size_t)
#  define MORLOC_ATOMIC_LOAD_ACQ(x)  atomic_load_explicit(&(x), memory_order_acquire)
#  define MORLOC_ATOMIC_LOAD_RLX(x)  atomic_load_explicit(&(x), memory_order_relaxed)
#endif

#ifdef __cplusplus
extern "C" {
#endif

// ========================================================================
// Section 1: System includes and basic typedefs
// ========================================================================

#include <stdarg.h>     // va_list, va_start, va_arg, va_end (used by pool templates)
#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <sys/socket.h>
#include <sys/types.h>  // pid_t, ssize_t
#include <sys/un.h>     // struct sockaddr_un

// Error message output parameter: all fallible functions take this as their
// last argument. On failure the callee sets *errmsg_ to a heap-allocated
// string describing the error. On success *errmsg_ is set to NULL.
typedef char** errmsg_;
#define ERRMSG char** errmsg_

// Convenience macros used by language extensions (pymorloc.c, rmorloc.c, cppmorloc.cpp)
#include <stdlib.h>  // free
#define FREE(ptr) if(ptr != NULL){ free(ptr); ptr = NULL; }

// Size limits shared between library and consumers.
#define MAX_FILENAME_SIZE 128
#define MAX_ERRMSG_SIZE   1024
#define MAX_PATH_SIZE     512

// ========================================================================
// Section 2: Memory / SHM types
// ========================================================================

// Pointer types for the multi-volume shared memory pool.
//
// relptr_t  -- index into the logical (multi-volume) pool; shared between
//              processes.
// volptr_t  -- index into a single volume (0 = first block after shm header).
// absptr_t  -- absolute virtual address in the current process.
typedef ssize_t relptr_t;
typedef ssize_t volptr_t;
typedef void*   absptr_t;

#define VOLNULL -1
#define RELNULL -1

// Magic numbers for integrity checks.
#define SHM_MAGIC 0xFECA0DF0
#define BLK_MAGIC 0x0CB10DF0

#define MAX_VOLUME_NUMBER 32768

// The volume every process of a program shares. Volume 0 is never mapped, so
// a buffer- or file-relative offset that reaches SHM unrebased fails to
// resolve. Mirrors morloc-runtime-types::shm_types::PRIMARY_VOLUME.
#define MORLOC_PRIMARY_VOLUME 1

// Indexed relptr encoding: bit 63 = sentinel, bits 62..48 = 15-bit
// volume index, bits 47..0 = 48-bit offset within the volume's data
// region. Mirrors morloc-runtime-types::shm_types; kept here so the
// C/C++ bridges can do per-relptr arithmetic without crossing FFI.
#define RELPTR_VOL_IDX_SHIFT 48
#define RELPTR_VOL_IDX_MASK  ((uint64_t)0x7FFF)
#define RELPTR_OFFSET_MASK   ((uint64_t)0x0000FFFFFFFFFFFF)
#define RELPTR_SENTINEL_MASK ((uint64_t)0x8000000000000000)

static inline size_t relptr_vol_idx(relptr_t p) {
    return (size_t)(((uint64_t)p >> RELPTR_VOL_IDX_SHIFT) & RELPTR_VOL_IDX_MASK);
}

static inline size_t relptr_offset_bits(relptr_t p) {
    return (size_t)((uint64_t)p & RELPTR_OFFSET_MASK);
}

// Shared memory volume header (lives at the start of each mmap'd region).
// Opaque: only the runtime reads or writes its fields.
typedef struct shm_s shm_t;

// Block header preceding every allocation inside a shared memory volume.
// Opaque: only the runtime reads or writes its fields.
typedef struct block_header_s block_header_t;

// ========================================================================
// Section 3: Schema types
// ========================================================================

// Explicit values pin the wire-format ABI. Slot 12 is reserved (formerly
// MORLOC_TENSOR; tensors now serialize as Packable tuples of (dims, data)).
// Subsequent slots keep their original values so the wire format is
// backward-compatible at the byte level.
typedef enum {
    MORLOC_NIL      = 0,
    MORLOC_BOOL     = 1,
    MORLOC_SINT8    = 2,
    MORLOC_SINT16   = 3,
    MORLOC_SINT32   = 4,
    MORLOC_SINT64   = 5,
    MORLOC_UINT8    = 6,
    MORLOC_UINT16   = 7,
    MORLOC_UINT32   = 8,
    MORLOC_UINT64   = 9,
    MORLOC_FLOAT32  = 10,
    MORLOC_FLOAT64  = 11,
    /* slot 12 reserved (formerly tensor) */
    MORLOC_STRING   = 13,
    MORLOC_ARRAY    = 14,
    MORLOC_TUPLE    = 15,
    MORLOC_MAP      = 16,
    MORLOC_OPTIONAL = 17,
    MORLOC_INT      = 18, // variable-width integer
    MORLOC_TABLE    = 19, // Arrow IPC primitive. Schema columns (if any) are
                          // open constraints on the buffer's actual schema; the
                          // binary layout is fully described by the Arrow
                          // buffer itself, not by the morloc Schema. Wire form
                          // is `T` (no declared columns) or `T:K<entries>`.
    MORLOC_RECUR    = 20, // Back-reference to a named schema declared by
                          // `&<klen><name>` earlier on the path. Carries the
                          // referenced name in `Schema.name`; structurally
                          // terminates descent at the back-ref point. Wire form
                          // is `^<klen><name>`.
    MORLOC_IFILE    = 21, // Random-access stream-file handle (read-only).
    MORLOC_OSTREAM  = 22, // Sequential stream-file writer handle.
    MORLOC_ISTREAM  = 23, // Sequential stream-file reader handle.
    MORLOC_ALPHABET = 24, // A `data` type whose constructors are spelled by
                          // byte (FMT-14). One byte: the symbol itself. The
                          // symbol set is a 256-bit bitmap in Schema.offsets.
    MORLOC_ENUM     = 25, // A `data` type whose constructors take no
                          // arguments. One byte: the constructor's 0-based
                          // position in the declaration IS the wire tag.
                          // Constructor names travel in Schema.keys, so JSON
                          // renders the name rather than the ordinal and an
                          // out-of-range tag is rejected by name. Wire form is
                          // `e<count>(<klen><name>)*`.
                          //
                          // Slot 12 is deliberately not reused: it once held
                          // MORLOC_TENSOR, and an old packet carrying a 12
                          // would be silently reinterpreted rather than
                          // rejected.
                          //
                          // Declaration order is part of the type's wire
                          // contract. Appending a constructor leaves every
                          // existing value byte-identical; reordering does
                          // not, and is a breaking change.
    MORLOC_VARIANT  = 26  // A `data` type with at least one constructor that
                          // takes arguments. Sixteen bytes: a tag byte at
                          // offset 0, padding, and a relptr at offset 8 to
                          // the arm's payload -- a tuple of that arm's
                          // fields, RELNULL for an arm with none.
                          //
                          // The payload is behind a pointer so the slot's
                          // width does not depend on any arm's, which is what
                          // makes a recursive `data` type have a fixed size.
                          // Wire form is
                          // `v<count>(<klen><name><arity><schema>*arity)*`.
                          //
                          // Unlike every other type here, the payload's
                          // schema is chosen by the TAG, so a walker has to
                          // read the value and not just the schema.
    // Stream-handle types (`F`/`O`/`I`) share a 16-byte tagged-union wire
    // form. The schema code selects the morloc-level type; the tag byte
    // (byte 0 of the field) picks the encoding: `TAG_PATH` (0) means the
    // payload is a relptr to a path suballoc `{size: u64, bytes...}`,
    // `TAG_HANDLE` (1) means the payload is a bare slot id valid only in
    // the sender+receiver's shared SHM registry (intra-nexus). See
    // `morloc_runtime_types::stream_handle` for the layout. The in-
    // language native form is `uint64_t` (the local slot id) regardless
    // of tag; sender and receiver each own independent fds, mmaps, and
    // arena-tracked close lifetimes.
} morloc_serial_type;

// Byte offset of the payload relptr in a MORLOC_VARIANT slot.
#define MORLOC_VARIANT_PAYLOAD_OFFSET 8

// Schema: recursive type descriptor used for serialisation/deserialisation.
//
// `name` carries either a named-schema declaration (on the outer node of
// a `&<klen><name>X` wire form, representing a recursive record like
// `Tree`) or a back-reference target (on every `MORLOC_RECUR` node).
// NULL for all non-recursive schemas. Appended at the struct's tail so
// adding the field does not move any pre-existing offsets.
struct Schema;
typedef struct Schema {
    morloc_serial_type type;
    size_t size;       // number of parameters
    size_t width;      // bytes per element when stored in a fixed-width array
    size_t* offsets;   // field offsets (tuples)
    char* hint;
    struct Schema** parameters;
    char** keys;       // field names (records only)
    char* name;        // recursive-schema declaration / back-ref name (or NULL)
    // Layout facts, computed once by the runtime when it builds the schema
    // so no language recomputes (and can disagree on) them:
    size_t alignment;       // alignment of a slot of this type
    size_t data_alignment;  // alignment of an array's data when this is its element
    bool fixed_width;       // no pointer anywhere below: a value is its own bytes
    void* converted;        // the runtime's own forms of this schema; opaque
} Schema;

// FMT-14: whether byte `b` is a symbol of the alphabet `s`, whose offsets
// hold the 256-bit symbol set as four 64-bit words.
static inline bool morloc_alphabet_has(const Schema* s, uint8_t b) {
    return ((uint64_t)s->offsets[b >> 6] >> (b & 63)) & 1;
}

// Variable-length array in voidstar representation.
typedef struct Array {
    size_t size;
    relptr_t data;
} Array;

// ========================================================================
// Section 4: Packet types
// ========================================================================

#define MORLOC_PACKET_MAGIC 0x0707f86d

// Packet type discriminator.
typedef uint8_t command_type_t;
#define PACKET_TYPE_DATA   ((command_type_t)0)
#define PACKET_TYPE_CALL   ((command_type_t)1)
#define PACKET_TYPE_PING   ((command_type_t)2)
#define PACKET_TYPE_STREAM ((command_type_t)3)
#define PACKET_TYPE_FOOTER ((command_type_t)4)

// Stream packet length-field sentinel. Streams are append-only and have
// no global content length; the header's `length` field is always set
// to (uint64_t)-1. Future versions may interpret a non-sentinel value
// as a declared maximum stream length.
#define STREAM_LENGTH_SENTINEL ((uint64_t)0xFFFFFFFFFFFFFFFFULL)

// Stream EOF tail: 8 bytes at end-of-file when a stream has a footer.
// Layout: [footer_length: u32 LE][footer_magic: 4 bytes].
// STREAM_TAIL_MAGIC is MORLOC_PACKET_MAGIC (0x0707f86d) with its bytes
// reversed: { 0x07, 0x07, 0xf8, 0x6d }. Since the same bytes in LE
// (6d f8 07 07) are the start of every packet header, the reversed
// form cannot collide with a packet-header start byte sequence.
// A reader checks the last 8 bytes; magic match -> footer present at
// (file_size - 8 - footer_length). The reader then re-validates the
// candidate footer's own header (PACKET_MAGIC + PACKET_TYPE_FOOTER)
// before trusting it.
#define STREAM_TAIL_SIZE 8

// Packed command sub-structs (all 8 bytes wide).
typedef struct __attribute__((packed)) packet_command_type_s {
    command_type_t type;
    uint8_t padding[7];
} packet_command_type_t;

#define PACKET_ENTRYPOINT_LOCAL      0x00
#define PACKET_ENTRYPOINT_REMOTE_SFS 0x01

typedef struct __attribute__((packed)) packet_command_call_s {
    command_type_t type;
    uint8_t entrypoint;
    uint8_t padding[2];
    uint32_t midx;
} packet_command_call_t;

// Data source, format, compression, encryption, and status constants.
#define PACKET_SOURCE_MESG  0x00
#define PACKET_SOURCE_FILE  0x01
#define PACKET_SOURCE_RPTR  0x02

#define PACKET_FORMAT_JSON     0x00
#define PACKET_FORMAT_TEXT     0x02
#define PACKET_FORMAT_DATA     0x03
#define PACKET_FORMAT_VOIDSTAR 0x04
#define PACKET_FORMAT_ARROW    0x05

#define PACKET_COMPRESSION_NONE 0x00
#define PACKET_COMPRESSION_ZSTD 0x01
#define PACKET_ENCRYPTION_NONE  0x00

#define PACKET_STATUS_PASS 0x00
#define PACKET_STATUS_FAIL 0x01
#define PACKET_STATUS_PIPE_CLOSED 0x02
#define PACKET_STATUS_PEER_DIED 0x03
#define PACKET_STATUS_CONVERSION_FAILED 0x04

// The reader closed the pipe: mlc_write / mlc_flush / mlc_close return it
// with no errmsg.
#define MLC_RESULT_PIPE_CLOSED 2

typedef struct __attribute__((packed)) packet_command_data_s {
    command_type_t type;
    uint8_t source;
    uint8_t format;
    uint8_t compression;
    uint8_t encryption;
    uint8_t status;
    uint8_t generation[2]; // SHM-13: a reference packet's block generation, little endian; never 0
} packet_command_data_t;

typedef struct __attribute__((packed)) packet_command_ping_s {
    command_type_t type;
    uint8_t padding[7];
} packet_command_ping_t;

typedef union __attribute__((packed)) packet_command_u {
    packet_command_type_t cmd_type;
    packet_command_call_t call;
    packet_command_data_t data;
    packet_command_ping_t ping;
} packet_command_t;

// 32-byte packet header (stable binary format, packed).
typedef struct __attribute__((packed)) morloc_packet_header_s {
    uint32_t magic;
    uint16_t plain;
    uint16_t version;
    uint16_t flavor;
    uint16_t mode;
    packet_command_t command;
    uint32_t offset;
    uint64_t length;
} morloc_packet_header_t;

// Default inline threshold: voidstar data <= this size is embedded in
// the packet payload (PACKET_SOURCE_MESG); larger payloads route to
// shared memory (PACKET_SOURCE_RPTR) or, when SHM is disabled, to a
// temp file (PACKET_SOURCE_FILE). This is only the compile-time
// default; the effective value at runtime is tunable per-program via
// `morloc make --inline-size`, propagated through the manifest and
// the MORLOC_INLINE_BYTES env var.
#define MORLOC_INLINE_THRESHOLD (64 * 1024)

// Bytes of shared memory the whole program holds now, or -1 when
// MORLOC_SHM_STATS_PATH is unset.
int64_t morloc_shm_live_bytes(void);

// The ABI/wire-format contract version compiled into this libmorloc.so (the
// value of MORLOC_ABI_VERSION at build time).
uint32_t morloc_abi_version(void);

// LIFE-6: the build id of this libmorloc, a hash of the runtime source.
uint64_t morloc_build_id(void);

// LIFE-6: called by every pool before anything else reaches libmorloc. An
// installed binding passes the build id it was compiled against
// (MORLOC_BINDING_BUILD_ID); code compiled into the program passes 0. On a
// mismatch with this libmorloc, or between this libmorloc and the nexus's
// _MORLOC_BUILD_ID, the process prints one line and exits 75. Its signature
// never changes.
void morloc_require_build(uint64_t binding);

// ========================================================================
// Log emission for `log: true` labeled manifolds
// ========================================================================

// Allocate a fresh call id for pairing start / pass / fail log lines.
// The returned u64 is opaque to the pool; internally morloc_log_emit
// renders it as "{pid}:{counter}" for the {id} placeholder.
uint64_t morloc_log_next_id(void);

// Emit one formatted log line to stderr. `tmpl` is a null-terminated
// pre-rendered template (the morloc compiler has already substituted
// static placeholders like {name}, {module}, and the ANSI color codes
// from {c:red}). This function fills in the runtime placeholders
// ({date}, {runtime}, {id}), strips ANSI CSI sequences when stderr is
// not a TTY (or when NO_COLOR is set), and writes the line + newline
// atomically. `runtime_seconds` is the duration to substitute into
// {runtime}; pass 0.0 for start events. `call_id` should come from
// morloc_log_next_id and be reused across the start/pass/fail trio
// for one invocation. `group` is the label group (e.g. "a" for an
// a:foo reference); when _MORLOC_RUN_DIR is set, the color-stripped
// line is also appended to $_MORLOC_RUN_DIR/<group>/log. NULL or empty
// `group` skips the tee. NULL `tmpl` is a no-op.
void morloc_log_emit(
    const char* tmpl,
    const char* group,
    double runtime_seconds,
    uint64_t call_id
);

// Record one timing for a `benchmark: true` labeled manifold. `key` is
// the pre-rendered "group\tname\tlang" identity the compiler stamped on
// the manifold; `seconds` is the duration of one successful call. The
// record is appended to <tmpdir>/benchmark.records, which the nexus
// aggregates at end of run into one summary row per label.
//
// A file rather than an in-process counter because pools do not share a
// process model: C++/Rust run worker threads, Python/R fork worker
// processes, and a counter in a forked child dies with it. Appends are
// short enough to be atomic under O_APPEND, so concurrent workers --
// threads or processes -- interleave whole records. NULL `key` is a
// no-op, as is any call under MORLOC_QUIET.
void morloc_bench_record(const char* key, double seconds);

// ========================================================================
// Per-run workdir lifecycle
// ========================================================================

void morloc_run_init(void);

// Write summary.json (if the run directory has been materialized) and
// flush any per-label log tee handles. Called from the nexus's
// clean_exit after pool teardown so any final pool-side log writes
// land in the per-label files before the handles close.
void morloc_run_finalize(int exit_code);

// Metadata sub-header in packet metadata sections.
#define MORLOC_METADATA_TYPE_SCHEMA_STRING   0x01
#define MORLOC_METADATA_TYPE_XXHASH          0x02
#define MORLOC_METADATA_TYPE_VOL_INDEX       0x03
#define MORLOC_METADATA_TYPE_FRAME_INDEX     0x04
#define MORLOC_METADATA_TYPE_SUBPACKET_INDEX 0x05
#define MORLOC_METADATA_TYPE_STREAM_DIAG     0x06
#define MORLOC_METADATA_TYPE_FOOTER_FINAL    0x07
#define MORLOC_METADATA_TYPE_FOOTER_STATUS   0x08
#define MORLOC_METADATA_TYPE_PROGRAM_FILE    0x09
#define MORLOC_METADATA_TYPE_UNMARKED        0x0A
#define MORLOC_METADATA_HEADER_MAGIC         "mmh"

typedef struct __attribute__((packed)) morloc_metadata_header_s {
    char magic[3];
    uint8_t type;
    uint32_t size;
} morloc_metadata_header_t;

// Handle-kind discriminants. Must agree with
// morloc-runtime-types::packet::MLC_KIND_*.
#define MLC_KIND_IFILE   0
#define MLC_KIND_ISTREAM 1
#define MLC_KIND_OSTREAM 2
#define MLC_KIND_CHANNEL 3

// Fixed-size diagnostic block carried inside every stream footer. The
// temp footer's whole purpose is this block. Tooling like
// `morloc-nexus file` reads this directly from a STREAM_PACKET file's
// EOF to produce a writer status report. See morloc-runtime-types
// (packet.rs) for the canonical definition and the byte-counter
// semantics (PAYLOAD-only totals so the ratio is clean).
#define MORLOC_STREAM_DIAG_VERSION       1
#define MORLOC_STREAM_DIAG_TAIL_MAX      8
#define MORLOC_STREAM_TEMP_FOOTER_BYTES 208  // 32 (hdr) + 8 (meta hdr) + 160 (diag) + 8 (tail)

typedef struct __attribute__((packed)) morloc_stream_diag_s {
    // Header lane: four u32s, two u64-aligned slots (16 B)
    uint32_t diag_version;
    uint32_t writer_pid;
    uint32_t n_oversize_subpackets;
    uint32_t tail_len;

    // Reserved (8 B) for future-extensible fields
    uint64_t _reserved;

    // Identification + running totals (72 B = 9 * u64)
    uint64_t writer_start_time;            // unix-epoch microseconds at @open
    uint64_t subpacket_count;
    uint64_t element_count;
    uint64_t bytes_uncompressed_total;     // PAYLOAD-only
    uint64_t bytes_compressed_total;       // PAYLOAD-only
    uint64_t largest_packet_uncompressed;
    uint64_t largest_packet_idx;
    uint64_t first_flush_time;
    uint64_t last_flush_time;

    // Tail window (MORLOC_STREAM_DIAG_TAIL_MAX * 8 = 64 B). Only
    // tail[0..tail_len] is meaningful.
    uint64_t tail[MORLOC_STREAM_DIAG_TAIL_MAX];
} morloc_stream_diag_t;

#if !defined(__cplusplus)
_Static_assert(sizeof(morloc_stream_diag_t) == 160,
               "morloc_stream_diag_t must be 160 bytes; struct/wire mismatch");
#else
static_assert(sizeof(morloc_stream_diag_t) == 160,
              "morloc_stream_diag_t must be 160 bytes; struct/wire mismatch");
#endif

// ========================================================================
// Section 5: Expression / eval types
// ========================================================================

typedef struct argument_s {
    char* value;
    char** fields;
    char** default_fields;
    size_t size;
} argument_t;

typedef enum {
    MORLOC_X_DAT,
    MORLOC_X_APP,
    MORLOC_X_LAM,
    MORLOC_X_BND,
    MORLOC_X_PAT,
    MORLOC_X_FMT,
    MORLOC_X_SHOW,
    MORLOC_X_READ,
    MORLOC_X_HASH,
    MORLOC_X_SAVE,
    MORLOC_X_LOAD,
    MORLOC_X_MAP,
    // IFile / IStream / OStream handle intrinsics.
    MORLOC_X_OPEN,          // path -> handle; the kind byte selects the family
    MORLOC_X_CLOSE,         // handle -> ()
    MORLOC_X_FSCHEMA,       // path -> schema string
    MORLOC_X_FLENGTH,       // handle -> total element count
    MORLOC_X_IFILE_WALK,    // handle + walk path + DFS-ordered args -> value
    MORLOC_X_NEXT,          // IStream handle -> [a]; empty list at EOF
    MORLOC_X_STREAM,        // IFile handle -> IStream handle
    MORLOC_X_OPEN_OSTREAM,  // schema + path -> OStream handle
    MORLOC_X_WRITE,         // (level, value, handle) -> ()
    MORLOC_X_APPEND,        // schema + path -> OStream handle, append mode
    MORLOC_X_CONCAT,        // [paths] + dest -> ()
    MORLOC_X_FLUSH,         // handle -> ()
    MORLOC_X_STDIN,         // schema -> IStream handle on fd 0
    MORLOC_X_STDOUT,        // schema -> OStream handle on fd 1
    MORLOC_X_STDERR,        // schema -> OStream handle on fd 2
    MORLOC_X_THROW,         // msg -> raises; never returns
    MORLOC_X_TRY,           // body -> Try Str a
    MORLOC_X_IF,            // (cond, then, else) -> value
    MORLOC_X_STREAM_LAYOUT, // IFile handle -> [(U64,U64,U64)]
    MORLOC_X_TAG_TEST,      // (subject) + a tag -> Bool. Tests whether a
                            // `data` value carries a given constructor. The
                            // tag travels as DATA, not as a second value:
                            // a payload-bearing constructor is a function
                            // into its type and has no value to compare
                            // against. The nexus answers this itself rather
                            // than dispatching to a pool, because the tag is
                            // a byte it already holds -- a pattern match in
                            // a pure morloc function costs no round trip.
    MORLOC_X_CTOR_FIELD,    // (subject) + a tag and index -> field. Reads one
                            // field out of a `data` value whose constructor
                            // a guarding tag test has already established.
                            // The tag selects the arm whose schema describes
                            // the out-of-line payload; the index selects the
                            // field within it.
    MORLOC_X_CTOR_MAKE,     // fields + a tag -> a `data` value. Builds the
                            // tagged-pointer form: the tag, then the arm's
                            // fields written out of line as a tuple. A
                            // constructor with no arguments is its tag byte
                            // and needs no node.
    MORLOC_X_LIST_LEN_TEST, // (list) + a length -> Bool. A list pattern's
                            // length test, answered in the nexus.
    MORLOC_X_EQUAL,         // (a, b) -> Bool: the two values are equal (@eq).
    MORLOC_X_LESS_EQ,       // (a, b) -> Bool: a orders before or with b (@le).
    MORLOC_X_COND,          // n (test, value) arms + else -> value (EMIT-5)
    MORLOC_X_CHAIN,         // n operands -> Bool: && or || over them (EMIT-5)
    MORLOC_X_LETS,          // n lets + body -> value (EMIT-5)
    MORLOC_X_WIDEN,         // value -> the value at a type of its layout (INTR-10)
    MORLOC_X_NARROW         // value -> the same, once each alphabet byte is checked (INTR-11)
} morloc_expression_type;

typedef enum { APPLY_PATTERN, APPLY_LAMBDA, APPLY_FORMAT } morloc_app_expression_type;

// Bracket patterns are leaf types: the node carries no selectors or
// field indices, and arity is decided by the surrounding App node
// (SELECT_BRACKET_INDEX takes 2 args, SELECT_BRACKET_SLICE takes 4).
typedef enum {
    SELECT_BY_KEY,
    SELECT_BY_INDEX,
    SELECT_END,
    SELECT_BRACKET_INDEX,
    SELECT_BRACKET_SLICE
} morloc_pattern_type;

// Forward declarations.
typedef struct morloc_expression_s morloc_expression_t;
typedef struct morloc_app_expression_s morloc_app_expression_t;
typedef struct morloc_lam_expression_s morloc_lam_expression_t;
typedef struct morloc_data_s morloc_data_t;
typedef struct morloc_pattern_s morloc_pattern_t;

// Length-aware string literal payload. Used wherever the nexus expression
// tree carries a morloc Str: the `data` buffer is NOT NUL-terminated and may
// contain interior NUL bytes. The companion `s` member of primitive_t below
// is reserved for BigInt decimal literals, which are always plain C-strings.
typedef struct morloc_string_s {
    char*  data;
    size_t size;
} morloc_string_t;

typedef union primitive_u {
    char*            s;    // BigInt "j" decimal-string only (no interior NUL)
    morloc_string_t* str;  // Str literals (NUL-safe)
    uint8_t  z;
    bool     b;
    int8_t   i1;
    int16_t  i2;
    int32_t  i4;
    int64_t  i8;
    uint8_t  u1;
    uint16_t u2;
    uint32_t u4;
    uint64_t u8;
    float    f4;
    double   f8;
} primitive_t;

typedef struct morloc_data_array_s {
    Schema* schema;
    size_t size;
    morloc_expression_t** values;
} morloc_data_array_t;

typedef struct morloc_data_s {
    bool is_voidstar;
    union {
        primitive_t lit_val;
        morloc_expression_t** tuple_val;
        morloc_data_array_t* array_val;
        void* voidstar;
    } data;
} morloc_data_t;

typedef struct morloc_app_expression_s {
    morloc_app_expression_type type;
    union {
        morloc_pattern_t* pattern;
        morloc_lam_expression_t* lambda;
        // Length-aware literal pieces for string interpolation; aliases
        // morloc_expression_t.expr.interpolation on the wrapped Fmt node.
        morloc_string_t** fmt;
    } function;
    morloc_expression_t** args;
    size_t nargs;
} morloc_app_expression_t;

typedef struct morloc_lam_expression_s {
    size_t nargs;
    char** args;
    morloc_expression_t* body;
} morloc_lam_expression_t;

typedef struct morloc_pattern_s {
    morloc_pattern_type type;
    size_t size;
    union {
        size_t* indices;
        char** keys;
    } fields;
    morloc_pattern_t** selectors;
} morloc_pattern_t;

// zstd `level` is consulted only when `format` is "voidstar"; codegen
// emits a literal 0 for the other formats so the layout stays uniform.
typedef struct morloc_save_expression_s {
    char* format;
    morloc_expression_t* level;
    morloc_expression_t* value;
    morloc_expression_t* path;
} morloc_save_expression_t;

// Pure-morloc list map. `func` is a Lam expression of one parameter.
typedef struct morloc_map_expression_s {
    morloc_expression_t* func;
    morloc_expression_t* list;
} morloc_map_expression_t;

typedef struct morloc_tag_test_expression_s {
    morloc_expression_t* subject;
    uint8_t tag;
} morloc_tag_test_expression_t;

typedef struct morloc_ctor_field_expression_s {
    morloc_expression_t* subject;
    uint8_t tag;
    uint32_t index;
} morloc_ctor_field_expression_t;

// A list pattern's length test: does `subject` have exactly `length`
// elements.
typedef struct morloc_list_len_test_expression_s {
    morloc_expression_t* subject;
    size_t length;
} morloc_list_len_test_expression_t;

typedef struct morloc_ctor_make_expression_s {
    morloc_expression_t** fields;
    size_t nfields;
    uint8_t tag;
} morloc_ctor_make_expression_t;

// Pure-nexus conditional. Both branches share the If node's schema.
typedef struct morloc_if_expression_s {
    morloc_expression_t* cond;
    morloc_expression_t* then_branch;
    morloc_expression_t* else_branch;
} morloc_if_expression_t;

typedef struct morloc_open_expression_s {
    uint8_t kind;            // selects IFile / IStream / OStream
    morloc_expression_t* path;
} morloc_open_expression_t;

// Unified IFile pattern walker. `path` encodes the walk chain
// (".[]", ".[:]", ".1.foo"); `args` carries the DFS-ordered runtime
// bounds (bracket-index consumes 1, bracket-slice consumes 3).
typedef struct morloc_ifile_walk_expression_s {
    morloc_expression_t* handle;
    char* path;
    morloc_expression_t** args;
    uint64_t n_args;
} morloc_ifile_walk_expression_t;

typedef struct morloc_binds_s {
    char** names;
    morloc_expression_t** values;
    uint64_t n;
} morloc_binds_t;

typedef struct morloc_cond_expression_s {
    morloc_binds_t** binds;
    morloc_expression_t** conds;
    morloc_expression_t** thens;
    uint64_t n;
    morloc_expression_t* else_branch;
} morloc_cond_expression_t;

typedef struct morloc_chain_expression_s {
    morloc_binds_t** binds;
    morloc_expression_t** args;
    uint64_t n;
    uint8_t is_and;
} morloc_chain_expression_t;

typedef struct morloc_lets_expression_s {
    morloc_binds_t* binds;
    morloc_expression_t* body;
} morloc_lets_expression_t;

typedef struct morloc_expression_s {
    morloc_expression_type type;
    Schema* schema;
    union {
        morloc_app_expression_t* app_expr;
        morloc_lam_expression_t* lam_expr;
        char* bnd_expr;
        // Length-aware array of literal pieces for string interpolation
        // (Fmt expressions). Each piece may contain interior NULs.
        morloc_string_t** interpolation;
        morloc_pattern_t* pattern_expr;
        morloc_data_t* data_expr;
        morloc_expression_t* unary_expr;
        morloc_save_expression_t* save_expr;
        morloc_map_expression_t* map_expr;
        morloc_tag_test_expression_t* tag_test_expr;
        morloc_ctor_field_expression_t* ctor_field_expr;
        morloc_ctor_make_expression_t* ctor_make_expr;
        morloc_list_len_test_expression_t* list_len_test_expr;
        morloc_if_expression_t* if_expr;
        morloc_open_expression_t* open_expr;
        morloc_ifile_walk_expression_t* ifile_walk_expr;
        morloc_cond_expression_t* cond_expr;
        morloc_chain_expression_t* chain_expr;
        morloc_lets_expression_t* lets_expr;
    } expr;
} morloc_expression_t;

// ========================================================================
// Section 6: Manifest types
// ========================================================================

typedef struct {
    char* lang;
    char** exec;             // NULL-terminated array
    char* socket;            // socket basename
    char* metadata_json;     // reserved
    bool  allow_string_null; // whether the pool's language can carry interior-NUL Str
} manifest_pool_t;

typedef enum {
    MARG_POS = 0,
    MARG_OPT,
    MARG_FLAG,
    MARG_GRP
} manifest_arg_kind_t;

typedef struct manifest_arg_s manifest_arg_t;

typedef struct {
    char* path;
    int64_t time;
    char* morloc_version;
} manifest_build_t;

// One enforceable invariant on an argument, a return value, or a
// command. `value_json` is NULL for constraint types that carry no
// payload (e.g. "non_empty").
typedef struct {
    char* ctype;
    char* value_json;
} manifest_constraint_t;

typedef struct {
    char* key;
    manifest_arg_t* arg;
} manifest_grp_entry_t;

struct manifest_arg_s {
    manifest_arg_kind_t kind;
    // The root a value of this arg is read and written with ("b" for a
    // flag, including a flag entry of a group), built once at load. NULL
    // only for an option entry of a group, which has no schema of its own
    // (the group's schema covers it).
    Schema* schema;
    char* type_desc;         // user-facing type name; NULL for flags
    char* metavar;
    bool quoted;
    char short_opt;
    char* long_opt;
    char* long_rev;
    char short_rev;          // 0 when the reverse spelling has no short name
    char* default_val;
    char** desc;
    size_t n_desc;
    manifest_constraint_t* constraints;
    size_t n_constraints;
    char grp_short;          // group sub-fields; meaningful when kind == MARG_GRP
    char* grp_long;
    manifest_grp_entry_t* entries;
    size_t n_entries;
    char* metadata_json;     // reserved
};

typedef struct {
    Schema* schema;          // root of the return value, built once at load
    char* type_desc;
    char** desc;
    size_t n_desc;
    manifest_constraint_t* constraints;
    size_t n_constraints;
    char* metadata_json;     // reserved
    // Media type (RFC 6838, e.g. "image/png") from a `@mime` return
    // type; NULL when untyped.
    char* mime;
    // The writer schema (WIRE-13) of the value; NULL when no `@encoding`
    // reaches it.
    char* writer_schema;
} manifest_return_t;

typedef struct {
    char* name;
    char** desc;
    size_t n_desc;
    char* metadata_json;     // reserved
} manifest_cmd_group_t;

// One terminal-action flag (`@render` / `@with`) on a parent command.
// `short_flag`, `long_flag` and `is_default` avoid the C keywords the
// corresponding Rust fields use.
typedef struct {
    char short_flag;         // 0 when there is none
    char* long_flag;
    char* entry;             // synthesized internal command carrying the action
    char* description;
    bool render;
    bool is_default;
    uint8_t kind;            // 0 value, 1 gather, 2 stream, 3 fold
} manifest_terminal_t;

typedef struct {
    char* name;
    bool is_pure;
    uint32_t mid;
    size_t pool_index;
    size_t* needed_pools;
    size_t n_needed_pools;
    char** desc;
    size_t n_desc;
    manifest_arg_t* args;
    size_t n_args;
    manifest_return_t ret;
    manifest_constraint_t* constraints;
    size_t n_constraints;
    morloc_expression_t* expr;
    char* group;
    char* metadata_json;     // reserved
    manifest_terminal_t* terminals;
    size_t n_terminals;
    // True for synthesized internal commands (e.g. `@render` entries):
    // hidden from /discover but still callable by name.
    bool internal;
    // True when the command streams its output.
    bool streams;
} manifest_command_t;

typedef struct {
    char* stype;             // `type` is a C keyword
    char* host;
    int32_t port;
    char* socket;
    char* metadata_json;     // reserved
} manifest_service_t;

typedef struct {
    char* name;
    manifest_build_t build;
    manifest_pool_t* pools;
    size_t n_pools;
    manifest_command_t* commands;
    size_t n_commands;
    manifest_cmd_group_t* groups;
    size_t n_groups;
    manifest_service_t* service;
    char* metadata_json;        // reserved
    // When true, skip the runtime NUL-in-Str scan at cross-pool
    // boundaries; set via `morloc make --unsafe-skip-null-check`.
    bool unsafe_skip_null_check;
    // The runtime's parsed manifest; opaque to C.
    void* rust;
} manifest_t;

// ========================================================================
// Section 7: Daemon / HTTP / Router types
// ========================================================================

// -- Call types --

typedef struct morloc_call_s {
    uint32_t midx;
    uint8_t** args;
    size_t nargs;
    int owns_args;
} morloc_call_t;

typedef struct language_daemon_s {
    char* socket_path;
    char* tmpdir;
    char* shm_basename;
    shm_t* shm;
    size_t shm_default_size;
    int server_fd;
    uint64_t socket_dev;
    uint64_t socket_ino;
    int socket_hold;
} language_daemon_t;

typedef struct morloc_socket_s {
    char* lang;
    char** syscmd;
    char* socket_filename;
    int pid;
} morloc_socket_t;

// -- Daemon config and request/response --

typedef void (*pool_check_fn_t)(morloc_socket_t* sockets, size_t n_pools);
typedef bool (*pool_alive_fn_t)(size_t pool_index);

// Port sentinel convention:
//   tcp_port / http_port == -1  -> listener not configured
//   tcp_port / http_port ==  0  -> bind ephemeral (OS picks the port);
//                                  daemon_run reads it back with
//                                  getsockname() and emits an stderr
//                                  ready line plus an entry in the
//                                  optional port_file_path JSON.
//   0..=65535 otherwise         -> bind that specific port.
//
// port_file_path is optional. When non-NULL, daemon_run writes a JSON
// document of shape {"http":N|null,"tcp":N|null,"unix":"PATH"|null}
// atomically (tmp + rename) after all listeners are bound. This is the
// race-free discovery channel for orchestrators spawning many daemons
// in parallel.
typedef struct daemon_config_s {
    const char* unix_socket_path;
    int tcp_port;
    int http_port;
    const char* port_file_path;
    pool_check_fn_t pool_check_fn;
    pool_alive_fn_t pool_alive_fn;
    size_t n_pools;
    int eval_timeout;
    // When true, `call` results over the Unix socket / TCP transports are
    // returned as a raw morloc data packet instead of a JSON envelope.
    bool output_packet;
    // zstd preset (0..=9) for `output_packet` results; 0 = no compression.
    unsigned char compression_level;
    // Stops every pool; called when requests outlast the shutdown grace.
    void (*stop_pools_fn)(void);
    // Ends the process at once, from any thread, whatever locks are held.
    void (*emergency_exit_fn)(int);
} daemon_config_t;

typedef enum {
    DAEMON_CALL,
    DAEMON_DISCOVER,
    DAEMON_HEALTH,
    DAEMON_EVAL,
    DAEMON_TYPECHECK,
    DAEMON_BIND,
    DAEMON_BINDINGS,
    DAEMON_UNBIND
} daemon_method_t;

typedef struct daemon_request_s {
    char* id;
    daemon_method_t method;
    char* command;
    char* args_json;
    char* expr;
    char* name;
    // Output projection from `?render=<flag>` on an HTTP `/call`; NULL when absent.
    char* render;
    // Set by the serving front-end's forward to request the raw-media form of an
    // `@mime` return (bytes+mime, base64 on the wire). Direct length-prefixed
    // clients leave it false and receive the JSON `result` field.
    bool media;
    // Select the command's @default action (never together with `render`).
    bool render_default;
} daemon_request_t;

// Error classification for daemon failures. On success, error_kind is
// DAEMON_ERROR_OK (0). On failure, it drives HTTP status mapping in
// handle_http_connection (BAD_REQUEST -> 400, NOT_FOUND -> 404,
// TIMEOUT -> 408, RECOVERING -> 503, INTERNAL -> 500, FAILED -> 500,
// FORBIDDEN -> 403, LIMIT -> 413, REPLY_LIMIT -> 500). The socket
// protocol names it in the error envelope's "class" field.
#define DAEMON_ERROR_OK          0
#define DAEMON_ERROR_BAD_REQUEST 1
#define DAEMON_ERROR_NOT_FOUND   2
#define DAEMON_ERROR_TIMEOUT     3
#define DAEMON_ERROR_RECOVERING  4
#define DAEMON_ERROR_INTERNAL    5
#define DAEMON_ERROR_FAILED      6
#define DAEMON_ERROR_FORBIDDEN   7
#define DAEMON_ERROR_LIMIT       8
#define DAEMON_ERROR_REPLY_LIMIT 9

typedef struct daemon_response_s {
    char* id;
    bool success;
    int error_kind;
    char* result_json;
    char* error;
    // Raw morloc data-packet bytes for the `-f packet` daemon wire (Unix
    // socket / TCP). NULL in JSON mode; when non-NULL the length-prefixed
    // handler writes these bytes verbatim instead of the JSON envelope.
    unsigned char* result_bytes;
    size_t result_len;
    // Media type of a raw-media result in `result_bytes`, or NULL.
    char* mime;
    // The output action that ran ("raw" for the command's own value) when the
    // request selected one, or NULL.
    char* action;
    // True when `result_bytes` hold text: a Str, or a list of Str, in UTF-8.
    bool result_text;
} daemon_response_t;

// -- Router types --

typedef struct router_program_s {
    char* name;
    char* manifest_path;
    manifest_t* manifest;
    pid_t daemon_pid;
    char daemon_socket[sizeof(((struct sockaddr_un*)0)->sun_path)];
    void* state;
} router_program_t;

typedef struct router_s {
    router_program_t* programs;
    size_t n_programs;
    char* fdb_path;
} router_t;

// ========================================================================
// Section 8: Pool types
// ========================================================================

typedef uint8_t* (*pool_dispatch_fn_t)(
    uint32_t mid,
    const uint8_t** args,
    size_t nargs,
    void* ctx
);

typedef struct {
    pool_dispatch_fn_t local_dispatch;
    pool_dispatch_fn_t remote_dispatch;
    void* dispatch_ctx;
    // Release what a dispatch still holds: run on the worker thread once the
    // reply holds the caller's reference and before it is sent; NULL for none.
    void (*release_dispatch)(void);
} pool_config_t;

typedef struct pool_state_s pool_state_t;

// ========================================================================
// Section 9: Arrow types
// ========================================================================

#ifndef ARROW_C_DATA_INTERFACE
#define ARROW_C_DATA_INTERFACE

struct ArrowSchema {
    const char* format;
    const char* name;
    const char* metadata;
    int64_t flags;
    int64_t n_children;
    struct ArrowSchema** children;
    struct ArrowSchema* dictionary;
    void (*release)(struct ArrowSchema*);
    void* private_data;
};

struct ArrowArray {
    int64_t length;
    int64_t null_count;
    int64_t offset;
    int64_t n_buffers;
    int64_t n_children;
    const void** buffers;
    struct ArrowArray** children;
    struct ArrowArray* dictionary;
    void (*release)(struct ArrowArray*);
    void* private_data;
};

struct ArrowArrayStream {
    int (*get_schema)(struct ArrowArrayStream*, struct ArrowSchema* out);
    int (*get_next)(struct ArrowArrayStream*, struct ArrowArray* out);
    const char* (*get_last_error)(struct ArrowArrayStream*);
    void (*release)(struct ArrowArrayStream*);
    void* private_data;
};

#endif // ARROW_C_DATA_INTERFACE

#define ARROW_SHM_MAGIC    0xA770DA7A
#define ARROW_SHM_VERSION  2
// Buffers are laid out a cache line apart within a block, so no two share
// one. What a consumer may rely on absolutely is the block's own
// alignment, which is sixteen -- enough for the widest Arrow word, a
// 128-bit decimal or string view.
#define ARROW_BUFFER_ALIGN 64
#define ARROW_ALIGN_UP(x)  (((x) + ARROW_BUFFER_ALIGN - 1) & ~((size_t)ARROW_BUFFER_ALIGN - 1))

// Flags a table node carries verbatim from ArrowSchema.flags.
#define ARROW_FLAG_DICTIONARY_ORDERED 1
#define ARROW_FLAG_NULLABLE           2
#define ARROW_FLAG_MAP_KEYS_SORTED    4

// A table block: a descriptor table over opaque Arrow buffers. Node 0 is
// the root struct array; the children of node k are the contiguous nodes
// starting at child_index. Buffers are LOCAL (bytes in this block) or
// NULL (the slot the C Data Interface leaves as a null pointer); EXTERN
// is reserved. Every offset is relative to the block start. Consumers
// never walk these directly: arrow_from_shm builds C Data Interface views
// whose buffer pointers point into the block.
#define ARROW_BUF_NULL   0
#define ARROW_BUF_LOCAL  1
#define ARROW_BUF_EXTERN 2

typedef struct arrow_shm_header {
    uint32_t magic;
    uint32_t version;
    uint32_t n_columns;
    uint32_t n_nodes;
    uint64_t n_rows;
    uint64_t total_size;
    uint64_t metadata_offset;
    uint32_t metadata_length;
    uint32_t n_buffers;
    uint32_t nodes_offset;
    uint32_t buffers_offset;
    uint32_t strtab_offset;
    uint32_t strtab_length;
} arrow_shm_header_t;

typedef struct arrow_node_desc {
    int64_t  length;
    int64_t  null_count;
    int64_t  offset;
    int64_t  flags;
    uint32_t format_offset;
    uint32_t name_offset;
    uint32_t metadata_offset;
    uint32_t buffer_index;
    uint32_t n_buffers;
    uint32_t child_index;
    uint32_t n_children;
    uint32_t dictionary_index;
} arrow_node_desc_t;

typedef struct arrow_buffer_desc {
    uint64_t size;
    uint64_t offset;
    uint64_t extern_ref;
    uint32_t kind;
    uint32_t pad;
} arrow_buffer_desc_t;

#if defined(__cplusplus)
static_assert(sizeof(arrow_shm_header_t) == 64, "arrow_shm_header_t must be 64 bytes");
static_assert(sizeof(arrow_node_desc_t) == 64, "arrow_node_desc_t must be 64 bytes");
static_assert(sizeof(arrow_buffer_desc_t) == 32, "arrow_buffer_desc_t must be 32 bytes");
#else
_Static_assert(sizeof(arrow_shm_header_t) == 64, "arrow_shm_header_t must be 64 bytes");
_Static_assert(sizeof(arrow_node_desc_t) == 64, "arrow_node_desc_t must be 64 bytes");
_Static_assert(sizeof(arrow_buffer_desc_t) == 32, "arrow_buffer_desc_t must be 32 bytes");
#endif

// ========================================================================
// Section 10: Slurm / resource types
// ========================================================================

typedef struct resources_s {
    int memory; // in GB
    int time;   // walltime in seconds
    int cpus;
    int gpus;
} resources_t;

// ========================================================================
// Section 11: Function declarations -- Memory / SHM
// ========================================================================

shm_t* shinit(const char* shm_basename, size_t shm_size, ERRMSG);
bool shclose(ERRMSG);
void shm_set_fallback_dir(const char* dir);
void* shmalloc(size_t size, ERRMSG);
bool shfree(absptr_t ptr, ERRMSG);
bool shincref(absptr_t ptr, ERRMSG);
uint64_t morloc_fork_generation(void);
void morloc_exit_if_forked(void);
// FORK-17
void mlc_exit_if_forked_since(uint64_t generation);
void mlc_exit_forked(void);

// -- Parallel helpers (WPOOL, model/runtime/workers.md) -----------------------
//
// morloc_par_run runs span(job, i) once for each i in [0, nspans) claimed
// before a span returns nonzero, on the calling thread and on at most
// min(workers, nspans) - 1 of the process's helper threads. end(job) runs on
// a helper after the spans of each pick, before it leaves the job. Returns
// once no helper is on the job: 0 if every span returned 0, else 1. Neither
// callback may unwind.
typedef int (*morloc_par_span_fn)(void* job, size_t span);
typedef void (*morloc_par_end_fn)(void* job);
int morloc_par_run(size_t nspans, size_t workers, morloc_par_span_fn span, morloc_par_end_fn end, void* job);
// Always 1.
int morloc_par_pool_enabled(void);
// WPOOL-11: the CPUs this process may run on, read at most once a second.
size_t morloc_available_cpus(void);
size_t total_shm_size(void);
absptr_t rel2abs(relptr_t ptr, ERRMSG);

// -- Lock-free per-process volume base table ---------------------------------
//
// libmorloc.so publishes a base+size entry for every SHM volume it has
// mapped into this process. `resolve_region` below reads from the
// table inline, replacing what used to be a mutex-guarded FFI call
// (~100 ns) with an Acquire-load + branch + add (~5 ns). On a miss --
// volume not yet mapped in this process -- it falls through to the
// FFI `rel2abs_extent` which lazily opens the segment and publishes the
// entry. Publication and withdrawal happen inside libmorloc.so's
// `shinit` / `shopen_diag` / `shclose`.
//
// Layout is part of the libmorloc.so ABI:
struct morloc_vol_entry {
    MORLOC_ATOMIC_PTR(void) data_base;   // 0 if slot empty in this process
    MORLOC_ATOMIC_SIZE      data_size;   // valid when data_base != 0
};
extern struct morloc_vol_entry MORLOC_VOL_TABLE[MAX_VOLUME_NUMBER];

#if !defined(__cplusplus)
_Static_assert(sizeof(MORLOC_ATOMIC_PTR(void))   == sizeof(void*),
               "atomic pointer layout mismatch");
_Static_assert(sizeof(MORLOC_ATOMIC_SIZE)        == sizeof(size_t),
               "atomic size_t layout mismatch");
_Static_assert(sizeof(struct morloc_vol_entry)   == 2 * sizeof(void*),
               "morloc_vol_entry layout mismatch");
#endif

// Where a value's relative pointers lead: shared memory when `base` is NULL,
// else an inline packet payload of `len` bytes at `base`, whose relptrs are
// offsets into it. Every resolve names the space and the number of bytes it
// will read, so a malformed value is refused instead of read past its end.
typedef struct morloc_space_s {
    const void* base;
    size_t len;
} morloc_space_t;

static inline morloc_space_t morloc_shm_space(void) {
    morloc_space_t s = { NULL, 0 };
    return s;
}

static inline morloc_space_t morloc_payload_space(const void* base, size_t len) {
    morloc_space_t s = { base, len };
    return s;
}

// Resolve `relptr` in shared memory to `extent` readable bytes.
absptr_t rel2abs_extent(relptr_t ptr, size_t extent, ERRMSG);
// The error a payload resolve reports; always returns NULL.
void* morloc_payload_region_error(relptr_t relptr, size_t extent, size_t len, ERRMSG);

// Resolve `relptr` to `extent` readable bytes in `space`. A shared-memory
// resolve reads the lock-free volume table inline and falls through to the
// FFI `rel2abs_extent` when the volume is not yet mapped in this process.
static inline void* resolve_region(relptr_t relptr, size_t extent, morloc_space_t space, ERRMSG) {
    size_t off = relptr_offset_bits(relptr);
    if (space.base) {
        if (relptr >= 0 && off <= space.len && extent <= space.len - off) {
            return (char*)space.base + off;
        }
        return morloc_payload_region_error(relptr, extent, space.len, errmsg_);
    }
    size_t vol = relptr_vol_idx(relptr);
    void* data_base = MORLOC_ATOMIC_LOAD_ACQ(MORLOC_VOL_TABLE[vol].data_base);
    if (relptr >= 0 && data_base) {
        size_t data_size = MORLOC_ATOMIC_LOAD_RLX(MORLOC_VOL_TABLE[vol].data_size);
        if (off <= data_size && extent <= data_size - off) {
            return (char*)data_base + off;
        }
    }
    return rel2abs_extent(relptr, extent, errmsg_);
}

// Resolve the data of an array of `n` elements of `width` bytes.
static inline void* resolve_array(relptr_t relptr, size_t n, size_t width, morloc_space_t space, ERRMSG) {
    size_t extent;
    // An overflowing length fits nowhere, which the resolve reports.
    if (__builtin_mul_overflow(n, width, &extent)) {
        extent = SIZE_MAX;
    }
    return resolve_region(relptr, extent, space, errmsg_);
}

relptr_t abs2rel(absptr_t ptr, ERRMSG);

// ========================================================================
// Section 12: Function declarations -- Schema
// ========================================================================

// A root that writes `schema` byte for byte; text holding language hints is
// refused (FMT-12).
Schema* parse_schema(const char* schema, ERRMSG);
void free_schema(Schema* schema);
// Parse a pool's compiled schema table: n roots, or NULL with errmsg set.
// A root reads its tree from concrete[i] and writes general[i]. general[i]
// is NULL when it equals concrete[i]; a NULL general means every one does.
Schema* const* mlc_parse_schema_table(const char* const* concrete, const char* const* general, size_t n, ERRMSG);
// Free a table mlc_parse_schema_table returned, with its n roots.
void mlc_free_schema_table(Schema* const* table, size_t n);
// The text a root writes; NULL for a part.
const char* mlc_schema_text(const Schema* schema);
// Narrow a double to the nearest float: 0 on success, -1 when a finite value
// lies beyond the float range (a plain C conversion is then undefined).
int morloc_f32_from_f64(double v, float* out);

// Inline helpers used by language extensions (pymorloc.c, rmorloc.c)
#define ALIGN_UP(x, align) (((x) + (align) - 1) & ~((size_t)(align) - 1))

// ========================================================================
// Section 14: Function declarations -- Packets
// ========================================================================

// True iff `n` bytes hold a packet header and the payload that header claims.
static inline bool morloc_packet_fits(const uint8_t* packet, size_t n) {
    if (n < sizeof(morloc_packet_header_t)) return false;
    const morloc_packet_header_t* h = (const morloc_packet_header_t*)packet;
    size_t room = n - sizeof(morloc_packet_header_t);
    return (size_t)h->offset <= room && h->length <= room - (size_t)h->offset;
}
bool packet_is_ping(const uint8_t* packet, ERRMSG);
bool packet_is_local_call(const uint8_t* packet, ERRMSG);
bool packet_is_remote_call(const uint8_t* packet, ERRMSG);
size_t morloc_packet_size(const uint8_t* packet, ERRMSG);
uint8_t* morloc_dup_packet(const uint8_t* packet, absptr_t* block_out, ERRMSG);
uint8_t* return_ping(const uint8_t* packet, ERRMSG);
uint8_t* make_standard_data_packet(relptr_t ptr, const Schema* schema);
uint8_t* make_arrow_data_packet(relptr_t ptr, const Schema* schema);
// SHM-13: the block a received data packet names by reference, checked; NULL
// for a packet that names none, and NULL with errmsg set for one that may
// not be read. The only way a binding resolves a received reference.
absptr_t mlc_packet_block(const uint8_t* packet, ERRMSG);
// SHM-13: the block a pool's tracker may release for a packet it has
// finished with; NULL for a packet that names none or may not be read.
absptr_t mlc_tracked_block(const uint8_t* packet);
uint8_t* make_data_packet_from_flat(const uint8_t* flat, size_t flat_size, const Schema* schema);
// Returns 1 iff `path` names a file whose first 32 bytes parse as a
// morloc packet header with `cmd_type = STREAM`. 0 otherwise. Used by
// per-language pool `_get_value` implementations to detect stream
// indirection targets (nexus emits FILE+DATA for stream files, and
// the language runtime discriminates here whether to slurp via
// get_morloc_data_packet_value or iterate via mlc_open_finished_istream/mlc_next).
int32_t file_is_stream_packet(const char* path);
uint8_t* make_fail_packet(const char* failure_message);
uint8_t* make_pipe_closed_packet(const char* failure_message);
bool morloc_packet_is_pipe_closed(const uint8_t* packet);
bool morloc_packet_is_conversion_failure(const uint8_t* packet);
// Record that a value could not be converted between languages: the call this
// thread is answering then fails, past every @try (FAIL-7).
bool morloc_note_conversion_failure(const char* message);
bool morloc_quiet_conversions(bool quiet);
bool morloc_serves_request(void);
char* get_morloc_data_packet_error_message(const uint8_t* data, ERRMSG);
uint8_t* get_morloc_data_packet_value(const uint8_t* data, const Schema* schema, ERRMSG);

// Cross-pool NUL-in-Str guard. Walks a schema-typed voidstar and returns a
// heap description of the first String slot holding an interior NUL, or NULL
// when there is none. The caller frees the result.
//
// `space` is where the value's relative pointers lead (see morloc_space_t).
//
// Only called where the compiler emitted a check -- codegen knows the
// receiving language and whether the type carries a Str, so a language that
// tolerates NULs, or a type with no strings in it, costs nothing at all. The
// MORLOC_NULL_CHECK=off opt-out is handled inside, so every binder inherits
// it without repeating the probe.
char* morloc_first_null_in_value(
    const void* voidstar,
    const Schema* schema,
    morloc_space_t space);

// The offset of the first byte of a Str body that is not valid UTF-8, or -1
// when it is valid or the check is off (FMT-10).
int64_t mlc_utf8_check(const uint8_t* bytes, size_t len);

uint8_t* make_morloc_local_call_packet(uint32_t midx, const uint8_t* const* arg_packets, size_t nargs, ERRMSG);
morloc_call_t* read_morloc_call_packet(const uint8_t* packet, ERRMSG);
void free_morloc_call(morloc_call_t* call);
int print_morloc_data_packet(const uint8_t* packet, const Schema* schema, ERRMSG);
uint8_t* make_data_packet_auto(void* voidstar, relptr_t relptr, const Schema* schema, ERRMSG);
uint8_t* make_inline_data_packet(void* voidstar, const Schema* schema, ERRMSG);
void* read_voidstar_binary(const uint8_t* blob, size_t blob_size, const Schema* schema, ERRMSG);

// ========================================================================
// Section 15: Function declarations -- Printing / output
// ========================================================================

// Returns: 0 = ok, 1 = error (see errmsg), 2 = downstream pipe closed
// (BrokenPipe on write). On 2, errmsg is NOT set; caller should exit with
// 141 (128 + SIGPIPE) to match conventional CLI behavior.
// `writer` is a writer schema (WIRE-13) of `schema`, or NULL for the
// default forms.
int32_t print_voidstar(const void* voidstar, const Schema* schema, const char* writer, bool keep_null, ERRMSG);
int32_t pretty_print_voidstar(const void* voidstar, const Schema* schema, const char* writer, bool keep_null, ERRMSG);
int32_t print_arrow_as_json(const void* data, ERRMSG);
int32_t print_arrow_as_table(const void* data, ERRMSG);
char* voidstar_to_json_string(const void* voidstar, const Schema* schema, ERRMSG);
char* voidstar_to_written_json(const void* voidstar, const Schema* schema, const char* writer, ERRMSG);

// ========================================================================
// Section 16: Function declarations -- Daemon / socket communication
// ========================================================================

// Settings read through libmorloc (model/runtime/env.md ENV-2): whether
// MORLOC_TRACE names `topic`, and MORLOC_R_GC_BUDGET_BYTES.
int morloc_trace_enabled(const char* topic);
uint64_t morloc_r_gc_budget_bytes(void);

// Parent death: a process the nexus starts ends its process group when the
// nexus ends. `guard` watches from a thread; a process with a loop of its own
// takes the descriptor from `adopt` (-1 if none), polls it, and calls
// `teardown` at end of file.
int morloc_lifeline_adopt(void);
void morloc_lifeline_guard(void);
// The number of threads in this process, or -1 if it cannot be read.
long morloc_thread_count(void);
// Fork a worker, refusing (-2, child never runs) unless this process had one
// thread at the fork; -1 with *error set if the fork failed.
pid_t morloc_fork_worker(long* threads_at_fork, int* error);
// Shared-memory references this process holds, net of those it handed on.
// Held references plus stream file locks: a worker retires only at zero.
// Record a language's view of a block it holds a reference on, under a key,
// so a forked child keeps the block while it lives; forget it on release.
void morloc_view_held(const void* block, const void* key);
void morloc_view_released(const void* key);
// Release the references of leases whose forked holder is gone (rate-limited).
// Remove the current namespace's leases kept outside the run directory.
void morloc_remove_leases(void);
// Release every free lease and remove the temp directories of processes
// that are gone, now.
void morloc_reclaim_all(void);
// Remove this process's temp directory (a retiring worker's).
// The temp root of the run whose directory is run_dir (user_tmpdir: the
// user's --tmpdir, or NULL), as a malloc'd string the caller frees.
char* morloc_run_temp_root(const char* run_dir, const char* user_tmpdir);
// True once a daemon request handler panicked; the daemon then shuts down
// and exits as failed.
bool morloc_daemon_worker_panicked(void);
void morloc_daemon_fail(void);
void morloc_install_panic_hook(void (*exit_fn)(void));
void morloc_set_panic_classifier(bool (*classify)(const uint8_t* file, size_t len));
void morloc_daemon_remove_endpoints(void);
bool morloc_panic_decide(const uint8_t* file, size_t file_len, const uint8_t* line, size_t line_len, bool fatal);
uint8_t morloc_catch_scope(uint8_t kind);
void morloc_panic_caught(void);
const char* morloc_lifeline_child_env(int* read_fd);

void close_socket(int socket_id);
void close_daemon(language_daemon_t** daemon_ptr);
uint8_t* stream_from_client(int client_fd, ERRMSG);
uint8_t* send_and_receive_over_socket(const char* socket_path, const uint8_t* packet, ERRMSG);
size_t send_reply_to_foreign_server(int client_fd, uint8_t* packet, void (*release)(void), ERRMSG);

// Daemon event loop and dispatch.
// False when a request was still running at exit: the caller must then
// exit without unmapping shared memory or freeing what the request uses.
bool daemon_run(daemon_config_t* config, manifest_t* manifest,
                morloc_socket_t* sockets, size_t n_pools,
                const char* shm_basename);
daemon_response_t* daemon_dispatch(manifest_t* manifest,
                                   daemon_request_t* request,
                                   morloc_socket_t* sockets,
                                   const char* shm_basename);
daemon_request_t* daemon_parse_request(const char* json, size_t len, ERRMSG);
void daemon_free_request(daemon_request_t* req);
void daemon_free_response(daemon_response_t* resp);

// Binding store (public types only; internal hash table functions are Rust-side).

// ========================================================================
// Section 17: Function declarations -- Router
// ========================================================================

router_t* router_init_explicit(const char* fdb_path, const char* const* names,
                               size_t n_names, ERRMSG);
daemon_response_t* router_forward(router_t* router, const char* program,
                                  daemon_request_t* request, ERRMSG);
void router_terminate_children(router_t* router);

// ========================================================================
// Section 18: Function declarations -- Pool
// ========================================================================

int pool_main(int argc, char** argv, pool_config_t* config);

// A pool whose workers are forked processes (Python, R). The language gives
// how to fork (NULL: morloc_fork_worker), how a worker loads its sources, how
// it serves one accepted connection (and closes it), if its workers retire
// when idle what it releases first (NULL: they never retire), and what it
// flushes before a worker exits. A non-zero status from worker_init or serve
// ends the worker with that status.
typedef struct morloc_fork_pool_s {
    const char* lang;
    void* ctx;
    pid_t (*fork)(void* ctx);
    int (*worker_init)(void* ctx);
    int (*serve)(int client_fd, void* ctx);
    void (*before_retire)(void* ctx);
    void (*worker_exit)(void* ctx, int status);
} morloc_fork_pool_t;

// Run the pool until it is stopped or a worker ends without retiring; the
// process's exit status. Workers never return from it.
int morloc_fork_pool_run(const char* socket_path, const char* tmpdir,
                         const char* shm_basename, const morloc_fork_pool_t* cfg);
// Report a fatal signal with the manifold the faulting thread was executing
// (`current_frame` returns it as a pointer and byte length, or NULL), then
// die of the signal. Installed once per pool process.
void morloc_install_crash_handler(const char* lang,
                                  const char* (*current_frame)(size_t* len));

// ========================================================================
// Section 19: Function declarations -- Arrow
// ========================================================================

// Move a C Data Interface struct array into a fresh SHM block. Takes
// ownership of `array` (its release callback runs once the copy is made);
// `schema` is only read. The typed form additionally casts declared columns
// to their declared types, refuses nulls in non-optional columns, and
// orders declared columns first. Returns RELNULL with ERRMSG set on error.
relptr_t arrow_to_shm(struct ArrowArray* array, const struct ArrowSchema* schema, ERRMSG);
relptr_t arrow_to_shm_typed(struct ArrowArray* array, const struct ArrowSchema* schema,
                            const Schema* declared, ERRMSG);
// As arrow_to_shm_typed for a C stream interface producer: every batch the
// stream yields is concatenated into one table. Takes ownership of the
// stream (releasing it when drained).
relptr_t arrow_stream_to_shm_typed(struct ArrowArrayStream* stream, const Schema* declared, ERRMSG);
// Check a block against the morloc column schema it is received under:
// every declared column present with an acceptable physical type, and no
// nulls or nullable flag on a column declared non-optional. 0 on success.
int arrow_validate(const arrow_shm_header_t* header, const Schema* schema, ERRMSG);
// Record a block this pool received so a table returned unchanged is passed
// through with a fresh reference instead of a copy; forget them where the
// pool releases its received blocks. MORLOC_TEST_ARROW_BORROW=off disables the
// pass-through entirely.
int arrow_from_shm_owned(const arrow_shm_header_t* header, int acquire,
                         struct ArrowSchema* out_schema,
                         struct ArrowArray* out_array, ERRMSG);
size_t arrow_live_view_bytes(void);
int arrow_from_shm(const arrow_shm_header_t* header,
                   struct ArrowSchema* out_schema,
                   struct ArrowArray* out_array, ERRMSG);

// ========================================================================
// Section 20: Function declarations -- Cache
// ========================================================================

// Per-pool source fingerprint, parsed once from _MORLOC_POOL_HASH at
// first call and cached. Returns 0 when the env var is absent. The
// pool's cache wrap mixes this into every cache key so editing the
// morloc source (or any declared hash-include file) invalidates every
// stale entry from this pool.
uint64_t morloc_pool_hash(void);

// Counters consumed by the run summary (Stage 4). Each event is
// independent: a `record_miss` followed by a successful compute and
// store fires `record_store` as well.
void morloc_cache_record_hit(void);
void morloc_cache_record_miss(void);
void morloc_cache_record_store(void);

// Compute the cache key from a manifold id and N byte slices, one per
// argument's content (resolved through the schema so SHM-backed packets
// hash their actual values, NEVER raw relptr bits). The seed chain
// mixes in pool_hash (read once from _MORLOC_POOL_HASH) so source edits
// invalidate cache entries. Each `arg_schemas[i]` is the non-null schema
// of `arg_packets[i]`; on a null schema the function returns 0 and sets
// *errmsg.
uint64_t morloc_cache_key_compute(
    uint32_t midx,
    const uint8_t* const* arg_packets,
    const Schema* const* arg_schemas,
    size_t n_args,
    ERRMSG
);

// Look up a cached result packet under <label>/<key>.packet. Returns
// heap bytes (caller frees with free()) and writes the byte length to
// *size_out on hit. NULL on miss (not an error) or on I/O failure
// (errmsg set). Does NOT call morloc_cache_record_hit() -- the wrap
// records hits/misses explicitly so the dispatch-loop and call_cached
// paths attribute their own results.
uint8_t* morloc_cache_lookup(uint64_t key, const char* label, size_t* size_out, ERRMSG);

// Store the value carried by a packet under <label>/<key>.packet,
// materializing the packet to a self-contained form before writing so SHM-backed (PACKET_SOURCE_RPTR) and file-backed
// (PACKET_SOURCE_FILE) payloads survive across processes. `schema` is
// the root describing the packet payload, whose text the entry carries
// (a part is a defect that ends the process); on materialization failure
// the store fails and *errmsg is set. Atomic write. Returns true on
// success. Does NOT call morloc_cache_record_store().
bool morloc_cache_store(
    uint64_t key,
    const char* label,
    const uint8_t* data,
    size_t size,
    const Schema* schema,
    ERRMSG
);

// Debug trace (`morloc make --debug`). A manifold's catch block records its
// args: `packets[i]` with the root `schemas[i]` of its type (a null or a
// part is recorded as a failed serialize). Never throws.
void morloc_debug_record_frame(
    uint32_t midx,
    const char* name,
    const char* srcloc,
    const char* lang,
    const uint8_t* const* packets,
    const Schema* const* schemas,
    size_t n
);
char* morloc_debug_drain_frames(void);
void morloc_debug_flush_dispatch(void);

// ========================================================================
// Section 21: Function declarations -- CLI / argument parsing
// ========================================================================

argument_t* initialize_positional(char* value);
argument_t* initialize_unrolled(size_t size, char* default_value, char** fields, char** default_fields);
void free_argument_t(argument_t* arg);
uint8_t* parse_cli_data_argument(uint8_t* dest, const argument_t* arg, const Schema* schema, ERRMSG);
// One command-line token read as an argument of `schema` would be, as
// JSON text the caller frees.
char* cli_token_to_json(const char* token, const Schema* schema, ERRMSG);
// Variadic-list assembly entry point (matches `--' @many` in the
// nexus manifest). Parses N CLI argument_t's into a single packet
// wrapping a morloc list whose element schema is the list schema's
// inner type. Each element goes through the same source classifier
// (inline JSON / file / stdin) as parse_cli_data_argument, so binary
// payloads (morloc voidstar, arrow IPC) are accepted per
// element without JSON conversion.
uint8_t* parse_cli_data_argument_list(
    uint8_t* dest, const argument_t* const* args, size_t n,
    const Schema* list_schema, ERRMSG);
void* load_morloc_data_file(const char* path, uint8_t* data, size_t data_size, const Schema* schema, ERRMSG);

// ========================================================================
// Section 22: Function declarations -- Expression evaluation
// ========================================================================

absptr_t morloc_eval(
    morloc_expression_t* expr, Schema* return_schema,
    uint8_t** arg_voidstar, Schema** arg_schemas, size_t nargs, ERRMSG);

// ========================================================================
// Section 23: Function declarations -- Manifest
// ========================================================================

manifest_t* parse_manifest(const char* text, ERRMSG);
morloc_expression_t* build_manifest_expr(const char* json_str, ERRMSG);

// ========================================================================
// Section 24: Function declarations -- Intrinsics
// ========================================================================

int mlc_save_json(const void* data, const Schema* schema, int64_t level, const char* path, ERRMSG);
// @save voidstar: produces a morloc data packet. When level > 0 the
// packet's payload is zstd-compressed and the header carries
// PACKET_COMPRESSION_ZSTD; level == 0 writes uncompressed (legacy shape).
int mlc_save_voidstar(const void* data, const Schema* schema, int64_t level, const char* path, ERRMSG);
void* mlc_load(const char* path, const Schema* schema, ERRMSG);
char* mlc_hash(const void* data, const Schema* schema, ERRMSG);
int mlc_narrow_check(const void* data, const Schema* src, const Schema* dst, ERRMSG);
char* mlc_show(const void* data, const Schema* schema, ERRMSG);
// @eq / @le: -1, 0 or 1 as `a` orders before, with or after `b`.
int mlc_compare(const void* a, const void* b, const Schema* schema, ERRMSG);
void* mlc_read(const char* json_str, const Schema* schema, ERRMSG);

// -- Stream-handle intrinsics ---------------------------------------------
// Open `path` as an IFile whose file must store `schema`. Returns the
// handle, or -1 with errmsg set. Every schema a stream open takes is a
// root, a compiled table entry, whose text a writer writes.
int64_t mlc_open_ifile(const Schema* schema, const char* path, ERRMSG);
// The status a pool exits with on a defect or an error nothing handled (PANIC-1).
#define MORLOC_PANIC_EXIT_STATUS 70
// A pool's defect exit calls this first: when `msg` says shared memory was
// lost, the process ends with status 71 instead (SHM-17, PANIC-14).
void morloc_exit_if_shared_memory_lost(const char* msg);
// End this process with `status`, and with it the run when the run is one
// process (SOLO-14).
void morloc_end_process(int32_t status);
// Close any open handle, bumping its registry slot's generation.
// Returns 0 on success, non-zero on failure.
int32_t mlc_close(int64_t handle, ERRMSG);
// Read a file's schema string without opening it as a typed handle.
// Caller frees the returned C string.
char* mlc_fschema(const char* path, ERRMSG);
// One runtime arg to mlc_ifile_walk. `has` encodes presence (0 = absent /
// use default, 1 = use `value`). `value` carries the i64 payload (an
// index for `.[]` steps, one of start/stop/step for `.[:]` steps).
// Field steps consume no args; bracket-index consumes 1; bracket-slice
// consumes 3. Args appear in DFS order matching the path.
typedef struct {
    uint8_t has;
    uint8_t _pad[7];
    int64_t value;
} mlc_ifile_walk_arg;
// Unified IFile pattern walker. The `path` string encodes a walk-step
// chain:
//   .<int>   - tuple/record-index field step
//   .<name>  - record-field-key step
//   .[]      - bracket-index leaf  (consumes 1 arg)
//   .[:]     - bracket-slice leaf  (consumes 3 args)
// Returns a fresh SHM voidstar block holding the materialized value.
// Caller frees via shfree. Errors propagate through errmsg.
void* mlc_ifile_walk(int64_t handle,
                     const char* path,
                     const mlc_ifile_walk_arg* args,
                     uint64_t n_args,
                     ERRMSG);
// Total element count of an IFile (`length f`). Returns -1 on error.
// Errors cleanly when the IFile's value type is not a list.
int64_t mlc_ifile_length(int64_t handle, ERRMSG);

// -- Cross-pool handle wire codec -----------------------------------------
//
// Stream handles are slot ids in a process-local registry. To cross a
// pool boundary the sender's bridge writes the handle's path (and kind)
// on the wire; the receiver's bridge re-opens that path in its own
// registry and binds a fresh local handle. Each pool owns its own fd +
// mmap and is responsible for closing its own slot (typically via the
// arena that recorded it).

// Length of the path string a handle would pack to, without allocating
// the string itself. Used by per-language get_shm_size's IFile-array
// sizing pass to size SHM exactly rather than reserve PATH_MAX per
// element. Returns the byte length, or -1 on error.
int64_t mlc_handle_path_len(int64_t handle, ERRMSG);

// Voidstar wire-layout helpers. `dest` is the Array slot in the
// voidstar buffer; `cursor` is the bridge's outer to_voidstar cursor
// (advanced past the path bytes on success). Returns 0 on success.
// On the read side, `space` is where the field's path lives.
int32_t mlc_write_handle_voidstar(int64_t handle, void* dest,
                                  void** cursor, ERRMSG);
// `handle_node` is the node of the argument's schema that types the
// handle; what its file must store is read from it.
int64_t mlc_read_handle_voidstar(const void* arr, morloc_space_t space,
                                 uint8_t kind, const Schema* handle_node, ERRMSG);

// Batched IFile-array helpers. Each acquires the stream registry mutex
// once and walks N handles, instead of N short critical sections through
// the singular helpers above. The bridges' std::vector / list / ndarray
// overloads route IFile arrays through these.
//
// `mlc_handles_path_lens` returns the sum of all handles' path byte
// lengths, or -1 on error. When `out_lens` is non-NULL, the per-handle
// lengths are also written there; sum-only callers may pass NULL.
//
// `mlc_write_handles_voidstar` writes N consecutive Array slots starting
// at `dest`, with `elem_stride` bytes between slots (= sizeof(Array)
// for a packed array). `cursor` is advanced past the concatenated path
// bytes. Returns 0 on success, nonzero on error.
int64_t mlc_handles_path_lens(const int64_t* handles, size_t n,
                              int64_t* out_lens, ERRMSG);
int32_t mlc_write_handles_voidstar(const int64_t* handles, size_t n,
                                   void* dest, size_t elem_stride,
                                   void** cursor, ERRMSG);

// IStream: forward-only file readers.
//
// `mlc_next(handle)` materialises the IStream's current sub-packet into
// a fresh SHM block typed `[a]` (an Array struct, with element + sub-
// allocation bytes following), advances the IStream cursor, and returns
// the AbsPtr to the Array. At EOF the returned Array has `size == 0`
// and `data == RELNULL`; the per-language wrapper surfaces this as the
// language's empty list. On error returns NULL with errmsg set.
//
// `mlc_stream(ifile_handle)` opens a fresh IStream slot bound to the
// same path as the source IFile (independent fd + mmap + cursor). The
// new handle is auto-registered with the current `eval_arena`.
void* mlc_next(int64_t handle, ERRMSG);
int64_t mlc_stream(int64_t ifile_handle, ERRMSG);

// `mlc_next_with(handle, decode, ctx)` is `mlc_next` handing the batch to
// `decode` (never NULL) where it lies instead of copying it into a block: `data` is the
// `[a]` and `space` where its offsets lead. Neither outlives the call. A
// decoder returns 0, or nonzero having kept its own error; it must not
// unwind out of the call. Returns 0 when `decode` read the batch, 1 when it
// failed, -1 with errmsg set when the runtime failed, before the decoder ran
// or after it succeeded; the batch is consumed either way (SLOT-25).
typedef int32_t (*mlc_next_decode_fn)(void* ctx, const void* data, morloc_space_t space);
int32_t mlc_next_with(int64_t handle, mlc_next_decode_fn decode, void* ctx, ERRMSG);

// `mlc_ifile_slice_with(handle, bounds, on_begin, decode, ctx)` is the
// unit-step slice `.[start:stop]` of an IFile (`bounds[0]`, `bounds[1]`)
// handed to `decode` one piece per sub-packet it spans, in order, after
// `on_begin` got the slice's length; each piece is an `[a]` decoded as for
// `mlc_next_with`. Returns as `mlc_next_with`; a failing callback ends the
// slice (SLOT-25).
typedef int32_t (*mlc_slice_begin_fn)(void* ctx, uint64_t n);
int32_t mlc_ifile_slice_with(int64_t handle, const mlc_ifile_walk_arg* bounds,
    mlc_slice_begin_fn on_begin, mlc_next_decode_fn decode, void* ctx, ERRMSG);

// `mlc_next_frame(handle, eof)` reads the next sub-packet of a file-backed
// IStream like `mlc_next`, but tells the end of the stream apart from an
// empty sub-packet: at the end it returns NULL and sets `*eof` to 1.
void* mlc_next_frame(int64_t handle, int32_t* eof, ERRMSG);

// `mlc_stream_layout(handle)` returns the per-sub-packet layout of an IFile
// as a fresh SHM voidstar `Array<Tuple3<U64,U64,U64>>`: one
// (element_offset, element_count, uncompressed_size) triple per sub-packet.
// A DATA packet yields a single triple; an empty stream an empty Array.
// The per-language wrapper deserialises via from_voidstar. Error -> NULL.
void* mlc_stream_layout(int64_t handle, ERRMSG);

// OStream: forward-only file writers.
//
// `mlc_open_ostream(schema, path)` is the typed-open path for
// `@open path :: <IO> (OStream T)`; `schema` is the root of `[T]`. The runtime creates the file
// (O_CREAT|O_EXCL), flock'-acquires it, writes the stream header with
// the schema metadata block, and returns a fresh OSTREAM slot handle.
//
// `mlc_write(level, handle, payload_voidstar)` writes one sub-packet
// of element-list type [T]. `payload_voidstar` points to a SHM Array
// struct (the user's `[T]` value materialised by the bridge's
// `to_voidstar<vector<T>>`). `level` is the zstd compression level (0
// = uncompressed); the first @write fixes the level for the file's
// lifetime, subsequent writes must match.
//
// `mlc_append(schema, path)` opens an existing OStream file for
// append: forward-scans to find the last complete sub-packet, truncates
// any partial trailing bytes, re-opens with append semantics, and
// returns a fresh OSTREAM handle whose cursor sits at the resume offset.
// The schema must match the file's stored schema (mismatches error
// before any bytes are written).
//
// `mlc_concat(paths, n_paths, dest)` concatenates a sequence of stream
// files via sendfile, exploiting the stream-packet concat invariant.
// The dest file is created with a merged final footer.
int64_t mlc_open_ostream(const Schema* schema, const char* path, ERRMSG);
// `mlc_open_istream(schema, path)` is the typed-open path for
// `@open path :: <IO> (IStream T)`. Like the OStream entry the codegen
// threads the element schema for T. A real file reads its schema off
// disk; the `/dev/stdin` sentinel routes to the nexus stdin RPC channel,
// declaring the schema so the nexus guards the incoming stream, and
// rejecting an IFile open of stdin (a pipe is not seekable).
int64_t mlc_open_istream(const Schema* schema, const char* path, ERRMSG);
// As mlc_open_istream, for a whole-list argument: a file without a final
// footer is refused (SLOT-29).
int64_t mlc_open_finished_istream(const Schema* schema, const char* path, ERRMSG);
int64_t mlc_open_channel(const Schema* schema, ERRMSG);
bool mlc_settle(int64_t handle, ERRMSG);
bool mlc_spawn(const char* socket_path, uint32_t mid, const uint8_t* const* args, size_t nargs, int64_t handle, ERRMSG);
// @stdin / @stdout / @stderr intrinsics -- open implied. The nexus is the
// sole owner of fd 0/1/2; these register slots that route mlc_next /
// mlc_write through the pool-nexus RPC socket. At most one open per
// stdio kind per nexus (enforced by CAS in the shared registry).
int64_t mlc_open_stdin (const Schema* schema, ERRMSG);
int64_t mlc_open_stdout(const Schema* schema, ERRMSG);
int64_t mlc_open_stderr(const Schema* schema, ERRMSG);
// Reclaim any stdio singleton claim this pool dispatch left open (e.g. an
// exception unwound past @close). Each pool language calls this after a
// dispatch returns so a leaked claim does not wedge the next open. Cheap
// on the no-stdio path (a single thread-local read).
void mlc_reclaim_stdio_after_dispatch(void);
int32_t mlc_write(int64_t level, int64_t handle,
                  const void* payload_voidstar, ERRMSG);
// SLOT-36: an in-place @write batch. `mlc_write_begin` returns 0 when the
// batch is open, MLC_WRITE_FALLBACK when it is written with `mlc_write`
// instead, or the codes of mlc_write. An element is placed with its exact
// portable size; offsets inside its room are relative to `base` and
// alignment is taken from `origin`. `reached` is where the previous room's
// encoding ended. Under the MLC_WRITE_NOWAIT flag, a placement that would
// wait for queue room places nothing and returns MLC_WRITE_WOULD_BLOCK;
// the binding then calls `mlc_write_wait` and places again (SLOT-37).
#define MLC_WRITE_FALLBACK 3
#define MLC_WRITE_NOWAIT 1
#define MLC_WRITE_WOULD_BLOCK 4
typedef struct mlc_room_s {
    uint8_t* slot;
    uint8_t* data;
    uint8_t* end;
    uint8_t* base;
    uint8_t* origin;
} mlc_room_t;
int32_t mlc_write_begin(int64_t level, int64_t handle, int32_t flags, ERRMSG);
int32_t mlc_write_place(uint64_t size, const uint8_t* reached, mlc_room_t* room, ERRMSG);
int32_t mlc_write_place_run(uint64_t k, const uint8_t* reached, uint8_t** slots, uint64_t* placed, ERRMSG);
int32_t mlc_write_wait(const uint8_t* reached, ERRMSG);
int32_t mlc_write_commit(const uint8_t* reached, ERRMSG);
// SLOT-36, SLOT-37: place one leaf element (a Str, an array of fixed-width
// numbers, or an array of an alphabet) from the n elements at `src`. `*end`
// is where the room ends: pass it as `reached`. MLC_PLACE_VALID_TEXT says a
// Str is known UTF-8. MLC_WRITE_NOT_TEXT (a Str) or MLC_WRITE_NOT_SYMBOL
// (an alphabet), with `*bad` the offset of the first bad byte, means the
// batch was aborted.
#define MLC_PLACE_VALID_TEXT 2
#define MLC_WRITE_NOT_TEXT 5
#define MLC_WRITE_NOT_SYMBOL 6
int32_t mlc_write_place_bytes(const uint8_t* src, uint64_t n, uint32_t flags, const uint8_t* reached,
                              const uint8_t** end, int64_t* bad, ERRMSG);
// SLOT-36: place one element that is a list of k leaves, each written from
// its n elements at `data`, as mlc_write_place_bytes writes one leaf. On
// MLC_WRITE_NOT_TEXT or MLC_WRITE_NOT_SYMBOL, `*bad_piece` is the leaf and `*bad` the offset of its
// first bad byte, and the batch was aborted.
typedef struct mlc_piece_s {
    const uint8_t* data;
    uint64_t n;
} mlc_piece_t;
int32_t mlc_write_place_pieces(const mlc_piece_t* pieces, uint64_t k, uint32_t flags, const uint8_t* reached,
                               const uint8_t** end, int64_t* bad_piece, int64_t* bad, ERRMSG);
void mlc_write_abort(void);
bool mlc_write_open(void);
int64_t mlc_append(const Schema* schema, const char* path, ERRMSG);
int32_t mlc_concat(const char* const* paths, size_t n_paths,
                   const char* dest, ERRMSG);
// `mlc_flush(handle)` forces any elements buffered for an OStream to
// be written as a sub-packet now (instead of waiting for the buffer
// to fill or for @close). No-op when the buffer is empty.
int32_t mlc_flush(int64_t handle, ERRMSG);

// Write the list `batch` as one element of a stream of lists, and flush it
// (FOLD-9). Returns as mlc_write does.
int32_t mlc_put_batch(int64_t handle, const void* batch, ERRMSG);

// Why the `n` names cannot name the fields of the record `schema` (WIRE-17),
// as a message the caller frees, or NULL when they can.
char* mlc_record_names_problem(const Schema* schema, const char* const* names, size_t n);

// `mlc_tell()` returns the number of elements written to the process's
// @stdout OStream so far (its element_count), or 0 if none is open. Used by
// @tell to thread the per-batch element offset into a with:/render: handler.
uint64_t mlc_tell(ERRMSG);

// `mlc_tmpfile()` creates a fresh empty file in the morloc tmpdir, registers
// it for removal when the pool call ends, and returns its path (caller frees
// the returned string). Used by the whole-list with:/render: gather.
char* mlc_tmpfile(ERRMSG);

// `mlc_unlink_tmp(path)` unlinks a temp file created by mlc_tmpfile in this
// call and drops it from the registry. Errors (returns non-zero, sets errmsg)
// if the path was not a registered temp file -- @close is not a general
// file-removal tool.
int32_t mlc_unlink_tmp(const char* path, ERRMSG);

// ------------------------------------------------------------------------
// The fork side (model/runtime/side.md): an in-pool accumulator's record,
// through which a forked child's batches reach it. Each returns -1 (or
// NULL) on error.

// A new gather entry holding `native`, the container mlc_side_with_native
// gives its function.
int64_t mlc_side_new(void* native, ERRMSG);

// 1 when a gather's put holds its batch natively, 0 when it goes to the
// side file. A put that then finds the side route reports it.
int32_t mlc_side_route(int64_t id, ERRMSG);

// 1 after `f(native, arg)` ran under the entry lock (SIDE-5), 0 when the
// batch goes to the side file instead. A fold's entry puts natively in its
// owner in every state but taken (FOLD-1). `is_fold` names the fold in an
// error that finds no entry.
int32_t mlc_side_with_native(int64_t id, int32_t is_fold,
                             void (*f)(void* native, void* arg), void* arg, ERRMSG);

// Write a batch to the side file. Returns 0 on success. A NULL schema (a
// batch with no wire form) poisons the file, so the take fails, and fails.
int32_t mlc_side_put(int64_t id, const Schema* schema, const void* value, ERRMSG);

// End the entry in its owner; a reader over the side batches, in order.
void* mlc_side_take(int64_t id, ERRMSG);

// The next side batch as a fresh SHM value, or NULL with *eof set.
void* mlc_side_next(void* reader, const Schema* schema, int32_t* eof, ERRMSG);

void mlc_side_reader_free(void* reader);

// End an entry without reading it.
void mlc_side_drop(int64_t id);

// Native fold slots (model/runtime/fold.md). Values are the binding's own
// pointers; the runtime never reads them.

// A fold entry; `fresh(ctx)` makes a slot's first value (FOLD-6) under the
// entry lock.
int64_t mlc_fold_new(void* ctx, void* (*fresh)(void* ctx), ERRMSG);

// FOLD-1 phase one: 1 with this thread's value checked out (*fresh set when
// `fresh` just made it), 0 when the batch goes to the side file.
int32_t mlc_fold_checkout(int64_t id, void** value, int32_t* fresh, ERRMSG);

// FOLD-1 phase three. Returns 0 once stored; on error the caller keeps
// `value`.
int32_t mlc_fold_store(int64_t id, void* value, ERRMSG);

// FOLD-4: this thread's checked-out step failed.
void mlc_fold_failed(int64_t id);
// SIDE-12: a put into a gather, fold or stream handle raised.
void mlc_sink_failed(int64_t h);

// FOLD-2..4: seal and end the fold. *values (free with free()) holds every
// stored value, the caller's to release, even on error. Returns the reader
// over the side batches, or NULL on error.
void* mlc_fold_take(int64_t id, void*** values, size_t* n, ERRMSG);

// End a fold unread; its stored values as for mlc_fold_take.
void mlc_fold_drop(int64_t id, void*** values, size_t* n);

// ========================================================================
// Section 25: Function declarations -- Slurm
// ========================================================================

uint8_t* remote_call(
    int midx,
    const char* socket_basename,
    const char* cache_path,
    const resources_t* resources,
    const uint8_t* const* arg_packets,
    size_t nargs,
    ERRMSG);

// ========================================================================
// Section 26: Function declarations -- Utility
// ========================================================================

void hex(const void* ptr, size_t size);
uint8_t* read_binary_file(const char* filename, size_t* file_size, ERRMSG);

// ========================================================================
// Section 27: Function declarations -- JSON reader
// ========================================================================

uint8_t* read_json_with_schema(uint8_t* voidstar, char* json_data, const Schema* schema, ERRMSG);

#ifdef __cplusplus
}
#endif

#endif // __MORLOC_H__
