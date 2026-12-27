#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <R.h>
#include <Rinternals.h>
#include <Rdefines.h>
#include <R_ext/Arith.h>
#include <R_ext/Riconv.h>
#include <Rversion.h>

#include <math.h>
#include <stdint.h>
#include <stdbool.h>
#include <langinfo.h>

// Every switch over a serial type names each kind, so a new kind cannot
// fall into a default written before it existed.
#pragma GCC diagnostic error "-Wswitch-enum"
#include <strings.h>
#include <stdarg.h>
#include <limits.h>
#include <string.h>
#include <errno.h>
#include <time.h>
#include <fcntl.h>
#include <sys/mman.h>
#include <poll.h>
#include <sys/socket.h>
#include <sys/wait.h>
#include <signal.h>
#include <unistd.h>

#include "morloc.h"

// {{{ macros

// R 4.5.0 removed Rf_findVar / Rf_findVarInFrame from the C API in favor of
// R_getVar / R_getVarEx (both added in 4.5.0). findVarInFrame(rho, sym) looked
// up a symbol in a SINGLE frame (no inheritance) and returned R_UnboundValue
// when absent; R_getVarEx(sym, rho, inherits=FALSE, ifnotfound=R_UnboundValue)
// is the portable equivalent (note the swapped argument order). The version
// guard keeps older R -- which lacks R_getVarEx -- compiling.
#if defined(R_VERSION) && R_VERSION >= R_Version(4, 5, 0)
#  define MORLOC_FIND_IN_FRAME(rho, sym) R_getVarEx((sym), (rho), FALSE, R_UnboundValue)
#else
#  define MORLOC_FIND_IN_FRAME(rho, sym) findVarInFrame((rho), (sym))
#endif

// CLOENV left the C API in favor of R_ClosureEnv, added in 4.5.0.
#if defined(R_VERSION) && R_VERSION >= R_Version(4, 5, 0)
#  define MORLOC_CLOSURE_ENV(f) R_ClosureEnv(f)
#else
#  define MORLOC_CLOSURE_ENV(f) CLOENV(f)
#endif

#define MAYFAIL char* child_errmsg_ = NULL;

// Set when a stream write found its reader gone during the current dispatch.
static int r_pipe_closed = 0;

// FAIL-7: set while a value is converted between languages, and left set by
// the error of one that failed.
static int r_crossing = 0;

// SHM-16: the live table bytes above which the next collection runs in
// this request, 0 for the budget
static size_t r_gc_next = 0;

// SHM-16
static size_t r_gc_budget(void) {
    static size_t budget = 0;
    static int budget_read = 0;
    if (!budget_read) {
        budget = (size_t)morloc_r_gc_budget_bytes();
        budget_read = 1;
    }
    return budget;
}

// SHM-16
static void r_collect_if_tables_pile_up(void) {
    size_t budget = r_gc_budget();
    if (budget == 0) return;
    if (arrow_live_view_bytes() <= (r_gc_next > budget ? r_gc_next : budget)) return;
    R_gc();
    r_gc_next = 2 * arrow_live_view_bytes();
}

// The environment pool.R defines the pool's own names in: that of the
// worker init function it passes to morloc_fork_pool_run_r.
static SEXP r_pool_env = NULL;

static SEXP pool_env(void) {
    if (r_pool_env == NULL) {
        Rf_error("morloc internal error: the R pool environment is not set");
    }
    return r_pool_env;
}

// Raise the closed-pipe condition (pool.R), which ends the call.
static void raise_pipe_closed(void) {
    r_pipe_closed = 1;
    SEXP call = PROTECT(Rf_lang1(Rf_install("morloc_mlc_pipe_closed")));
    Rf_eval(call, pool_env());
    UNPROTECT(1);
}

// User-attributable failures carry the message alone -- no source file, line,
// or function. Those locate the runtime, not the user's program, and the user
// cannot act on them; the nexus already prints the manifold call chain, which
// is the location that means something. This matches the C++ binder, which
// throws a bare std::runtime_error message. Genuine invariant violations keep
// their location, in MORLOC_INTERNAL_ABORT below, where a bug report wants it.
#define R_TRY(fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL){ \
        morloc_error_take("", child_errmsg_); \
    }

// PANIC-14: set while a value another pool built is read.
static __thread int reading_runtime_value = 0;

// R_TRY for a structural read: a defect inside a value another pool built.
#define R_TRY_READ(fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL){ \
        if (reading_runtime_value) { MORLOC_INTERNAL_ABORT("%s", child_errmsg_); } \
        morloc_error_take("", child_errmsg_); \
    }

#define R_TRY_WITH_READ(clean, fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL){ \
        if (reading_runtime_value) { MORLOC_INTERNAL_ABORT("%s", child_errmsg_); } \
        clean; \
        morloc_error_take("", child_errmsg_); \
    }

#define R_TRY_WITH(clean, fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL){ \
        clean; \
        morloc_error_take("", child_errmsg_); \
    }

#define MORLOC_ERROR(msg, ...) raise_error(msg, ##__VA_ARGS__);

// Raises an R error, which is a failed conversion while a value is converted
// between languages (FAIL-7).
static void __attribute__((noreturn, format(printf, 1, 2))) raise_error(const char* format, ...) {
    va_list args, again;
    va_start(args, format);
    va_copy(again, args);
    int n = vsnprintf(NULL, 0, format, args);
    va_end(args);
    char* text = R_alloc((size_t)(n < 0 ? 0 : n) + 1, 1);
    vsnprintf(text, (size_t)(n < 0 ? 0 : n) + 1, format, again);
    va_end(again);
    if (r_crossing) morloc_note_conversion_failure(text);
    error("%s", text);
}

// Raise an R error from a heap-allocated message the runtime handed back,
// freeing it first: error() does not return, so the text is copied into
// memory R releases itself before the longjmp.
static void morloc_error_take(const char* prefix, char* heap_msg) {
    const char* body = heap_msg ? heap_msg : "";
    size_t n = strlen(prefix) + strlen(body) + 1;
    char* msg = R_alloc(n, 1);
    snprintf(msg, n, "%s%s", prefix, body);
    free(heap_msg);
    raise_error("%s", msg);
}

// Whether the native encoding of this process is UTF-8 or ASCII, so that a
// string in it is already UTF-8 if it is text at all.
static bool r_native_is_utf8(void) {
    const char* cs = nl_langinfo(CODESET);
    return cs == NULL || strcasecmp(cs, "UTF-8") == 0 || strcasecmp(cs, "utf8") == 0
        || strcmp(cs, "ANSI_X3.4-1968") == 0 || strcmp(cs, "ASCII") == 0 || strcmp(cs, "US-ASCII") == 0;
}

// Fail on Str bytes that are not UTF-8 (FMT-10), unless the check is off.
static void r_require_text(const char* s, size_t n) {
    int64_t bad = mlc_utf8_check((const uint8_t*)s, n);
    if (bad >= 0) {
        MORLOC_ERROR("R produced a Str that is not valid UTF-8 (byte %lld of %zu)", (long long)bad, n);
    }
}

// Whether the UTF-8 check is off (FMT-10): the runtime then accepts any
// bytes, a byte that is never UTF-8 included.
static bool r_utf8_check_off(void) {
    return mlc_utf8_check((const uint8_t*)"\xff", 1) < 0;
}

// Convert n bytes in encoding `from` ("" for the locale's) to UTF-8, or
// return NULL when they are not text in that encoding.
static const char* r_iconv_utf8(const char* str, size_t n, const char* from, size_t* out_len, size_t* bad_at) {
    void* cd = Riconv_open("UTF-8", from);
    if (cd == (void*)(-1)) {
        MORLOC_ERROR("R cannot convert its string encoding to UTF-8");
    }
    size_t cap = 4 * n + 1;
    char* out = R_alloc(cap, 1);
    const char* in = str;
    size_t in_left = n;
    char* o = out;
    size_t o_left = cap - 1;
    size_t rc = Riconv(cd, &in, &in_left, &o, &o_left);
    Riconv_close(cd);
    if (rc == (size_t)(-1)) {
        *bad_at = n - in_left;
        return NULL;
    }
    *o = '\0';
    *out_len = (size_t)(o - out);
    return out;
}

// Convert to UTF-8 (FMT-10). Bytes that are not text in `from` fail, unless
// the check is off, when they are passed on as they are.
static const char* r_to_utf8(const char* str, size_t n, const char* from, size_t* out_len) {
    size_t bad = 0;
    const char* out = r_iconv_utf8(str, n, from, out_len, &bad);
    if (out == NULL && strcmp(from, "CP1252") == 0) {
        out = r_iconv_utf8(str, n, "ISO-8859-1", out_len, &bad);
    }
    if (out != NULL) {
        return out;
    }
    if (r_utf8_check_off()) {
        *out_len = n;
        return str;
    }
    MORLOC_ERROR("R produced a Str that is not text in its encoding (byte %zu of %zu)", bad, n);
    return NULL;
}

static bool r_bytes_ascii(const char* s, size_t n) {
    for (size_t i = 0; i < n; i++) {
        if ((unsigned char)s[i] & 0x80) {
            return false;
        }
    }
    return true;
}

// The UTF-8 bytes of an R string (FMT-10): one marked latin1 is converted as
// R reads it (CP1252), and one in the native encoding of a locale that is
// neither UTF-8 nor ASCII is converted from it; any other (ASCII, marked
// UTF-8 or bytes, or native in a UTF-8 locale) is used as it is. With
// `check`, the result must be UTF-8.
static const char* r_str_utf8(SEXP chr, size_t* len, bool check) {
    const char* s = CHAR(chr);
    size_t n = (size_t)LENGTH(chr);
    if (!r_bytes_ascii(s, n)) {
        cetype_t ce = Rf_getCharCE(chr);
        if (ce == CE_LATIN1) {
            s = r_to_utf8(s, n, "CP1252", &n);
        } else if (ce == CE_NATIVE && !r_native_is_utf8()) {
            s = r_to_utf8(s, n, "", &n);
        }
        if (check) {
            r_require_text(s, n);
        }
    }
    if (len != NULL) {
        *len = n;
    }
    return s;
}

// A Str value's UTF-8 bytes; NA has no Str form (an absent value is a
// ?Str's NULL).
static const char* r_str_value(SEXP chr, size_t* len, bool check) {
    if (chr == NA_STRING) {
        MORLOC_ERROR("NA cannot be written as a Str");
    }
    return r_str_utf8(chr, len, check);
}

// A Str value's UTF-8 bytes, as r_str_value with no check, and whether they
// are all ASCII, which makes them text with no check.
static const char* r_str_leaf(SEXP chr, size_t* len, int* ascii) {
    if (chr == NA_STRING) {
        MORLOC_ERROR("NA cannot be written as a Str");
    }
    const char* s = CHAR(chr);
    size_t n = (size_t)LENGTH(chr);
    *ascii = r_bytes_ascii(s, n);
    if (*ascii) {
        *len = n;
        return s;
    }
    return r_str_utf8(chr, len, false);
}

// Reject a voidstar carrying an interior NUL in a Str slot. `guard` is
// codegen's per-call decision; `cleanup` releases whatever the caller owns
// before the longjmp out of error(). The path returned by the runtime names
// the offending slot (e.g. ".field[3] (byte 2 of 7)") so a NUL buried in a
// container is locatable without a debugger.
#define MORLOC_REJECT_NUL(guard, ptr, schema, space, cleanup) \
    if (guard) { \
        char* nul_path_ = morloc_first_null_in_value((ptr), (schema), (space)); \
        if (nul_path_ != NULL) { \
            char nul_buf_[512]; \
            snprintf(nul_buf_, sizeof(nul_buf_), \
                "R cannot represent an embedded NUL byte in a string; one arrived%s%s", \
                nul_path_[0] == ' ' ? "" : " at ", nul_path_); \
            free(nul_path_); \
            cleanup; \
            MORLOC_ERROR("%s", nul_buf_); \
        } \
    }

// End the pool on a genuine morloc-invariant violation (compiler bug,
// unreachable branch, libmorloc contract violation). The message carries
// the runtime source location, unlike MORLOC_ERROR: a genuine invariant
// violation is a bug report, and the location is the useful part. Use ONLY
// for genuine bugs; user-attributable failures go through MORLOC_ERROR or
// error() so @try can catch them.
static void __attribute__((noinline, noreturn)) morloc_internal_abort_impl(
    const char* file, int line, const char* func, const char* fmt, ...
) {
    char _msg[3584];
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(_msg, sizeof(_msg), fmt, ap);
    va_end(ap);
    morloc_exit_if_shared_memory_lost(_msg);
    fprintf(stderr, "morloc internal error (R pool, %s:%d in %s): %s\n", file, line, func, _msg);
    fflush(stderr);
    // PANIC-5
    _exit(MORLOC_PANIC_EXIT_STATUS);
}
// The buffers live in the helper's frame, not the caller's, so a walker
// that can abort does not carry them on every level.
#define MORLOC_INTERNAL_ABORT(msg, ...) \
    morloc_internal_abort_impl(__FILE__, __LINE__, __func__, msg, ##__VA_ARGS__)

// R_TRY for the machinery that carries values between pools: IPC, packet
// construction and decode. These failures are not attributable to user data
// or foreign-function behavior and leave the pool unable to continue, so
// they end the pool rather than raise the catchable error() R_TRY raises.
#define R_TRY_INFRA(fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL){ \
        MORLOC_INTERNAL_ABORT("%s", child_errmsg_); \
    }

#define R_TRY_WITH_INFRA(clean, fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL){ \
        clean; \
        MORLOC_INTERNAL_ABORT("%s", child_errmsg_); \
    }

/// }}}

// {{{ shm_tracker
//
// Deferred-cleanup list of SHM blocks that morloc_put_value handed off to a
// PACKET_SOURCE_RPTR result packet. The voidstar's relptr is shipped to the
// caller; the pool retains the only reference until the next request. We
// flush at the start of every request (in run_job_c) so blocks from the
// prior request are released before any new allocations land. Mirrors the
// pattern in pymorloc.c and pool.cpp.

#define SHM_TRACKER_INIT_CAP 16
// The tag of a schema object: an external pointer to a root of a parsed
// schema table, protecting its table entry, list(concrete, general or NULL).
static SEXP r_schema_tag = NULL;

SEXP morloc_schema_table(SEXP entries_r);

// The parsed schema of a schema object; anything else is binding misuse. A
// copy R made by serializing has lost its address and is parsed again from
// its entry.
static Schema* r_schema(SEXP schema_r, const char* fn) {
    if (TYPEOF(schema_r) != EXTPTRSXP || R_ExternalPtrTag(schema_r) != r_schema_tag) {
        MORLOC_INTERNAL_ABORT("%s: a schema must be an entry of the pool's schema table, not %s",
                              fn, type2char(TYPEOF(schema_r)));
    }
    if (R_ExternalPtrAddr(schema_r) == NULL) {
        SEXP entries = PROTECT(allocVector(VECSXP, 1));
        SET_VECTOR_ELT(entries, 0, R_ExternalPtrProtected(schema_r));
        SEXP table = morloc_schema_table(entries);
        R_SetExternalPtrAddr(schema_r, R_ExternalPtrAddr(VECTOR_ELT(table, 0)));
        UNPROTECT(1);
    }
    return (Schema*)R_ExternalPtrAddr(schema_r);
}

// The text a schema object writes.
static const char* r_schema_text(SEXP schema_r, const char* fn) {
    const char* text = mlc_schema_text(r_schema(schema_r, fn));
    if (text == NULL) {
        MORLOC_INTERNAL_ABORT("%s: a schema object has no text", fn);
    }
    return text;
}

// The tables morloc_schema_table has parsed, each with a copy of its
// entries.
typedef struct { SEXP entries; SEXP table; } r_schema_table_t;
static r_schema_table_t* r_schema_tables = NULL;
static size_t r_schema_tables_len = 0;

static bool r_schema_entry_ok(SEXP entry) {
    if (TYPEOF(entry) != VECSXP || XLENGTH(entry) != 2) return false;
    SEXP c = VECTOR_ELT(entry, 0);
    SEXP g = VECTOR_ELT(entry, 1);
    bool c_ok = TYPEOF(c) == STRSXP && XLENGTH(c) == 1 && STRING_ELT(c, 0) != NA_STRING;
    bool g_ok = g == R_NilValue || (TYPEOF(g) == STRSXP && XLENGTH(g) == 1 && STRING_ELT(g, 0) != NA_STRING);
    return c_ok && g_ok;
}

// morloc_schema_table(list(list(concrete, general or NULL), ...)): the
// pool's schema table, parsed once into schema objects. The same entries
// give the same objects.
SEXP morloc_schema_table(SEXP entries_r) {
    if (TYPEOF(entries_r) != VECSXP) {
        MORLOC_INTERNAL_ABORT("morloc_schema_table: a schema table must be a list, not %s",
                              type2char(TYPEOF(entries_r)));
    }
    R_xlen_t n = XLENGTH(entries_r);
    for (R_xlen_t i = 0; i < n; i++) {
        if (!r_schema_entry_ok(VECTOR_ELT(entries_r, i))) {
            MORLOC_INTERNAL_ABORT("morloc_schema_table: entry %lld is not a list of a string and a string or NULL",
                                  (long long)i);
        }
    }
    for (size_t k = 0; k < r_schema_tables_len; k++) {
        if (R_compute_identical(entries_r, r_schema_tables[k].entries, 16)) {
            return r_schema_tables[k].table;
        }
    }
    const char** concrete = (const char**)R_alloc(n ? (size_t)n : 1, sizeof(char*));
    const char** general = (const char**)R_alloc(n ? (size_t)n : 1, sizeof(char*));
    for (R_xlen_t i = 0; i < n; i++) {
        SEXP entry = VECTOR_ELT(entries_r, i);
        SEXP g = VECTOR_ELT(entry, 1);
        concrete[i] = r_str_utf8(STRING_ELT(VECTOR_ELT(entry, 0), 0), NULL, false);
        general[i] = g == R_NilValue ? NULL : r_str_utf8(STRING_ELT(g, 0), NULL, false);
    }
    SEXP key = PROTECT(duplicate(entries_r));
    SEXP table = PROTECT(allocVector(VECSXP, n));
    for (R_xlen_t i = 0; i < n; i++) {
        SET_VECTOR_ELT(table, i, R_MakeExternalPtr(NULL, r_schema_tag, VECTOR_ELT(key, i)));
    }
    r_schema_table_t* grown = (r_schema_table_t*)realloc(r_schema_tables, (r_schema_tables_len + 1) * sizeof(r_schema_table_t));
    if (grown == NULL) {
        MORLOC_INTERNAL_ABORT("morloc_schema_table: out of memory");
    }
    r_schema_tables = grown;
    R_PreserveObject(key);
    R_PreserveObject(table);
    char* errmsg = NULL;
    Schema* const* roots = mlc_parse_schema_table(concrete, general, (size_t)n, &errmsg);
    if (errmsg != NULL) {
        MORLOC_INTERNAL_ABORT("morloc_schema_table: %s", errmsg);
    }
    for (R_xlen_t i = 0; i < n; i++) {
        R_SetExternalPtrAddr(VECTOR_ELT(table, i), roots[i]);
    }
    r_schema_tables[r_schema_tables_len].entries = key;
    r_schema_tables[r_schema_tables_len].table = table;
    r_schema_tables_len++;
    UNPROTECT(2);
    return table;
}

// The text a schema object writes.
SEXP morloc_schema_text(SEXP schema_r) {
    return mkString(r_schema_text(schema_r, __func__));
}

typedef struct {
    absptr_t ptr;
} shm_entry_t;
static shm_entry_t* shm_tracker = NULL;
static size_t shm_tracker_count = 0;
static size_t shm_tracker_cap = 0;
static uint64_t shm_tracker_gen = 0;

static void shm_tracker_forget_inherited(void) {
    uint64_t g = morloc_fork_generation();
    if (g == shm_tracker_gen) {
        return;
    }
    shm_tracker_count = 0;
    shm_tracker_gen = g;
}

static void shm_tracker_push(absptr_t ptr) {
    shm_tracker_forget_inherited();
    if (shm_tracker_count >= shm_tracker_cap) {
        size_t new_cap = shm_tracker_cap ? shm_tracker_cap * 2 : SHM_TRACKER_INIT_CAP;
        shm_entry_t* new_buf = (shm_entry_t*)realloc(shm_tracker, new_cap * sizeof(shm_entry_t));
        if (!new_buf) {
            // Dropping the entry would leak the reference it holds and let a
            // later release miss it; there is no way to continue correctly.
            MORLOC_INTERNAL_ABORT("out of memory growing the SHM tracker");
        }
        shm_tracker = new_buf;
        shm_tracker_cap = new_cap;
    }
    shm_tracker[shm_tracker_count].ptr = ptr;
    shm_tracker_count++;
}

static void shm_tracker_flush(void) {
    shm_tracker_forget_inherited();
    for (size_t i = 0; i < shm_tracker_count; i++) {
        char* err = NULL;
        shfree(shm_tracker[i].ptr, &err);
        if (err) { free(err); }
    }
    shm_tracker_count = 0;
}

// Drop one tracker entry matching ptr (swap-with-last) and shfree the
// block. Used by morloc_release_packet_shm to
// free a morloc_put_value-tracked packet's SHM as soon as its
// codegen-determined scope ends, rather than waiting for the next
// dispatch flush.
static bool shm_tracker_release_one(absptr_t ptr) {
    shm_tracker_forget_inherited();
    for (size_t i = 0; i < shm_tracker_count; i++) {
        if (shm_tracker[i].ptr == ptr) {
            shm_tracker[i] = shm_tracker[shm_tracker_count - 1];
            shm_tracker_count--;
            char* err = NULL;
            shfree(ptr, &err);
            if (err) { free(err); }
            return true;
        }
    }
    return false;
}

/// }}}

// -- Recursive-record env (named-schema stack) -----------------------------
//
// Mirrors the pymorloc.c stack: thread-local push/pop discipline so the
// schema walkers can resolve MORLOC_RECUR back-references to their
// declarations on the way in or out.
typedef struct {
    const char* name;
    const Schema* schema;
} recur_env_entry_t;

static __thread recur_env_entry_t* recur_env_stack = NULL;
static __thread size_t recur_env_depth = 0;
static __thread size_t recur_env_cap = 0;

static int recur_env_push(const Schema* schema) {
    if (schema == NULL || schema->name == NULL || schema->type == MORLOC_RECUR) return 0;
    // A declaration re-entered through its own back-reference is already
    // the innermost entry; pushing it again would grow the stack by one
    // per level of the value.
    if (recur_env_depth > 0 && recur_env_stack[recur_env_depth - 1].schema == schema) return 0;
    if (recur_env_depth >= recur_env_cap) {
        size_t cap = recur_env_cap ? recur_env_cap * 2 : 64;
        recur_env_entry_t* grown = (recur_env_entry_t*)realloc(recur_env_stack, cap * sizeof(recur_env_entry_t));
        if (grown == NULL) error("out of memory growing the schema declaration stack");
        recur_env_stack = grown;
        recur_env_cap = cap;
    }
    recur_env_stack[recur_env_depth].name = schema->name;
    recur_env_stack[recur_env_depth].schema = schema;
    recur_env_depth++;
    return 1;
}

static void recur_env_pop(int pushed) {
    if (pushed && recur_env_depth > 0) recur_env_depth--;
}

static const Schema* recur_env_lookup(const char* name) {
    if (name == NULL) return NULL;
    for (size_t i = recur_env_depth; i > 0; i--) {
        const recur_env_entry_t* e = &recur_env_stack[i - 1];
        if (e->name != NULL && strcmp(e->name, name) == 0) {
            return e->schema;
        }
    }
    return NULL;
}

// {{{ bit64 (integer64) helpers
//
// I64 / U64 / IFile handles are mapped to the `bit64::integer64`
// R class (stdlib/root-r/main.loc). integer64 is implemented as a
// REALSXP whose 8 bytes per cell are reinterpreted as int64_t; the S3
// class attribute "integer64" tags the storage. The R-level package
// `bit64` must be loaded for downstream R code to do arithmetic on
// these vectors; the C runtime itself only needs the in-band byte
// layout, which we marshal here.

static int is_integer64(SEXP obj) {
    if (TYPEOF(obj) != REALSXP) return 0;
    SEXP cls = getAttrib(obj, R_ClassSymbol);
    if (cls == R_NilValue || TYPEOF(cls) != STRSXP) return 0;
    for (R_xlen_t i = 0; i < LENGTH(cls); i++) {
        if (strcmp(CHAR(STRING_ELT(cls, i)), "integer64") == 0) {
            return 1;
        }
    }
    return 0;
}

// Allocate a fresh REALSXP and tag it with class "integer64". Caller
// is responsible for PROTECTing the result if it escapes into a
// longer-lived scope.
static SEXP alloc_integer64(R_xlen_t n) {
    SEXP v = PROTECT(allocVector(REALSXP, n));
    SEXP cls = PROTECT(mkString("integer64"));
    setAttrib(v, R_ClassSymbol, cls);
    UNPROTECT(2);
    return v;
}

// Wrap a single int64_t as a length-1 integer64 SEXP.
static SEXP make_integer64_scalar(int64_t v) {
    SEXP s = PROTECT(alloc_integer64(1));
    memcpy(&REAL(s)[0], &v, sizeof(int64_t));
    UNPROTECT(1);
    return s;
}

// The first element of an integer, double or integer64 vector as an exact
// int64. NA, a fraction, or a double outside int64 is an error, never a
// rounded or wrapped value.
static int64_t i64_from_sexp(SEXP obj) {
    if (XLENGTH(obj) < 1) {
        MORLOC_ERROR("expected an integer, got an empty %s", type2char(TYPEOF(obj)));
    }
    if (TYPEOF(obj) == INTSXP) {
        int v = INTEGER(obj)[0];
        if (v == NA_INTEGER) {
            MORLOC_ERROR("expected an integer, got NA");
        }
        return (int64_t)v;
    }
    if (TYPEOF(obj) == REALSXP) {
        if (is_integer64(obj)) {
            int64_t v;
            memcpy(&v, &REAL(obj)[0], sizeof(int64_t));
            if (v == INT64_MIN) {
                MORLOC_ERROR("expected an integer, got NA");
            }
            return v;
        }
        double d = REAL(obj)[0];
        // [-2^63, 2^63) is exactly the doubles that convert without overflow.
        if (!(d >= -9223372036854775808.0 && d < 9223372036854775808.0) || d != trunc(d)) {
            MORLOC_ERROR("expected an integer, got %g", d);
        }
        return (int64_t)d;
    }
    MORLOC_ERROR("expected an integer, got %s", type2char(TYPEOF(obj)));
    return 0;
}

// The value of an R integer, double or bit64 integer64 scalar as a double;
// NA for R's NA in any of them.
static double r_number(SEXP obj) {
    if (XLENGTH(obj) != 1) {
        MORLOC_ERROR("Expected a single number, but got %lld", (long long)XLENGTH(obj));
    }
    if (is_integer64(obj)) {
        int64_t v;
        memcpy(&v, &REAL(obj)[0], sizeof(int64_t));
        return v == INT64_MIN ? NA_REAL : (double)v;
    }
    return asReal(obj);
}

// }}} bit64 helpers

// {{{ marshalling walks
//
// A value is marshalled in three passes -- size, write, read -- and each is
// an explicit-stack traversal rather than a recursive one, so a value's depth
// is bounded by memory and not by the C stack. A frame names one node; the
// driver pops a frame, keeps the recursion environment in step with it, and
// calls the pass's step, which does the node's own work and hands its
// compound children back to the walk. A leaf (a scalar, a string, a vector
// of scalars) is stepped on the spot.
//
// Frames are only needed when the schema can describe a value of unbounded
// depth, which is when it holds a back-reference. Otherwise the walk runs in
// direct mode: a child is stepped by calling the step from its parent's, and
// the depth is the schema's own height.
//
// A list of compound elements is visited once per element: the step handles
// element `idx` and re-pushes its own frame beneath the element's, so the
// frame stack stays proportional to depth rather than to element count. A
// read builds each container before its elements and stores every child into
// its parent's slot as soon as it exists, so the whole partial result is
// reachable from the PROTECTed root and no level needs a PROTECT of its own.
//
// An R error is a longjmp, so nothing here owns memory that a longjmp could
// strand: the frame stack is a reusable buffer, and the recur env is reset at
// every entry point (walks never nest).

typedef enum {
    R_SLOT_ROOT,   // the walk's result
    R_SLOT_LIST    // SET_VECTOR_ELT(parent, index, obj)
} r_slot_kind_t;

typedef struct {
    const Schema* schema;   // the node's schema, resolved by the driver
    SEXP obj;               // size/write: the value; read: the parent container
    void* dest;             // write: the node's slot; read: its wire data
    void* aux;              // a sequence's element region, kept across visits
    size_t idx;             // the element to visit, for a sequence
    R_xlen_t slot;          // read: index into the parent
    unsigned char slot_kind;
    unsigned char inline_slot; // size: the parent already counted this node's width
    unsigned char env_pushed;
    unsigned char pop_env;     // sentinel: pop the recur env and nothing else
} r_frame_t;

typedef struct {
    r_frame_t* frames;
    size_t len;
    size_t cap;
    r_frame_t cur;
    int direct;
    // The last schema asked about by r_flat and its answer: a loop over an
    // array asks about the same element schema once per element.
    const Schema* flat_schema;
    int flat_answer;
    ssize_t total;          // size pass
    void** cursor;          // write pass
    // Write pass in a stream's buffer (SLOT-36): offsets are from `base`,
    // alignment from `origin`, and a step's compound children are laid out
    // after it, in field order. NULL otherwise.
    char* base;
    char* origin;
    int in_step;
    int deferring;
    size_t later_len;
    morloc_space_t space;   // read pass: where relptrs lead
    SEXP result;            // read pass: the root, PROTECTed until returned
} r_walk_t;

// The frame buffer outlives any one walk so an error's longjmp leaves
// nothing to free.
static __thread r_frame_t* r_frames = NULL;
static __thread size_t r_frames_cap = 0;
static __thread r_frame_t* r_later = NULL;
static __thread size_t r_later_cap = 0;

// True iff a back-reference occurs anywhere under `schema`.
static int r_schema_has_recur(const Schema* schema) {
    if (schema == NULL) return 0;
    if (schema->type == MORLOC_RECUR) return 1;
    // An enum's size counts constructors and it has no parameters.
    if (schema->parameters == NULL) return 0;
    for (size_t i = 0; i < schema->size; i++) {
        if (r_schema_has_recur(schema->parameters[i])) return 1;
    }
    return 0;
}

// A child of a schema that cannot describe unbounded depth is stepped by
// call; only a schema holding a back-reference needs a frame.
static int r_flat(r_walk_t* w, const Schema* schema) {
    if (w->direct) return 1;
    if (schema != w->flat_schema) {
        w->flat_schema = schema;
        w->flat_answer = !r_schema_has_recur(schema);
    }
    return w->flat_answer;
}

static void r_walk_init(r_walk_t* w, const Schema* root) {
    memset(w, 0, sizeof(*w));
    w->direct = !r_schema_has_recur(root);
    recur_env_depth = 0;
}

static void r_push(r_walk_t* w, const r_frame_t* f) {
    if (w->len >= r_frames_cap) {
        size_t cap = r_frames_cap ? r_frames_cap * 2 : 64;
        r_frame_t* grown = (r_frame_t*)realloc(r_frames, cap * sizeof(r_frame_t));
        if (grown == NULL) {
            MORLOC_ERROR("out of memory growing the marshalling walk");
        }
        r_frames = grown;
        r_frames_cap = cap;
    }
    r_frames[w->len++] = *f;
}

// Hold a child's frame until the current step returns.
static void r_defer(r_walk_t* w, const r_frame_t* f) {
    if (w->later_len >= r_later_cap) {
        size_t cap = r_later_cap ? r_later_cap * 2 : 16;
        r_frame_t* grown = (r_frame_t*)realloc(r_later, cap * sizeof(r_frame_t));
        if (grown == NULL) {
            MORLOC_ERROR("out of memory growing the marshalling walk");
        }
        r_later = grown;
        r_later_cap = cap;
    }
    r_later[w->later_len++] = *f;
}

// `p` aligned to `align`, from the element's origin when placed.
static void* r_align(r_walk_t* w, void* p, size_t align) {
    uintptr_t c = (uintptr_t)p;
    if (w->origin != NULL) {
        return w->origin + ALIGN_UP(c - (uintptr_t)w->origin, align);
    }
    return (void*)ALIGN_UP(c, align);
}

// The relative pointer to `p`: an offset from the walk's base in a
// stream's buffer, else a shared-memory relptr.
static relptr_t r_rel(r_walk_t* w, void* p) {
    MAYFAIL
    if (w->base != NULL) return (relptr_t)((char*)p - w->base);
    return R_TRY(abs2rel, p);
}

// Where a relative pointer `r_rel` made leads.
static char* r_abs(r_walk_t* w, relptr_t rel) {
    MAYFAIL
    if (w->base != NULL) return w->base + rel;
    return (char*)R_TRY(rel2abs, rel);
}

// The data pointer of an empty array or string.
static relptr_t r_empty_rel(r_walk_t* w) {
    return w->base != NULL ? 0 : RELNULL;
}

// Visit the current node again for element `idx`, carrying `aux`.
static void r_resume(r_walk_t* w, size_t idx, void* aux) {
    r_frame_t f = w->cur;
    f.idx = idx;
    f.aux = aux;
    f.inline_slot = 0;
    f.env_pushed = 1;
    r_push(w, &f);
}

// Resolve a back-reference to the declaration on the env stack.
static const Schema* r_resolve(const Schema* schema) {
    if (schema->type != MORLOC_RECUR) return schema;
    const Schema* target = recur_env_lookup(schema->name);
    if (target == NULL) {
        MORLOC_INTERNAL_ABORT("Recur back-reference to undeclared schema name '%s'",
                     schema->name ? schema->name : "?");
    }
    return target;
}

// Pop the next frame into w->cur, keeping the recur env in step: a named
// declaration is pushed on its first visit and popped by a sentinel frame
// beneath its children. Returns 0 when the walk is done.
static int r_next(r_walk_t* w) {
    while (w->len > 0) {
        r_frame_t f = r_frames[--w->len];
        if (f.pop_env) {
            recur_env_pop(1);
            continue;
        }
        f.schema = r_resolve(f.schema);
        if (!f.env_pushed && recur_env_push(f.schema)) {
            r_frame_t sentinel;
            memset(&sentinel, 0, sizeof(sentinel));
            sentinel.pop_env = 1;
            r_push(w, &sentinel);
            f.env_pushed = 1;
        }
        w->cur = f;
        return 1;
    }
    return 0;
}

// }}} marshalling walks

// {{{ to_voidstar

// The element of a named list that a record's field `key` names, or -1.
static int r_field_index(SEXP names, const char* key) {
    for (int j = 0; j < length(names); j++) {
        if (strcmp(CHAR(STRING_ELT(names, j)), key) == 0) return j;
    }
    return -1;
}

// Raise what is wrong with the names a list gives a record (WIRE-17).
static void __attribute__((noreturn)) r_names_error(const Schema* schema, SEXP names) {
    size_t n = (size_t)xlength(names);
    const char** given = (const char**)R_alloc(n ? n : 1, sizeof(char*));
    for (size_t i = 0; i < n; i++) given[i] = CHAR(STRING_ELT(names, (R_xlen_t)i));
    char* problem = mlc_record_names_problem(schema, given, n);
    size_t len = problem ? strlen(problem) : 0;
    char* text = R_alloc(len + 1, 1);
    memcpy(text, problem ? problem : "", len + 1);
    free(problem);
    raise_error("%s", text);
}

// Resolve a constructor name against a variant schema's key list, yielding
// its tag. The tag is the constructor's position in the declaration, which is
// what the wire carries, and the keys arrive in that same order.
static ssize_t variant_tag_of(const Schema* schema, SEXP obj) {
    if (TYPEOF(obj) != VECSXP || Rf_length(obj) != 2) {
        return -1;
    }
    SEXP name = VECTOR_ELT(obj, 0);
    if (TYPEOF(name) != STRSXP || Rf_length(name) < 1) {
        return -1;
    }
    const char* want = CHAR(STRING_ELT(name, 0));
    for (size_t i = 0; i < schema->size; i++) {
        if (schema->keys[i] && strcmp(schema->keys[i], want) == 0) {
            return (ssize_t)i;
        }
    }
    return -1;
}

// Element i of an atomic vector as a scalar of the same type.
static SEXP r_atomic_elt(SEXP obj, size_t i) {
    switch (TYPEOF(obj)) {
        case LGLSXP:  return ScalarLogical(LOGICAL(obj)[i]);
        case INTSXP:  return ScalarInteger(INTEGER(obj)[i]);
        case REALSXP: return ScalarReal(REAL(obj)[i]);
        case RAWSXP:  return ScalarRaw(RAW(obj)[i]);
        default:
            MORLOC_ERROR("not an atomic vector: %s", type2char(TYPEOF(obj)));
    }
    return R_NilValue;
}

static void r_size_step(r_walk_t* w, const Schema* schema, SEXP obj, size_t idx);

// Account for a child. `inline_slot` says the child's fixed width lies
// inside the parent's (tuple and record fields), so only its tail is added.
static void r_size_child(r_walk_t* w, const Schema* schema, SEXP obj, int inline_slot) {
    const Schema* s = r_resolve(schema);
    if (r_flat(w, s)) {
        if (inline_slot) w->total -= (ssize_t)s->width;
        r_size_step(w, s, obj, 0);
        return;
    }
    r_frame_t f;
    memset(&f, 0, sizeof(f));
    f.schema = s;
    f.obj = obj;
    f.inline_slot = (unsigned char)inline_slot;
    r_push(w, &f);
}

static void r_size_step(r_walk_t* w, const Schema* schema, SEXP obj, size_t idx) {
    size_t size = 0;
    switch (schema->type) {
        case MORLOC_STRING:
        case MORLOC_ARRAY:
            {
                const Schema* elem = r_resolve(schema->parameters[0]);
                int per_visit = 0;
                if (idx > 0) {
                    // A sequence of compound elements, one per visit.
                    size_t n = (size_t)LENGTH(obj);
                    if (idx >= n) return;
                    if (idx + 1 < n) r_resume(w, idx + 1, NULL);
                    r_size_child(w, elem, VECTOR_ELT(obj, idx), 0);
                    return;
                }
                size_t length = (size_t)LENGTH(obj);
                size = sizeof(Array);
                // worst-case cursor alignment padding for element data.
                // String stays at natural element alignment (1 byte for chars);
                // Array bumps to 64 for primitive numeric elements (SIMD/BLAS).
                size_t buf_align = (schema->type == MORLOC_STRING)
                    ? schema->parameters[0]->alignment
                    : schema->parameters[0]->data_alignment;
                if (length > 0) size += buf_align - 1;
                // Array of IFile handles: each element is wire-encoded as
                // Array<u8>(path). The REALSXP fast-path below would treat
                // bit64-backed IFile handles as fixed-width 8-byte ints
                // and silently under-count by path_len per element. Use
                // the batched registry call so we acquire the stream-
                // registry mutex once instead of N times.
                if (schema->type == MORLOC_ARRAY
                    && (schema->parameters[0]->type == MORLOC_IFILE
                     || schema->parameters[0]->type == MORLOC_OSTREAM
                     || schema->parameters[0]->type == MORLOC_ISTREAM)) {
                    int is_b64 = is_integer64(obj);
                    int is_list = (TYPEOF(obj) == VECSXP);
                    if (!is_b64 && !is_list) {
                        MORLOC_ERROR(
                            "Expected list or bit64::integer64 vector for [IFile a],"
                            " got %s", type2char(TYPEOF(obj)));
                    }
                    // bit64 stores int64 directly in REALSXP slots; pass
                    // the buffer through. Lists must be extracted first.
                    const int64_t* handles;
                    if (is_b64) {
                        handles = (const int64_t*)REAL(obj);
                    } else {
                        int64_t* scratch = (int64_t*)R_alloc(length, sizeof(int64_t));
                        for (size_t i = 0; i < length; i++) {
                            scratch[i] = i64_from_sexp(VECTOR_ELT(obj, i));
                        }
                        handles = scratch;
                    }
                    char* child_errmsg_ = NULL;
                    int64_t paths_total = R_TRY(mlc_handles_path_lens,
                        handles, length, NULL);
                    size += length * sizeof(Array) + (size_t)paths_total;
                    w->total += (ssize_t)size;
                    return;
                }
                const char* str;

                // R's NULL stands in for a zero-length vector (e.g. an
                // R function returning numeric(0) may surface as NULL
                // through some code paths, and a literal `[] :: Vector
                // 0 a` deserialised on the wire-empty branch is
                // represented as NULL). Treat it as an empty array
                // with no element data; the inner switch's TYPE-based
                // arms would otherwise fall to default and error.
                if (TYPEOF(obj) == NILSXP) {
                    w->total += (ssize_t)size;
                    return;
                }

                switch (TYPEOF(obj)) {
                    case CHARSXP:
                        if (schema->type == MORLOC_STRING) {
                            size_t n = 0;
                            r_str_value(obj, &n, true);
                            size += n;
                        } else {
                            str = CHAR(obj);
                            size += (size_t)strlen(str);  // Do not include null terminator
                        }
                        break;
                    case STRSXP:
                        if (schema->type == MORLOC_STRING) {
                            if (LENGTH(obj) != 1) {
                                MORLOC_ERROR("Expected character vector of length 1, but got length %zu", length);
                            }
                            size_t n = 0;
                            r_str_value(STRING_ELT(obj, 0), &n, true);
                            size += n;
                        } else if(elem->type == MORLOC_STRING){
                            for(size_t i = 0; i < length; i++){
                                r_size_child(w, elem, STRING_ELT(obj, i), 0);
                            }
                        } else if(elem->type == MORLOC_ENUM){
                            // Constructor names, which cost a tag byte
                            // each: the names travel in the schema and
                            // never in the buffer.
                            size += length * elem->width;
                        } else {
                            MORLOC_ERROR("Expected a list for this array, but got a character vector");
                        }
                        break;
                    case VECSXP:  // This handles lists
                        if (r_flat(w, elem)) {
                            for (size_t i = 0; i < length; i++) {
                                r_size_child(w, elem, VECTOR_ELT(obj, i), 0);
                            }
                        } else {
                            per_visit = 1;
                        }
                        break;
                    case LGLSXP:
                    case INTSXP:
                    case REALSXP:
                    case RAWSXP:
                        if (elem->type == MORLOC_OPTIONAL) {
                            // An atomic vector standing for a list of
                            // optionals: the writer takes every element
                            // as present, so each costs its slot plus an
                            // out-of-line inner value.
                            for (size_t i = 0; i < length; i++) {
                                SEXP e = PROTECT(r_atomic_elt(obj, i));
                                r_size_step(w, elem, e, 0);
                                UNPROTECT(1);
                            }
                        } else {
                            if (schema->type == MORLOC_STRING && TYPEOF(obj) == RAWSXP) {
                                r_require_text((const char*)RAW(obj), length);
                            }
                            // Inline BigInt and fixed-width types: width covers the full element
                            size += length * elem->width;
                        }
                        break;
                    default:
                        MORLOC_ERROR("Unsupported type in get_shm_size array: %s", type2char(TYPEOF(obj)));
                }
                w->total += (ssize_t)size;
                if (per_visit && length > 0) {
                    // One compound element per visit, starting here.
                    if (length > 1) r_resume(w, 1, NULL);
                    r_size_child(w, elem, VECTOR_ELT(obj, 0), 0);
                }
                return;
            }

        case MORLOC_TUPLE:
            if (!isVectorList(obj)) {
                MORLOC_ERROR("Expected list for MORLOC_TUPLE, but got %s", type2char(TYPEOF(obj)));
            }

            {
                size_t array_size = (size_t)xlength(obj);
                if (array_size != schema->size) {
                    MORLOC_ERROR("Expected tuple of length %zu, but found list of length %zu", schema->size, array_size);
                }
                w->total += (ssize_t)schema->width;
                for (R_xlen_t i = 0; i < (R_xlen_t)array_size; ++i) {
                    SEXP item = VECTOR_ELT(obj, i);
                    r_size_child(w, schema->parameters[i], item, 1);
                }
                return;
            }

        case MORLOC_MAP:
            {
                if (isNewList(obj)) {
                    // Handle named list
                    w->total += (ssize_t)schema->width;
                    SEXP names = getAttrib(obj, R_NamesSymbol);
                    if (names == R_NilValue) {
                        MORLOC_ERROR("List must have names for MORLOC_MAP");
                    }
                    R_xlen_t found = 0;
                    for (size_t i = 0; i < schema->size; ++i) {
                        int index = r_field_index(names, schema->keys[i]);
                        found += index != -1;
                        if (index != -1) {
                            SEXP value = VECTOR_ELT(obj, index);
                            r_size_child(w, schema->parameters[i], value, 1);
                        } else if (schema->parameters[i]->type != MORLOC_OPTIONAL) {
                            r_names_error(schema, names);
                        }
                    }
                    if (found != xlength(obj)) r_names_error(schema, names);
                    return;
                } else {
                    MORLOC_ERROR("Expected a named list for MORLOC_MAP");
                }
            }

        case MORLOC_VARIANT: {
            // list("Circle", list(fields...)): the 16-byte slot, worst-case
            // padding before the payload, and the payload's own size. A
            // nullary arm has no payload and needs only the slot.
            ssize_t vtag = variant_tag_of(schema, obj);
            if (vtag < 0) MORLOC_ERROR("not a constructor of this `data` type");
            const Schema* varm = schema->parameters[vtag];
            if (varm->size == 0) {
                w->total += (ssize_t)schema->width;
                return;
            }
            {
                SEXP vfields = VECTOR_ELT(obj, 1);
                size_t varm_align = varm->alignment;
                w->total += (ssize_t)(schema->width + (varm_align - 1));
                r_size_child(w, varm, vfields, 0);
                return;
            }
        }

        case MORLOC_OPTIONAL:
            // Slot is sizeof(relptr) (= schema->width). Absent -> just the slot.
            // Present -> slot + worst-case alignment padding for the inner T +
            // T's total size (its own width plus any variable extras).
            if (obj == R_NilValue) {
                w->total += (ssize_t)schema->width;
                return;
            }
            {
                const Schema* inner = r_resolve(schema->parameters[0]);
                size_t inner_align = inner->alignment;
                w->total += (ssize_t)(schema->width + (inner_align - 1));
                r_size_child(w, inner, obj, 0);
                return;
            }

        case MORLOC_NIL:
        case MORLOC_BOOL:
        case MORLOC_SINT8:
        case MORLOC_SINT16:
        case MORLOC_SINT32:
        case MORLOC_SINT64:
        case MORLOC_UINT8:
        case MORLOC_UINT16:
        case MORLOC_UINT32:
        case MORLOC_UINT64:
        case MORLOC_FLOAT32:
        case MORLOC_FLOAT64:
        case MORLOC_ENUM:
        case MORLOC_ALPHABET:
            w->total += (ssize_t)schema->width;
            return;
        case MORLOC_INT:
            // Inline BigInt: R values always fit inline (16 bytes)
            w->total += 16;
            return;
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM: {
            // Stream-handle field: look up the exact suballoc cost via
            // the registry (returns 8 + path_len for TAG_PATH, 0 for
            // empty).
            int64_t handle = i64_from_sexp(obj);
            char* err = NULL;
            int64_t n = mlc_handle_path_len(handle, &err);
            if (n < 0) {
                char msg[512];
                snprintf(msg, sizeof(msg), "mlc_handle_path_len: %s",
                         err ? err : "(null)");
                free(err);
                MORLOC_ERROR("%s", msg);
            }
            w->total += (ssize_t)(sizeof(Array) + (size_t)n);
            return;
        }

        case MORLOC_TABLE:
        case MORLOC_RECUR:
        default:
            MORLOC_ERROR("Unhandled schema type %d in get_size_inner", (int)schema->type);
            break;
    }

    w->total += (ssize_t)size;
}

// The bytes a value occupies in shared memory.
static size_t get_shm_size(const Schema* schema, SEXP obj) {
    r_walk_t w;
    r_walk_init(&w, schema);
    r_size_child(&w, schema, obj, 0);
    while (r_next(&w)) {
        if (w.cur.inline_slot) w.total -= (ssize_t)w.cur.schema->width;
        r_size_step(&w, w.cur.schema, w.cur.obj, w.cur.idx);
    }
    return (size_t)(w.total < 0 ? 0 : w.total);
}

// IEEE 754 double can exactly represent every integer in [-2^53, 2^53].
// Beyond that, fixed-width 64-bit integers cannot survive a round-trip
// through R's "numeric" storage: nearby int64 / uint64 values collapse to
// the same double, and casting back is silent corruption. Use this bound
// as the threshold for the SINT64 / UINT64 / MORLOC_INT paths instead of
// (double)INT64_MAX, which itself rounds to 2^63 and defeats the check.
#define R_DOUBLE_INT_MAX 9007199254740992LL  // 2^53

// NA/NaN rejection: NaN comparisons are always false, so the range checks
// below silently admit any NaN (including R's NA_integer_/NA_real_, which
// asReal collapses to NA_REAL). Casting NaN to an integer is undefined
// behaviour and typically wraps to INT*_MIN. Reject explicitly.
//
// The r_store_* functions take the value as r_number gives it, so a scalar
// and an element of an atomic vector go through the same checks.
#define R_STORE_FIXED(CTYPE, MIN, MAX) \
    static inline void r_store_##CTYPE(double value, void* dest) { \
        if (ISNAN(value)) { \
            MORLOC_ERROR("Cannot pack NA or NaN into %s", #CTYPE); \
        } \
        if (value < MIN || value > MAX) { \
            MORLOC_ERROR("Integer overflow for %s", #CTYPE); \
        } \
        *(CTYPE*)dest = (CTYPE)value; \
    }

R_STORE_FIXED(int8_t, INT8_MIN, INT8_MAX)
R_STORE_FIXED(int16_t, INT16_MIN, INT16_MAX)
R_STORE_FIXED(int32_t, INT32_MIN, INT32_MAX)
R_STORE_FIXED(uint8_t, 0, UINT8_MAX)
R_STORE_FIXED(uint16_t, 0, UINT16_MAX)
R_STORE_FIXED(uint32_t, 0, UINT32_MAX)

#define HANDLE_SINT_TYPE(CTYPE, MIN, MAX) \
    do { \
        if (!(isInteger(obj) || isReal(obj))) { \
            MORLOC_ERROR("Expected integer for %s, but got %s", #CTYPE, type2char(TYPEOF(obj))); \
        } \
        r_store_##CTYPE(r_number(obj), dest); \
    } while(0)

// An enum's R form is an ordered factor: integer storage plus a levels
// attribute, which is R's own enum. The names come from the schema, so
// nothing has to be generated into the pool.
//
// Ordered, not plain: a constructor's declaration position is its tag, and
// comparison follows that order in every other language. An unordered
// factor makes `<` return NA with a warning, so an ordering that holds
// everywhere else answers NA here. The levels are in declaration order, so
// R's own comparison then agrees with the wire tag.
//
// Factor codes are 1-based while the wire tag is 0-based. Both directions
// of that conversion live here and nowhere else, because an off-by-one
// between them corrupts silently -- every value still decodes, just to the
// neighbouring constructor.
static void attach_levels(SEXP obj, const Schema* schema) {
    SEXP levels = PROTECT(allocVector(STRSXP, (R_xlen_t)schema->size));
    for (size_t i = 0; i < schema->size; i++) {
        SET_STRING_ELT(levels, (R_xlen_t)i, mkChar(schema->keys[i]));
    }
    setAttrib(obj, R_LevelsSymbol, levels);
    UNPROTECT(1);
}

static void attach_factor_levels(SEXP obj, const Schema* schema) {
    SEXP levels = PROTECT(allocVector(STRSXP, (R_xlen_t)schema->size));
    for (size_t i = 0; i < schema->size; i++) {
        SET_STRING_ELT(levels, (R_xlen_t)i, mkChar(schema->keys[i]));
    }
    SEXP klass = PROTECT(allocVector(STRSXP, 2));
    SET_STRING_ELT(klass, 0, mkChar("ordered"));
    SET_STRING_ELT(klass, 1, mkChar("factor"));
    setAttrib(obj, R_LevelsSymbol, levels);
    setAttrib(obj, R_ClassSymbol, klass);
    UNPROTECT(2);
}

// Resolve a constructor name against the schema's table. A constructor's
// position in the declaration IS its wire tag. Returns -1 when the name is
// not a constructor of this type.
static long enum_tag_of_name(const Schema* schema, const char* name) {
    for (size_t i = 0; i < schema->size; i++) {
        if (strcmp(name, schema->keys[i]) == 0) {
            return (long)i;
        }
    }
    return -1;
}

// The tag a factor's code means, resolved through the factor's OWN levels
// rather than through its integer code. attach_factor_levels builds levels
// in schema order on the way out, but a factor a user built in sourced R
// carries whatever order R chose -- factor("G", levels = c("T","G","C","A"))
// has code 2, and taking that as the tag silently decodes as the schema's
// second constructor. Returns -1 for a code with no level; -2 for a level
// that is not a constructor of this type.
static long enum_tag_of_factor_code(const Schema* schema, SEXP levels, int code) {
    if (isNull(levels) || code == NA_INTEGER || code < 1 || code > LENGTH(levels)) {
        return -1;
    }
    long tag = enum_tag_of_name(schema, CHAR(STRING_ELT(levels, code - 1)));
    return tag < 0 ? -2 : tag;
}

#define HANDLE_UINT_TYPE(CTYPE, MAX) \
    do { \
        if (!(isInteger(obj) || isReal(obj))) { \
            MORLOC_ERROR("Expected integer for %s, but got %s", #CTYPE, type2char(TYPEOF(obj))); \
        } \
        r_store_##CTYPE(r_number(obj), dest); \
    } while(0)

// 64-bit fixed-width: distinct from HANDLE_*_TYPE because the full 64-bit
// range is only representable when the SEXP arrives as a bit64::integer64
// (REALSXP whose 8 bytes are an int64). For integer64 values the bits are
// memcpy'd directly -- no double round-trip, so the full [-2^63, 2^63-1]
// range round-trips losslessly. Plain REALSXP / INTSXP still work for
// convenience (e.g. integer literals from R user code), with the existing
// 2^53 precision ceiling.
static inline void r_store_int64_t(double value, void* dest) {
    if (ISNAN(value)) {
        MORLOC_ERROR("Cannot pack NA or NaN into int64_t");
    }
    value = trunc(value);
    if (value < -(double)R_DOUBLE_INT_MAX || value > (double)R_DOUBLE_INT_MAX) {
        MORLOC_ERROR(
            "Integer %.0f does not fit in R's numeric type"
            " (max 2^53 = 9007199254740992 for integer precision)."
            " Wrap with bit64::as.integer64() for the full Int64 range.",
            value);
    }
    *(int64_t*)dest = (int64_t)value;
}

static inline void r_store_uint64_t(double value, void* dest) {
    if (ISNAN(value)) {
        MORLOC_ERROR("Cannot pack NA or NaN into uint64_t");
    }
    value = trunc(value);
    if (value < 0 || value > (double)R_DOUBLE_INT_MAX) {
        MORLOC_ERROR(
            "Unsigned integer %.0f does not fit in R's numeric type"
            " (max 2^53 = 9007199254740992 for integer precision)."
            " Wrap with bit64::as.integer64() for the full UInt64 range.",
            value);
    }
    *(uint64_t*)dest = (uint64_t)value;
}

// MORLOC_INT from a number, inline BigInt: [size=1, value]
static inline void r_store_bigint(double value, void* dest) {
    if (ISNAN(value)) {
        MORLOC_ERROR("Cannot pack NA or NaN into MORLOC_INT");
    }
    value = trunc(value);
    // (double)INT64_MAX rounds to 2^63 and defeats the bound check;
    // anything outside [-2^53, 2^53] cannot have come from R as a
    // precise integer, so reject rather than silently corrupt.
    if (value < -(double)R_DOUBLE_INT_MAX || value > (double)R_DOUBLE_INT_MAX) {
        MORLOC_ERROR(
            "Integer %.0f does not fit in R's numeric type"
            " (max 2^53 = 9007199254740992 for integer precision).",
            value);
    }
    int64_t* fields = (int64_t*)dest;
    fields[0] = 1;
    fields[1] = (int64_t)value;
}

static inline void r_store_float(double d, void* dest) {
    if (morloc_f32_from_f64(d, (float*)dest) != 0) {
        MORLOC_ERROR("value %g out of range for F32", d);
    }
}

static inline void r_store_double(double d, void* dest) {
    *(double*)dest = d;
}

#define HANDLE_SINT64() \
    do { \
        if (is_integer64(obj)) { \
            int64_t v; \
            memcpy(&v, &REAL(obj)[0], sizeof(int64_t)); \
            if (v == INT64_MIN) { \
                MORLOC_ERROR("Cannot pack NA or NaN into int64_t"); \
            } \
            *(int64_t*)dest = v; \
            break; \
        } \
        if (!(isInteger(obj) || isReal(obj))) { \
            MORLOC_ERROR("Expected integer for int64_t, but got %s", type2char(TYPEOF(obj))); \
        } \
        r_store_int64_t(r_number(obj), dest); \
    } while(0)

#define HANDLE_UINT64() \
    do { \
        if (is_integer64(obj)) { \
            int64_t v; \
            memcpy(&v, &REAL(obj)[0], sizeof(int64_t)); \
            if (v < 0) { \
                MORLOC_ERROR("Negative integer64 %lld for uint64_t (R cannot hold values >= 2^63)", (long long)v); \
            } \
            *(uint64_t*)dest = (uint64_t)v; \
            break; \
        } \
        if (!(isInteger(obj) || isReal(obj))) { \
            MORLOC_ERROR("Expected integer for uint64_t, but got %s", type2char(TYPEOF(obj))); \
        } \
        r_store_uint64_t(r_number(obj), dest); \
    } while(0)

// {{{ write pass

// Write the n elements of an atomic vector with the checks the scalar path
// gives each element as a ScalarLogical/ScalarInteger/ScalarReal; 0 when
// the elements must take the scalar path instead.
static int r_write_atomic(const Schema* es, char* start, SEXP obj, size_t n) {
    size_t width = es->width;
    if (TYPEOF(obj) == LGLSXP) {
        if (es->type != MORLOC_BOOL) return 0;
        const int* x = LOGICAL(obj);
        for (size_t i = 0; i < n; i++) {
            if (x[i] == NA_LOGICAL) {
                MORLOC_ERROR("Expected one TRUE or FALSE for MORLOC_BOOL");
            }
            *(uint8_t*)(start + i * width) = (uint8_t)(x[i] != 0);
        }
        return 1;
    }
    const int* ix = NULL;
    const double* dx = NULL;
    if (TYPEOF(obj) == INTSXP) {
        ix = INTEGER(obj);
    } else if (TYPEOF(obj) == REALSXP && !is_integer64(obj)) {
        dx = REAL(obj);
    } else {
        return 0;
    }
    if (dx != NULL && es->type == MORLOC_FLOAT64 && width == sizeof(double)) {
        memcpy(start, dx, n * sizeof(double));
        return 1;
    }
#define R_ATOMIC_LOOP(STORE) \
    if (ix != NULL) { \
        for (size_t i = 0; i < n; i++) { \
            STORE(ix[i] == NA_INTEGER ? NA_REAL : (double)ix[i], start + i * width); \
        } \
    } else { \
        for (size_t i = 0; i < n; i++) { \
            STORE(dx[i], start + i * width); \
        } \
    } \
    return 1;
    switch (es->type) {
        case MORLOC_SINT8:   R_ATOMIC_LOOP(r_store_int8_t)
        case MORLOC_SINT16:  R_ATOMIC_LOOP(r_store_int16_t)
        case MORLOC_SINT32:  R_ATOMIC_LOOP(r_store_int32_t)
        case MORLOC_SINT64:  R_ATOMIC_LOOP(r_store_int64_t)
        case MORLOC_UINT8:   R_ATOMIC_LOOP(r_store_uint8_t)
        case MORLOC_UINT16:  R_ATOMIC_LOOP(r_store_uint16_t)
        case MORLOC_UINT32:  R_ATOMIC_LOOP(r_store_uint32_t)
        case MORLOC_UINT64:  R_ATOMIC_LOOP(r_store_uint64_t)
        case MORLOC_INT:     R_ATOMIC_LOOP(r_store_bigint)
        case MORLOC_FLOAT32: R_ATOMIC_LOOP(r_store_float)
        case MORLOC_FLOAT64: R_ATOMIC_LOOP(r_store_double)
        case MORLOC_NIL:
        case MORLOC_BOOL:
        case MORLOC_STRING:
        case MORLOC_ARRAY:
        case MORLOC_TUPLE:
        case MORLOC_MAP:
        case MORLOC_OPTIONAL:
        case MORLOC_TABLE:
        case MORLOC_ALPHABET:
        case MORLOC_RECUR:
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM:
        case MORLOC_ENUM:
        case MORLOC_VARIANT:
        default:
            return 0;
    }
#undef R_ATOMIC_LOOP
}

static void r_write_step(r_walk_t* w, const Schema* schema, void* dest, SEXP obj, size_t idx);

// Write a child into its slot: a leaf now, a compound node by call or by
// frame.
static void r_write_child(r_walk_t* w, const Schema* schema, void* dest, SEXP obj) {
    const Schema* s = r_resolve(schema);
    // A child that may write a tail waits behind a deferred sibling.
    int later = w->deferring && !s->fixed_width;
    if (!later && r_flat(w, s)) {
        r_write_step(w, s, dest, obj, 0);
        return;
    }
    r_frame_t f;
    memset(&f, 0, sizeof(f));
    f.schema = s;
    f.obj = obj;
    f.dest = dest;
    if (later) {
        r_defer(w, &f);
        return;
    }
    if (w->in_step && w->base != NULL) {
        w->deferring = 1;
        r_defer(w, &f);
        return;
    }
    r_push(w, &f);
}

static void r_write_step(r_walk_t* w, const Schema* schema, void* dest, SEXP obj, size_t idx){
    MAYFAIL
    void** cursor = w->cursor;

    switch (schema->type) {
        case MORLOC_NIL:
            // A nil slot has no width; nothing is written for it.
            if (obj != R_NilValue) {
                MORLOC_ERROR("Expected NULL for MORLOC_NIL, but got %s", type2char(TYPEOF(obj)));
            }
            break;
        case MORLOC_BOOL:
            if (!isLogical(obj)) {
                MORLOC_ERROR("Expected logical for MORLOC_BOOL, but got %s", type2char(TYPEOF(obj)));
            }
            if (XLENGTH(obj) != 1 || LOGICAL(obj)[0] == NA_LOGICAL) {
                MORLOC_ERROR("Expected one TRUE or FALSE for MORLOC_BOOL");
            }
            *((uint8_t*)dest) = (uint8_t)(LOGICAL(obj)[0] == TRUE);
            break;
        case MORLOC_SINT8:
            HANDLE_SINT_TYPE(int8_t, INT8_MIN, INT8_MAX);
            break;
        case MORLOC_SINT16:
            HANDLE_SINT_TYPE(int16_t, INT16_MIN, INT16_MAX);
            break;
        case MORLOC_SINT32:
            HANDLE_SINT_TYPE(int32_t, INT32_MIN, INT32_MAX);
            break;
        case MORLOC_SINT64:
            HANDLE_SINT64();
            break;
        case MORLOC_UINT8:
            HANDLE_UINT_TYPE(uint8_t, UINT8_MAX);
            break;
        // Bound by the constructor count rather than UINT8_MAX: a tag no
        // constructor claims is a type error, not an overflow.
        case MORLOC_ENUM: {
            // A factor carries 1-based codes; a character vector names the
            // constructor directly. A bare integer is deliberately NOT
            // accepted: it would be ambiguous between the wire tag and a
            // factor code, and the two differ by one.
            long tag = -1;
            if (isFactor(obj)) {
                SEXP levels = getAttrib(obj, R_LevelsSymbol);
                int code = asInteger(obj);
                tag = enum_tag_of_factor_code(schema, levels, code);
                if (tag == -1) {
                    MORLOC_ERROR("factor has no level for its code");
                }
                if (tag == -2) {
                    MORLOC_ERROR("'%s' is not a constructor of this type",
                                 CHAR(STRING_ELT(levels, code - 1)));
                }
            } else if (isString(obj) && LENGTH(obj) == 1) {
                const char* name = CHAR(STRING_ELT(obj, 0));
                tag = enum_tag_of_name(schema, name);
                if (tag < 0) {
                    MORLOC_ERROR("'%s' is not a constructor of this type", name);
                }
            } else {
                MORLOC_ERROR("Expected a factor or a constructor name, but got %s",
                             type2char(TYPEOF(obj)));
            }
            if (tag < 0 || (size_t)tag >= schema->size) {
                MORLOC_ERROR("enum tag %ld is out of range; the type has %zu constructors",
                             tag, schema->size);
            }
            *(uint8_t*)dest = (uint8_t)tag;
            break;
        }
        // An alphabet value is a raw(1) holding its symbol (FMT-14); any
        // other byte is refused (WIRE-15).
        case MORLOC_ALPHABET:
            if (TYPEOF(obj) != RAWSXP || LENGTH(obj) != 1) {
                MORLOC_ERROR("Expected a raw value of length 1 for an alphabet value, but got %s of length %d",
                             type2char(TYPEOF(obj)), (int)Rf_length(obj));
            }
            if (!morloc_alphabet_has(schema, RAW(obj)[0])) {
                MORLOC_ERROR("byte %u is not a symbol of its alphabet", (unsigned)RAW(obj)[0]);
            }
            *(uint8_t*)dest = RAW(obj)[0];
            break;
        case MORLOC_UINT16:
            HANDLE_UINT_TYPE(uint16_t, UINT16_MAX);
            break;
        case MORLOC_UINT32:
            HANDLE_UINT_TYPE(uint32_t, UINT32_MAX);
            break;
        case MORLOC_UINT64:
            HANDLE_UINT64();
            break;
        case MORLOC_INT: {
            // Inline BigInt: [size=1, value] -- no allocation needed
            if (is_integer64(obj)) {
                int64_t v;
                memcpy(&v, &REAL(obj)[0], sizeof(int64_t));
                if (v == INT64_MIN) {
                    MORLOC_ERROR("Cannot pack NA or NaN into MORLOC_INT");
                }
                int64_t* fields = (int64_t*)dest;
                fields[0] = 1;
                fields[1] = v;
                break;
            }
            if (!(isInteger(obj) || isReal(obj))) {
                MORLOC_ERROR("Expected integer or numeric for MORLOC_INT, but got %s", type2char(TYPEOF(obj)));
            }
            r_store_bigint(r_number(obj), dest);
            break;
        }
        case MORLOC_FLOAT32:
            if (!(isReal(obj) || isInteger(obj))) {
                MORLOC_ERROR("Expected numeric for MORLOC_FLOAT32, but got %s", type2char(TYPEOF(obj)));
            }
            r_store_float(r_number(obj), dest);
            break;

        case MORLOC_FLOAT64:
            if (!(isReal(obj) || isInteger(obj))) {
                MORLOC_ERROR("Expected numeric for MORLOC_FLOAT64, but got %s", type2char(TYPEOF(obj)));
            }
            r_store_double(r_number(obj), dest);
            break;
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM: {
            int64_t handle = i64_from_sexp(obj);
            R_TRY(mlc_write_handle_voidstar, handle, dest, cursor);
            break;
        }
        case MORLOC_STRING:
            {
                const char* str = NULL;
                size_t length = 0;
                switch(TYPEOF(obj)){
                    case CHARSXP:
                        str = r_str_value(obj, &length, false);
                        break;
                    case STRSXP:
                        if (LENGTH(obj) == 1) {
                            str = r_str_value(STRING_ELT(obj, 0), &length, false);
                        } else {
                            MORLOC_ERROR("Expected character of length 1");
                        }
                        break;
                    case RAWSXP:
                        // RAW() yields Rbyte* (unsigned char*); we treat the
                        // LENGTH(obj) bytes as an opaque char buffer. Cast to
                        // avoid a -Wpointer-sign mismatch (clang warns).
                        str = (const char*)RAW(obj);
                        length = LENGTH(obj);
                        break;
                    default:
                      MORLOC_ERROR("Expected a character type");
                      break;
                }

                Array* array = (Array*)dest;
                array->size = length;  // Do not include null terminator
                if(length > 0){
                    // String character data: natural alignment (1 byte for chars)
                    *cursor = r_align(w, *cursor, schema->parameters[0]->alignment);
                    array->data = r_rel(w, *cursor);
                    absptr_t tmp_ptr = r_abs(w, array->data);
                    memcpy(tmp_ptr, str, array->size);
                } else {
                    array->data = r_empty_rel(w);
                }

                // move cursor to the location after the copied data
                *cursor = (void*)(*(char**)cursor + array->size);
            }
            break;
        case MORLOC_ARRAY: {
            // Braced so the declarations below are legal directly under the
            // label: C forbids a declaration immediately after a case label
            // (a label must precede a statement). gcc allowed it; clang/ld64
            // (macOS) rejects it. Matches the braced MORLOC_RECUR/ISTREAM cases.
            Array* array = (Array*)dest;
            if (idx > 0) {
                // A sequence of compound elements, one per visit.
                if (idx >= array->size) break;
                const Schema* elem = r_resolve(schema->parameters[0]);
                char* start = (char*)w->cur.aux;
                if (idx + 1 < array->size) r_resume(w, idx + 1, start);
                r_write_child(w, elem, start + idx * elem->width, VECTOR_ELT(obj, idx));
                break;
            }
            // An alphabet sequence is a raw vector of its symbols (FMT-14),
            // or a list of raw(1) values.
            if (r_resolve(schema->parameters[0])->type == MORLOC_ALPHABET
                && TYPEOF(obj) != RAWSXP && TYPEOF(obj) != VECSXP && TYPEOF(obj) != NILSXP) {
                MORLOC_ERROR("Expected a raw vector for an alphabet sequence, but got %s",
                             type2char(TYPEOF(obj)));
            }
            array->size = (size_t)length(obj);
            if(array->size == 0){
                array->data = r_empty_rel(w);
                break;
            }

            // align cursor for element data placement
            // (bumps to 64 for primitive numerics for SIMD/BLAS)
            *cursor = r_align(w, *cursor, schema->parameters[0]->data_alignment);
            array->data = r_rel(w, *cursor);
            const Schema* element_schema = r_resolve(schema->parameters[0]);
            char* start;

            // Batched stream-handle array write: one registry lock for
            // all N handles. Accepts both VECSXP (list of bit64 scalars)
            // and REALSXP (bit64 vector, which stores int64 in REAL
            // slots).
            if ((element_schema->type == MORLOC_IFILE
                 || element_schema->type == MORLOC_OSTREAM
                 || element_schema->type == MORLOC_ISTREAM)
                && (TYPEOF(obj) == VECSXP
                    || (TYPEOF(obj) == REALSXP && is_integer64(obj)))) {
                const int64_t* handles;
                if (TYPEOF(obj) == REALSXP) {
                    handles = (const int64_t*)REAL(obj);
                } else {
                    int64_t* scratch = (int64_t*)R_alloc(array->size, sizeof(int64_t));
                    for (size_t i = 0; i < array->size; i++) {
                        scratch[i] = i64_from_sexp(VECTOR_ELT(obj, i));
                    }
                    handles = scratch;
                }
                *cursor = (void*)(*(char**)cursor + array->size * element_schema->width);
                start = r_abs(w, array->data);
                R_TRY(mlc_write_handles_voidstar,
                    handles, array->size, start, element_schema->width, cursor);
                break;
            }

            // An enum array is one vector carrying the levels, not a
            // sequence of values that each carry them: pull an element out
            // of a factor and the levels stay behind, leaving a bare
            // integer the scalar path rejects. Resolve the whole vector
            // here instead. A character vector of constructor names is
            // accepted for the same reason the scalar path accepts one.
            if (element_schema->type == MORLOC_ENUM
                && (isFactor(obj) || TYPEOF(obj) == STRSXP)) {
                *cursor = (void*)(*(char**)cursor + array->size * element_schema->width);
                start = r_abs(w, array->data);
                SEXP levels = isFactor(obj)
                    ? getAttrib(obj, R_LevelsSymbol)
                    : R_NilValue;
                for (size_t i = 0; i < array->size; i++) {
                    long tag;
                    if (isFactor(obj)) {
                        int code = INTEGER(obj)[i];
                        tag = enum_tag_of_factor_code(element_schema, levels, code);
                        if (tag == -1) {
                            MORLOC_ERROR("factor has no level for its code");
                        }
                        if (tag == -2) {
                            MORLOC_ERROR("'%s' is not a constructor of this type",
                                         CHAR(STRING_ELT(levels, code - 1)));
                        }
                    } else {
                        const char* name = CHAR(STRING_ELT(obj, i));
                        tag = enum_tag_of_name(element_schema, name);
                        if (tag < 0) {
                            MORLOC_ERROR("'%s' is not a constructor of this type", name);
                        }
                    }
                    *(uint8_t*)(start + i * element_schema->width) = (uint8_t)tag;
                }
                break;
            }

            switch (TYPEOF(obj)) {
                case STRSXP:
                    {
                        if(element_schema->type == MORLOC_STRING){
                            // set the cursor the the location after the array headers
                            *cursor = (void*)(*(char**)cursor + array->size * element_schema->width);
                            start = r_abs(w, array->data);
                            for(size_t i = 0; i < array->size; i++){
                                SEXP elem = STRING_ELT(obj, i);
                                r_write_child(w, element_schema, start + i * element_schema->width, elem);
                            }
                        } else {
                            MORLOC_ERROR("Expected character vector of length 1, but got length %ld", array->size);
                        }
                    }
                    break;
                case RAWSXP:  // Raw vectors
                    if (element_schema->type == MORLOC_ENUM) {
                        // A Vector of a nullary data type holds its tags.
                        for (size_t i = 0; i < array->size; i++) {
                            if ((size_t)RAW(obj)[i] >= element_schema->size) {
                                MORLOC_ERROR("enum tag %d is out of range; the type has %zu constructors",
                                             (int)RAW(obj)[i], element_schema->size);
                            }
                        }
                    } else if (element_schema->type == MORLOC_ALPHABET) {
                        for (size_t i = 0; i < array->size; i++) {
                            if (!morloc_alphabet_has(element_schema, RAW(obj)[i])) {
                                MORLOC_ERROR("element %zu has byte value %u, which is not a symbol of its alphabet",
                                             i, (unsigned)RAW(obj)[i]);
                            }
                        }
                    } else if (element_schema->type != MORLOC_UINT8) {
                        MORLOC_ERROR("Expected MORLOC_UINT8 for raw vector");
                    }
                    absptr_t tmp_ptr = r_abs(w, array->data);
                    memcpy(tmp_ptr, RAW(obj), array->size * sizeof(uint8_t));
                    *cursor = (void*)(*(char**)cursor + array->size * sizeof(uint8_t));
                    break;
                case VECSXP:  // This handles lists
                    *cursor = (void*)(*(char**)cursor + array->size * element_schema->width);
                    start = r_abs(w, array->data);
                    if (!r_flat(w, element_schema)) {
                        // One compound element per visit, starting here.
                        if (array->size > 1) r_resume(w, 1, start);
                        r_write_child(w, element_schema, start, VECTOR_ELT(obj, 0));
                        break;
                    }
                    for (size_t i = 0; i < array->size; i++) {
                        SEXP elem = VECTOR_ELT(obj, i);
                        r_write_child(w, element_schema, start + i * element_schema->width, elem);
                    }
                    break;
                // A scalar element is a temporary; it is written before the
                // next is made, never handed to a frame.
                case LGLSXP:
                    *cursor = (void*)(*(char**)cursor + array->size * element_schema->width);
                    start = r_abs(w, array->data);
                    if (r_write_atomic(element_schema, start, obj, array->size)) break;
                    for (int i = 0; i < array->size; i++) {
                        SEXP elem = PROTECT(ScalarLogical(LOGICAL(obj)[i]));
                        r_write_step(w, element_schema, start + i * element_schema->width, elem, 0);
                        UNPROTECT(1);
                    }
                    break;
                case INTSXP:
                    *cursor = (void*)(*(char**)cursor + array->size * element_schema->width);
                    start = r_abs(w, array->data);
                    if (r_write_atomic(element_schema, start, obj, array->size)) break;
                    for (int i = 0; i < array->size; i++) {
                        SEXP elem = PROTECT(ScalarInteger(INTEGER(obj)[i]));
                        r_write_step(w, element_schema, start + i * element_schema->width, elem, 0);
                        UNPROTECT(1);
                    }
                    break;
                case REALSXP:
                    *cursor = (void*)(*(char**)cursor + array->size * element_schema->width);
                    start = r_abs(w, array->data);
                    // bit64::integer64 storage: REALSXP's 8 bytes per
                    // cell ARE the int64. For SINT64 / UINT64 element
                    // schemas we can memcpy the whole vector directly
                    // and bypass the per-element ScalarReal round-trip
                    // (which would strip the integer64 class).
                    if (is_integer64(obj) && (element_schema->type == MORLOC_SINT64
                                              || element_schema->type == MORLOC_UINT64)) {
                        for (size_t i = 0; i < array->size; i++) {
                            if (((const int64_t*)REAL(obj))[i] == INT64_MIN) {
                                MORLOC_ERROR("Cannot pack NA into an int64 element at index %zu", i);
                            }
                        }
                        if (element_schema->type == MORLOC_UINT64) {
                            const int64_t* v = (const int64_t*)REAL(obj);
                            for (size_t i = 0; i < array->size; i++) {
                                if (v[i] < 0) {
                                    MORLOC_ERROR("Negative integer64 %lld for uint64_t at index %zu (R cannot hold values >= 2^63)",
                                                 (long long)v[i], i);
                                }
                            }
                        }
                        memcpy(start, REAL(obj), array->size * sizeof(int64_t));
                        break;
                    }
                    if (r_write_atomic(element_schema, start, obj, array->size)) break;
                    int elem_i64 = is_integer64(obj);
                    for (int i = 0; i < array->size; i++) {
                        SEXP elem = PROTECT(elem_i64
                            ? make_integer64_scalar(((const int64_t*)REAL(obj))[i])
                            : ScalarReal(REAL(obj)[i]));
                        r_write_step(w, element_schema, start + i * element_schema->width, elem, 0);
                        UNPROTECT(1);
                    }
                    break;
                default:
                    MORLOC_ERROR("Unsupported type in to_voidstar array: %s", type2char(TYPEOF(obj)));
            }
            break;
        }

        case MORLOC_TUPLE:
            if (!isVectorList(obj)) {
                MORLOC_ERROR("Expected list for MORLOC_TUPLE, but got %s", type2char(TYPEOF(obj)));
            }

            {
                R_xlen_t size = xlength(obj);
                if ((size_t)size != schema->size) {
                    MORLOC_ERROR("Expected tuple of length %zu, but found list of length %zu", schema->size, (size_t)size);
                }
                for (R_xlen_t i = 0; i < size; ++i) {
                    SEXP item = VECTOR_ELT(obj, i);
                    r_write_child(w, schema->parameters[i], (char*)dest + schema->offsets[i], item);
                }
            }
            break;

        case MORLOC_MAP:
            {
                if (isNewList(obj)) {
                    // Handle named list
                    SEXP names = getAttrib(obj, R_NamesSymbol);
                    if (names == R_NilValue) {
                        MORLOC_ERROR("List must have names for MORLOC_MAP");
                    }
                    R_xlen_t found = 0;
                    for (size_t i = 0; i < schema->size; ++i) {
                        int index = r_field_index(names, schema->keys[i]);
                        found += index != -1;
                        if (index != -1) {
                            SEXP value = VECTOR_ELT(obj, index);
                            r_write_child(w, schema->parameters[i], (char*)dest + schema->offsets[i], value);
                        } else if (schema->parameters[i]->type == MORLOC_OPTIONAL) {
                            *(relptr_t*)((char*)dest + schema->offsets[i]) = RELNULL;
                        } else {
                            r_names_error(schema, names);
                        }
                    }
                    if (found != xlength(obj)) r_names_error(schema, names);
                } else {
                    MORLOC_ERROR("Expected a named list for MORLOC_MAP");
                }
            }
            break;

        case MORLOC_VARIANT: {
            // Tag byte, determined padding, then a relptr to the arm's
            // fields written at the cursor. A nullary arm writes RELNULL and
            // allocates nothing, matching the wire form.
            ssize_t wtag = variant_tag_of(schema, obj);
            if (wtag < 0) MORLOC_ERROR("not a constructor of this `data` type");
            const Schema* warm = schema->parameters[wtag];
            *((uint8_t*)dest) = (uint8_t)wtag;
            memset((char*)dest + 1, 0, MORLOC_VARIANT_PAYLOAD_OFFSET - 1);
            if (warm->size == 0) {
                *(relptr_t*)((char*)dest + MORLOC_VARIANT_PAYLOAD_OFFSET) = RELNULL;
            } else {
                SEXP wfields = VECTOR_ELT(obj, 1);
                size_t warm_align = warm->alignment;
                *cursor = r_align(w, *cursor, warm_align);
                *(relptr_t*)((char*)dest + MORLOC_VARIANT_PAYLOAD_OFFSET) = r_rel(w, *cursor);
                void* arm_dest = *cursor;
                *cursor = (void*)((char*)*cursor + warm->width);
                r_write_child(w, warm, arm_dest, wfields);
            }
            break;
        }

        case MORLOC_OPTIONAL:
            // The slot is a relptr. Absent -> write RELNULL. Present ->
            // align the cursor for the inner T, write the inner's relptr
            // into the slot, advance the cursor past T's width, then fill
            // T's body.
            if (obj == R_NilValue) {
                *((relptr_t*)dest) = RELNULL;
            } else {
                const Schema* inner_schema = r_resolve(schema->parameters[0]);
                size_t inner_align = inner_schema->alignment;
                *cursor = r_align(w, *cursor, inner_align);
                *(relptr_t*)dest = r_rel(w, *cursor);
                void* inner_dest = *cursor;
                *cursor = (void*)((char*)*cursor + inner_schema->width);
                r_write_child(w, inner_schema, inner_dest, obj);
            }
            break;

        case MORLOC_TABLE:
        case MORLOC_RECUR:
        default:
            MORLOC_ERROR("Unhandled schema type %d in to_voidstar_inner", (int)schema->type);
            break;
    }
}

// Step the frames of a write walk to the end, laying out the children a
// step deferred after it returns (SLOT-36).
static void r_write_run(r_walk_t* w) {
    while (r_next(w)) {
        w->in_step = 1;
        w->deferring = 0;
        r_write_step(w, w->cur.schema, w->cur.dest, w->cur.obj, w->cur.idx);
        w->in_step = 0;
        w->deferring = 0;
        while (w->later_len > 0) {
            r_push(w, &r_later[--w->later_len]);
        }
    }
}

// Write `obj` into the slot at `dest`, appending variable-length parts at
// the cursor.
static void* to_voidstar_inner(void* dest, void** cursor, SEXP obj, const Schema* schema){
    r_walk_t w;
    r_walk_init(&w, schema);
    w.cursor = cursor;
    r_write_child(&w, schema, dest, obj);
    r_write_run(&w);
    return dest;
}

typedef struct {
    SEXP obj;
    Schema* schema;
    void* held;
    void* dest;
} r_encode_t;

static SEXP r_encode_body(void* data) { MAYFAIL
    r_encode_t* e = (r_encode_t*)data;
    size_t total_size = get_shm_size(e->schema, e->obj);
    e->dest = R_TRY(shmalloc, total_size);
    void* cursor = (void*)((char*)e->dest + e->schema->width);
    to_voidstar_inner(e->dest, &cursor, e->obj, e->schema);
    return R_NilValue;
}

static void r_encode_cleanup(void* data, Rboolean jump) {
    if (!jump) return;
    r_encode_t* e = (r_encode_t*)data;
    void* blocks[2] = { e->dest, e->held };
    for (int i = 0; i < 2; i++) {
        if (blocks[i] != NULL) {
            char* errmsg = NULL;
            shfree(blocks[i], &errmsg);
            free(errmsg);
        }
    }
}

// Encode `obj` into a new SHM block. When the encoding raises an R error,
// the new block, the caller's block `held` (may be NULL) and `schema` are
// released before the error continues.
static void* to_voidstar(SEXP obj, Schema* schema, void* held) {
    r_encode_t e = { obj, schema, held, NULL };
    SEXP cont = PROTECT(R_MakeUnwindCont());
    R_UnwindProtect(r_encode_body, &e, r_encode_cleanup, &e, cont);
    UNPROTECT(1);
    return e.dest;
}

// }}} write pass

// }}} to_voidstar

// {{{ from_voidstar

// Store a finished node into its parent's slot, or as the PROTECTed root.
static void r_store(r_walk_t* w, unsigned char slot_kind, SEXP parent, R_xlen_t slot, SEXP obj) {
    if (slot_kind == R_SLOT_ROOT) {
        w->result = obj;
        PROTECT(obj);
        return;
    }
    SET_VECTOR_ELT(parent, slot, obj);
}

// How an R value holds an array, decided by its element type and, for a
// Vector of a nullary data type, the "vector" form: one decision for the
// decoder and the literal builder (NATIVE-9).
typedef enum {
    RF_LOGICAL, RF_INTEGER, RF_DOUBLE, RF_INT64, RF_RAW, RF_FACTOR,
    RF_CHARACTER, RF_LIST
} r_array_form_t;

static r_array_form_t r_array_form(const Schema* array_schema, const Schema* element_schema) {
    switch (element_schema->type) {
        case MORLOC_BOOL:    return RF_LOGICAL;
        case MORLOC_SINT8:
        case MORLOC_SINT16:
        case MORLOC_UINT16:
        case MORLOC_INT:     return RF_INTEGER;
        case MORLOC_SINT32:
        case MORLOC_UINT32:
        case MORLOC_FLOAT32:
        case MORLOC_FLOAT64: return RF_DOUBLE;
        case MORLOC_SINT64:
        case MORLOC_UINT64:  return RF_INT64;
        case MORLOC_UINT8:   return RF_RAW;
        case MORLOC_ALPHABET: return RF_RAW;
        case MORLOC_ENUM:
            return (array_schema->hint != NULL && strcmp(array_schema->hint, "vector") == 0)
                ? RF_RAW : RF_FACTOR;
        case MORLOC_STRING:  return RF_CHARACTER;
        case MORLOC_NIL:
        case MORLOC_ARRAY:
        case MORLOC_TUPLE:
        case MORLOC_MAP:
        case MORLOC_OPTIONAL:
        case MORLOC_TABLE:
        case MORLOC_RECUR:
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM:
        case MORLOC_VARIANT:
        default:             return RF_LIST;
    }
}

// The atomic vector of `n` fixed-width elements at `start` (wire layout),
// in `form`.
static SEXP r_atomic_from_bytes(r_array_form_t form, const Schema* element_schema, const char* start, size_t n) {
    MAYFAIL
    SEXP obj;
    switch (element_schema->type) {
        case MORLOC_BOOL:
            obj = PROTECT(allocVector(LGLSXP, n));
            for (size_t i = 0; i < n; i++) LOGICAL(obj)[i] = start[i] ? TRUE : FALSE;
            break;
        case MORLOC_SINT8:
            obj = PROTECT(allocVector(INTSXP, n));
            for (size_t i = 0; i < n; i++) INTEGER(obj)[i] = ((const int8_t*)start)[i];
            break;
        case MORLOC_SINT16:
            obj = PROTECT(allocVector(INTSXP, n));
            for (size_t i = 0; i < n; i++) INTEGER(obj)[i] = ((const int16_t*)start)[i];
            break;
        case MORLOC_UINT16:
            obj = PROTECT(allocVector(INTSXP, n));
            for (size_t i = 0; i < n; i++) INTEGER(obj)[i] = ((const uint16_t*)start)[i];
            break;
        // INT32_MIN is NA_integer_ in R, so an I32 array is double; a double
        // holds every int32 and uint32 exactly.
        case MORLOC_SINT32:
            obj = PROTECT(allocVector(REALSXP, n));
            for (size_t i = 0; i < n; i++) REAL(obj)[i] = ((const int32_t*)start)[i];
            break;
        case MORLOC_UINT32:
            obj = PROTECT(allocVector(REALSXP, n));
            for (size_t i = 0; i < n; i++) REAL(obj)[i] = ((const uint32_t*)start)[i];
            break;
        // bit64::integer64 storage is bit-identical to an int64_t array.
        case MORLOC_SINT64:
            for (size_t i = 0; i < n; i++) {
                if (((const int64_t*)start)[i] == INT64_MIN) {
                    MORLOC_ERROR("Int64 value at index %zu is bit64's NA (-2^63) and does not fit in R's integer64", i);
                }
            }
            obj = PROTECT(alloc_integer64(n));
            if (n > 0) memcpy(REAL(obj), start, n * sizeof(int64_t));
            break;
        case MORLOC_UINT64:
            for (size_t i = 0; i < n; i++) {
                uint64_t u = ((const uint64_t*)start)[i];
                if (u > (uint64_t)INT64_MAX) {
                    MORLOC_ERROR("UInt64 value %llu at index %zu does not fit in R's integer64 (max 2^63-1)",
                                 (unsigned long long)u, i);
                }
            }
            obj = PROTECT(alloc_integer64(n));
            if (n > 0) memcpy(REAL(obj), start, n * sizeof(uint64_t));
            break;
        case MORLOC_UINT8:
            obj = PROTECT(allocVector(RAWSXP, n));
            if (n > 0) memcpy(RAW(obj), start, n);
            break;
        case MORLOC_ALPHABET:
            for (size_t i = 0; i < n; i++) {
                if (!morloc_alphabet_has(element_schema, ((const uint8_t*)start)[i])) {
                    MORLOC_ERROR("byte %u at index %zu is not a symbol of its alphabet",
                                 (unsigned)((const uint8_t*)start)[i], i);
                }
            }
            obj = PROTECT(allocVector(RAWSXP, n));
            if (n > 0) memcpy(RAW(obj), start, n);
            break;
        // A factor's storage is 1-based codes; the raw form holds the tags
        // and names the constructors in a levels attribute.
        case MORLOC_ENUM:
            if (form == RF_RAW) {
                obj = PROTECT(allocVector(RAWSXP, n));
                if (n > 0) memcpy(RAW(obj), start, n);
                attach_levels(obj, element_schema);
            } else {
                obj = PROTECT(allocVector(INTSXP, n));
                for (size_t i = 0; i < n; i++) INTEGER(obj)[i] = (int)((const uint8_t*)start)[i] + 1;
                attach_factor_levels(obj, element_schema);
            }
            break;
        case MORLOC_FLOAT32:
            obj = PROTECT(allocVector(REALSXP, n));
            for (size_t i = 0; i < n; i++) REAL(obj)[i] = ((const float*)start)[i];
            break;
        case MORLOC_FLOAT64:
            obj = PROTECT(allocVector(REALSXP, n));
            if (n > 0) memcpy(REAL(obj), start, n * sizeof(double));
            break;
        // Inline BigInt elements: [size:i64, value:i64]. Int is R's 32-bit
        // integer.
        case MORLOC_INT: {
            size_t elem_w = element_schema->width;
            for (size_t i = 0; i < n; i++) {
                const int64_t* f = (const int64_t*)(start + i * elem_w);
                if (f[0] > 1) {
                    MORLOC_ERROR(
                        "Integer overflow at array index %zu: %lld-limb BigInt"
                        " does not fit in R's numeric type"
                        " (max 2^53 = 9007199254740992 for integer precision).",
                        i, (long long)f[0]);
                }
                int64_t val = (f[0] == 0) ? 0 : f[1];
                if (val <= INT32_MIN || val > INT32_MAX) {
                    MORLOC_ERROR(
                        "Integer overflow at array index %zu: Int value %lld"
                        " does not fit in R's integer (-2147483647 to 2147483647).",
                        i, (long long)val);
                }
            }
            obj = PROTECT(allocVector(INTSXP, n));
            for (size_t i = 0; i < n; i++) {
                const int64_t* f = (const int64_t*)(start + i * elem_w);
                INTEGER(obj)[i] = (int)((f[0] == 0) ? 0 : f[1]);
            }
            break;
        }
        case MORLOC_NIL:
        case MORLOC_STRING:
        case MORLOC_ARRAY:
        case MORLOC_TUPLE:
        case MORLOC_MAP:
        case MORLOC_OPTIONAL:
        case MORLOC_TABLE:
        case MORLOC_RECUR:
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM:
        case MORLOC_VARIANT:
        default:
            MORLOC_INTERNAL_ABORT("r_atomic_from_bytes: no atomic form for this element type");
    }
    UNPROTECT(1);
    return obj;
}

static void r_read_step(r_walk_t* w, const Schema* schema, const void* data, size_t idx, unsigned char slot_kind, SEXP parent, R_xlen_t slot);

// Read a child into its parent's slot: a leaf now, a compound node by call
// or by frame.
static void r_read_child(r_walk_t* w, const Schema* schema, const void* data, unsigned char slot_kind, SEXP parent, R_xlen_t slot) {
    const Schema* s = r_resolve(schema);
    if (r_flat(w, s)) {
        r_read_step(w, s, data, 0, slot_kind, parent, slot);
        return;
    }
    r_frame_t f;
    memset(&f, 0, sizeof(f));
    f.schema = s;
    f.dest = (void*)data;
    f.obj = parent;
    f.slot = slot;
    f.slot_kind = slot_kind;
    r_push(w, &f);
}

static void r_read_step(r_walk_t* w, const Schema* schema, const void* data, size_t idx, unsigned char slot_kind, SEXP parent, R_xlen_t slot) {
    MAYFAIL
    const morloc_space_t space = w->space;

    if(data == NULL){
        MORLOC_ERROR("NULL data (%s:%d in %s)", __FILE__, __LINE__, __func__);
    }

    if(schema == NULL){
        MORLOC_ERROR("NULL schema (%s:%d in %s)", __FILE__, __LINE__, __func__);
    }

    if (idx > 0) {
        // A list of compound elements, one per visit: `parent` is the
        // container built on the first visit.
        const Array* array = (const Array*)data;
        if (idx >= array->size) return;
        const Schema* element_schema = r_resolve(schema->parameters[0]);
        const char* start = (const char*)w->cur.aux;
        if (idx + 1 < array->size) r_resume(w, idx + 1, w->cur.aux);
        r_read_child(w, element_schema, start + element_schema->width * idx, slot_kind, parent, (R_xlen_t)idx);
        return;
    }

    SEXP obj = R_NilValue;
    switch (schema->type) {
        case MORLOC_NIL:
            obj = R_NilValue;
            break;
        case MORLOC_BOOL:
            obj = ScalarLogical((bool)*(uint8_t*)data);
            break;
        case MORLOC_SINT8:
            obj = ScalarInteger((int)(*(int8_t*)data));
            break;
        case MORLOC_SINT16:
            obj = ScalarInteger((int)(*(int16_t*)data));
            break;
        case MORLOC_SINT32:
            // R's integer reserves INT32_MIN as NA_integer_, so storing the
            // full Int32 range as INTSXP would conflate the legitimate value
            // -2^31 with missing data. Use REALSXP (double) instead -- int32
            // fits in 53 bits, so values round-trip exactly.
            obj = ScalarReal((double)(*(int32_t*)data));
            break;
        case MORLOC_SINT64: {
            // Int64 maps to bit64::integer64 in R: a REALSXP whose 8 bytes
            // are the int64, tagged with its class. bit64 reserves
            // INT64_MIN for NA, so that one value cannot enter R.
            int64_t val = *(int64_t*)data;
            if (val == INT64_MIN) {
                MORLOC_ERROR("Int64 value %lld is bit64's NA and does not fit in R's integer64",
                             (long long)val);
            }
            obj = PROTECT(make_integer64_scalar(val));
            UNPROTECT(1);
            break;
        }
        case MORLOC_UINT8:
            obj = ScalarInteger((int)(*(uint8_t*)data));
            break;
        // The 0-based wire tag reaches R as a plain integer; the generated
        // wrapper turns it into a factor, which is where the 1-based
        // adjustment belongs -- R factor codes start at 1.
        case MORLOC_ENUM:
            obj = PROTECT(ScalarInteger((int)(*(uint8_t*)data) + 1));
            attach_factor_levels(obj, schema);
            UNPROTECT(1);
            break;
        case MORLOC_ALPHABET:
            if (!morloc_alphabet_has(schema, *(const uint8_t*)data)) {
                MORLOC_ERROR("byte %u is not a symbol of its alphabet", (unsigned)*(const uint8_t*)data);
            }
            obj = ScalarRaw(*(const uint8_t*)data);
            break;
        case MORLOC_UINT16:
            obj = ScalarInteger((int)(*(uint16_t*)data));
            break;
        case MORLOC_UINT32:
            obj = ScalarReal((double)(*(uint32_t*)data));
            break;
        case MORLOC_UINT64: {
            // UInt64 maps to bit64::integer64 in R. bit64 is signed,
            // so values with the high bit set will appear negative in R
            // user code -- this is the bit64 contract and matches how
            // we tag (uint64_t)val by reinterpret. No range check
            // needed; the full UInt64 range round-trips bit-for-bit.
            uint64_t val = *(uint64_t*)data;
            if (val > (uint64_t)INT64_MAX) {
                MORLOC_ERROR("UInt64 value %llu does not fit in R's integer64 (max 2^63-1)",
                             (unsigned long long)val);
            }
            int64_t bits = (int64_t)val;
            obj = PROTECT(make_integer64_scalar(bits));
            UNPROTECT(1);
            break;
        }
        case MORLOC_FLOAT32:
            obj = ScalarReal((double)(*(float*)data));
            break;
        case MORLOC_FLOAT64:
            obj = ScalarReal(*(double*)data);
            break;
        case MORLOC_INT: {
            // Inline BigInt: [size:i64, value_or_relptr:i64]
            const int64_t* fields = (const int64_t*)data;
            int64_t bigint_size = fields[0];
            if (bigint_size <= 1) {
                int64_t val = (bigint_size == 0) ? 0 : fields[1];
                if (val > INT32_MIN && val <= INT32_MAX) {
                    obj = ScalarInteger((int)val);
                } else {
                    MORLOC_ERROR(
                        "Integer overflow: Int value %lld does not fit in R's integer"
                        " (-2147483647 to 2147483647).",
                        (long long)val);
                }
            } else {
                // Overflow: multi-limb integer
                MORLOC_ERROR(
                    "Integer overflow: %lld-limb integer (%lld bits)"
                    " does not fit in R's numeric type (max 2^53 for integer precision).",
                    (long long)bigint_size, (long long)(bigint_size * 64));
            }
            break;
        }
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM: {
            uint8_t kind = (schema->type == MORLOC_IFILE)   ? MLC_KIND_IFILE
                         : (schema->type == MORLOC_OSTREAM) ? MLC_KIND_OSTREAM
                         :                                    MLC_KIND_ISTREAM;
            int64_t handle = R_TRY(mlc_read_handle_voidstar, data, space, kind, schema);
            obj = make_integer64_scalar(handle);
            break;
        }
        case MORLOC_STRING: {
                if (schema->hint != NULL && strcmp(schema->hint, "raw") == 0){
                    Array* raw_array = (Array*)data;
                    if(raw_array->size > 0){
                        void* tmp_ptr = R_TRY_READ(resolve_array, raw_array->data, raw_array->size, 1, space);
                        obj = PROTECT(allocVector(RAWSXP, raw_array->size));
                        memcpy(RAW(obj), tmp_ptr, raw_array->size);
                    } else {
                        obj = PROTECT(allocVector(RAWSXP, 0));
                    }
                    UNPROTECT(1);
                } else {
                    Array* str_array = (Array*)data;
                    if(str_array->size > 0){
                        void* tmp_ptr = R_TRY_READ(resolve_array, str_array->data, str_array->size, 1, space);
                        SEXP chr = PROTECT(mkCharLenCE(tmp_ptr, (int)str_array->size, CE_UTF8));
                        obj = PROTECT(ScalarString(chr));
                    } else {
                        SEXP chr = PROTECT(mkChar(""));
                        obj = PROTECT(ScalarString(chr));
                    }
                    UNPROTECT(2);
                }
            }
            break;
        case MORLOC_ARRAY:
            {
                Array* array = (Array*)data;
                const Schema* element_schema = r_resolve(schema->parameters[0]);
                r_array_form_t form = r_array_form(schema, element_schema);
                if (form == RF_LIST) {
                    // A list of compound values: store it, then fill its
                    // elements in place.
                    obj = PROTECT(allocVector(VECSXP, array->size));
                    r_store(w, slot_kind, parent, slot, obj);
                    UNPROTECT(1);
                    if (array->size == 0) {
                        return;
                    }
                    char* start = (char*)R_TRY_READ(resolve_array, array->data, array->size, element_schema->width, space);
                    size_t width = element_schema->width;
                    if (r_flat(w, element_schema)) {
                        for (size_t i = 0; i < array->size; i++) {
                            r_read_child(w, element_schema, start + width * i, R_SLOT_LIST, obj, (R_xlen_t)i);
                        }
                        return;
                    }
                    // One compound element per visit, starting here; later
                    // visits find the container in `parent`.
                    w->cur.obj = obj;
                    w->cur.slot_kind = R_SLOT_LIST;
                    if (array->size > 1) r_resume(w, 1, start);
                    r_read_child(w, element_schema, start, R_SLOT_LIST, obj, 0);
                    return;
                }
                if (form == RF_CHARACTER) {
                    obj = PROTECT(allocVector(STRSXP, array->size));
                    if (array->size > 0) {
                        char* start = (char*)R_TRY_READ(resolve_array, array->data, array->size, element_schema->width, space);
                        size_t width = element_schema->width;
                        for (size_t i = 0; i < array->size; i++) {
                            Array* str_array = (Array*)(start + i * width);
                            SEXP item;
                            if (str_array->size == 0) {
                                item = PROTECT(mkCharLen("", 0));
                            } else {
                                void* str_ptr = R_TRY_WITH_READ(UNPROTECT(1), resolve_array, str_array->data, str_array->size, 1, space);
                                item = PROTECT(mkCharLenCE(str_ptr, (int)str_array->size, CE_UTF8));
                            }
                            UNPROTECT(1);
                            SET_STRING_ELT(obj, i, item);
                        }
                    }
                    UNPROTECT(1);
                } else {
                    const char* start = NULL;
                    if (array->size > 0) {
                        start = (const char*)R_TRY_READ(resolve_array, array->data, array->size, element_schema->width, space);
                    }
                    obj = r_atomic_from_bytes(form, element_schema, start, array->size);
                }
            }
            break;
        case MORLOC_TUPLE: {
            obj = PROTECT(allocVector(VECSXP, schema->size));
            r_store(w, slot_kind, parent, slot, obj);
            UNPROTECT(1);
            for (size_t i = 0; i < schema->size; i++) {
                void* item_ptr = (char*)data + schema->offsets[i];
                r_read_child(w, schema->parameters[i], item_ptr, R_SLOT_LIST, obj, (R_xlen_t)i);
            }
            return;
        }
        case MORLOC_MAP: {
            // R_NilValue is a legitimate field value: it stands for both
            // MORLOC_NIL fields and absent MORLOC_OPTIONAL fields (the
            // recursive `?T` tail of an LL, for instance).
            obj = PROTECT(allocVector(VECSXP, schema->size));
            SEXP names = PROTECT(allocVector(STRSXP, schema->size));
            for (size_t i = 0; i < schema->size; i++) {
                SET_STRING_ELT(names, i, mkChar(schema->keys[i]));
            }
            setAttrib(obj, R_NamesSymbol, names);
            r_store(w, slot_kind, parent, slot, obj);
            UNPROTECT(2);
            for (size_t i = 0; i < schema->size; i++) {
                void* item_ptr = (char*)data + schema->offsets[i];
                r_read_child(w, schema->parameters[i], item_ptr, R_SLOT_LIST, obj, (R_xlen_t)i);
            }
            return;
        }
        case MORLOC_VARIANT: {
            // A payload-bearing `data` value crosses as a STRUCTURAL pair --
            // the constructor's name and a list of its fields -- because the
            // generic marshaller has no pool-level type to build. Documented
            // interim form; see the note on the Python/R variant spelling in
            // the code generator.
            uint8_t vtag = *(const uint8_t*)data;
            if ((size_t)vtag >= schema->size) {
                if (reading_runtime_value) { MORLOC_INTERNAL_ABORT("variant tag is out of range for this type"); }
                MORLOC_ERROR("variant tag is out of range for this type");
            }
            const Schema* varm = schema->parameters[vtag];
            SEXP pair = PROTECT(allocVector(VECSXP, 2));
            SET_VECTOR_ELT(pair, 0, mkString(schema->keys[vtag]));
            r_store(w, slot_kind, parent, slot, pair);
            UNPROTECT(1);
            relptr_t vrel = *(const relptr_t*)((const char*)data + MORLOC_VARIANT_PAYLOAD_OFFSET);
            if (vrel == RELNULL) {
                SET_VECTOR_ELT(pair, 1, allocVector(VECSXP, 0));
                return;
            }
            const void* payload = R_TRY_READ(resolve_region, vrel, varm->width, space);
            r_read_child(w, varm, payload, R_SLOT_LIST, pair, 1);
            return;
        }
        case MORLOC_OPTIONAL: {
            // The Optional slot is a relptr (RELNULL = absent). Resolve and
            // read the inner T's body into this same slot when present.
            relptr_t relptr = *(const relptr_t*)data;
            if (relptr == RELNULL) {
                obj = R_NilValue;
                break;
            }
            const Schema* inner = r_resolve(schema->parameters[0]);
            const void* inner_abs = R_TRY_READ(resolve_region, relptr, inner->width, space);
            r_read_child(w, schema->parameters[0], inner_abs, slot_kind, parent, slot);
            return;
        }
        case MORLOC_TABLE:
        case MORLOC_RECUR:
        default:
            MORLOC_ERROR("Unsupported schema type %d in from_voidstar", (int)schema->type);
    }

    r_store(w, slot_kind, parent, slot, obj);
}

// Build the R value at `data`. The result is unprotected on return.
static SEXP from_voidstar(const void* data, const Schema* schema, morloc_space_t space) {
    r_walk_t w;
    r_walk_init(&w, schema);
    w.space = space;
    r_read_child(&w, schema, data, R_SLOT_ROOT, R_NilValue, 0);
    while (r_next(&w)) {
        r_read_step(&w, w.cur.schema, w.cur.dest, w.cur.idx, w.cur.slot_kind, w.cur.obj, w.cur.slot);
    }
    UNPROTECT(1);
    return w.result;
}

// }}} from_voidstar

// {{{ exported morloc API functions

// Fork generation of the process that created the daemon (FORK-14)
static uint64_t daemon_creator_generation = UINT64_MAX;

// Close the daemon when the R object dies
static void daemon_finalizer(SEXP ptr) {
    if (!R_ExternalPtrAddr(ptr)) return;
    // Skip cleanup in forked children -- they must not unlink the socket file
    if (daemon_creator_generation != UINT64_MAX && morloc_fork_generation() != daemon_creator_generation) {
        R_ClearExternalPtr(ptr);
        return;
    }
    language_daemon_t* daemon = (language_daemon_t*)R_ExternalPtrAddr(ptr);
    if(daemon != NULL){
        close_daemon(&daemon);
    }
    R_ClearExternalPtr(ptr);
}

// {{{ stdio

SEXP morloc_set_line_buffered(void) {
    // Only stderr - stdout is left fully buffered for performance
    // and flushed explicitly after each job.
    setvbuf(stderr, NULL, _IOLBF, 0);
    return R_NilValue;
}

// }}} stdio


// Sets whether a value is being converted between languages; its value is
// what that was.
SEXP morloc_set_crossing(SEXP now) {
    int outer = r_crossing;
    r_crossing = asLogical(now) == TRUE;
    return ScalarLogical(outer);
}

SEXP morloc_is_crossing(void) {
    return ScalarLogical(r_crossing);
}

// Records an error raised by source code that converts a value.
SEXP morloc_conversion_failed(SEXP text) {
    r_crossing = 1;
    morloc_note_conversion_failure(translateCharUTF8(STRING_ELT(text, 0)));
    return R_NilValue;
}

SEXP morloc_quiet_conversions_r(SEXP quiet) {
    return ScalarLogical(morloc_quiet_conversions(asLogical(quiet) == TRUE));
}

// Evaluates a call of R code that converts a value, between languages if
// r_crossing says so.
static SEXP eval_conversion(SEXP call, SEXP env) {
    if (!r_crossing) return eval(call, env);
    SEXP quoted = PROTECT(lang2(install("quote"), call));
    SEXP cross = PROTECT(lang3(MORLOC_FIND_IN_FRAME(pool_env(), install(".mlc_eval_cross")), quoted, env));
    r_crossing = 0;
    SEXP value = eval(cross, pool_env());
    r_crossing = 1;
    UNPROTECT(2);
    return value;
}

// put_value
// With `self_contained_r` true the packet embeds the value rather than
// referencing a shared-memory block, for a value that must outlive this
// dispatch's blocks, such as a closure's captured value applied back
// later from another pool.
static SEXP pack_value(SEXP obj_r, SEXP schema_r, SEXP self_contained_r) { MAYFAIL
    bool self_contained = (TYPEOF(self_contained_r) == LGLSXP && LENGTH(self_contained_r) == 1)
                        ? (LOGICAL(self_contained_r)[0] == TRUE)
                        : false;

    Schema* schema = r_schema(schema_r, __func__);

    // Arrow dispatch: schema marker `T` (MORLOC_TABLE) routes through the
    // Arrow C Data Interface. The legacy `<arrow>` hint has been retired;
    // the schema type itself now signals the dispatch.
    if (schema->type == MORLOC_TABLE) {
        // Export R arrow RecordBatch via C Data Interface -> copy to shm -> packet
        // arrow::ExportRecordBatch(batch, array_ptr, schema_ptr)
        struct ArrowSchema arrow_schema;
        struct ArrowArray arrow_array;
        memset(&arrow_schema, 0, sizeof(arrow_schema));
        memset(&arrow_array, 0, sizeof(arrow_array));

        SEXP arrow_ns = PROTECT(R_FindNamespace(mkString("arrow")));
        SEXP export_fn = PROTECT(MORLOC_FIND_IN_FRAME(arrow_ns, install("ExportRecordBatch")));
        SEXP coerce_fn = PROTECT(MORLOC_FIND_IN_FRAME(arrow_ns, install("as_record_batch")));
        if (export_fn == R_UnboundValue || coerce_fn == R_UnboundValue) {
            UNPROTECT(3);
            MORLOC_ERROR("arrow::ExportRecordBatch not found; is the arrow package installed?");
        }

        // Anything arrow can view as a record batch (a data.frame, a Table,
        // a RecordBatch itself) is exported; the coercion is a no-op on a
        // RecordBatch.
        SEXP coerce_call = PROTECT(lang2(coerce_fn, obj_r));
        SEXP batch_r = PROTECT(eval_conversion(coerce_call, arrow_ns));
        SEXP array_ptr_r = PROTECT(R_MakeExternalPtr(&arrow_array, R_NilValue, R_NilValue));
        SEXP schema_ptr_r = PROTECT(R_MakeExternalPtr(&arrow_schema, R_NilValue, R_NilValue));
        SEXP call = PROTECT(lang4(export_fn, batch_r, array_ptr_r, schema_ptr_r));
        eval_conversion(call, arrow_ns);
        UNPROTECT(8);

        // arrow_to_shm_typed consumes the array; the schema is only read.
        char* errmsg = NULL;
        relptr_t relptr = arrow_to_shm_typed(&arrow_array, &arrow_schema, schema, &errmsg);
        if (arrow_schema.release) arrow_schema.release(&arrow_schema);

        if (errmsg) {
            morloc_error_take("Arrow export failed: ", errmsg);
        }

        // The block is this pool's own until the next dispatch releases it.
        char* resolve_err = NULL;
        void* shm_ptr = rel2abs(relptr, &resolve_err);
        if (resolve_err) { free(resolve_err); }
        if (shm_ptr) {
            shm_tracker_push((absptr_t)shm_ptr);
        }

        uint8_t* packet = NULL;
        if (self_contained) {
            packet = R_TRY_INFRA(make_inline_data_packet, shm_ptr, schema);
        } else {
            packet = make_arrow_data_packet(relptr, schema);
        }
        if (!packet) {
            MORLOC_INTERNAL_ABORT("Failed to create arrow data packet");
        }

        size_t packet_size = R_TRY_WITH({free(packet); }, morloc_packet_size, packet);
        SEXP result = PROTECT(allocVector(RAWSXP, packet_size));
        memcpy(RAW(result), packet, packet_size);
        free(packet);
        UNPROTECT(1);
        return result;
    }

    void* voidstar = to_voidstar(obj_r, schema, NULL);
    if (!voidstar) {
        MORLOC_ERROR("Failed to convert R object to internal representation");
    }

    relptr_t relptr = R_TRY(abs2rel, voidstar);

    uint8_t* packet = NULL;
    if (self_contained) {
        packet = R_TRY_INFRA(make_inline_data_packet, voidstar, schema);
    } else {
        packet = R_TRY_INFRA(make_data_packet_auto, voidstar, relptr, schema);
    }

    const morloc_packet_header_t* hdr = (const morloc_packet_header_t*)packet;
    if (hdr->command.data.source == PACKET_SOURCE_RPTR) {
        // SHM is referenced by the result packet. Hand voidstar to the
        // tracker: it is released once the reply holds the caller's
        // reference (send_reply_to_foreign_server in dispatch_manifold_c).
        shm_tracker_push((absptr_t)voidstar);
    } else {
        // Data inlined in packet -- free SHM immediately. shfree zeros the
        // block on final ref-drop.
        char* free_err = NULL;
        shfree((absptr_t)voidstar, &free_err);
        if (free_err) { free(free_err); }
    }

    size_t packet_size = R_TRY_WITH(
        {free(packet);},
        morloc_packet_size, packet);

    SEXP result = PROTECT(allocVector(RAWSXP, packet_size));
    memcpy(RAW(result), packet, packet_size);
    free(packet);

    UNPROTECT(1);
    return result;
}

SEXP morloc_pack_value(SEXP obj_r, SEXP schema_r, SEXP self_contained_r) {
    return pack_value(obj_r, schema_r, self_contained_r);
}

// In a process user code forked, the parent is to learn of every failure,
// those R itself raises included, so the conversion runs under a handler.
SEXP morloc_put_value(SEXP obj_r, SEXP schema_r, SEXP self_contained_r) {
    int outer = r_crossing;
    if (!morloc_serves_request()) {
        SEXP call = PROTECT(lang4(install("morloc_pack_value"), obj_r, schema_r, self_contained_r));
        r_crossing = 1;
        SEXP packet = eval_conversion(call, pool_env());
        r_crossing = outer;
        UNPROTECT(1);
        return packet;
    }
    r_crossing = 1;
    SEXP packet = pack_value(obj_r, schema_r, self_contained_r);
    r_crossing = outer;
    return packet;
}



// -- Stream-handle bindings -----------------------------------------------

SEXP morloc_mlc_close(SEXP handle_r) { MAYFAIL
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_close: handle must be a single number");
    }
    int64_t handle = i64_from_sexp(handle_r);
    int rc = R_TRY(mlc_close, handle);
    if (rc == MLC_RESULT_PIPE_CLOSED) raise_pipe_closed();
    return R_NilValue;
}

SEXP morloc_mlc_fschema(SEXP path_r) { MAYFAIL
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        error("mlc_fschema: path must be a single string");
    }
    const char* path = CHAR(STRING_ELT(path_r, 0));
    char* s = R_TRY(mlc_fschema, path);
    if (s == NULL) {
        MORLOC_INTERNAL_ABORT("mlc_fschema returned NULL (libmorloc contract violation)");
    }
    SEXP result = PROTECT(mkString(s));
    free(s);
    UNPROTECT(1);
    return result;
}

// @tmpfile: create a temp file (removed when the pool call ends), return path.
SEXP morloc_mlc_tmpfile(void) { MAYFAIL
    char* path = R_TRY(mlc_tmpfile);
    if (path == NULL) {
        MORLOC_INTERNAL_ABORT("mlc_tmpfile returned NULL (libmorloc contract violation)");
    }
    SEXP result = PROTECT(mkString(path));
    free(path);
    UNPROTECT(1);
    return result;
}

// @close on a Str path: unlink a registered temp file. Errors if the path was
// not created by mlc_tmpfile in this call.
SEXP morloc_mlc_unlink_tmp(SEXP path_r) { MAYFAIL
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        error("mlc_unlink_tmp: path must be a single string");
    }
    const char* path = CHAR(STRING_ELT(path_r, 0));
    R_TRY(mlc_unlink_tmp, path);
    return R_NilValue;
}

// @tell: elements written to @stdout so far. Returned as R numeric (double);
// U64 maps to "numeric" in root-r and is exact up to 2^53 (matching the
// ifile_length / list-slice indexing convention). Never fails (returns 0 when
// no @stdout is open).
SEXP morloc_mlc_tell(void) { MAYFAIL
    uint64_t n = R_TRY(mlc_tell);
    SEXP result = PROTECT(allocVector(REALSXP, 1));
    REAL(result)[0] = (double)n;
    UNPROTECT(1);
    return result;
}

// Shared scaffold for the @save family. The formats (voidstar, JSON)
// share the same R-side shape: pack value -> SHM voidstar,
// hand off to the corresponding libmorloc save function, free the SHM
// block. Each wrapper passes the libmorloc function pointer for the
// format-specific write.
typedef int (*morloc_save_fn)(const void*, const Schema*, int64_t,
                              const char*, char**);

static SEXP morloc_mlc_save_dispatch(SEXP obj_r, SEXP schema_r,
                                     SEXP level_r, SEXP path_r,
                                     morloc_save_fn save_fn,
                                     const char* fn_name) { MAYFAIL
    if (!(TYPEOF(level_r) == INTSXP || TYPEOF(level_r) == REALSXP)
        || LENGTH(level_r) != 1) {
        MORLOC_ERROR("%s: level must be a single integer 0-9", fn_name);
    }
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        MORLOC_ERROR("%s: path must be a single string", fn_name);
    }
    int64_t level = i64_from_sexp(level_r);
    const char* path = CHAR(STRING_ELT(path_r, 0));

    Schema* schema = r_schema(schema_r, fn_name);

    void* voidstar = to_voidstar(obj_r, schema, NULL);
    if (!voidstar) {
        MORLOC_ERROR("%s: failed to convert R object to voidstar", fn_name);
    }

    R_TRY_WITH(
        { char* err = NULL; shfree(voidstar, &err); free(err); },
        save_fn, (absptr_t)voidstar, schema, level, path);

    {
        char* err = NULL;
        shfree(voidstar, &err);
        free(err);
    }
    return R_NilValue;
}

// @save :: voidstar binary file format. `level` is the zstd preset
// (0 = uncompressed, 1-9 = increasing ratio).
SEXP morloc_mlc_save_voidstar(SEXP obj_r, SEXP schema_r,
                              SEXP level_r, SEXP path_r) {
    return morloc_mlc_save_dispatch(obj_r, schema_r, level_r, path_r,
                                    mlc_save_voidstar, "mlc_save_voidstar");
}

// @savej :: JSON file format. `level` is currently ignored.
SEXP morloc_mlc_save_json(SEXP obj_r, SEXP schema_r,
                         SEXP level_r, SEXP path_r) {
    return morloc_mlc_save_dispatch(obj_r, schema_r, level_r, path_r,
                                    mlc_save_json, "mlc_save_json");
}

// @hash :: content-addressed digest of a value. Returns a hex string.
// Mirrors pymorloc.c's pybinding__mlc_hash / pool.cpp's _mlc_hash.
SEXP morloc_mlc_hash(SEXP obj_r, SEXP schema_r) { MAYFAIL
    Schema* schema = r_schema(schema_r, __func__);

    void* voidstar = to_voidstar(obj_r, schema, NULL);
    if (!voidstar) {
        MORLOC_ERROR("mlc_hash: failed to convert R object to voidstar");
    }

    char* hex = R_TRY_WITH(
        { char* err = NULL; shfree(voidstar, &err); free(err); },
        mlc_hash, voidstar, schema);

    {
        char* err = NULL;
        shfree(voidstar, &err);
        free(err);
    }

    SEXP result = PROTECT(mkString(hex));
    free(hex);
    UNPROTECT(1);
    return result;
}

// @eq / @le :: order two values of one schema: -1, 0 or 1.
SEXP morloc_mlc_compare(SEXP a_r, SEXP b_r, SEXP schema_r) { MAYFAIL
    Schema* schema = r_schema(schema_r, __func__);

    void* va = to_voidstar(a_r, schema, NULL);
    if (!va) {
        MORLOC_ERROR("mlc_compare: failed to convert R object to voidstar");
    }
    void* vb = to_voidstar(b_r, schema, va);
    if (!vb) {
        char* err = NULL;
        shfree(va, &err);
        free(err);
        MORLOC_ERROR("mlc_compare: failed to convert R object to voidstar");
    }

    int order = R_TRY_WITH(
        { char* err = NULL; shfree(va, &err); free(err); err = NULL; shfree(vb, &err); free(err); },
        mlc_compare, va, vb, schema);

    {
        char* err = NULL;
        shfree(va, &err);
        free(err);
        err = NULL;
        shfree(vb, &err);
        free(err);
    }
    return ScalarInteger(order);
}

// @load :: Str -> <IO, Err> a. Missing file / decode failure raises
// via MORLOC_ERROR (an R error condition catchable by morloc_mlc_catch).
SEXP morloc_mlc_load(SEXP schema_r, SEXP path_r) { MAYFAIL
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        error("mlc_load: path must be a single string");
    }
    const char* path = CHAR(STRING_ELT(path_r, 0));

    Schema* schema = r_schema(schema_r, __func__);

    void* voidstar = R_TRY(mlc_load, path, schema);
    if (voidstar == NULL) {
        MORLOC_INTERNAL_ABORT("@load: the runtime failed without giving a reason");
    }

    // Tracked while it is read, so an R error on the way still releases
    // it; from_voidstar deep-copies, so it is released as soon as that
    // returns. The tracker owns `schema` from here.
    shm_tracker_push((absptr_t)voidstar);
    SEXP obj = from_voidstar(voidstar, schema, morloc_shm_space());
    shm_tracker_release_one((absptr_t)voidstar);
    return obj;
}

// @read :: Str -> <Err> a. Parse failure raises via MORLOC_ERROR
// (an R error condition catchable by morloc_mlc_catch).
// @widen / @narrow: a value read as a type of the same layout (INTR-10,
// INTR-11); a narrowing first checks each byte that lands in an alphabet.
SEXP morloc_mlc_convert(SEXP obj_r, SEXP src_r, SEXP dst_r, SEXP check_r) { MAYFAIL
    Schema* src = r_schema(src_r, __func__);
    Schema* dst = r_schema(dst_r, __func__);

    void* voidstar = to_voidstar(obj_r, src, NULL);
    if (!voidstar) {
        MORLOC_ERROR("mlc_convert: failed to convert R object to voidstar");
    }

    if (asLogical(check_r) == TRUE) {
        char* errmsg = NULL;
        mlc_narrow_check(voidstar, src, dst, &errmsg);
        if (errmsg != NULL) {
            char* err = NULL; shfree(voidstar, &err); free(err);
            morloc_error_take("", errmsg);
        }
    }

    shm_tracker_push((absptr_t)voidstar);
    SEXP obj = from_voidstar(voidstar, dst, morloc_shm_space());
    shm_tracker_release_one((absptr_t)voidstar);
    return obj;
}

SEXP morloc_mlc_read(SEXP schema_r, SEXP json_str_r) { MAYFAIL
    if (TYPEOF(json_str_r) != STRSXP || LENGTH(json_str_r) != 1) {
        error("mlc_read: json must be a single string");
    }
    const char* json_str = r_str_utf8(STRING_ELT(json_str_r, 0), NULL, false);

    Schema* schema = r_schema(schema_r, __func__);

    char* errmsg = NULL;
    void* voidstar = mlc_read(json_str, schema, &errmsg);
    if (voidstar == NULL) {
        // Parse failure surfaces as a catchable R error condition.
        char msg_buf[512];
        if (errmsg != NULL) {
            snprintf(msg_buf, sizeof(msg_buf), "@read: %s", errmsg);
            free(errmsg);
        } else {
            snprintf(msg_buf, sizeof(msg_buf), "@read: parse failed");
        }
        MORLOC_ERROR("%s", msg_buf);
    }
    if (errmsg != NULL) { free(errmsg); }

    shm_tracker_push((absptr_t)voidstar);
    SEXP obj = from_voidstar(voidstar, schema, morloc_shm_space());
    shm_tracker_release_one((absptr_t)voidstar);
    return obj;
}

// Element `i` of a literal: a list item, or a length-one copy of an atomic
// element keeping the class and levels that say what it is (a factor, an
// integer64, a raw tag vector).
static SEXP r_literal_elt(SEXP x, size_t i) {
    if (isNewList(x)) return VECTOR_ELT(x, (R_xlen_t)i);
    SEXP levels = getAttrib(x, R_LevelsSymbol);
    if (TYPEOF(x) == RAWSXP && levels != R_NilValue) {
        // A raw tag vector: the element as the factor it stands for.
        SEXP e = PROTECT(ScalarInteger((int)RAW(x)[i] + 1));
        SEXP klass = PROTECT(allocVector(STRSXP, 2));
        SET_STRING_ELT(klass, 0, mkChar("ordered"));
        SET_STRING_ELT(klass, 1, mkChar("factor"));
        setAttrib(e, R_LevelsSymbol, levels);
        setAttrib(e, R_ClassSymbol, klass);
        UNPROTECT(2);
        return e;
    }
    SEXP e = PROTECT(r_atomic_elt(x, i));
    setAttrib(e, R_ClassSymbol, getAttrib(x, R_ClassSymbol));
    setAttrib(e, R_LevelsSymbol, levels);
    UNPROTECT(1);
    return e;
}

// A literal built in this pool, given the form the decoder gives a value of
// its schema (NATIVE-9). A list literal is written element by element with
// the encoder's checks and filled by the decoder's own construction; an I64
// or U64 scalar becomes integer64. Anything else already has its form.
SEXP morloc_mlc_conform(SEXP obj_r, SEXP schema_r) { MAYFAIL
    const Schema* schema = r_schema(schema_r, __func__);
    r_walk_t w;
    if (schema->type == MORLOC_SINT64 || schema->type == MORLOC_UINT64) {
        int64_t v = 0;
        if (isString(obj_r) && LENGTH(obj_r) == 1) {
            // A literal too wide for a double is written as its digits.
            const char* text = CHAR(STRING_ELT(obj_r, 0));
            char* end = NULL;
            errno = 0;
            if (schema->type == MORLOC_SINT64) {
                long long x = strtoll(text, &end, 10);
                v = (int64_t)x;
            } else {
                unsigned long long x = strtoull(text, &end, 10);
                if (text[0] == '-') errno = ERANGE;
                memcpy(&v, &x, sizeof v);
            }
            if (errno != 0 || end == text || *end != '\0') {
                MORLOC_ERROR("integer literal %s is out of range", text);
            }
        } else {
            r_walk_init(&w, schema);
            r_write_step(&w, schema, &v, obj_r, 0);
        }
        return r_atomic_from_bytes(RF_INT64, schema, (const char*)&v, 1);
    }
    if (schema->type != MORLOC_ARRAY) {
        return obj_r;
    }
    const Schema* element_schema = schema->parameters[0];
    if (element_schema->type == MORLOC_RECUR) {
        return obj_r;
    }
    r_array_form_t form = r_array_form(schema, element_schema);
    if (form == RF_LIST) {
        return obj_r;
    }
    // An empty literal may be R's NULL.
    R_xlen_t n = obj_r == R_NilValue ? 0 : XLENGTH(obj_r);
    if (form == RF_CHARACTER) {
        SEXP out = PROTECT(allocVector(STRSXP, n));
        for (R_xlen_t i = 0; i < n; i++) {
            SEXP item = isString(obj_r) ? STRING_ELT(obj_r, i) : R_NilValue;
            if (item == R_NilValue) {
                SEXP boxed = isNewList(obj_r) ? VECTOR_ELT(obj_r, i) : R_NilValue;
                if (!isString(boxed) || LENGTH(boxed) != 1) {
                    MORLOC_ERROR("Expected character of length 1");
                }
                item = STRING_ELT(boxed, 0);
            }
            // The encoder writes NA as the text "NA".
            SET_STRING_ELT(out, i, item == NA_STRING ? mkChar("NA") : item);
        }
        UNPROTECT(1);
        return out;
    }
    size_t width = element_schema->width;
    char* buf = n > 0 ? R_alloc((size_t)n, (int)width) : NULL;
    r_walk_init(&w, element_schema);
    for (R_xlen_t i = 0; i < n; i++) {
        SEXP item = PROTECT(r_literal_elt(obj_r, (size_t)i));
        r_write_step(&w, element_schema, buf + (size_t)i * width, item, (size_t)i);
        UNPROTECT(1);
    }
    return r_atomic_from_bytes(form, element_schema, buf, (size_t)n);
}

// Helper: R bound -> (has_X, value) pair for one mlc_ifile_walk arg.
// NULL / NA / NA_integer_ / NA_real_ -> absent (has=0); else use the
// integer / real / integer64 value.
static inline void r_optint_to_pair(SEXP x, uint8_t* has_out, int64_t* val_out) {
    *has_out = 1;
    *val_out = 0;
    if (x == R_NilValue) { *has_out = 0; return; }
    if (TYPEOF(x) == INTSXP) {
        if (LENGTH(x) == 0 || INTEGER(x)[0] == NA_INTEGER) { *has_out = 0; return; }
        *val_out = (int64_t)INTEGER(x)[0];
        return;
    }
    if (TYPEOF(x) == REALSXP) {
        if (LENGTH(x) == 0) { *has_out = 0; return; }
        if (is_integer64(x)) {
            // bit64::integer64: 8 bytes are the int64. NA_INTEGER64
            // is INT64_MIN; we surface NA as has=0 to match the
            // optional-bound semantics callers expect.
            int64_t v;
            memcpy(&v, &REAL(x)[0], sizeof(int64_t));
            if (v == INT64_MIN) { *has_out = 0; return; }
            *val_out = v;
            return;
        }
        if (ISNA(REAL(x)[0])) { *has_out = 0; return; }
        *val_out = i64_from_sexp(x);
        return;
    }
    *has_out = 0;
}

// Unified IFile pattern walker. R signature:
//   morloc_mlc_ifile_walk(schema, handle, path, args_list)
// where `args_list` is an R list of (NULL | integer | numeric), one per
// bracket runtime arg in DFS order (field steps consume no args;
// bracket-index consumes 1; bracket-slice consumes 3).
SEXP morloc_mlc_ifile_walk(SEXP schema_r, SEXP handle_r,
                           SEXP path_r, SEXP args_r) { MAYFAIL
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_ifile_walk: handle must be a single number");
    }
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        error("mlc_ifile_walk: path must be a single string");
    }
    if (TYPEOF(args_r) != VECSXP) {
        error("mlc_ifile_walk: args must be a list");
    }
    int64_t handle = i64_from_sexp(handle_r);
    const char* path = CHAR(STRING_ELT(path_r, 0));

    R_xlen_t n = XLENGTH(args_r);
    mlc_ifile_walk_arg* packed = NULL;
    if (n > 0) {
        packed = (mlc_ifile_walk_arg*)calloc((size_t)n, sizeof(mlc_ifile_walk_arg));
        if (packed == NULL) MORLOC_INTERNAL_ABORT("mlc_ifile_walk: alloc failed (OOM)");
        for (R_xlen_t i = 0; i < n; i++) {
            r_optint_to_pair(VECTOR_ELT(args_r, i), &packed[i].has, &packed[i].value);
        }
    }

    Schema* schema = r_schema(schema_r, __func__);

    void* voidstar = R_TRY_WITH(free(packed),
                                mlc_ifile_walk,
                                handle, path, packed, (uint64_t)n);
    free(packed);
    if (voidstar == NULL) {
        return R_NilValue;
    }
    SEXP result = from_voidstar(voidstar, schema, morloc_shm_space());
    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return result;
}

SEXP morloc_mlc_ifile_length(SEXP handle_r) { MAYFAIL
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_ifile_length: handle must be a single number");
    }
    int64_t handle = i64_from_sexp(handle_r);
    int64_t n = R_TRY(mlc_ifile_length, handle);
    // length returns Int (morloc); on the R side Int maps to "integer"
    // (32-bit) -- which would overflow for very large lengths. Use
    // numeric/double here for compatibility with the existing R Int
    // pack/unpack path (Int < 2^53 round-trips losslessly). Callers
    // who need the full 64-bit range can switch to mlc_ifile_walk's
    // path-string + arg list directly.
    SEXP result = PROTECT(allocVector(REALSXP, 1));
    REAL(result)[0] = (double)n;
    UNPROTECT(1);
    return result;
}

// @next: materialise the IStream's current sub-packet into R-side
// `[a]`, advancing the cursor. Mirrors mlc_ifile_walk's shfree-deferred
// pattern so from_voidstar can produce zero-copy views.
SEXP morloc_mlc_next(SEXP schema_r, SEXP handle_r) { MAYFAIL
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_next: handle must be a single number");
    }
    int64_t handle = i64_from_sexp(handle_r);
    Schema* schema = r_schema(schema_r, __func__);
    void* voidstar = R_TRY(mlc_next, handle);
    if (voidstar == NULL) {
        return R_NilValue;
    }
    SEXP result = from_voidstar(voidstar, schema, morloc_shm_space());
    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return result;
}

// Read the next frame (sub-packet) of a file-backed IStream as an R list;
// NULL at the end of the stream. An empty frame is an empty list.
SEXP morloc_mlc_next_frame(SEXP schema_r, SEXP handle_r) { MAYFAIL
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_next_frame: handle must be a single number");
    }
    int64_t handle = i64_from_sexp(handle_r);
    int32_t eof = 0;
    void* voidstar = R_TRY(mlc_next_frame, handle, &eof);
    if (eof) {
        return R_NilValue;
    }
    Schema* schema = r_schema(schema_r, __func__);
    SEXP result = from_voidstar(voidstar, schema, morloc_shm_space());
    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return result;
}

SEXP morloc_mlc_stream_layout(SEXP schema_r, SEXP handle_r) { MAYFAIL
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_stream_layout: handle must be a single number");
    }
    int64_t handle = i64_from_sexp(handle_r);
    Schema* schema = r_schema(schema_r, __func__);
    void* voidstar = R_TRY(mlc_stream_layout, handle);
    if (voidstar == NULL) {
        return R_NilValue;
    }
    SEXP result = from_voidstar(voidstar, schema, morloc_shm_space());
    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return result;
}

SEXP morloc_mlc_stream(SEXP ifile_handle_r) { MAYFAIL
    if ((TYPEOF(ifile_handle_r) != INTSXP && TYPEOF(ifile_handle_r) != REALSXP)
        || LENGTH(ifile_handle_r) != 1) {
        error("mlc_stream: ifile handle must be a single number");
    }
    int64_t ifh = i64_from_sexp(ifile_handle_r);
    int64_t new_h = R_TRY(mlc_stream, ifh);
    SEXP result = PROTECT(allocVector(REALSXP, 1));
    REAL(result)[0] = (double)new_h;
    UNPROTECT(1);
    return result;
}

// @open path :: <IO> (OStream T) -- typed open binding.
SEXP morloc_mlc_open_ostream(SEXP schema_r, SEXP path_r) { MAYFAIL
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        error("mlc_open_ostream: path must be a single string");
    }
    Schema* schema = r_schema(schema_r, __func__);
    const char* path = CHAR(STRING_ELT(path_r, 0));
    int64_t h = R_TRY(mlc_open_ostream, schema, path);
    return make_integer64_scalar(h);
}

SEXP morloc_mlc_open_ifile(SEXP schema_r, SEXP path_r) { MAYFAIL
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        error("mlc_open_ifile: path must be a single string");
    }
    Schema* schema = r_schema(schema_r, __func__);
    const char* path = CHAR(STRING_ELT(path_r, 0));
    int64_t h = R_TRY(mlc_open_ifile, schema, path);
    return make_integer64_scalar(h);
}

SEXP morloc_mlc_open_istream(SEXP schema_r, SEXP path_r) { MAYFAIL
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        error("mlc_open_istream: path must be a single string");
    }
    Schema* schema = r_schema(schema_r, __func__);
    const char* path = CHAR(STRING_ELT(path_r, 0));
    int64_t h = R_TRY(mlc_open_istream, schema, path);
    return make_integer64_scalar(h);
}

// @stdin / @stdout / @stderr :: <IO> Handle T -- nullary intrinsics.
// Nexus owns fd 0/1/2; the runtime routes @next / @write through the
// pool-nexus RPC socket.
SEXP morloc_mlc_open_stdin(SEXP schema_r) { MAYFAIL
    Schema* schema = r_schema(schema_r, __func__);
    int64_t h = R_TRY(mlc_open_stdin, schema);
    return make_integer64_scalar(h);
}

SEXP morloc_mlc_open_stdout(SEXP schema_r) { MAYFAIL
    Schema* schema = r_schema(schema_r, __func__);
    int64_t h = R_TRY(mlc_open_stdout, schema);
    return make_integer64_scalar(h);
}

SEXP morloc_mlc_open_stderr(SEXP schema_r) { MAYFAIL
    Schema* schema = r_schema(schema_r, __func__);
    int64_t h = R_TRY(mlc_open_stderr, schema);
    return make_integer64_scalar(h);
}

// An in-place @write batch (SLOT-36, SLOT-37): a list, or a character
// vector of Str elements, written into an output file's buffer.
typedef struct {
    const Schema* schema;
    SEXP value;
    int64_t level;
    int64_t handle;
    int open;
    int fallback;
} r_place_t;

// Act on an in-place call's result: a closed pipe unwinds as the
// pipe-closed condition, any other refusal as an error.
static void r_place_rc(r_place_t* pl, int rc) {
    if (rc == 0) return;
    pl->open = 0;
    if (rc == MLC_RESULT_PIPE_CLOSED) raise_pipe_closed();
    MORLOC_ERROR("@write: an in-place call failed with code %d", rc);
}

// SLOT-36: place `n` elements at `src` as a leaf the runtime writes whole,
// checking a Str's bytes as text and an alphabet's as its symbols. A leaf
// either check refuses has aborted the batch when this raises.
static void r_place_leaf(r_place_t* pl, const char* src, size_t n, uint32_t flags, const uint8_t** reached) {
    const uint8_t* end = NULL;
    int64_t bad = -1;
    char* err = NULL;
    int32_t rc = mlc_write_place_bytes((const uint8_t*)src, (uint64_t)n, flags, *reached, &end, &bad, &err);
    if (rc == MLC_WRITE_NOT_TEXT) {
        free(err);
        pl->open = 0;
        MORLOC_ERROR("R produced a Str that is not valid UTF-8 (byte %lld of %zu)", (long long)bad, n);
    }
    if (rc == MLC_WRITE_NOT_SYMBOL) {
        free(err);
        pl->open = 0;
        MORLOC_ERROR("R produced a byte 0x%02X that is not a symbol of its alphabet (element %lld of %zu)",
                     (unsigned)((const uint8_t*)src)[bad], (long long)bad, n);
    }
    if (err != NULL) {
        pl->open = 0;
        morloc_error_take("", err);
    }
    r_place_rc(pl, rc);
    *reached = end;
}

// The bytes of `x` when it is a leaf of `elem` held in its wire form: a
// raw vector for a Str, a [U8] or a list of an alphabet, a double vector
// for a [Real]. Returns 0 otherwise.
static int r_leaf_bytes(const Schema* elem, SEXP x, const char** src, size_t* n) {
    if (elem->type == MORLOC_STRING && TYPEOF(x) == RAWSXP) {
        *src = (const char*)RAW(x);
        *n = (size_t)XLENGTH(x);
        return 1;
    }
    if (elem->type != MORLOC_ARRAY) return 0;
    const Schema* p = elem->parameters[0];
    if ((p->type == MORLOC_UINT8 || (p->type == MORLOC_ALPHABET && p->width == 1)) && TYPEOF(x) == RAWSXP) {
        *src = (const char*)RAW(x);
        *n = (size_t)XLENGTH(x);
        return 1;
    }
    if (p->type == MORLOC_FLOAT64 && p->width == sizeof(double) && TYPEOF(x) == REALSXP && !is_integer64(x)) {
        *src = (const char*)REAL(x);
        *n = (size_t)XLENGTH(x);
        return 1;
    }
    return 0;
}

static SEXP r_place_body(void* data) { MAYFAIL
    r_place_t* pl = (r_place_t*)data;
    const Schema* elem = r_resolve(pl->schema->parameters[0]);
    SEXP xs = pl->value;
    const size_t n = (size_t)XLENGTH(xs);
    const int strs = TYPEOF(xs) == STRSXP;
    if (mlc_write_open()) {
        MORLOC_ERROR("@write: a batch is already being written on this thread (a @write from code run while encoding one)");
    }
    int rc = R_TRY(mlc_write_begin, pl->level, pl->handle, 0);
    if (rc == MLC_WRITE_FALLBACK) {
        pl->fallback = 1;
        return R_NilValue;
    }
    r_place_rc(pl, rc);
    pl->open = 1;
    const size_t width = elem->width;
    const int run = (elem->fixed_width || elem->type == MORLOC_INT) && width > 0;
    const uint8_t* reached = NULL;
    r_walk_t w;
    for (size_t i = 0; i < n;) {
        if (run) {
            uint8_t* slots = NULL;
            uint64_t placed = 0;
            rc = R_TRY(mlc_write_place_run, (uint64_t)(n - i), reached, &slots, &placed);
            r_place_rc(pl, rc);
            r_walk_init(&w, elem);
            for (uint64_t j = 0; j < placed; j++) {
                SEXP x = strs ? STRING_ELT(xs, i + j) : VECTOR_ELT(xs, i + j);
                r_write_child(&w, elem, slots + j * width, x);
                r_write_run(&w);
            }
            reached = slots + placed * width;
            i += (size_t)placed;
            continue;
        }
        if (strs) {
            size_t len = 0;
            int ascii = 0;
            // NA is refused here; the runtime checks text that is not ASCII as it copies it.
            const char* str = r_str_leaf(STRING_ELT(xs, i), &len, &ascii);
            r_place_leaf(pl, str, len, ascii ? MLC_PLACE_VALID_TEXT : 0, &reached);
            i++;
            continue;
        }
        SEXP x = VECTOR_ELT(xs, i);
        const char* leaf = NULL;
        size_t leaf_n = 0;
        if (r_leaf_bytes(elem, x, &leaf, &leaf_n)) {
            r_place_leaf(pl, leaf, leaf_n, 0, &reached);
            i++;
            continue;
        }
        size_t size = get_shm_size(elem, x);
        mlc_room_t room;
        rc = R_TRY(mlc_write_place, (uint64_t)size, reached, &room);
        r_place_rc(pl, rc);
        void* cursor = room.data;
        r_walk_init(&w, elem);
        w.cursor = &cursor;
        w.base = (char*)room.base;
        w.origin = (char*)room.origin;
        r_write_child(&w, elem, room.slot, x);
        r_write_run(&w);
        reached = (const uint8_t*)cursor;
        i++;
    }
    pl->open = 0;
    rc = R_TRY(mlc_write_commit, reached);
    r_place_rc(pl, rc);
    return R_NilValue;
}

static void r_place_cleanup(void* data, Rboolean jump) {
    r_place_t* pl = (r_place_t*)data;
    if (jump && pl->open) {
        pl->open = 0;
        mlc_write_abort();
    }
}

// 1 when the batch was written in place, 0 when it takes a voidstar copy.
// An R error aborts the batch and continues to unwind.
static int r_write_in_place(const Schema* schema, int64_t level, SEXP value, int64_t handle) {
    if (schema->type != MORLOC_ARRAY) return 0;
    const Schema* elem = r_resolve(schema->parameters[0]);
    if (elem->type == MORLOC_TABLE) return 0;
    if (!(TYPEOF(value) == VECSXP || (TYPEOF(value) == STRSXP && elem->type == MORLOC_STRING))) return 0;
    r_place_t pl = { schema, value, level, handle, 0, 0 };
    SEXP cont = PROTECT(R_MakeUnwindCont());
    R_UnwindProtect(r_place_body, &pl, r_place_cleanup, &pl, cont);
    UNPROTECT(1);
    return !pl.fallback;
}

// One @write's state, freed whether it returns or an R error unwinds it.
typedef struct {
    Schema* schema;
    SEXP value;
    int64_t level;
    int64_t handle;
    void* voidstar;
    int rc;
} r_write_t;

static SEXP r_write_body(void* data) { MAYFAIL
    r_write_t* wr = (r_write_t*)data;
    if (r_write_in_place(wr->schema, wr->level, wr->value, wr->handle)) return R_NilValue;
    size_t bytes = get_shm_size(wr->schema, wr->value);
    wr->voidstar = R_TRY(shmalloc, bytes);
    void* cursor = (uint8_t*)wr->voidstar + wr->schema->width;
    to_voidstar_inner(wr->voidstar, &cursor, wr->value, wr->schema);
    wr->rc = R_TRY(mlc_write, wr->level, wr->handle, wr->voidstar);
    return R_NilValue;
}

// Runs again after a normal return, so it frees only once.
static void r_write_cleanup(void* data, Rboolean jump) {
    (void)jump;
    r_write_t* wr = (r_write_t*)data;
    if (wr->voidstar != NULL) {
        char* shfree_errmsg = NULL;
        shfree(wr->voidstar, &shfree_errmsg);
        free(shfree_errmsg);
        wr->voidstar = NULL;
    }
}

// @write: serialise value to voidstar, emit one sub-packet.
SEXP morloc_mlc_write(SEXP schema_r, SEXP level_r, SEXP value_r, SEXP handle_r) { MAYFAIL
    if ((TYPEOF(level_r) != INTSXP && TYPEOF(level_r) != REALSXP)
        || LENGTH(level_r) != 1) {
        error("mlc_write: level must be a single number");
    }
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP)
        || LENGTH(handle_r) != 1) {
        error("mlc_write: handle must be a single number");
    }
    int64_t handle = i64_from_sexp(handle_r);
    int64_t level = i64_from_sexp(level_r);
    Schema* schema = r_schema(schema_r, __func__);
    r_write_t wr = { schema, value_r, level, handle, NULL, 0 };
    SEXP cont = PROTECT(R_MakeUnwindCont());
    R_UnwindProtect(r_write_body, &wr, r_write_cleanup, &wr, cont);
    UNPROTECT(1);
    r_write_cleanup(&wr, TRUE);
    if (wr.rc == MLC_RESULT_PIPE_CLOSED) raise_pipe_closed();
    return R_NilValue;
}

// -- Native folds (model/runtime/fold.md) --------------------------------
// FOLD-6, FOLD-10

static void* r_fold_fresh(void* init) {
    return init;
}

static void r_fold_release(void** values, size_t n) {
    for (size_t i = 0; i < n; i++) R_ReleaseObject((SEXP)values[i]);
    free(values);
}

SEXP morloc_mlc_fold_new(SEXP init_r) { MAYFAIL
    int64_t h = R_TRY(mlc_fold_new, (void*)init_r, r_fold_fresh);
    return make_integer64_scalar(h);
}

// list(kind, value, fresh): kind 1 with this thread's value, 0 for the side
// file, 2 for a stream handle (FOLD-9); a fresh value is init, which the
// caller copies (FOLD-6).
SEXP morloc_mlc_fold_checkout(SEXP h_r) { MAYFAIL
    int64_t h = i64_from_sexp(h_r);
    SEXP out = PROTECT(allocVector(VECSXP, 3));
    SET_VECTOR_ELT(out, 2, ScalarLogical(FALSE));
    if (h >= 0) {
        SET_VECTOR_ELT(out, 0, ScalarInteger(2));
        UNPROTECT(1);
        return out;
    }
    void* value = NULL;
    int32_t fresh = 0;
    int32_t r = R_TRY_WITH(UNPROTECT(1), mlc_fold_checkout, h, &value, &fresh);
    SET_VECTOR_ELT(out, 0, ScalarInteger(r));
    if (r == 1) {
        SET_VECTOR_ELT(out, 1, (SEXP)value);
        SET_VECTOR_ELT(out, 2, ScalarLogical(fresh != 0));
        if (!fresh) R_ReleaseObject((SEXP)value);
    }
    UNPROTECT(1);
    return out;
}

SEXP morloc_mlc_fold_store(SEXP h_r, SEXP value_r) { MAYFAIL
    int64_t h = i64_from_sexp(h_r);
    R_PreserveObject(value_r);
    R_TRY_WITH(R_ReleaseObject(value_r), mlc_fold_store, h, (void*)value_r);
    return R_NilValue;
}

// FORK-17
SEXP morloc_mlc_fork_generation(void) {
    return make_integer64_scalar((int64_t)morloc_fork_generation());
}

SEXP morloc_mlc_exit_if_forked_since(SEXP g_r) {
    mlc_exit_if_forked_since((uint64_t)i64_from_sexp(g_r));
    return R_NilValue;
}

SEXP morloc_mlc_sink_failed(SEXP h_r) {
    mlc_sink_failed(i64_from_sexp(h_r));
    return R_NilValue;
}

SEXP morloc_mlc_fold_failed(SEXP h_r) {
    mlc_fold_failed(i64_from_sexp(h_r));
    return R_NilValue;
}

SEXP morloc_mlc_fold_drop(SEXP h_r) {
    void** values = NULL;
    size_t n = 0;
    mlc_fold_drop(i64_from_sexp(h_r), &values, &n);
    r_fold_release(values, n);
    return R_NilValue;
}

// A NULL schema (no wire form) fails the fold (SIDE-10).
SEXP morloc_mlc_side_put(SEXP id_r, SEXP schema_r, SEXP value_r) { MAYFAIL
    int64_t id = i64_from_sexp(id_r);
    if (schema_r == R_NilValue) {
        R_TRY(mlc_side_put, id, NULL, NULL);
        return R_NilValue;
    }
    Schema* schema = r_schema(schema_r, __func__);
    void* voidstar = to_voidstar(value_r, schema, NULL);
    R_TRY_WITH(
        { char* err = NULL; shfree(voidstar, &err); free(err); },
        mlc_side_put, id, schema, voidstar);
    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return R_NilValue;
}

typedef struct {
    void* reader;
    Schema* schema;
} side_reader_r;

static void side_reader_r_free(SEXP p) {
    side_reader_r* r = (side_reader_r*)R_ExternalPtrAddr(p);
    if (r == NULL) return;
    mlc_side_reader_free(r->reader);
    free(r);
    R_ClearExternalPtr(p);
}

// list(values, reader): the fold's stored values and the reader over its
// side batches. With a NULL schema, a batch in the file fails the take.
SEXP morloc_mlc_fold_take(SEXP h_r, SEXP schema_r) { MAYFAIL
    int64_t h = i64_from_sexp(h_r);
    void** values = NULL;
    size_t n = 0;
    char* errmsg = NULL;
    void* reader = mlc_fold_take(h, &values, &n, &errmsg);
    SEXP vs = PROTECT(allocVector(VECSXP, (R_xlen_t)n));
    for (size_t i = 0; i < n; i++) SET_VECTOR_ELT(vs, (R_xlen_t)i, (SEXP)values[i]);
    r_fold_release(values, n);
    if (reader == NULL) {
        UNPROTECT(1);
        morloc_error_take("", errmsg);
    }
    Schema* schema = NULL;
    if (schema_r != R_NilValue) {
        schema = r_schema(schema_r, __func__);
    }
    side_reader_r* r = (side_reader_r*)calloc(1, sizeof(side_reader_r));
    if (r == NULL) {
        mlc_side_reader_free(reader);
        MORLOC_ERROR("out of memory");
    }
    r->reader = reader;
    r->schema = schema;
    SEXP p = PROTECT(R_MakeExternalPtr(r, R_NilValue, R_NilValue));
    R_RegisterCFinalizerEx(p, side_reader_r_free, TRUE);
    SEXP out = PROTECT(allocVector(VECSXP, 2));
    SET_VECTOR_ELT(out, 0, vs);
    SET_VECTOR_ELT(out, 1, p);
    UNPROTECT(3);
    return out;
}

// The next side batch in a list of one, or an empty list at the end.
SEXP morloc_mlc_side_next(SEXP p) { MAYFAIL
    side_reader_r* r = (side_reader_r*)R_ExternalPtrAddr(p);
    if (r == NULL) return allocVector(VECSXP, 0);
    int32_t eof = 0;
    void* voidstar = R_TRY_WITH(side_reader_r_free(p), mlc_side_next, r->reader, r->schema, &eof);
    if (eof) {
        side_reader_r_free(p);
        return allocVector(VECSXP, 0);
    }
    SEXP out = PROTECT(allocVector(VECSXP, 1));
    SET_VECTOR_ELT(out, 0, from_voidstar(voidstar, r->schema, morloc_shm_space()));
    char* shfree_errmsg = NULL;
    shfree(voidstar, &shfree_errmsg);
    free(shfree_errmsg);
    UNPROTECT(1);
    return out;
}

SEXP morloc_mlc_append(SEXP schema_r, SEXP path_r) { MAYFAIL
    if (TYPEOF(path_r) != STRSXP || LENGTH(path_r) != 1) {
        error("mlc_append: path must be a single string");
    }
    Schema* schema = r_schema(schema_r, __func__);
    const char* path = CHAR(STRING_ELT(path_r, 0));
    int64_t h = R_TRY(mlc_append, schema, path);
    return make_integer64_scalar(h);
}

SEXP morloc_mlc_concat(SEXP paths_r, SEXP dest_r) { MAYFAIL
    if (TYPEOF(paths_r) != STRSXP) {
        error("mlc_concat: paths must be a character vector");
    }
    if (TYPEOF(dest_r) != STRSXP || LENGTH(dest_r) != 1) {
        error("mlc_concat: dest must be a single string");
    }
    R_xlen_t n = XLENGTH(paths_r);
    const char** raw = NULL;
    if (n > 0) {
        raw = (const char**)R_alloc((size_t)n, sizeof(char*));
        for (R_xlen_t i = 0; i < n; i++) {
            raw[i] = CHAR(STRING_ELT(paths_r, i));
        }
    }
    R_TRY(mlc_concat, raw, (size_t)n, CHAR(STRING_ELT(dest_r, 0)));
    return R_NilValue;
}

SEXP morloc_mlc_flush(SEXP handle_r) { MAYFAIL
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_flush: handle must be a single number");
    }
    int64_t handle = i64_from_sexp(handle_r);
    int rc = R_TRY(mlc_flush, handle);
    if (rc == MLC_RESULT_PIPE_CLOSED) raise_pipe_closed();
    return R_NilValue;
}


// mlc_open_channel(schema) -> handle. A channel is one handle for both ends:
// a streamed @parse argument's producer writes it, its reader reads it.
SEXP morloc_mlc_open_channel(SEXP schema_r) { MAYFAIL
    int64_t h = R_TRY(mlc_open_channel, r_schema(schema_r, __func__));
    return make_integer64_scalar(h);
}

// mlc_settle(handle) -> NULL. Release the channel; raises the producer's
// failure, unchanged, if a reader was handed it.
SEXP morloc_mlc_settle(SEXP handle_r) { MAYFAIL
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_settle: handle must be a single number");
    }
    mlc_settle(i64_from_sexp(handle_r), &child_errmsg_);
    if (child_errmsg_ != NULL) {
        // R frees an R_alloc'd copy when error() unwinds.
        char* msg = R_alloc(strlen(child_errmsg_) + 1, 1);
        strcpy(msg, child_errmsg_);
        free(child_errmsg_);
        error("%s", msg);
    }
    return R_NilValue;
}

// mlc_spawn(socket_path, mid, packets, handle) -> NULL. Send the call
// without waiting for it; its outcome is recorded on the channel.
SEXP morloc_mlc_spawn(SEXP socket_path_r, SEXP mid_r, SEXP args_r, SEXP handle_r) { MAYFAIL
    if (TYPEOF(socket_path_r) != STRSXP || LENGTH(socket_path_r) != 1) {
        MORLOC_INTERNAL_ABORT("mlc_spawn: socket_path must be a single string");
    }
    if (TYPEOF(mid_r) != INTSXP || LENGTH(mid_r) != 1) {
        MORLOC_INTERNAL_ABORT("mlc_spawn: mid must be a single integer");
    }
    if (TYPEOF(args_r) != VECSXP) {
        MORLOC_INTERNAL_ABORT("mlc_spawn: args must be a list of raw vectors");
    }
    if ((TYPEOF(handle_r) != INTSXP && TYPEOF(handle_r) != REALSXP) || LENGTH(handle_r) != 1) {
        error("mlc_spawn: handle must be a single number");
    }
    size_t nargs = (size_t)LENGTH(args_r);
    const uint8_t** arg_packets = (const uint8_t**)R_alloc(nargs > 0 ? nargs : 1, sizeof(uint8_t*));
    for (size_t i = 0; i < nargs; i++) {
        SEXP arg = VECTOR_ELT(args_r, i);
        if (TYPEOF(arg) != RAWSXP) {
            MORLOC_ERROR("mlc_spawn: every packet must be a raw vector (argument %zu)", i + 1);
        }
        arg_packets[i] = RAW(arg);
    }
    R_TRY_INFRA(mlc_spawn, CHAR(STRING_ELT(socket_path_r, 0)), (uint32_t)INTEGER(mid_r)[0],
                arg_packets, nargs, i64_from_sexp(handle_r));
    return R_NilValue;
}

// mlc_show: serialize a value to a JSON string
SEXP morloc_mlc_show(SEXP obj_r, SEXP schema_r) { MAYFAIL

    Schema* schema = r_schema(schema_r, __func__);

    void* voidstar = to_voidstar(obj_r, schema, NULL);
    if (!voidstar) {
        MORLOC_ERROR("Failed to convert R object to internal representation");
    }

    char* json = R_TRY_WITH({ char* e_ = NULL; shfree(voidstar, &e_); free(e_); }, mlc_show, voidstar, schema);

    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }

    SEXP result = PROTECT(ScalarString(mkCharCE(json, CE_UTF8)));
    free(json);
    UNPROTECT(1);
    return result;
}


// The third argument is codegen's decision about whether this particular
// deserialization can carry an interior NUL into R: true only when the value's
// type contains a Str. R cannot hold one, so the byte has to be caught here,
// at the boundary, rather than deeper inside base R where it surfaces as
// "embedded nul in string" with no indication of where it came from.
typedef struct { const void* data; const Schema* schema; } r_value_read_t;

static SEXP r_read_value(void* p) {
    r_value_read_t* a = (r_value_read_t*)p;
    return from_voidstar(a->data, a->schema, morloc_shm_space());
}

// PANIC-14
static void r_end_value_read(void* p) {
    (void)p;
    reading_runtime_value = 0;
}

static SEXP read_packet(SEXP packet_r, SEXP schema_r, SEXP check_nul_r) { MAYFAIL
    if (TYPEOF(packet_r) != RAWSXP) {
        MORLOC_ERROR("packet must be a raw vector");
    }
    bool check_nul = (TYPEOF(check_nul_r) == LGLSXP && LENGTH(check_nul_r) == 1)
                   ? (LOGICAL(check_nul_r)[0] == TRUE)
                   : false;

    // Extract arguments
    uint8_t* packet = RAW(packet_r);
    size_t packet_size = (size_t)LENGTH(packet_r);
    if (!morloc_packet_fits(packet, packet_size)) {
        MORLOC_ERROR("a %zu-byte packet is shorter than its header claims", packet_size);
    }

    const morloc_packet_header_t* header = (const morloc_packet_header_t*)packet;
    uint8_t source = header->command.data.source;
    uint8_t format = header->command.data.format;

    Schema* schema = r_schema(schema_r, __func__);

    // Arrow dispatch: a table-typed value is a block. It arrives by
    // reference (an Arrow packet) or in a form the runtime materializes
    // into a block of this pool's own (a cached result read back from a
    // file, a captured value carried inline).
    if (schema->type == MORLOC_TABLE) {
        bool materialized = (source != PACKET_SOURCE_RPTR);
        // PANIC-13: a value read from a file or carried inline is input;
        // PANIC-14: one another pool built is not.
        uint8_t* arrow_ptr = NULL;
        if (materialized) {
            arrow_ptr = R_TRY(get_morloc_data_packet_value, packet, schema);
        } else {
            arrow_ptr = R_TRY_INFRA(get_morloc_data_packet_value, packet, schema);
        }
        const arrow_shm_header_t* arrow_hdr = (const arrow_shm_header_t*)arrow_ptr;

        char* validate_err = NULL;
        if (arrow_validate(arrow_hdr, schema, &validate_err) != 0) {
            if (materialized) {
                char* ferr = NULL;
                shfree((absptr_t)arrow_ptr, &ferr);
                if (ferr) { free(ferr); }
            }
            morloc_error_take("Arrow table failed validation: ", validate_err);
        }

        // The batch holds the block for exactly as long as R reads it: a
        // table that arrived by reference takes one of its own, while a
        // block this pool materialized passes its only reference to the
        // view.
        struct ArrowSchema arrow_schema;
        struct ArrowArray arrow_array;
        char* arrow_err = NULL;
        if (arrow_from_shm_owned(arrow_hdr, materialized ? 0 : 1,
                                 &arrow_schema, &arrow_array, &arrow_err) != 0) {
            if (materialized) {
                char* ferr = NULL;
                shfree((absptr_t)arrow_ptr, &ferr);
                if (ferr) { free(ferr); }
            }
            morloc_error_take("Arrow import failed: ", arrow_err);
        }

        r_collect_if_tables_pile_up();

        // Import via R arrow package: arrow::ImportRecordBatch(array_ptr, schema_ptr)
        SEXP arrow_ns = PROTECT(R_FindNamespace(mkString("arrow")));
        SEXP import_fn = PROTECT(MORLOC_FIND_IN_FRAME(arrow_ns, install("ImportRecordBatch")));
        if (import_fn == R_UnboundValue) {
            if (arrow_schema.release) arrow_schema.release(&arrow_schema);
            if (arrow_array.release) arrow_array.release(&arrow_array);
            UNPROTECT(2);
            MORLOC_ERROR("arrow::ImportRecordBatch not found; is the arrow package installed?");
        }

        // ImportRecordBatch moves both structs and, on every path known,
        // releases them itself when it fails; an R error raised past that
        // point unwinds through here with nothing left to release. The
        // releases after the call are then no-ops; they hold only if an
        // import fails without releasing.
        SEXP array_ptr_r = PROTECT(R_MakeExternalPtr(&arrow_array, R_NilValue, R_NilValue));
        SEXP schema_ptr_r = PROTECT(R_MakeExternalPtr(&arrow_schema, R_NilValue, R_NilValue));
        SEXP call = PROTECT(lang3(import_fn, array_ptr_r, schema_ptr_r));
        SEXP obj_r = PROTECT(eval_conversion(call, arrow_ns));
        UNPROTECT(6);
        if (arrow_schema.release) arrow_schema.release(&arrow_schema);
        if (arrow_array.release) arrow_array.release(&arrow_array);

        return obj_r;
    }
    if (format == PACKET_FORMAT_ARROW) {
        MORLOC_ERROR("Arrow packet received for a non-table type");
    }

    // Fast path: inline voidstar -- read directly from packet, no SHM
    // needed. A payload that is compressed or encrypted cannot be walked
    // where it lies, so it falls through to the general path, which expands
    // the body and re-enters. Testing for the plain values rather than
    // against the known transforms keeps a future one from being read as
    // raw bytes.
    if (source == PACKET_SOURCE_MESG && format == PACKET_FORMAT_VOIDSTAR
        && header->command.data.compression == PACKET_COMPRESSION_NONE
        && header->command.data.encryption == PACKET_ENCRYPTION_NONE) {
        const uint8_t* payload = packet + sizeof(morloc_packet_header_t) + header->offset;
        morloc_space_t space = morloc_payload_space(payload, (size_t)header->length);
        if ((size_t)header->length < schema->width) {
            MORLOC_ERROR("a %zu-byte inline payload cannot hold its %zu-byte value",
                         (size_t)header->length, schema->width);
        }
        MORLOC_REJECT_NUL(check_nul, (const void*)payload, schema, space,
                          (void)0);
        SEXP obj_r = from_voidstar((const void*)payload, schema, space);
        if (obj_r == NULL) {
            MORLOC_ERROR("Failed to convert internal representation to R object");
        }
        return obj_r;
    }

    // Stream ingest: FILE+DATA pointing at a stream-packet file. Nexus
    // emits this shape for `[a]` receivers; peek here to distinguish
    // stream from ordinary data-indirection. Uses `mlc_ifile_length`
    // to preallocate the result vector (element_count from the file's
    // StreamDiag), so PROTECT depth stays at O(1) regardless of how
    // many sub-packets the stream carries.
    if (source == PACKET_SOURCE_FILE && format == PACKET_FORMAT_DATA) {
        size_t payload_len = header->length;
        char path[PATH_MAX];
        if (payload_len >= sizeof(path)) {
            MORLOC_ERROR("stream ingest: path exceeds PATH_MAX");
        }
        memcpy(path, packet + sizeof(morloc_packet_header_t) + header->offset,
               payload_len);
        path[payload_len] = '\0';
        if (file_is_stream_packet(path)) {
            char* open_err = NULL;
            int64_t handle = mlc_open_finished_istream(r_schema(schema_r, __func__), path, &open_err);
            if (open_err) {
                char msg[512];
                snprintf(msg, sizeof(msg), "stream ingest: %s", open_err);
                free(open_err);
                MORLOC_ERROR("%s", msg);
            }
            char* len_err = NULL;
            int64_t total_i64 = mlc_ifile_length(handle, &len_err);
            if (len_err || total_i64 < 0) {
                char* cerr = NULL; mlc_close(handle, &cerr);
                if (cerr) free(cerr);
                if (len_err) {
                    char msg[512];
                    snprintf(msg, sizeof(msg), "stream ingest: mlc_ifile_length failed: %s", len_err);
                    free(len_err);
                    MORLOC_ERROR("%s", msg);
                }
                MORLOC_ERROR("stream ingest: mlc_ifile_length returned %lld",
                             (long long)total_i64);
            }
            // The list is built as the vector type the chunks decode to: an
            // atomic vector for `[Int]`, `[Str]` and the like, a generic list
            // for anything else. The first chunk, empty or not, sets it.
            SEXP result = R_NilValue;
            PROTECT_INDEX result_ix;
            PROTECT_WITH_INDEX(result, &result_ix);
            R_xlen_t off = 0;
            while (1) {
                char* nerr = NULL;
                int32_t eof = 0;
                void* chunk = mlc_next_frame(handle, &eof, &nerr);
                if (nerr) {
                    UNPROTECT(1);
                    char msg[512];
                    snprintf(msg, sizeof(msg), "stream ingest: mlc_next failed: %s", nerr);
                    free(nerr);
                    char* cerr = NULL; mlc_close(handle, &cerr);
                    if (cerr) free(cerr);
                    MORLOC_ERROR("%s", msg);
                }
                if (eof || chunk == NULL) break;
                SEXP chunk_r = PROTECT(from_voidstar(chunk, schema, morloc_shm_space()));
                char* ferr = NULL; shfree(chunk, &ferr);
                if (ferr) free(ferr);
                if (result == R_NilValue) {
                    result = allocVector(TYPEOF(chunk_r), (R_xlen_t)total_i64);
                    REPROTECT(result, result_ix);
                }
                if (TYPEOF(chunk_r) != TYPEOF(result)) {
                    UNPROTECT(2);
                    char* cerr = NULL; mlc_close(handle, &cerr);
                    if (cerr) free(cerr);
                    MORLOC_ERROR("stream ingest: sub-packets decode to different R types");
                }
                R_xlen_t sz = XLENGTH(chunk_r);
                for (R_xlen_t j = 0; j < sz && off < (R_xlen_t)total_i64; j++, off++) {
                    switch (TYPEOF(result)) {
                        case INTSXP:  INTEGER(result)[off] = INTEGER(chunk_r)[j]; break;
                        case REALSXP: REAL(result)[off] = REAL(chunk_r)[j]; break;
                        case LGLSXP:  LOGICAL(result)[off] = LOGICAL(chunk_r)[j]; break;
                        case RAWSXP:  RAW(result)[off] = RAW(chunk_r)[j]; break;
                        case STRSXP:  SET_STRING_ELT(result, off, STRING_ELT(chunk_r, j)); break;
                        default:      SET_VECTOR_ELT(result, off, VECTOR_ELT(chunk_r, j)); break;
                    }
                }
                UNPROTECT(1);
            }
            char* cerr = NULL; mlc_close(handle, &cerr);
            if (cerr) free(cerr);
            if (result == R_NilValue) {
                // A stream with no sub-packets decodes as an empty one would.
                Array empty = { 0, RELNULL };
                result = from_voidstar(&empty, schema, morloc_shm_space());
                REPROTECT(result, result_ix);
            }
            UNPROTECT(1);
            return result;
        }
        // Not a stream file -- fall through to legacy FILE+DATA handling.
    }

    // SHM paths (RPTR source from upstream pool/daemon, or a value
    // decoded from an inline or file packet).
    bool is_rptr = (source == PACKET_SOURCE_RPTR);
    // PANIC-13, PANIC-14
    uint8_t* voidstar = NULL;
    if (is_rptr) {
        voidstar = R_TRY_INFRA(get_morloc_data_packet_value, packet, schema);
    } else {
        voidstar = R_TRY(get_morloc_data_packet_value, packet, schema);
    }

    if (is_rptr) {
        // The value is read under a reference of this pool's own. Whoever
        // handed over the packet keeps it alive meanwhile -- a caller
        // blocked in its call, or the donated reference a foreign call's
        // result carries -- so a refused acquire means the block is already
        // gone. The reference is tracked so an R error while reading still
        // releases it, at the next flush; a successful read releases it
        // below, since from_voidstar deep-copies.
        char* incref_err = NULL;
        bool acquired = shincref((absptr_t)voidstar, &incref_err);
        if (incref_err) { free(incref_err); }
        if (!acquired) {
            MORLOC_INTERNAL_ABORT("received value's shared-memory block is no longer live");
        }
        shm_tracker_push((absptr_t)voidstar);
    }

    MORLOC_REJECT_NUL(check_nul, voidstar, schema, morloc_shm_space(), {});

    r_value_read_t value_read = { voidstar, schema };
    SEXP obj_r;
    if (is_rptr) {
        reading_runtime_value = 1;
        obj_r = R_ExecWithCleanup(r_read_value, &value_read, r_end_value_read, NULL);
    } else {
        obj_r = r_read_value(&value_read);
    }
    if (obj_r == NULL) {
        if (!is_rptr) {
            char* free_err = NULL;
            shfree((absptr_t)voidstar, &free_err);
            if (free_err) { free(free_err); }
        }
        MORLOC_ERROR("Failed to convert internal representation to R object");
    }

    if (is_rptr) {
        shm_tracker_release_one((absptr_t)voidstar);
    } else {
        // We allocated this voidstar when decoding the packet. from_voidstar deep-copied into R-managed memory,
        // so the SHM block is no longer needed.
        char* free_err = NULL;
        shfree((absptr_t)voidstar, &free_err);
        if (free_err) { free(free_err); }
    }

    return obj_r;
}

SEXP morloc_get_value(SEXP packet_r, SEXP schema_r, SEXP check_nul_r) {
    int outer = r_crossing;
    if (!morloc_serves_request()) {
        SEXP call = PROTECT(lang4(install("morloc_read_packet"), packet_r, schema_r, check_nul_r));
        r_crossing = 1;
        SEXP value = eval_conversion(call, pool_env());
        r_crossing = outer;
        UNPROTECT(1);
        return value;
    }
    r_crossing = 1;
    SEXP value = read_packet(packet_r, schema_r, check_nul_r);
    r_crossing = outer;
    return value;
}

// A value of bytes in morloc's binary form that came from no other pool.
SEXP morloc_read_packet(SEXP packet_r, SEXP schema_r, SEXP check_nul_r) {
    return read_packet(packet_r, schema_r, check_nul_r);
}

// Raises the failure a call's reply reports, if it reports one.
static void raise_failed_reply(uint8_t* reply) {
    char* check_err = NULL;
    char* fail_msg = get_morloc_data_packet_error_message(reply, &check_err);
    if (check_err != NULL) { free(check_err); }
    if (fail_msg == NULL) return;
    bool pipe_closed = morloc_packet_is_pipe_closed(reply);
    bool conversion_failed = morloc_packet_is_conversion_failure(reply);
    free(reply);
    if (pipe_closed) {
        free(fail_msg);
        raise_pipe_closed();
    }
    if (conversion_failed) r_crossing = 1;
    morloc_error_take("", fail_msg);
}


SEXP morloc_foreign_call(SEXP socket_path_r, SEXP mid_r, SEXP args_r) { MAYFAIL
    // Validate inputs
    if (TYPEOF(socket_path_r) != STRSXP || LENGTH(socket_path_r) != 1) {
        MORLOC_INTERNAL_ABORT("socket_path must be a single string");
    }
    if (TYPEOF(mid_r) != INTSXP || LENGTH(mid_r) != 1) {
        MORLOC_INTERNAL_ABORT("mid must be a single integer");
    }
    if (TYPEOF(args_r) != VECSXP) {
        MORLOC_INTERNAL_ABORT("args must be a list of raw vectors");
    }

    // Extract arguments
    const char* socket_path = CHAR(STRING_ELT(socket_path_r, 0));
    int mid = INTEGER(mid_r)[0];
    size_t nargs = (size_t)LENGTH(args_r);

    // Allocate temporary storage
    const uint8_t** arg_packets = (const uint8_t**)R_alloc(nargs, sizeof(uint8_t*));

    // Convert R raw vectors to C buffers
    for (size_t i = 0; i < nargs; i++) {
        SEXP arg = VECTOR_ELT(args_r, i);
        if (TYPEOF(arg) != RAWSXP) {
            MORLOC_ERROR("All arguments must be raw vectors (argument %zu)", i+1);
        }
        arg_packets[i] = RAW(arg);
    }

    // Create call packet
    uint8_t* packet = R_TRY_INFRA(
        make_morloc_local_call_packet,
        (uint32_t)mid,
        arg_packets,
        nargs
    );

    // Send/receive over socket
    uint8_t* result = R_TRY_WITH_INFRA(free(packet),
        send_and_receive_over_socket,
        socket_path,
        packet
    );

    free(packet);
    raise_failed_reply(result);

    // SHM-3, SHM-8, SHM-13
    {
        absptr_t res_block = R_TRY_WITH_INFRA(free(result), mlc_packet_block, result);
        if (res_block) {
            shm_tracker_push(res_block);
        }
    }

    // Get result size
    size_t result_length = R_TRY_WITH(free(result), morloc_packet_size, result);

    // Create result raw vector
    SEXP result_r = PROTECT(allocVector(RAWSXP, result_length));
    memcpy(RAW(result_r), result, result_length);
    free(result);

    // Cleanup
    UNPROTECT(1);
    return result_r;
}


// -- log emission bridge to libmorloc.so ----------------------------------

SEXP morloc_log_next_id_r(void) {
    uint64_t id = morloc_log_next_id();
    // R's numeric is double; for our pid:counter values this is safe up
    // to 2^53. The pool round-trips the id back into morloc_log_emit_r
    // without inspecting it.
    return ScalarReal((double)id);
}

SEXP morloc_log_emit_r(SEXP tmpl_r, SEXP group_r, SEXP runtime_r, SEXP call_id_r) {
    if (TYPEOF(tmpl_r) != STRSXP || LENGTH(tmpl_r) != 1) {
        MORLOC_INTERNAL_ABORT("log_emit: template must be a single string");
    }
    const char* tmpl = CHAR(STRING_ELT(tmpl_r, 0));
    // group may be NA or an empty string -- both translate to a NULL
    // C pointer so the tee is skipped.
    const char* group = NULL;
    if (TYPEOF(group_r) == STRSXP && LENGTH(group_r) == 1) {
        SEXP s = STRING_ELT(group_r, 0);
        if (s != NA_STRING) {
            const char* g = CHAR(s);
            if (g && g[0] != '\0') {
                group = g;
            }
        }
    }
    double runtime = asReal(runtime_r);
    uint64_t call_id = (uint64_t)asReal(call_id_r);
    morloc_log_emit(tmpl, group, runtime, call_id);
    return R_NilValue;
}

SEXP morloc_bench_record_r(SEXP key_r, SEXP seconds_r) {
    // A NULL or NA key is an unmeasured label; libmorloc treats it as a no-op.
    const char* key = NULL;
    if (TYPEOF(key_r) == STRSXP && LENGTH(key_r) == 1) {
        SEXP s = STRING_ELT(key_r, 0);
        if (s != NA_STRING) {
            const char* k = CHAR(s);
            if (k && k[0] != '\0') {
                key = k;
            }
        }
    }
    morloc_bench_record(key, asReal(seconds_r));
    return R_NilValue;
}


// Release the SHM ref owned by a morloc_put_value-produced packet. The
// codegen inserts this call at the end of a serialize let's scope so
// the tracker entry is dropped as soon as the packet is no longer
// needed. No-op for inline (non-RPTR) packets, so callers can invoke
// unconditionally.
SEXP morloc_release_packet_shm(SEXP packet_r) {
    if (TYPEOF(packet_r) != RAWSXP) {
        return R_NilValue;
    }
    R_xlen_t packet_size = LENGTH(packet_r);
    if ((size_t)packet_size < sizeof(morloc_packet_header_t)) {
        return R_NilValue;
    }
    const uint8_t* packet = (const uint8_t*)RAW(packet_r);
    if (((const morloc_packet_header_t*)packet)->command.data.source == PACKET_SOURCE_RPTR) {
        absptr_t block = mlc_tracked_block(packet);
        if (block) {
            shm_tracker_release_one(block);
        }
    }
    return R_NilValue;
}


SEXP extract_element_by_name(SEXP list, const char* key) {
  // Ensure inputs are correct types
  if (TYPEOF(list) != VECSXP) MORLOC_INTERNAL_ABORT("Input must be a list");

  // Get list names attribute
  SEXP names = Rf_getAttrib(list, R_NamesSymbol);
  if (names == R_NilValue) MORLOC_ERROR("List must have names");

  // Iterate through list elements
  for (int i = 0; i < Rf_length(list); i++) {
    const char *current_name = CHAR(STRING_ELT(names, i));

    if (strcmp(key, current_name) == 0) {
      return VECTOR_ELT(list, i);  // Return matching element
    }
  }

  return R_NilValue;  // Return NULL if name not found
}


SEXP morloc_remote_call(SEXP midx, SEXP socket_path, SEXP cache_path, SEXP resources, SEXP arg_packets) { MAYFAIL
    // Protect all R inputs immediately
    PROTECT(socket_path);
    PROTECT(cache_path);
    PROTECT(resources);
    PROTECT(arg_packets = coerceVector(arg_packets, VECSXP));

    // Convert basic parameters
    int c_midx = INTEGER(midx)[0];
    const char* c_socket_path = CHAR(STRING_ELT(socket_path, 0));
    const char* c_cache_path = CHAR(STRING_ELT(cache_path, 0));

    // Extract resources with validation
    resources_t c_resources;
    SEXP mem = extract_element_by_name(resources, "memory");
    SEXP tim = extract_element_by_name(resources, "time");
    SEXP cpu = extract_element_by_name(resources, "cpus");
    SEXP gpu = extract_element_by_name(resources, "gpus");
    if (mem == R_NilValue || tim == R_NilValue || cpu == R_NilValue || gpu == R_NilValue) {
        UNPROTECT(4);
        MORLOC_ERROR("Missing required resource field (memory, time, cpus, or gpus)");
    }
    c_resources.memory = INTEGER(mem)[0];
    c_resources.time = INTEGER(tim)[0];
    c_resources.cpus = INTEGER(cpu)[0];
    c_resources.gpus = INTEGER(gpu)[0];

    // Process argument packets with type checking
    size_t nargs = LENGTH(arg_packets);
    const uint8_t** c_arg_packets = (const uint8_t**) R_alloc(nargs, sizeof(uint8_t*));

    for(size_t i = 0; i < nargs; i++) {
        SEXP raw_vec = VECTOR_ELT(arg_packets, i);
        if(TYPEOF(raw_vec) != RAWSXP) {
            UNPROTECT(4);
            MORLOC_ERROR("arg_packets must contain only raw vectors");
        }
        c_arg_packets[i] = (uint8_t*)RAW(raw_vec);
    }

    // Execute remote call
    uint8_t* result_packet = R_TRY_WITH(UNPROTECT(4),
        remote_call,
        c_midx,
        c_socket_path,
        c_cache_path,
        &c_resources,
        c_arg_packets,
        nargs
    );

    if (result_packet) raise_failed_reply(result_packet);

    // Validate and copy result
    size_t packet_size = R_TRY_WITH({free(result_packet); UNPROTECT(4);}, morloc_packet_size, result_packet);
    if(!result_packet || packet_size == 0) {
        if(result_packet) free(result_packet);
        UNPROTECT(4);
        MORLOC_ERROR("Invalid result packet from remote call");
    }

    SEXP result_packet_r = PROTECT(allocVector(RAWSXP, packet_size));
    memcpy(RAW(result_packet_r), result_packet, packet_size);
    free(result_packet);

    // Cleanup and return
    UNPROTECT(5);  // socket_path, cache_path, resources, arg_packets, result_packet_r
    return result_packet_r;
}


// {{{ exit and tracing

// Immediately terminate the process without running any cleanup.
// Must be used by forked worker children instead of R's quit().
// R's quit() runs finalizers that try to free objects allocated by the
// parent process, which corrupts the heap on glibc >= 2.39.
SEXP morloc_exit(SEXP status_r) {
    int status = INTEGER(status_r)[0];
    _exit(status);
    return R_NilValue; // unreachable
}

static int mlc_trace_ipc(void) {
    return morloc_trace_enabled("ipc");
}

// Emit one "[MLC_IPC] pid=<pid> <fmt>" line to stderr when tracing is on.
// Built into a single buffer and written once so concurrent pool processes'
// lines do not interleave mid-message.
static void mlc_trace(const char* fmt, ...) {
    if (!mlc_trace_ipc()) return;
    char buf[256];
    int m = snprintf(buf, sizeof(buf), "[MLC_IPC] pid=%d ", (int)getpid());
    if (m < 0) return;
    if (m > (int)sizeof(buf)) m = (int)sizeof(buf);
    va_list ap;
    va_start(ap, fmt);
    vsnprintf(buf + m, sizeof(buf) - (size_t)m, fmt, ap);
    va_end(ap);
    fputs(buf, stderr);
    fflush(stderr);
}

// }}} exit and tracing

// {{{ serving a call



// Normalize R's rendered error buffer into a bare message.
//
// R_curErrorBuf() returns the text as R would PRINT it: "Error: msg\n", or
// "Error in f(x): msg\n" when the condition carries a call. The nexus supplies
// its own framing around whatever a pool reports, so passing R's rendering
// through reports the word "Error" twice and buries a newline mid-packet. The
// C++ and Python binders report the bare message; this brings R in line.
//
// A buffer that does not match R's rendering is passed through untouched, so
// an unexpected shape degrades to the old behaviour rather than being mangled.
// Returns a heap string the caller frees, or NULL on allocation failure.
static char* r_error_message(const char* buf) {
    if (buf == NULL) {
        return NULL;
    }
    const char* p = buf;
    if (strncmp(p, "Error", 5) == 0) {
        const char* colon = strchr(p + 5, ':');
        if (colon != NULL) {
            p = colon + 1;
            while (*p == ' ') {
                p++;
            }
        }
    }
    size_t len = strlen(p);
    while (len > 0 && (p[len - 1] == '\n' || p[len - 1] == '\r' || p[len - 1] == ' ')) {
        len--;
    }
    char* out = (char*)malloc(len + 1);
    if (out == NULL) {
        return NULL;
    }
    memcpy(out, p, len);
    out[len] = '\0';
    return out;
}

// Send a fail packet to the client (best-effort, ignores send errors).
// Concatenates any recorded debug trace with the message so the nexus's
// summary.json carries both the foreign error and the morloc frames.
// Every manifold catch also appends its own "  at <name> [r] (mid=...,
// srcloc)" line to the exception message via string concat.
static void send_fail_to_client(int client_fd, const char* msg) {
    char* errmsg = NULL;
    char* trace = morloc_debug_drain_frames();
    char* full;
    if (trace == NULL) {
        full = (char*)msg;
    } else {
        size_t mlen = strlen(msg);
        size_t tlen = strlen(trace);
        full = (char*)malloc(mlen + tlen + 2);
        if (full) {
            memcpy(full, msg, mlen);
            full[mlen] = '\n';
            memcpy(full + mlen + 1, trace, tlen);
            full[mlen + 1 + tlen] = '\0';
        } else {
            full = (char*)msg;
        }
    }
    uint8_t* fail = make_fail_packet(full);
    send_reply_to_foreign_server(client_fd, fail, shm_tracker_flush, &errmsg);
    free(fail);
    if (trace != NULL) {
        free(trace);
        if (full != msg) free(full);
    }
}

// Dispatch a call to a manifold function. All packet handling is in C;
// only the manifold evaluation crosses into R via R_tryEval.
static void dispatch_manifold_c(int client_fd, const uint8_t* packet,
                                SEXP dispatch, const char* label) {
    char* errmsg = NULL;

    morloc_call_t* call = read_morloc_call_packet(packet, &errmsg);
    if (errmsg) {
        send_fail_to_client(client_fd, errmsg);
        return;
    }

    int midx = (int)call->midx;
    SEXP fn = (midx >= 1 && midx <= LENGTH(dispatch))
              ? VECTOR_ELT(dispatch, midx - 1) : R_NilValue;

    if (fn == R_NilValue) {
        char msg[128];
        snprintf(msg, sizeof(msg), "%s no function for manifold %d", label, midx);
        send_fail_to_client(client_fd, msg);
        free_morloc_call(call);
        return;
    }

    // Build R pairlist of raw-vector arguments: fn(arg1, arg2, ...)
    int nprotect = 0;
    SEXP pairlist = R_NilValue;
    for (int i = (int)call->nargs - 1; i >= 0; i--) {
        size_t arg_size = morloc_packet_size(call->args[i], &errmsg);
        if (errmsg) {
            UNPROTECT(nprotect);
            send_fail_to_client(client_fd, errmsg);
            free_morloc_call(call);
            return;
        }
        SEXP r_arg = PROTECT(allocVector(RAWSXP, arg_size));
        nprotect++;
        memcpy(RAW(r_arg), call->args[i], arg_size);
        pairlist = PROTECT(Rf_cons(r_arg, pairlist));
        nprotect++;
    }
    free_morloc_call(call);

    // .mlc_entry (pool.R) runs the manifold and adds the failure trace.
    SEXP entry_args = PROTECT(Rf_cons(fn, pairlist));
    nprotect++;
    SEXP r_call = PROTECT(Rf_lcons(Rf_install(".mlc_entry"), entry_args));
    nprotect++;

    // Single crossing into R: evaluate the manifold
    int eval_err = 0;
    r_pipe_closed = 0;
    r_crossing = 0;
    SEXP result = R_tryEvalSilent(r_call, pool_env(), &eval_err);
    // A process forked by user code during this call exits here (FORK-12).
    morloc_exit_if_forked();
    // SLOT-16: output the call left on stdout is written before its reply.
    mlc_reclaim_stdio_after_dispatch();
    if (r_crossing) {
        morloc_note_conversion_failure("a value could not be converted between languages");
        r_crossing = 0;
    }

    if (eval_err || result == R_NilValue || TYPEOF(result) != RAWSXP) {
        UNPROTECT(nprotect);
        if (eval_err && r_pipe_closed) {
            char* errmsg2 = NULL;
            uint8_t* closed = make_pipe_closed_packet("@stdout: downstream pipe closed");
            send_reply_to_foreign_server(client_fd, closed, shm_tracker_flush, &errmsg2);
            free(closed);
            free(errmsg2);
        } else if (eval_err) {
            char* bare = r_error_message(R_curErrorBuf());
            send_fail_to_client(client_fd, bare != NULL ? bare : R_curErrorBuf());
            free(bare);
        } else {
            send_fail_to_client(client_fd, "manifold returned non-raw result");
        }
        return;
    }

    PROTECT(result);
    nprotect++;

    // What the dispatch holds, the reply's own block included, is released
    // once the reply holds the caller's reference and before it is sent.
    send_reply_to_foreign_server(client_fd, RAW(result), shm_tracker_flush, &errmsg);
    if (errmsg) {
        // A failed response send was previously dropped silently, leaving the
        // caller with an unexplained "Connection closed" -- log the cause.
        fprintf(stderr, "morloc R pool: response send failed: %s\n", errmsg);
        fflush(stderr);
        free(errmsg);
    }
    UNPROTECT(nprotect);
}

// Process one client job entirely in C. Only crosses into R for
// the actual manifold evaluation.
static void run_job_c(int client_fd, SEXP dispatch, SEXP remote_dispatch) {
    char* errmsg = NULL;

    // A reply releases what its dispatch held (send_reply_to_foreign_server);
    // this covers a previous request that ended without sending one.
    shm_tracker_flush();

    r_gc_next = 0;
    r_collect_if_tables_pile_up();

    morloc_debug_flush_dispatch();

    mlc_trace("run_job ENTER client=%d\n", client_fd);

    uint8_t* packet = stream_from_client(client_fd, &errmsg);

    if (errmsg) {
        mlc_trace("run_job READ-FAIL client=%d err=%s\n", client_fd, errmsg);
        send_fail_to_client(client_fd, errmsg);
        free(errmsg);
        return;
    }

    bool is_local = packet_is_local_call(packet, &errmsg);
    if (!errmsg && is_local) {
        dispatch_manifold_c(client_fd, packet, dispatch, "Local");
    } else if (!errmsg) {
        bool is_remote = packet_is_remote_call(packet, &errmsg);
        if (!errmsg && is_remote) {
            dispatch_manifold_c(client_fd, packet, remote_dispatch, "Remote");
        } else if (!errmsg) {
            bool is_ping_pkt = packet_is_ping(packet, &errmsg);
            if (!errmsg && is_ping_pkt) {
                uint8_t* pong = return_ping(packet, &errmsg);
                if (!errmsg) {
                    send_reply_to_foreign_server(client_fd, pong, shm_tracker_flush, &errmsg);
                    free(pong);
                }
            } else if (!errmsg) {
                send_fail_to_client(client_fd, "Unexpected packet type");
            }
        }
    }

    if (errmsg) {
        send_fail_to_client(client_fd, errmsg);
    }

    // Reclaim any stdio singleton claim this dispatch left open (e.g. a
    // handler that raised past @close on a broken pipe). Runs on the same
    // worker thread that opened it, so the reclaim's call_id gate matches.
    // Without this a leaked @stdout claim wedges every later open with
    // "@stdout already open in this nexus".
    mlc_reclaim_stdio_after_dispatch();

    mlc_trace("run_job EXIT client=%d\n", client_fd);

    free(packet);
}

// }}} serving a call

// {{{ fork pool

// The worker's dispatch tables, set by its init function.
typedef struct {
    SEXP init;
    SEXP dispatch;
    SEXP remote_dispatch;
} r_fork_pool_ctx;

// Every R evaluation below runs under R_ToplevelExec, so an R error ends at
// this boundary instead of unwinding through the runtime's frames.
static void r_fork_pool_init_body(void* data) {
    r_fork_pool_ctx* c = (r_fork_pool_ctx*)data;
    SEXP call = PROTECT(Rf_lang1(c->init));
    SEXP tables = PROTECT(Rf_eval(call, R_GlobalEnv));
    c->dispatch = VECTOR_ELT(tables, 0);
    c->remote_dispatch = VECTOR_ELT(tables, 1);
    R_PreserveObject(c->dispatch);
    R_PreserveObject(c->remote_dispatch);
    UNPROTECT(2);
}

static int r_fork_pool_init(void* ctx) {
    return R_ToplevelExec(r_fork_pool_init_body, ctx) ? 0 : MORLOC_PANIC_EXIT_STATUS;
}

typedef struct {
    int fd;
    r_fork_pool_ctx* c;
} r_fork_pool_job;

static void r_fork_pool_serve_body(void* data) {
    r_fork_pool_job* job = (r_fork_pool_job*)data;
    run_job_c(job->fd, job->c->dispatch, job->c->remote_dispatch);
    fflush(stdout);
}

static int r_fork_pool_serve(int client_fd, void* ctx) {
    r_fork_pool_job job = { client_fd, (r_fork_pool_ctx*)ctx };
    return R_ToplevelExec(r_fork_pool_serve_body, &job) ? 0 : MORLOC_PANIC_EXIT_STATUS;
}

static void r_fork_pool_worker_exit(void* ctx, int status) {
    (void)ctx;
    (void)status;
    fflush(NULL);
}

// Run this pool's coordinator and forked workers until the pool ends; its
// exit status. `init_r` is the R function a new worker calls to load its
// sources; it returns list(dispatch, remote_dispatch). R workers never retire.
SEXP morloc_fork_pool_run_r(SEXP socket_path_r, SEXP tmpdir_r, SEXP shm_basename_r, SEXP init_r) {
    static r_fork_pool_ctx ctx;
    ctx.init = init_r;
    R_PreserveObject(init_r);
    r_pool_env = MORLOC_CLOSURE_ENV(init_r);
    morloc_fork_pool_t cfg = {
        .lang = "R",
        .ctx = &ctx,
        .fork = NULL,
        .worker_init = r_fork_pool_init,
        .serve = r_fork_pool_serve,
        .before_retire = NULL,
        .worker_exit = r_fork_pool_worker_exit,
    };
    int status = morloc_fork_pool_run(
        CHAR(STRING_ELT(socket_path_r, 0)),
        CHAR(STRING_ELT(tmpdir_r, 0)),
        CHAR(STRING_ELT(shm_basename_r, 0)),
        &cfg);
    return ScalarInteger(status);
}

// }}} fork pool


// -- Cache bridge to libmorloc.so -------------------------------------------

// Compute a cache key. Inputs:
//   midx_r:     integer manifold id
//   packets_r:  list of raw vectors (one packet per arg)
//   schemas_r:  list of schema objects (one per arg, same length)
// Returns a length-1 numeric (the 64-bit key cast to double; bit-exact up to
// 2^53, fine for our xxh64 keys round-tripping back into other cache calls).
SEXP morloc_cache_key_compute_r(SEXP midx_r, SEXP packets_r, SEXP schemas_r) {
    if (TYPEOF(midx_r) != INTSXP || LENGTH(midx_r) != 1) {
        MORLOC_INTERNAL_ABORT("cache_key_compute: midx must be a single integer");
    }
    if (TYPEOF(packets_r) != VECSXP) {
        MORLOC_INTERNAL_ABORT("cache_key_compute: packets must be a list of raw vectors");
    }
    if (TYPEOF(schemas_r) != VECSXP) {
        MORLOC_INTERNAL_ABORT("cache_key_compute: schemas must be a list of schema objects");
    }
    R_xlen_t n_args = XLENGTH(packets_r);
    if (XLENGTH(schemas_r) != n_args) {
        MORLOC_ERROR("cache_key_compute: packets and schemas must have equal length");
    }

    const uint8_t** packet_ptrs = (const uint8_t**)R_alloc(n_args, sizeof(uint8_t*));
    const Schema** schema_ptrs = (const Schema**)R_alloc(n_args, sizeof(Schema*));
    for (R_xlen_t i = 0; i < n_args; i++) {
        SEXP p = VECTOR_ELT(packets_r, i);
        if (TYPEOF(p) != RAWSXP) {
            MORLOC_ERROR("cache_key_compute: packet %lld must be a raw vector",
                (long long)i);
        }
        packet_ptrs[i] = (const uint8_t*)RAW(p);
        schema_ptrs[i] = r_schema(VECTOR_ELT(schemas_r, i), "cache_key_compute");
    }

    char* errmsg = NULL;
    uint64_t key = morloc_cache_key_compute(
        (uint32_t)INTEGER(midx_r)[0],
        packet_ptrs,
        schema_ptrs,
        (size_t)n_args,
        &errmsg
    );
    if (errmsg) {
        char buf[1024];
        snprintf(buf, sizeof(buf), "%s", errmsg);
        free(errmsg);
        MORLOC_ERROR("cache_key_compute failed: %s", buf);
    }
    return ScalarReal((double)key);
}

// debug_record_frame(midx, packets_list, schemas_list)
// packets_list: list of raw vectors (serialized packets, one per arg).
// schemas_list: list of schema objects.
// Appends one frame to the per-thread debug-trace stack.
SEXP morloc_debug_flush_dispatch_r(void) {
    morloc_debug_flush_dispatch();
    return R_NilValue;
}

SEXP morloc_debug_record_frame_r(SEXP midx_r, SEXP name_r, SEXP srcloc_r,
                                 SEXP lang_r, SEXP packets_r, SEXP schemas_r) {
    if (TYPEOF(midx_r) != INTSXP || LENGTH(midx_r) != 1) {
        MORLOC_INTERNAL_ABORT("debug_record_frame: midx must be a single integer");
    }
    if (TYPEOF(name_r) != STRSXP || LENGTH(name_r) != 1) {
        MORLOC_INTERNAL_ABORT("debug_record_frame: name must be a single string");
    }
    if (TYPEOF(srcloc_r) != STRSXP || LENGTH(srcloc_r) != 1) {
        MORLOC_INTERNAL_ABORT("debug_record_frame: srcloc must be a single string");
    }
    if (TYPEOF(lang_r) != STRSXP || LENGTH(lang_r) != 1) {
        MORLOC_INTERNAL_ABORT("debug_record_frame: lang must be a single string");
    }
    if (TYPEOF(packets_r) != VECSXP) {
        MORLOC_INTERNAL_ABORT("debug_record_frame: packets must be a list of raw vectors");
    }
    if (TYPEOF(schemas_r) != VECSXP) {
        MORLOC_INTERNAL_ABORT("debug_record_frame: schemas must be a list of schema objects");
    }
    R_xlen_t n_args = XLENGTH(packets_r);
    if (XLENGTH(schemas_r) != n_args) {
        MORLOC_INTERNAL_ABORT("debug_record_frame: packets and schemas length mismatch (codegen invariant)");
    }
    // "" == "no info attached"; the Rust runtime treats "" and NULL the
    // same. NA_STRING falls back to "" here so downstream sees empty.
    SEXP name_elt = STRING_ELT(name_r, 0);
    SEXP srcloc_elt = STRING_ELT(srcloc_r, 0);
    SEXP lang_elt = STRING_ELT(lang_r, 0);
    const char* name_c = (name_elt == NA_STRING) ? "" : CHAR(name_elt);
    const char* srcloc_c = (srcloc_elt == NA_STRING) ? "" : CHAR(srcloc_elt);
    const char* lang_c = (lang_elt == NA_STRING) ? "" : CHAR(lang_elt);
    if (n_args == 0) {
        morloc_debug_record_frame((uint32_t)INTEGER(midx_r)[0], name_c, srcloc_c,
                                  lang_c, NULL, NULL, 0);
        return R_NilValue;
    }
    const uint8_t** packet_ptrs = (const uint8_t**)R_alloc(n_args, sizeof(uint8_t*));
    const Schema** schema_ptrs = (const Schema**)R_alloc(n_args, sizeof(Schema*));
    for (R_xlen_t i = 0; i < n_args; i++) {
        SEXP p = VECTOR_ELT(packets_r, i);
        if (TYPEOF(p) != RAWSXP) {
            MORLOC_ERROR("debug_record_frame: packet %lld must be raw", (long long)i);
        }
        packet_ptrs[i] = (const uint8_t*)RAW(p);
        schema_ptrs[i] = r_schema(VECTOR_ELT(schemas_r, i), "debug_record_frame");
    }
    morloc_debug_record_frame((uint32_t)INTEGER(midx_r)[0], name_c, srcloc_c,
        lang_c, packet_ptrs, schema_ptrs, (size_t)n_args);
    return R_NilValue;
}

SEXP morloc_cache_lookup_r(SEXP key_r, SEXP label_r) {
    uint64_t key = (uint64_t)asReal(key_r);
    if (TYPEOF(label_r) != STRSXP || LENGTH(label_r) != 1) {
        MORLOC_INTERNAL_ABORT("cache_lookup: label must be a single string");
    }
    const char* label = CHAR(STRING_ELT(label_r, 0));
    size_t size = 0;
    char* errmsg = NULL;
    uint8_t* data = morloc_cache_lookup(key, label, &size, &errmsg);
    if (errmsg) {
        char buf[1024];
        snprintf(buf, sizeof(buf), "%s", errmsg);
        free(errmsg);
        MORLOC_ERROR("cache_lookup failed: %s", buf);
    }
    if (!data) {
        return R_NilValue;
    }
    SEXP result = PROTECT(allocVector(RAWSXP, size));
    memcpy(RAW(result), data, size);
    free(data);
    UNPROTECT(1);
    return result;
}

SEXP morloc_cache_store_r(SEXP key_r, SEXP label_r, SEXP packet_r, SEXP schema_r) {
    uint64_t key = (uint64_t)asReal(key_r);
    if (TYPEOF(label_r) != STRSXP || LENGTH(label_r) != 1) {
        MORLOC_INTERNAL_ABORT("cache_store: label must be a single string");
    }
    if (TYPEOF(packet_r) != RAWSXP) {
        MORLOC_ERROR("cache_store: packet must be a raw vector");
    }
    const char* label = CHAR(STRING_ELT(label_r, 0));
    const Schema* schema = r_schema(schema_r, "cache_store");
    char* errmsg = NULL;
    bool ok = morloc_cache_store(
        key, label,
        (const uint8_t*)RAW(packet_r),
        (size_t)XLENGTH(packet_r),
        schema,
        &errmsg
    );
    if (!ok) {
        if (errmsg) {
            char buf[1024];
            snprintf(buf, sizeof(buf), "%s", errmsg);
            free(errmsg);
            MORLOC_ERROR("cache_store failed: %s", buf);
        }
        MORLOC_ERROR("cache_store failed");
    }
    return R_NilValue;
}

SEXP morloc_cache_record_hit_r(void) {
    morloc_cache_record_hit();
    return R_NilValue;
}

SEXP morloc_cache_record_miss_r(void) {
    morloc_cache_record_miss();
    return R_NilValue;
}

SEXP morloc_cache_record_store_r(void) {
    morloc_cache_record_store();
    return R_NilValue;
}

// }}} exported functions


// R extracts the package name from the .so filename by stripping the "lib"
// prefix and ".so" suffix and looks for R_init_<that name>. Our shared
// library is installed as "librmorloc.so", so the expected initializer is
// "R_init_librmorloc" -- not "R_init_rmorloc". We expose both names as
// aliases for the same body so the registration runs regardless of which
// stripping convention a given R build follows.
// SHIM-5: the R version this binding was compiled against.
static SEXP morloc_built_r_version(void) {
    return Rf_mkString(R_MAJOR "." R_MINOR);
}

static void __attribute__((unused)) _r_init_impl(DllInfo *info);
void R_init_librmorloc(DllInfo *info) { _r_init_impl(info); }
void R_init_rmorloc(DllInfo *info) { _r_init_impl(info); }

#ifndef MORLOC_BINDING_BUILD_ID
#error "MORLOC_BINDING_BUILD_ID is set by morloc init (LIFE-6)"
#endif
static void _r_init_impl(DllInfo *info) {
    morloc_require_build(MORLOC_BINDING_BUILD_ID);
    morloc_install_panic_hook(NULL);
    r_schema_tag = install("morloc_schema");
    R_CallMethodDef callMethods[] = {
        {"morloc_built_r_version", (DL_FUNC) &morloc_built_r_version, 0},
        {"morloc_schema_table", (DL_FUNC) &morloc_schema_table, 1},
        {"morloc_schema_text", (DL_FUNC) &morloc_schema_text, 1},
        {"morloc_foreign_call", (DL_FUNC) &morloc_foreign_call, 3},
        {"morloc_get_value", (DL_FUNC) &morloc_get_value, 3},
        {"morloc_put_value", (DL_FUNC) &morloc_put_value, 3},
        {"morloc_set_crossing", (DL_FUNC) &morloc_set_crossing, 1},
        {"morloc_is_crossing", (DL_FUNC) &morloc_is_crossing, 0},
        {"morloc_conversion_failed", (DL_FUNC) &morloc_conversion_failed, 1},
        {"morloc_quiet_conversions", (DL_FUNC) &morloc_quiet_conversions_r, 1},
        {"morloc_pack_value", (DL_FUNC) &morloc_pack_value, 3},
        {"morloc_read_packet", (DL_FUNC) &morloc_read_packet, 3},
        {"morloc_mlc_show", (DL_FUNC) &morloc_mlc_show, 2},
        {"morloc_mlc_fold_new", (DL_FUNC) &morloc_mlc_fold_new, 1},
        {"morloc_mlc_fold_checkout", (DL_FUNC) &morloc_mlc_fold_checkout, 1},
        {"morloc_mlc_fold_store", (DL_FUNC) &morloc_mlc_fold_store, 2},
        {"morloc_mlc_fold_failed", (DL_FUNC) &morloc_mlc_fold_failed, 1},
        {"morloc_mlc_sink_failed", (DL_FUNC) &morloc_mlc_sink_failed, 1},
        {"morloc_mlc_fork_generation", (DL_FUNC) &morloc_mlc_fork_generation, 0},
        {"morloc_mlc_exit_if_forked_since", (DL_FUNC) &morloc_mlc_exit_if_forked_since, 1},
        {"morloc_mlc_fold_drop", (DL_FUNC) &morloc_mlc_fold_drop, 1},
        {"morloc_mlc_fold_take", (DL_FUNC) &morloc_mlc_fold_take, 2},
        {"morloc_mlc_side_put", (DL_FUNC) &morloc_mlc_side_put, 3},
        {"morloc_mlc_side_next", (DL_FUNC) &morloc_mlc_side_next, 1},
        {"r_morloc_log_next_id", (DL_FUNC) &morloc_log_next_id_r, 0},
        {"r_morloc_log_emit", (DL_FUNC) &morloc_log_emit_r, 4},
        {"r_morloc_bench_record", (DL_FUNC) &morloc_bench_record_r, 2},
        {"morloc_remote_call", (DL_FUNC) &morloc_remote_call, 5},
        {"morloc_release_packet_shm", (DL_FUNC) &morloc_release_packet_shm, 1},
        {"morloc_exit", (DL_FUNC) &morloc_exit, 1},
        {"morloc_set_line_buffered", (DL_FUNC) &morloc_set_line_buffered, 0},
        {"morloc_fork_pool_run_r", (DL_FUNC) &morloc_fork_pool_run_r, 4},
        {"r_morloc_cache_key_compute", (DL_FUNC) &morloc_cache_key_compute_r, 3},
        {"r_morloc_debug_record_frame", (DL_FUNC) &morloc_debug_record_frame_r, 6},
        {"r_morloc_debug_flush_dispatch", (DL_FUNC) &morloc_debug_flush_dispatch_r, 0},
        {"r_morloc_cache_lookup", (DL_FUNC) &morloc_cache_lookup_r, 2},
        {"r_morloc_cache_store", (DL_FUNC) &morloc_cache_store_r, 4},
        {"r_morloc_cache_record_hit", (DL_FUNC) &morloc_cache_record_hit_r, 0},
        {"r_morloc_cache_record_miss", (DL_FUNC) &morloc_cache_record_miss_r, 0},
        {"r_morloc_cache_record_store", (DL_FUNC) &morloc_cache_record_store_r, 0},
        {"morloc_mlc_open_ifile", (DL_FUNC) &morloc_mlc_open_ifile, 2},
        {"morloc_mlc_close", (DL_FUNC) &morloc_mlc_close, 1},
        {"morloc_mlc_tmpfile", (DL_FUNC) &morloc_mlc_tmpfile, 0},
        {"morloc_mlc_unlink_tmp", (DL_FUNC) &morloc_mlc_unlink_tmp, 1},
        {"morloc_mlc_tell", (DL_FUNC) &morloc_mlc_tell, 0},
        {"morloc_mlc_fschema", (DL_FUNC) &morloc_mlc_fschema, 1},
        {"morloc_mlc_ifile_walk", (DL_FUNC) &morloc_mlc_ifile_walk, 4},
        {"morloc_mlc_ifile_length", (DL_FUNC) &morloc_mlc_ifile_length, 1},
        {"morloc_mlc_next", (DL_FUNC) &morloc_mlc_next, 2},
        {"morloc_mlc_next_frame", (DL_FUNC) &morloc_mlc_next_frame, 2},
        {"morloc_mlc_stream_layout", (DL_FUNC) &morloc_mlc_stream_layout, 2},
        {"morloc_mlc_stream", (DL_FUNC) &morloc_mlc_stream, 1},
        {"morloc_mlc_open_ostream", (DL_FUNC) &morloc_mlc_open_ostream, 2},
        {"morloc_mlc_open_istream", (DL_FUNC) &morloc_mlc_open_istream, 2},
        {"morloc_mlc_open_channel", (DL_FUNC) &morloc_mlc_open_channel, 1},
        {"morloc_mlc_settle", (DL_FUNC) &morloc_mlc_settle, 1},
        {"morloc_mlc_spawn", (DL_FUNC) &morloc_mlc_spawn, 4},
        {"morloc_mlc_open_stdin",   (DL_FUNC) &morloc_mlc_open_stdin,   1},
        {"morloc_mlc_open_stdout",  (DL_FUNC) &morloc_mlc_open_stdout,  1},
        {"morloc_mlc_open_stderr",  (DL_FUNC) &morloc_mlc_open_stderr,  1},
        {"morloc_mlc_write", (DL_FUNC) &morloc_mlc_write, 4},
        {"morloc_mlc_append", (DL_FUNC) &morloc_mlc_append, 2},
        {"morloc_mlc_concat", (DL_FUNC) &morloc_mlc_concat, 2},
        {"morloc_mlc_flush", (DL_FUNC) &morloc_mlc_flush, 1},
        {"morloc_mlc_save_voidstar", (DL_FUNC) &morloc_mlc_save_voidstar, 4},
        {"morloc_mlc_save_json", (DL_FUNC) &morloc_mlc_save_json, 4},
        {"morloc_mlc_hash", (DL_FUNC) &morloc_mlc_hash, 2},
        {"morloc_mlc_compare", (DL_FUNC) &morloc_mlc_compare, 3},
        {"morloc_mlc_load", (DL_FUNC) &morloc_mlc_load, 2},
        {"morloc_mlc_read", (DL_FUNC) &morloc_mlc_read, 2},
        {"morloc_mlc_convert", (DL_FUNC) &morloc_mlc_convert, 4},
        {"morloc_mlc_conform", (DL_FUNC) &morloc_mlc_conform, 2},
        {NULL, NULL, 0}
    };

    R_registerRoutines(info, NULL, callMethods, NULL, NULL);
    R_useDynamicSymbols(info, FALSE);
}
