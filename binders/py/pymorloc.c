#define PY_SSIZE_T_CLEAN
#include "morloc.h"
#include "Python.h"
#include <errno.h>
#include <float.h>
#include <limits.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/stat.h>

// boilerplate for numpy support
#define PY_ARRAY_UNIQUE_SYMBOL MORLOC_ARRAY_API
#define NPY_NO_DEPRECATED_API NPY_1_7_API_VERSION
#include <numpy/arrayobject.h>
#include <unistd.h>

// Every switch over a serial type names each kind, so a new kind cannot
// fall into a default written before it existed.
#pragma GCC diagnostic error "-Wswitch-enum"

// {{{ shm view owners
//
// A numpy array read out of shared memory can be a view onto the block
// rather than a copy. The view must keep the block alive for as long as it
// lives, which may be past the call that read it (a module global, a cell,
// the next batch of a loop), so it holds a reference of its own: its numpy
// base is an owner object that took one reference on the block and drops it
// when the last view goes. Every other value read from the block is a copy,
// so the reader releases its own reference as soon as the read returns.
//
// from_voidstar_owned names the block being read in a thread-local context
// and the view branch of the walker attaches the owner, created on first
// use and shared by every view of the block.

typedef struct {
    absptr_t block;
    uint64_t generation;
} shm_view_owner_t;

typedef struct {
    absptr_t block;
    PyObject* owner;
} shm_view_ctx_t;

static __thread shm_view_ctx_t shm_view_ctx = { NULL, NULL };

// PANIC-14: set while a value another pool built is read.
static __thread int reading_runtime_value = 0;

static void shm_view_owner_release(PyObject* capsule) {
    shm_view_owner_t* o = (shm_view_owner_t*)PyCapsule_GetPointer(capsule, "morloc.shm_view");
    if (o == NULL) {
        PyErr_Clear();
        return;
    }
    morloc_view_released(o);
    // A forked child inherits the object but not the reference: the
    // reference belongs to the process that took it (FORK-14); the child's
    // lease holds one of its own (FORK-15).
    if (o->generation == morloc_fork_generation()) {
        char* err = NULL;
        shfree(o->block, &err);
        if (err) { free(err); }
    }
    free(o);
}

// The owner for the block being read, creating it (and its reference) on
// first use. Returns a borrowed reference, or NULL with a Python error set.
static PyObject* shm_view_owner(void) {
    if (shm_view_ctx.owner != NULL) {
        return shm_view_ctx.owner;
    }
    shm_view_owner_t* o = (shm_view_owner_t*)malloc(sizeof(shm_view_owner_t));
    if (o == NULL) {
        PyErr_NoMemory();
        return NULL;
    }
    char* err = NULL;
    bool acquired = shincref(shm_view_ctx.block, &err);
    if (err) { free(err); }
    if (!acquired) {
        free(o);
        PyErr_SetString(PyExc_RuntimeError, "shared-memory block of a view is no longer live");
        return NULL;
    }
    o->block = shm_view_ctx.block;
    o->generation = morloc_fork_generation();
    morloc_view_held(o->block, o);
    PyObject* capsule = PyCapsule_New(o, "morloc.shm_view", shm_view_owner_release);
    if (capsule == NULL) {
        morloc_view_released(o);
        shfree(o->block, &err);
        if (err) { free(err); }
        free(o);
        return NULL;
    }
    shm_view_ctx.owner = capsule;
    return capsule;
}
// }}}

// SHM tracker for _put_value allocations (deferred cleanup)
#define SHM_TRACKER_INIT_CAP 16
typedef struct {
    absptr_t ptr;
} shm_entry_t;
// Per thread: a dispatch's flush frees only what its own thread tracked.
static __thread shm_entry_t* shm_tracker = NULL;
static __thread size_t shm_tracker_count = 0;
static __thread size_t shm_tracker_cap = 0;
static __thread uint64_t shm_tracker_gen = 0;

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
            fprintf(stderr, "morloc internal error (Py pool): out of memory growing the SHM tracker\n");
            abort();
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
// block. Used by release_packet_shm to free
// a put_value-tracked packet's SHM as soon as its codegen-determined
// scope ends, rather than waiting for the next dispatch flush.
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

#define NOTHING

#define MAYFAIL \
    char* child_errmsg_ = NULL; \

// Returns a strdup'd string that the caller must free, or NULL.
char* get_prior_err(){
    char* prior_err = NULL;
    if (PyErr_Occurred()) {
        // Fetch existing exception
        PyObject *type, *value, *traceback;
        PyErr_Fetch(&type, &value, &traceback);

        // Extract error message
        PyObject* str = PyObject_Str(value);  // Convert exception to string
        if (str) {
            const char* raw = PyUnicode_AsUTF8(str);
            if (raw) {
                prior_err = strdup(raw);
            }
            Py_DECREF(str);
        }
        Py_XDECREF(type);
        Py_XDECREF(value);
        Py_XDECREF(traceback);
    }
    return prior_err;
}


#define PyTRY(fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL){ \
        char* prior_err = get_prior_err(); \
        if(prior_err == NULL){ \
            PyErr_Format(PyExc_RuntimeError, "Error (%s:%d in %s):\n%s", __FILE__, __LINE__, __func__, child_errmsg_); \
        } else { \
            PyErr_Format(PyExc_RuntimeError, "%s\nError (%s:%d in %s):\n%s", prior_err, __FILE__, __LINE__, __func__, child_errmsg_); \
            free(prior_err); \
        } \
        free(child_errmsg_); \
        child_errmsg_ = NULL; \
        goto error; \
    }

#define PyRAISE(msg, ...) { \
    char* prior_err_ = get_prior_err(); \
    if(prior_err_ == NULL){ \
        PyErr_Format(PyExc_RuntimeError, "Error (%s:%d in %s):\n" msg "\n", __FILE__, __LINE__, __func__, ##__VA_ARGS__); \
    } else { \
        PyErr_Format(PyExc_RuntimeError, "%s\nError (%s:%d in %s):\n" msg "\n", prior_err_, __FILE__, __LINE__, __func__, ##__VA_ARGS__); \
        free(prior_err_); \
    } \
    goto error; \
    }

// MorlocException, a RuntimeError, is a call's failure: `@try` and user
// code catch it (PANIC-6). MorlocInternalError derives from BaseException,
// so `except Exception` and `@try` pass it and it ends the pool (PANIC-5).
static PyObject* PyMorlocException = NULL;
static PyObject* PyMorlocInternalError = NULL;
static PyObject* PyMorlocPipeClosed = NULL;
static PyObject* PyMorlocConversionFailure = NULL;

// A str as UTF-8 bytes a C string can hold: a lone surrogate becomes "?" and
// a NUL the two characters "\\0".
static PyObject* text_bytes(PyObject* text) {
    PyObject* nul = PyUnicode_FromStringAndSize("\0", 1);
    PyObject* shown = PyUnicode_FromString("\\0");
    PyObject* clean = (nul != NULL && shown != NULL) ? PyUnicode_Replace(text, nul, shown, -1) : NULL;
    PyObject* bytes = clean != NULL ? PyUnicode_AsEncodedString(clean, "utf-8", "replace") : NULL;
    Py_XDECREF(nul);
    Py_XDECREF(shown);
    Py_XDECREF(clean);
    return bytes;
}

// FAIL-7: raise the failure to convert a value between languages, whose
// message is that of `value`. It is no Exception, so neither @try nor an
// `except Exception` holds it. On a thread or in a process user code started it
// is an ordinary one, which a worker of theirs passes on; the run ends anyway.
static void raise_conversion_failure(PyObject* value) {
    PyObject* text = value != NULL ? PyObject_Str(value) : NULL;
    if (text == NULL) {
        PyErr_Clear();
        text = PyUnicode_FromString("a failure whose message cannot be read");
        if (text == NULL) return;
    }
    PyObject* bytes = text_bytes(text);
    if (bytes != NULL) {
        bool serving = morloc_note_conversion_failure(PyBytes_AS_STRING(bytes));
        PyErr_SetObject(serving ? PyMorlocConversionFailure : PyMorlocException, text);
        Py_DECREF(bytes);
    }
    Py_DECREF(text);
}

// FAIL-7: the pending exception of a conversion, raised as its failure.
static void conversion_failed(void) {
    if (!PyErr_ExceptionMatches(PyExc_Exception)) return;
    PyObject *type, *value, *trace;
    PyErr_Fetch(&type, &value, &trace);
    PyErr_NormalizeException(&type, &value, &trace);
    raise_conversion_failure(value);
    Py_XDECREF(type);
    Py_XDECREF(value);
    Py_XDECREF(trace);
}

// Raise the failure a call's reply reports, if it reports one.
static bool raise_failed_reply(const uint8_t* reply) {
    char* check_err = NULL;
    char* msg = get_morloc_data_packet_error_message(reply, &check_err);
    if (check_err != NULL) { free(check_err); }
    if (msg == NULL) return false;
    PyObject* kind = PyMorlocException;
    if (morloc_packet_is_pipe_closed(reply)) kind = PyMorlocPipeClosed;
    if (morloc_packet_is_conversion_failure(reply)) {
        if (morloc_note_conversion_failure(msg)) kind = PyMorlocConversionFailure;
    }
    PyErr_Format(kind, "%s", msg);
    free(msg);
    return true;
}

#define PIPE_CLOSED_MESSAGE "@stdout: downstream pipe closed"

#define PyINTERNAL_ABORT(msg, ...) { \
    PyErr_Format(PyMorlocInternalError, \
                 "morloc internal error (Py pool, %s:%d in %s):\n" msg "\n", \
                 __FILE__, __LINE__, __func__, ##__VA_ARGS__); \
    goto error; \
    }

// PyTRY with the GIL released around the call, for a libmorloc call that
// may wait on another worker (a channel read or write) or on a stream's
// slot lock (SLOT-37). `out` receives the result.
#define PyTRY_NOGIL(out, fun, ...) \
    Py_BEGIN_ALLOW_THREADS \
    out = fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    Py_END_ALLOW_THREADS \
    if(child_errmsg_ != NULL){ \
        char* prior_err = get_prior_err(); \
        if(prior_err == NULL){ \
            PyErr_Format(PyExc_RuntimeError, "Error (%s:%d in %s):\n%s", __FILE__, __LINE__, __func__, child_errmsg_); \
        } else { \
            PyErr_Format(PyExc_RuntimeError, "%s\nError (%s:%d in %s):\n%s", prior_err, __FILE__, __LINE__, __func__, child_errmsg_); \
            free(prior_err); \
        } \
        free(child_errmsg_); \
        child_errmsg_ = NULL; \
        goto error; \
    }

// PANIC-5: a failure of the machinery that carries values between pools
// ends the pool.
#define PyTRY_INFRA(fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL){ \
        morloc_exit_if_shared_memory_lost(child_errmsg_); \
        PyErr_Format(PyMorlocInternalError, \
                     "morloc internal error (Py pool, %s:%d in %s):\n%s", \
                     __FILE__, __LINE__, __func__, child_errmsg_); \
        free(child_errmsg_); \
        child_errmsg_ = NULL; \
        goto error; \
    }

// PyTRY for a structural read: a defect inside a value another pool built.
#define PyTRY_READ(fun, ...) \
    fun(__VA_ARGS__ __VA_OPT__(,) &child_errmsg_); \
    if(child_errmsg_ != NULL && reading_runtime_value){ \
        morloc_exit_if_shared_memory_lost(child_errmsg_); \
        PyErr_Format(PyMorlocInternalError, "morloc internal error (Py pool, %s:%d in %s):\n%s", \
                     __FILE__, __LINE__, __func__, child_errmsg_); \
        free(child_errmsg_); \
        child_errmsg_ = NULL; \
        goto error; \
    } \
    if(child_errmsg_ != NULL){ \
        char* prior_err = get_prior_err(); \
        if(prior_err == NULL){ \
            PyErr_Format(PyExc_RuntimeError, "Error (%s:%d in %s):\n%s", __FILE__, __LINE__, __func__, child_errmsg_); \
        } else { \
            PyErr_Format(PyExc_RuntimeError, "%s\nError (%s:%d in %s):\n%s", prior_err, __FILE__, __LINE__, __func__, child_errmsg_); \
            free(prior_err); \
        } \
        free(child_errmsg_); \
        child_errmsg_ = NULL; \
        goto error; \
    }

#define PARSE_ARGS_OR_ABORT(args, fmt, ...) \
    if (!PyArg_ParseTuple((args), (fmt), __VA_ARGS__)) { \
        char* why_ = get_prior_err(); \
        PyErr_Format(PyMorlocInternalError, \
                     "morloc internal error (Py pool, %s:%d in %s):\nPyArg_ParseTuple failed: %s\n", \
                     __FILE__, __LINE__, __func__, why_ ? why_ : ""); \
        free(why_); \
        goto error; \
    }

// -- Schema objects (FMT-12) ---------------------------------------------
//
// A pool's schema table, parsed once by schema_table, is a list of these.
// Every binding that takes a schema takes one of them; fold_take and
// side_put also take None, for a value with no wire form.

typedef struct {
    PyObject_HEAD
    Schema* schema;
} PySchemaObject;

static PyObject* py_schema_str(PyObject* self) {
    const char* text = mlc_schema_text(((PySchemaObject*)self)->schema);
    return PyUnicode_FromString(text != NULL ? text : "");
}

static PyObject* py_schema_repr(PyObject* self) {
    const char* text = mlc_schema_text(((PySchemaObject*)self)->schema);
    return PyUnicode_FromFormat("<pymorloc.Schema '%s'>", text != NULL ? text : "");
}

static PyTypeObject PySchemaType = {
    PyVarObject_HEAD_INIT(NULL, 0)
    .tp_name = "pymorloc.Schema",
    .tp_basicsize = sizeof(PySchemaObject),
    .tp_flags = Py_TPFLAGS_DEFAULT,
    .tp_doc = "A schema of the pool's table, parsed once",
    .tp_str = py_schema_str,
    .tp_repr = py_schema_repr,
};

// An "O&" converter: the parsed schema of a schema object.
static int py_schema_arg(PyObject* obj, void* out) {
    if (!Py_IS_TYPE(obj, &PySchemaType)) {
        PyErr_Format(PyMorlocInternalError, "a schema must be a pymorloc.Schema from the pool's table, not %s",
                     Py_TYPE(obj)->tp_name);
        return 0;
    }
    *(Schema**)out = ((PySchemaObject*)obj)->schema;
    return 1;
}

// The tables schema_table has parsed, by their entries.
static PyObject* schema_tables = NULL;

// schema_table([(concrete, general or None), ...]) -> [Schema, ...]
// The same entries give the same objects.
static PyObject* pybinding__schema_table(PyObject* self, PyObject* args) {
    (void)self;
    PyObject* entries;
    if (!PyArg_ParseTuple(args, "O", &entries)) {
        return NULL;
    }
    if (!PyList_Check(entries)) {
        PyErr_Format(PyMorlocInternalError, "a schema table must be a list, not %s", Py_TYPE(entries)->tp_name);
        return NULL;
    }
    Py_ssize_t n = PyList_GET_SIZE(entries);
    for (Py_ssize_t i = 0; i < n; i++) {
        PyObject* entry = PyList_GET_ITEM(entries, i);
        PyObject* g = NULL;
        if (!PyTuple_Check(entry) || PyTuple_GET_SIZE(entry) != 2
            || !PyUnicode_Check(PyTuple_GET_ITEM(entry, 0))
            || ((g = PyTuple_GET_ITEM(entry, 1)) != Py_None && !PyUnicode_Check(g))) {
            PyErr_Format(PyMorlocInternalError, "schema table entry %zd is not a (str, str or None) pair", i);
            return NULL;
        }
    }
    if (schema_tables == NULL && (schema_tables = PyDict_New()) == NULL) {
        return NULL;
    }
    PyObject* key = PyList_AsTuple(entries);
    if (key == NULL) {
        return NULL;
    }
    PyObject* cached = PyDict_GetItemWithError(schema_tables, key);
    if (cached != NULL || PyErr_Occurred()) {
        Py_DECREF(key);
        return cached != NULL ? PySequence_List(cached) : NULL;
    }
    const char** concrete = (const char**)calloc(n ? (size_t)n : 1, sizeof(char*));
    const char** general = (const char**)calloc(n ? (size_t)n : 1, sizeof(char*));
    Schema* const* roots = NULL;
    PyObject* objects = NULL;
    PyObject* result = NULL;
    if (concrete == NULL || general == NULL) {
        PyErr_NoMemory();
        goto done;
    }
    for (Py_ssize_t i = 0; i < n; i++) {
        PyObject* entry = PyList_GET_ITEM(entries, i);
        PyObject* g = PyTuple_GET_ITEM(entry, 1);
        concrete[i] = PyUnicode_AsUTF8(PyTuple_GET_ITEM(entry, 0));
        general[i] = (g == Py_None) ? NULL : PyUnicode_AsUTF8(g);
        if (concrete[i] == NULL || (g != Py_None && general[i] == NULL)) goto done;
    }
    char* errmsg = NULL;
    roots = mlc_parse_schema_table(concrete, general, (size_t)n, &errmsg);
    if (errmsg != NULL) {
        PyErr_Format(PyMorlocInternalError, "morloc internal error (Py pool): the schema table: %s", errmsg);
        free(errmsg);
        goto done;
    }
    objects = PyTuple_New(n);
    if (objects == NULL) goto done;
    for (Py_ssize_t i = 0; i < n; i++) {
        PySchemaObject* obj = PyObject_New(PySchemaObject, &PySchemaType);
        if (obj == NULL) goto done;
        obj->schema = roots[i];
        PyTuple_SET_ITEM(objects, i, (PyObject*)obj);
    }
    if (PyDict_SetItem(schema_tables, key, objects) != 0) goto done;
    roots = NULL;
    result = PySequence_List(objects);
done:
    Py_XDECREF(objects);
    if (roots != NULL) {
        mlc_free_schema_table(roots, (size_t)n);
    }
    Py_DECREF(key);
    free(concrete);
    free(general);
    return result;
}

#define PyTRACE(cond) \
    if(cond){ \
        char* prior_err = get_prior_err(); \
        if(prior_err != NULL){ \
            PyErr_Format(PyExc_TypeError, "Error (%s:%d in %s):\n%s", __FILE__, __LINE__, __func__, prior_err); \
            free(prior_err); \
            goto error; \
        } \
    }

PyObject* numpy_module = NULL;


// This function will be called to import numpy if, and only if, a numpy feature
// is used. This avoids the agonizingly long numpy import time. Idempotent:
// PyImport_ImportModule + import_array() reinitialize the C-API pointer table
// on every call, so guard with numpy_module and short-circuit after first init.
// Returns 0, or -1 with a Python error set.
int import_numpy(void) {
    if (numpy_module != NULL) {
        return 0;
    }
    numpy_module = PyImport_ImportModule("numpy");
    if (numpy_module == NULL) {
        return -1;
    }
    if (_import_array() < 0) {
        Py_CLEAR(numpy_module);
        return -1;
    }
    return 0;
}

// 1 if `obj` is a numpy ndarray the encoder can read, 0 if it is not an
// ndarray, -1 with a Python error set. Never imports numpy: an ndarray
// cannot exist unless numpy is already loaded. A masked array is refused,
// since its mask has no place on the wire.
static int py_is_ndarray(PyObject* obj) {
    if (numpy_module == NULL) {
        PyObject* np = PyDict_GetItemString(PyImport_GetModuleDict(), "numpy");
        if (np == NULL || !PyModule_Check(np)) {
            return 0;
        }
        if (import_numpy() != 0) return -1;
    }
    if (!PyArray_Check(obj)) return 0;
    if (Py_TYPE(obj) == &PyArray_Type) return 1;
    PyObject* ma = PyDict_GetItemString(PyImport_GetModuleDict(), "numpy.ma");
    if (ma == NULL || !PyModule_Check(ma)) return 1;
    PyObject* masked_type = PyObject_GetAttrString(ma, "MaskedArray");
    if (masked_type == NULL) return -1;
    int masked = PyObject_IsInstance(obj, masked_type);
    Py_DECREF(masked_type);
    if (masked < 0) return -1;
    if (masked) {
        PyErr_SetString(PyExc_TypeError,
            "a numpy masked array cannot be written as a list: its mask would be lost");
        return -1;
    }
    return 1;
}

// For a list-typed value, check that `obj` is a list, bytes, bytearray or
// ndarray. Returns 0, or -1 with a Python error set.
static int py_check_list_value(PyObject* obj) {
    if (PyList_Check(obj) || PyBytes_Check(obj) || PyByteArray_Check(obj)) return 0;
    int nd = py_is_ndarray(obj);
    if (nd < 0) return -1;
    if (nd == 0) {
        PyErr_Format(PyExc_TypeError,
            "Expected list, bytes, bytearray, or numpy array for a list, but got %s",
            Py_TYPE(obj)->tp_name);
        return -1;
    }
    return 0;
}



// -- Recursive-record env (named-schema stack) -----------------------------
//
// Schemas built from wire forms like `&4Treem25valuej8childrena^4Tree`
// carry a `name` on the outer (`Tree`) declaration and on every Recur
// back-reference. While walking the schema we maintain a stack of
// (name, schema) entries: push on entering a declaration, pop on exit.
// A Recur node looks up its target by scanning the stack top-down.
//
// The stack is per thread, so walks on different threads stay apart.
typedef struct {
    const char* name;
    const Schema* schema;
} recur_env_entry_t;

static __thread recur_env_entry_t* recur_env_stack = NULL;
static __thread size_t recur_env_depth = 0;
static __thread size_t recur_env_cap = 0;

// Returns 1 when pushed, 0 when the schema is not a declaration, -1 with
// a Python error set when the stack cannot grow.
static int recur_env_push(const Schema* schema) {
    // Only schemas with a non-null name and not Recur-typed are
    // declarations. Recur nodes share the `name` field as a lookup key,
    // not a binding site.
    if (schema == NULL || schema->name == NULL || schema->type == MORLOC_RECUR) {
        return 0;
    }
    // A declaration re-entered through its own back-reference is already
    // the innermost entry; pushing it again would grow the stack by one
    // per level of the value.
    if (recur_env_depth > 0 && recur_env_stack[recur_env_depth - 1].schema == schema) {
        return 0;
    }
    if (recur_env_depth >= recur_env_cap) {
        size_t cap = recur_env_cap ? recur_env_cap * 2 : 64;
        recur_env_entry_t* grown = (recur_env_entry_t*)realloc(recur_env_stack, cap * sizeof(recur_env_entry_t));
        if (grown == NULL) {
            PyErr_NoMemory();
            return -1;
        }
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

// Map morloc schema element type to numpy type number
static int schema_to_npy_type(morloc_serial_type type) {
    switch (type) {
        case MORLOC_BOOL:    return NPY_BOOL;
        case MORLOC_SINT8:   return NPY_INT8;
        case MORLOC_SINT16:  return NPY_INT16;
        case MORLOC_SINT32:  return NPY_INT32;
        case MORLOC_SINT64:  return NPY_INT64;
        case MORLOC_UINT8:   return NPY_UINT8;
        // An enum is a tag byte, so it maps to uint8 like any other.
        case MORLOC_ENUM:    return NPY_UINT8;
        // An alphabet value is its symbol's byte (FMT-14).
        case MORLOC_ALPHABET: return NPY_UINT8;
        case MORLOC_UINT16:  return NPY_UINT16;
        case MORLOC_UINT32:  return NPY_UINT32;
        case MORLOC_UINT64:  return NPY_UINT64;
        case MORLOC_FLOAT32: return NPY_FLOAT32;
        case MORLOC_FLOAT64: return NPY_FLOAT64;
        case MORLOC_NIL:
        case MORLOC_STRING:
        case MORLOC_ARRAY:
        case MORLOC_TUPLE:
        case MORLOC_MAP:
        case MORLOC_OPTIONAL:
        case MORLOC_INT:
        case MORLOC_TABLE:
        case MORLOC_RECUR:
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM:
        case MORLOC_VARIANT:
        default:             return -1;
    }
}

// The dtype of a "numpy.ndarray" whose elements have this schema: a
// fixed-width primitive's own, otherwise dtype=object, which keeps a Vector a
// NumPy array whatever its elements.
static int numpy_type_of(const Schema* element_schema) {
    int t = schema_to_npy_type(element_schema->type);
    return t < 0 ? NPY_OBJECT : t;
}

// The kinds whose wire form is one byte, by what that byte may hold.
typedef enum {
    BYTE_ELEM_NONE, // not a one-byte kind
    BYTE_ELEM_ANY,  // every byte is a value
    BYTE_ELEM_BOOL, // 0 or 1
    BYTE_ELEM_TAG,  // below the schema's constructor count
    BYTE_ELEM_SYM   // a symbol of the schema's alphabet (FMT-14)
} byte_elem_t;

static byte_elem_t byte_elem_kind(morloc_serial_type type) {
    switch (type) {
        case MORLOC_UINT8:
        case MORLOC_SINT8:
            return BYTE_ELEM_ANY;
        case MORLOC_BOOL:
            return BYTE_ELEM_BOOL;
        case MORLOC_ENUM:
            return BYTE_ELEM_TAG;
        case MORLOC_ALPHABET:
            return BYTE_ELEM_SYM;
        case MORLOC_NIL:
        case MORLOC_SINT16:
        case MORLOC_SINT32:
        case MORLOC_SINT64:
        case MORLOC_UINT16:
        case MORLOC_UINT32:
        case MORLOC_UINT64:
        case MORLOC_FLOAT32:
        case MORLOC_FLOAT64:
        case MORLOC_STRING:
        case MORLOC_ARRAY:
        case MORLOC_TUPLE:
        case MORLOC_MAP:
        case MORLOC_OPTIONAL:
        case MORLOC_INT:
        case MORLOC_TABLE:
        case MORLOC_RECUR:
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM:
        case MORLOC_VARIANT:
            return BYTE_ELEM_NONE;
    }
    return BYTE_ELEM_NONE;
}

// How a numpy array becomes the data of a list of `elem`.
//   NPY_ROUTE_BULK: its bytes already are the wire layout; copy them.
//   NPY_ROUTE_CAST: numpy widens it to that layout without loss; cast, copy.
//   NPY_ROUTE_EACH: convert and range-check element by element.
// The size and write passes both route through here, so they agree.
typedef enum { NPY_ROUTE_BULK, NPY_ROUTE_CAST, NPY_ROUTE_EACH } npy_route_t;

// True when every value of numpy kind `from_kind` (itemsize `from_size`)
// is exactly representable in kind `to_kind` of itemsize `to_size`.
static bool npy_widens_exactly(char from_kind, int from_size, char to_kind, int to_size) {
    if (from_size >= to_size) return false;
    if (from_kind == 'f') return to_kind == 'f';
    if (from_kind == 'i') return to_kind == 'i';
    if (from_kind == 'u') return to_kind == 'u' || to_kind == 'i';
    return false;
}

static int numpy_route(PyArrayObject* arr, const Schema* elem, npy_route_t* route) {
    if (PyArray_NDIM(arr) != 1) {
        PyErr_Format(PyExc_TypeError,
            "a numpy array passed as a list must be one-dimensional; got %d dimensions",
            PyArray_NDIM(arr));
        return -1;
    }
    int t = schema_to_npy_type(elem->type);
    if (PyArray_TYPE(arr) == NPY_OBJECT || t < 0) {
        *route = NPY_ROUTE_EACH;
        return 0;
    }
    if (PyArray_EquivTypenums(PyArray_TYPE(arr), t)
        && PyArray_ITEMSIZE(arr) == (npy_intp)elem->width
        && PyArray_ISNOTSWAPPED(arr)
        && PyArray_IS_C_CONTIGUOUS(arr)
        && PyArray_ISALIGNED(arr)) {
        *route = NPY_ROUTE_BULK;
        return 0;
    }
    // The target dtype is the element's own, so its width is the schema
    // width. Bool and enum take only their own dtype: widening a number into
    // them would skip their value checks.
    PyArray_Descr* want = PyArray_DescrFromType(t);
    char want_kind = want->kind;
    Py_DECREF(want);
    byte_elem_t bk = byte_elem_kind(elem->type);
    bool widen = (bk == BYTE_ELEM_NONE || bk == BYTE_ELEM_ANY)
        && npy_widens_exactly(PyArray_DESCR(arr)->kind, (int)PyArray_ITEMSIZE(arr),
                              want_kind, (int)elem->width);
    *route = widen ? NPY_ROUTE_CAST : NPY_ROUTE_EACH;
    return 0;
}

// Reject bytes that are not valid values of a one-byte element type: a
// bool must be 0 or 1, an enum tag must name one of its constructors.
static int check_byte_elements(const Schema* elem, const unsigned char* bytes, size_t n) {
    size_t limit;
    const char* what;
    switch (byte_elem_kind(elem->type)) {
        case BYTE_ELEM_NONE:
        case BYTE_ELEM_ANY:
            return 0;
        case BYTE_ELEM_BOOL:
            limit = 2;
            what = "bool (0 or 1)";
            break;
        case BYTE_ELEM_TAG:
            limit = elem->size;
            what = "constructor tag";
            break;
        case BYTE_ELEM_SYM:
            // WIRE-15
            for (size_t i = 0; i < n; i++) {
                if (!morloc_alphabet_has(elem, bytes[i])) {
                    PyErr_Format(PyExc_ValueError,
                        "element %zu has byte value %u, which is not a symbol of its alphabet",
                        i, (unsigned)bytes[i]);
                    return -1;
                }
            }
            return 0;
        default:
            PyErr_Format(PyExc_RuntimeError, "unknown byte element kind for schema type %d", (int)elem->type);
            return -1;
    }
    for (size_t i = 0; i < n; i++) {
        if (bytes[i] >= limit) {
            PyErr_Format(PyExc_ValueError,
                "element %zu has byte value %u, which is not a valid %s",
                i, (unsigned)bytes[i], what);
            return -1;
        }
    }
    return 0;
}

// Whether bytes / bytearray can stand for a list of `elem`: only when each
// element is one byte, so the byte count is the element count.
static bool bytes_fit_elements(const Schema* elem) {
    return elem->width == 1 && byte_elem_kind(elem->type) != BYTE_ELEM_NONE;
}

// -- Marshalling walks ------------------------------------------------------
//
// A value is marshalled in three passes -- size, write, read -- and each is
// an explicit-stack traversal rather than a recursive one, so a value's depth
// is bounded by memory and not by the C stack. A frame names one node; the
// driver pops a frame, keeps the recursion environment in step with it, and
// calls the pass's step, which does the node's own work and hands its
// compound children back to the walk. A leaf (a scalar, a string, an array of
// scalars) is stepped on the spot.
//
// Frames are only needed when the schema can describe a value of unbounded
// depth, which is when it holds a back-reference. Otherwise the walk runs in
// direct mode: a child is stepped by calling the step from its parent's, and
// the depth is the schema's own height.
//
// A sequence of compound elements is visited once per element: the step
// handles element `idx` and re-pushes its own frame beneath the element's,
// so the frame stack stays proportional to depth rather than to element
// count. A read builds each container before its elements and stores every
// child into its parent's slot as soon as it exists, so the whole partial
// result is reachable from the root and nothing needs a reference of its own.

typedef enum {
    PY_SLOT_ROOT,   // the walk's result
    PY_SLOT_TUPLE,  // PyTuple_SET_ITEM(parent, index, obj)
    PY_SLOT_LIST,   // PyList_SET_ITEM(parent, index, obj)
    PY_SLOT_DICT,   // PyDict_SetItemString(parent, key, obj)
    PY_SLOT_NPY,    // PyArray_SETITEM(parent, index, obj)
    PY_SLOT_OFFSET  // the slot at byte offset `slot` of a dataclass instance
} py_slot_kind_t;

typedef struct {
    const Schema* schema;   // the node's schema, resolved by the driver
    PyObject* obj;          // size/write: the value; read: the parent container
    void* dest;             // write: the node's slot; read: its wire data
    void* aux;              // a sequence's element region, kept across visits
    size_t idx;             // the element to visit, for a sequence
    Py_ssize_t slot;        // read: index into the parent
    const char* key;        // read: dict key into the parent
    unsigned char slot_kind;
    unsigned char inline_slot; // size: the parent already counted this node's width
    unsigned char env_pushed;
    unsigned char pop_env;     // sentinel: pop the recur env and nothing else
} py_frame_t;

typedef struct py_keyset {
    const Schema* schema;
    PyObject** keys;
    PyTypeObject* cls;      // the record's generated class (GEN-11), or NULL for a dict
    int kind;               // 0 dataclass, 1 pydantic
    Py_ssize_t* offsets;    // dataclass: each field's slot offset, by field index
    PyObject* given;        // pydantic: the frozenset of field names a model holds
} py_keyset_t;

typedef struct {
    py_frame_t* frames;
    size_t len;
    size_t cap;
    py_frame_t cur;
    int direct;
    // The last schema asked about by py_flat and its answer: a loop over
    // an array asks about the same element schema once per element.
    const Schema* flat_schema;
    int flat_answer;
    size_t env_base;        // recur env depth at entry, restored on exit
    ssize_t total;          // size pass
    void** cursor;          // write pass
    void* end;              // write pass: the end of the block the size pass measured
    struct py_keyset** keysets; // record key objects made by this walk, each allocated alone
    size_t n_keysets;
    morloc_space_t space;   // read pass: where relptrs lead
    PyObject* result;       // read pass: the root, owned until returned
    PyObject* keep;         // references the walk holds until it ends
    // SLOT-36: in a stream's buffer, offsets are relative to `base` and
    // parts aligned relative to `origin`; NULL for shared-memory relptrs.
    char* base;
    char* origin;
    // SLOT-36: deferred child frames, for the layout in a stream's buffer.
    py_frame_t* later;
    size_t later_len;
    size_t later_cap;
    int in_step;
    int deferring;
    // The registered classes of the `data` schemas the walk has met
    // (GEN-12), each looked up once per walk.
    const Schema* data_schemas[32];
    struct py_data* data_found[32];
    size_t n_data;
} py_walk_t;

// True iff a back-reference occurs anywhere under `schema`.
static int py_schema_has_recur(const Schema* schema) {
    if (schema == NULL) return 0;
    if (schema->type == MORLOC_RECUR) return 1;
    // An enum's size counts constructors and it has no parameters.
    if (schema->parameters == NULL) return 0;
    for (size_t i = 0; i < schema->size; i++) {
        if (py_schema_has_recur(schema->parameters[i])) return 1;
    }
    return 0;
}

// A child of a schema that cannot describe unbounded depth is stepped by
// call; only a schema holding a back-reference needs a frame.
static int py_flat(py_walk_t* w, const Schema* schema) {
    if (w->direct) return 1;
    if (schema != w->flat_schema) {
        w->flat_schema = schema;
        w->flat_answer = !py_schema_has_recur(schema);
    }
    return w->flat_answer;
}

static void py_walk_init(py_walk_t* w, const Schema* root) {
    memset(w, 0, sizeof(*w));
    w->direct = !py_schema_has_recur(root);
    w->flat_schema = NULL;
    w->flat_answer = 0;
    w->env_base = recur_env_depth;
}

static void py_keyset_free(py_keyset_t* ks);

static void py_walk_free(py_walk_t* w) {
    free(w->frames);
    w->frames = NULL;
    free(w->later);
    w->later = NULL;
    w->later_len = 0;
    w->later_cap = 0;
    Py_CLEAR(w->keep);
    for (size_t i = 0; i < w->n_keysets; i++) {
        py_keyset_free(w->keysets[i]);
    }
    free(w->keysets);
    w->keysets = NULL;
    w->n_keysets = 0;
    recur_env_depth = w->env_base;
}

// Generated record classes (GEN-11), by schema hint: the hint of a record
// of a class kind is the class's qualified name. Each entry is a tuple
// (class, kind, slot offsets), kind 0 a frozen slotted dataclass whose
// offsets map each field name to its slot, kind 1 a pydantic v2 model.
static PyObject* py_class_registry = NULL;

// The classes of each `data` type (GEN-12), by schema hint, the type's
// qualified class name: an enumeration's members, or per constructor its
// class and, for one with fields, each field's slot offset.
typedef struct py_data {
    int kind;               // 0 an enum.Enum, 1 a class per constructor, 2 an alphabet's enum.Enum
    size_t n;
    uint8_t symbols[256];   // an alphabet's members' bytes, in tag order
    int16_t by_symbol[256]; // an alphabet's member position by byte, -1 for a non-symbol
    PyObject** items;       // members, or classes (fields) and instances (none)
    PyTypeObject** types;   // each constructor's class
    size_t* nfields;
    Py_ssize_t** offsets;   // each field's slot offset, per constructor with fields
} py_data_t;

static PyObject* py_data_registry = NULL;

// The registered classes of a `data` schema, or NULL with a Python error
// set: every hint of a `data` type names a class the pool registered.
static py_data_t* py_data_of(py_walk_t* w, const Schema* schema) {
    for (size_t i = 0; i < w->n_data; i++) {
        if (w->data_schemas[i] == schema) return w->data_found[i];
    }
    PyObject* cap = (schema->hint != NULL && py_data_registry != NULL)
        ? PyDict_GetItemString(py_data_registry, schema->hint) : NULL;
    if (cap == NULL) {
        PyErr_Format(PyMorlocInternalError, "the `data` type %s has no registered class",
                     schema->hint ? schema->hint : "(unnamed)");
        return NULL;
    }
    py_data_t* d = (py_data_t*)PyCapsule_GetPointer(cap, NULL);
    if (d == NULL) return NULL;
    if (schema->type == MORLOC_ALPHABET) {
        bool same = d->kind == 2;
        size_t count = 0;
        for (size_t b = 0; same && b < 256; b++) {
            bool sym = morloc_alphabet_has(schema, (uint8_t)b);
            count += sym;
            same = sym == (d->by_symbol[b] >= 0);
        }
        if (!same || count != d->n) {
            PyErr_Format(PyMorlocInternalError, "the alphabet %s has registered members other than its schema's symbols",
                         schema->hint);
            return NULL;
        }
    } else if (d->kind == 2) {
        PyErr_Format(PyMorlocInternalError, "the `data` type %s is registered as an alphabet, but its schema is not one",
                     schema->hint);
        return NULL;
    } else if (d->n != schema->size) {
        PyErr_Format(PyMorlocInternalError, "the `data` type %s has %zu registered constructors, its schema %zu",
                     schema->hint, d->n, schema->size);
        return NULL;
    }
    if (w->n_data < 32) {
        w->data_schemas[w->n_data] = schema;
        w->data_found[w->n_data] = d;
        w->n_data++;
    }
    return d;
}

// The tag of a `data` value: the position of its member, or of its
// constructor's class, or -1 with a Python error set for any other value.
static ssize_t py_data_tag(py_data_t* d, const Schema* schema, PyObject* obj) {
    if (d->n > 16) {
        // Many constructors: read the tag the member or class carries.
        PyObject* t = d->kind != 1 ? PyObject_GetAttrString(obj, "_value_")
                                   : PyObject_GetAttrString((PyObject*)Py_TYPE(obj), "_mlc_tag");
        if (t != NULL) {
            long tag = PyLong_Check(t) ? PyLong_AsLong(t) : -1;
            Py_DECREF(t);
            if (d->kind == 2) tag = (tag >= 0 && tag < 256) ? d->by_symbol[tag] : -1;
            if (tag >= 0 && (size_t)tag < d->n
                && (d->kind != 1 ? obj == d->items[tag] : Py_TYPE(obj) == d->types[tag])) {
                return (ssize_t)tag;
            }
        }
        PyErr_Clear();
    } else {
        for (size_t i = 0; i < d->n; i++) {
            if (d->kind != 1 ? obj == d->items[i] : Py_TYPE(obj) == d->types[i]) return (ssize_t)i;
        }
    }
    PyErr_Format(PyExc_TypeError, "Expected a value of the `data` type %s, but got %s",
                 schema->hint ? schema->hint : "(unnamed)", Py_TYPE(obj)->tp_name);
    return -1;
}

// A field of a `data` value's constructor, borrowed.
static PyObject* py_data_field(py_data_t* d, size_t tag, PyObject* obj, size_t j) {
    PyObject* value = *(PyObject**)((char*)obj + d->offsets[tag][j]);
    if (value == NULL) {
        PyErr_Format(PyExc_AttributeError, "field f%zu of a `data` value is unset", j);
    }
    return value;
}

static void py_data_free(py_data_t* d) {
    if (d == NULL) return;
    for (size_t i = 0; i < d->n; i++) {
        if (d->items != NULL) Py_XDECREF(d->items[i]);
        if (d->offsets != NULL) free(d->offsets[i]);
    }
    free(d->items);
    free(d->types);
    free(d->nfields);
    free(d->offsets);
    free(d);
}

static void py_data_capsule_free(PyObject* cap) {
    py_data_free((py_data_t*)PyCapsule_GetPointer(cap, NULL));
}

static PyObject* pybinding__register_data(PyObject* self, PyObject* args) {
    (void)self;
    const char* hint;
    int kind;
    PyObject* items;
    if (!PyArg_ParseTuple(args, "siO!", &hint, &kind, &PyTuple_Type, &items)) return NULL;
    if (kind != 0 && kind != 1 && kind != 2) {
        PyErr_Format(PyExc_ValueError, "register_data: unknown kind %d", kind);
        return NULL;
    }
    size_t n = (size_t)PyTuple_GET_SIZE(items);
    py_data_t* d = (py_data_t*)calloc(1, sizeof(py_data_t));
    if (d == NULL) return PyErr_NoMemory();
    d->kind = kind;
    d->n = n;
    for (size_t b = 0; b < 256; b++) d->by_symbol[b] = -1;
    if (kind == 2 && n > 256) {
        PyErr_Format(PyExc_ValueError, "register_data: the alphabet %s has %zu members", hint, n);
        free(d);
        return NULL;
    }
    d->items = (PyObject**)calloc(n ? n : 1, sizeof(PyObject*));
    d->types = (PyTypeObject**)calloc(n ? n : 1, sizeof(PyTypeObject*));
    d->nfields = (size_t*)calloc(n ? n : 1, sizeof(size_t));
    d->offsets = (Py_ssize_t**)calloc(n ? n : 1, sizeof(Py_ssize_t*));
    if (!d->items || !d->types || !d->nfields || !d->offsets) {
        py_data_free(d);
        return PyErr_NoMemory();
    }
    for (size_t i = 0; i < n; i++) {
        PyObject* item = PyTuple_GET_ITEM(items, (Py_ssize_t)i);
        Py_INCREF(item);
        d->items[i] = item;
        if (kind == 1 && PyType_Check(item)) {
            PyTypeObject* cls = (PyTypeObject*)item;
            d->types[i] = cls;
            size_t k = 0;
            while (1) {
                char name[32];
                snprintf(name, sizeof name, "f%zu", k);
                PyObject* descr = PyDict_GetItemString(cls->tp_dict, name);
                if (descr == NULL) break;
                if (!Py_IS_TYPE(descr, &PyMemberDescr_Type)) {
                    PyErr_Format(PyExc_TypeError, "register_data: field %s of %s is not a slot", name, hint);
                    py_data_free(d);
                    return NULL;
                }
                k++;
            }
            d->nfields[i] = k;
            d->offsets[i] = (Py_ssize_t*)calloc(k ? k : 1, sizeof(Py_ssize_t));
            if (d->offsets[i] == NULL) {
                py_data_free(d);
                return PyErr_NoMemory();
            }
            for (size_t j = 0; j < k; j++) {
                char name[32];
                snprintf(name, sizeof name, "f%zu", j);
                PyObject* descr = PyDict_GetItemString(cls->tp_dict, name);
                d->offsets[i][j] = ((PyMemberDescrObject*)descr)->d_member->offset;
            }
        } else {
            d->types[i] = Py_TYPE(item);
        }
        if (kind == 2) {
            PyObject* v = PyObject_GetAttrString(item, "_value_");
            long b = (v != NULL && PyLong_Check(v)) ? PyLong_AsLong(v) : -1;
            Py_XDECREF(v);
            if (b < 0 || b > 255 || d->by_symbol[b] != -1) {
                PyErr_Clear();
                PyErr_Format(PyExc_ValueError, "register_data: member %zu of the alphabet %s is not a distinct byte", i, hint);
                py_data_free(d);
                return NULL;
            }
            d->symbols[i] = (uint8_t)b;
            d->by_symbol[b] = (int16_t)i;
        }
    }
    if (py_data_registry == NULL) {
        py_data_registry = PyDict_New();
        if (py_data_registry == NULL) {
            py_data_free(d);
            return NULL;
        }
    }
    // The capsule owns the description, so registering a hint again frees
    // the one it replaces.
    PyObject* cap = PyCapsule_New(d, NULL, py_data_capsule_free);
    if (cap == NULL) {
        py_data_free(d);
        return NULL;
    }
    int r = PyDict_SetItemString(py_data_registry, hint, cap);
    Py_DECREF(cap);
    if (r != 0) return NULL;
    Py_RETURN_NONE;
}

// A record schema's key objects and its generated class, if any, resolved
// once per walk rather than once per record. NULL with a Python error set.
static void py_keyset_free(py_keyset_t* ks) {
    if (ks == NULL) return;
    if (ks->keys != NULL) {
        for (size_t k = 0; k < ks->schema->size; k++) Py_XDECREF(ks->keys[k]);
    }
    free(ks->keys);
    free(ks->offsets);
    Py_XDECREF(ks->given);
    free(ks);
}

static py_keyset_t* py_record_set(py_walk_t* w, const Schema* schema) {
    for (size_t i = 0; i < w->n_keysets; i++) {
        if (w->keysets[i]->schema == schema) return w->keysets[i];
    }
    py_keyset_t* ks = (py_keyset_t*)calloc(1, sizeof(py_keyset_t));
    if (ks == NULL) { PyErr_NoMemory(); return NULL; }
    ks->schema = schema;
    ks->keys = (PyObject**)calloc(schema->size ? schema->size : 1, sizeof(PyObject*));
    if (ks->keys == NULL) { PyErr_NoMemory(); goto fail; }
    for (size_t k = 0; k < schema->size; k++) {
        ks->keys[k] = PyUnicode_InternFromString(schema->keys[k]);
        if (ks->keys[k] == NULL) goto fail;
    }
    PyObject* entry = (schema->hint != NULL && py_class_registry != NULL)
        ? PyDict_GetItemString(py_class_registry, schema->hint) : NULL;
    // A hint in the generated namespace (lang.yaml's class prefix) names a
    // class the pool registered (GEN-11); any other record is a dict.
    if (entry == NULL && schema->hint != NULL && strncmp(schema->hint, "mlc_types.", 10) == 0) {
        PyErr_Format(PyMorlocInternalError, "the record class %s is not registered", schema->hint);
        goto fail;
    }
    if (entry != NULL) {
        ks->cls = (PyTypeObject*)PyTuple_GET_ITEM(entry, 0);
        ks->kind = (int)PyLong_AsLong(PyTuple_GET_ITEM(entry, 1));
        if (ks->kind == 0) {
            PyObject* offsets = PyTuple_GET_ITEM(entry, 2);
            ks->offsets = (Py_ssize_t*)calloc(schema->size ? schema->size : 1, sizeof(Py_ssize_t));
            if (ks->offsets == NULL) { PyErr_NoMemory(); goto fail; }
            for (size_t k = 0; k < schema->size; k++) {
                PyObject* off = PyDict_GetItemWithError(offsets, ks->keys[k]);
                if (off == NULL) {
                    if (!PyErr_Occurred()) {
                        PyErr_Format(PyExc_TypeError, "the class %s has no field '%s'", schema->hint, schema->keys[k]);
                    }
                    goto fail;
                }
                ks->offsets[k] = PyLong_AsSsize_t(off);
            }
        } else {
            PyObject* names = PyTuple_New((Py_ssize_t)schema->size);
            if (names == NULL) goto fail;
            for (size_t k = 0; k < schema->size; k++) {
                Py_INCREF(ks->keys[k]);
                PyTuple_SET_ITEM(names, (Py_ssize_t)k, ks->keys[k]);
            }
            ks->given = PyFrozenSet_New(names);
            Py_DECREF(names);
            if (ks->given == NULL) goto fail;
        }
    }
    {
        py_keyset_t** grown = (py_keyset_t**)realloc(w->keysets, (w->n_keysets + 1) * sizeof(py_keyset_t*));
        if (grown == NULL) { PyErr_NoMemory(); goto fail; }
        w->keysets = grown;
        w->keysets[w->n_keysets++] = ks;
    }
    return ks;
fail:
    py_keyset_free(ks);
    return NULL;
}

static PyObject* pybinding__register_class(PyObject* self, PyObject* args) {
    (void)self;
    const char* hint;
    PyObject* cls;
    int kind;
    if (!PyArg_ParseTuple(args, "sOi", &hint, &cls, &kind)) return NULL;
    if (!PyType_Check(cls)) {
        PyErr_Format(PyExc_TypeError, "register_class: %s is not a class", hint);
        return NULL;
    }
    PyObject* offsets = PyDict_New();
    if (offsets == NULL) return NULL;
    if (kind == 0) {
        PyObject* fields = PyObject_GetAttrString(cls, "__dataclass_fields__");
        if (fields == NULL || !PyDict_Check(fields)) {
            Py_XDECREF(fields);
            Py_DECREF(offsets);
            PyErr_Format(PyExc_TypeError, "register_class: %s is not a dataclass", hint);
            return NULL;
        }
        Py_ssize_t pos = 0;
        PyObject* name;
        PyObject* field;
        while (PyDict_Next(fields, &pos, &name, &field)) {
            PyObject* descr = PyDict_GetItemWithError(((PyTypeObject*)cls)->tp_dict, name);
            if (descr == NULL || !Py_IS_TYPE(descr, &PyMemberDescr_Type)) {
                Py_DECREF(fields);
                Py_DECREF(offsets);
                if (!PyErr_Occurred()) {
                    PyErr_Format(PyExc_TypeError, "register_class: field %S of %s is not a slot", name, hint);
                }
                return NULL;
            }
            PyObject* off = PyLong_FromSsize_t(((PyMemberDescrObject*)descr)->d_member->offset);
            if (off == NULL || PyDict_SetItem(offsets, name, off) != 0) {
                Py_XDECREF(off);
                Py_DECREF(fields);
                Py_DECREF(offsets);
                return NULL;
            }
            Py_DECREF(off);
        }
        Py_DECREF(fields);
    } else if (kind == 1) {
        PyObject* pydantic = PyImport_ImportModule("pydantic");
        if (pydantic == NULL) { Py_DECREF(offsets); return NULL; }
        PyObject* version = PyObject_GetAttrString(pydantic, "VERSION");
        Py_DECREF(pydantic);
        if (version == NULL) { Py_DECREF(offsets); return NULL; }
        const char* v = PyUnicode_AsUTF8(version);
        int major = v ? atoi(v) : 0;
        Py_DECREF(version);
        if (major < 2) {
            Py_DECREF(offsets);
            PyErr_Format(PyExc_RuntimeError, "register_class: %s needs pydantic 2 or later", hint);
            return NULL;
        }
    } else {
        Py_DECREF(offsets);
        PyErr_Format(PyExc_ValueError, "register_class: unknown class kind %d", kind);
        return NULL;
    }
    if (py_class_registry == NULL) {
        py_class_registry = PyDict_New();
        if (py_class_registry == NULL) { Py_DECREF(offsets); return NULL; }
    }
    PyObject* entry = Py_BuildValue("(OiN)", cls, kind, offsets);
    if (entry == NULL) return NULL;
    int r = PyDict_SetItemString(py_class_registry, hint, entry);
    Py_DECREF(entry);
    if (r != 0) return NULL;
    Py_RETURN_NONE;
}

// Raise what is wrong with the names a dict gives a record (WIRE-17).
static void py_names_error(py_keyset_t* ks, PyObject* obj) {
    size_t n = (size_t)PyDict_Size(obj);
    const char** names = (const char**)calloc(n ? n : 1, sizeof(char*));
    if (names == NULL) { PyErr_NoMemory(); return; }
    PyObject* key;
    PyObject* value;
    Py_ssize_t pos = 0;
    size_t i = 0;
    while (i < n && PyDict_Next(obj, &pos, &key, &value)) {
        names[i] = PyUnicode_Check(key) ? PyUnicode_AsUTF8(key) : NULL;
        if (names[i] == NULL) {
            free(names);
            if (!PyErr_Occurred()) {
                PyErr_Format(PyExc_TypeError, "a record's keys are strings, not %s", Py_TYPE(key)->tp_name);
            }
            return;
        }
        i++;
    }
    char* problem = mlc_record_names_problem(ks->schema, names, i);
    free(names);
    PyErr_SetString(PyExc_TypeError, problem ? problem : "the record changed while it was being written");
    free(problem);
}

// A record field's value, borrowed, from a dict or an instance of the
// record's generated class (GEN-11), or NULL with a Python error set when
// the field is missing. A dict may leave out an optional field (WIRE-17);
// `found` counts the fields it gives.
static PyObject* py_set_field(py_keyset_t* ks, PyObject* obj, size_t i, Py_ssize_t* found) {
    PyObject* value = NULL;
    if (ks->cls == NULL) {
        value = PyDict_GetItemWithError(obj, ks->keys[i]);
        if (value != NULL) {
            ++*found;
        } else if (!PyErr_Occurred()) {
            if (ks->schema->parameters[i]->type == MORLOC_OPTIONAL) return Py_None;
            py_names_error(ks, obj);
        }
        return value;
    } else if (ks->kind == 0) {
        value = *(PyObject**)((char*)obj + ks->offsets[i]);
    } else {
        PyObject** dictptr = _PyObject_GetDictPtr(obj);
        if (dictptr != NULL && *dictptr != NULL) {
            value = PyDict_GetItemWithError(*dictptr, ks->keys[i]);
        }
    }
    if (value == NULL && !PyErr_Occurred()) {
        PyErr_Format(PyExc_KeyError, "record field '%s' is missing", ks->schema->keys[i]);
    }
    return value;
}

// The record value a schema node expects: an instance of exactly its
// generated class, or a dict. Returns 0, or -1 with a Python error set.
static int py_check_record(py_keyset_t* ks, const Schema* schema, PyObject* obj) {
    if (ks->cls != NULL) {
        if (Py_TYPE(obj) != ks->cls) {
            PyErr_Format(PyExc_TypeError, "Expected an instance of %s for a record, but got %s",
                         schema->hint, Py_TYPE(obj)->tp_name);
            return -1;
        }
        return 0;
    }
    if (!PyDict_Check(obj)) {
        PyErr_Format(PyExc_TypeError, "Expected dict for MORLOC_MAP, but got %s", Py_TYPE(obj)->tp_name);
        return -1;
    }
    return 0;
}

// An element the walk was about to visit is gone: Python code run during
// the walk (a dict key's __eq__) changed the value. Returns -1.
static int py_vanished(void) {
    if (!PyErr_Occurred()) {
        PyErr_SetString(PyExc_RuntimeError, "the value changed while it was being written");
    }
    return -1;
}

// Align the cursor to `align`, take `n` bytes there and return their
// start; NULL with a Python error set, writing nothing, when they no longer
// fit the space the size pass measured (the value changed between passes).
static char* py_take(py_walk_t* w, size_t align, size_t n) {
    uintptr_t c = (uintptr_t)*w->cursor;
    char* at = w->origin != NULL
        ? w->origin + ALIGN_UP(c - (uintptr_t)w->origin, align)
        : (char*)ALIGN_UP(c, align);
    if (at > (char*)w->end || n > (size_t)((char*)w->end - at)) {
        PyErr_SetString(PyExc_RuntimeError,
            "the value changed while it was being written: it no longer fits the space measured for it");
        return NULL;
    }
    *w->cursor = at + n;
    return at;
}

// The relative pointer to `p`: an offset from the walk's base in a
// stream's buffer, else a shared-memory relptr. -1 with a Python error set.
static int py_rel(py_walk_t* w, void* p, relptr_t* out) {
    if (w->base != NULL) {
        *out = (relptr_t)((char*)p - w->base);
        return 0;
    }
    char* err = NULL;
    *out = abs2rel(p, &err);
    if (err != NULL) {
        PyErr_SetString(PyExc_RuntimeError, err);
        free(err);
        return -1;
    }
    return 0;
}

// The data pointer of an empty array or string.
static relptr_t py_empty_rel(py_walk_t* w) {
    return w->base != NULL ? 0 : RELNULL;
}

// Hold a child's frame until the current step returns.
static int py_defer(py_walk_t* w, const py_frame_t* f) {
    if (w->later_len >= w->later_cap) {
        size_t cap = w->later_cap ? w->later_cap * 2 : 16;
        py_frame_t* grown = (py_frame_t*)realloc(w->later, cap * sizeof(py_frame_t));
        if (grown == NULL) {
            PyErr_NoMemory();
            return -1;
        }
        w->later = grown;
        w->later_cap = cap;
    }
    w->later[w->later_len++] = *f;
    return 0;
}

static int py_push(py_walk_t* w, const py_frame_t* f) {
    if (w->len >= w->cap) {
        size_t cap = w->cap ? w->cap * 2 : 64;
        py_frame_t* grown = (py_frame_t*)realloc(w->frames, cap * sizeof(py_frame_t));
        if (grown == NULL) {
            PyErr_NoMemory();
            return -1;
        }
        w->frames = grown;
        w->cap = cap;
    }
    w->frames[w->len++] = *f;
    return 0;
}

// Visit the current node again for element `idx`, carrying `aux`.
static int py_resume(py_walk_t* w, size_t idx, void* aux) {
    py_frame_t f = w->cur;
    f.idx = idx;
    f.aux = aux;
    f.inline_slot = 0;
    f.env_pushed = 1;
    return py_push(w, &f);
}

// Keep a reference alive for the rest of the walk (a numpy object-array
// element handed out as a new reference). Steals `obj`.
static int py_keep(py_walk_t* w, PyObject* obj) {
    if (w->keep == NULL) {
        w->keep = PyList_New(0);
        if (w->keep == NULL) { Py_DECREF(obj); return -1; }
    }
    int r = PyList_Append(w->keep, obj);
    Py_DECREF(obj);
    return r;
}

// Resolve a back-reference to the declaration on the env stack.
static const Schema* py_resolve(const Schema* schema) {
    if (schema->type != MORLOC_RECUR) return schema;
    const Schema* target = recur_env_lookup(schema->name);
    if (target == NULL) {
        PyErr_Format(PyMorlocInternalError,
            "morloc internal error (Py pool, %s:%d in %s):\nRecur back-reference to undeclared schema name '%s'\n",
            __FILE__, __LINE__, __func__, schema->name ? schema->name : "?");
    }
    return target;
}

// Pop the next frame into w->cur, keeping the recur env in step: a named
// declaration is pushed on its first visit and popped by a sentinel frame
// beneath its children. Returns 1 with a frame to step, 0 when the walk is
// done, -1 on error.
static int py_next(py_walk_t* w) {
    while (w->len > 0) {
        py_frame_t f = w->frames[--w->len];
        if (f.pop_env) {
            recur_env_pop(1);
            continue;
        }
        const Schema* s = py_resolve(f.schema);
        if (s == NULL) return -1;
        f.schema = s;
        if (!f.env_pushed) {
            int pushed = recur_env_push(s);
            if (pushed < 0) return -1;
            if (pushed) {
                py_frame_t sentinel;
                memset(&sentinel, 0, sizeof(sentinel));
                sentinel.pop_env = 1;
                if (py_push(w, &sentinel) != 0) return -1;
                f.env_pushed = 1;
            }
        }
        w->cur = f;
        return 1;
    }
    return 0;
}

// -- size pass --------------------------------------------------------------

// Extract N IFile handles from a Python list of bit64 ints into `out`.
// Sets PyErr and returns -1 if any element isn't a Python int. Used by
// the [IFile a] sizing and write fast paths; both batched mlc_handles_*
// calls take `const int64_t*`, so any Python sequence whose elements
// are Python ints can feed them after one round of extraction.
static int extract_ifile_handles_pylist(PyObject* list, int64_t* out, Py_ssize_t n) {
    for (Py_ssize_t i = 0; i < n; i++) {
        PyObject* item = PyList_GetItem(list, i);
        long long h = PyLong_AsLongLong(item);
        if (h == -1 && PyErr_Occurred()) {
            return -1;
        }
        out[i] = (int64_t)h;
    }
    return 0;
}

static int py_size_step(py_walk_t* w, const Schema* schema, PyObject* obj, size_t idx);

// The 64-bit limbs of an Int's two's-complement form, as the runtime
// counts them: one for any value an int64 holds. -1 with a Python error set.
static ssize_t py_int_limbs(PyObject* obj) {
    int overflow = 0;
    PyLong_AsLongLongAndOverflow(obj, &overflow);
    if (PyErr_Occurred()) return -1;
    if (overflow == 0) return 1;
    // bit_length(x) + 1 for x >= 0, bit_length(~x) + 1 for x < 0
    // int's own invert: a subclass's __invert__ must not run here.
    PyObject* mag = overflow < 0 ? PyLong_Type.tp_as_number->nb_invert(obj) : (Py_INCREF(obj), obj);
    if (mag == NULL) return -1;
    size_t nbits = _PyLong_NumBits(mag);
    Py_DECREF(mag);
    if (nbits == (size_t)-1 && PyErr_Occurred()) return -1;
    return (ssize_t)((nbits + 1 + 63) / 64);
}

// Account for a child. `inline_slot` says the child's fixed width lies
// inside the parent's (tuple and record fields), so only its tail is added.
static int py_size_child(py_walk_t* w, const Schema* schema, PyObject* obj, int inline_slot) {
    if (obj == NULL) return py_vanished();
    const Schema* s = py_resolve(schema);
    if (s == NULL) return -1;
    if (py_flat(w, s)) {
        if (inline_slot) w->total -= (ssize_t)s->width;
        Py_INCREF(obj);
        int r = py_size_step(w, s, obj, 0);
        Py_DECREF(obj);
        return r;
    }
    Py_INCREF(obj);
    if (py_keep(w, obj) != 0) return -1;
    py_frame_t f;
    memset(&f, 0, sizeof(f));
    f.schema = s;
    f.obj = obj;
    f.inline_slot = (unsigned char)inline_slot;
    return py_push(w, &f);
}

static int py_size_step(py_walk_t* w, const Schema* schema, PyObject* obj, size_t idx) {
    switch (schema->type) {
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
            return 0;
        case MORLOC_INT: {
            // Inline BigInt: 16 bytes for common case, more for overflow
            if (!PyLong_Check(obj)) {
                PyRAISE("Expected int for MORLOC_INT, but got %s", Py_TYPE(obj)->tp_name);
            }
            ssize_t limbs = py_int_limbs(obj);
            if (limbs < 0) return -1;
            size_t nlimbs = (size_t)limbs;
            if (nlimbs <= 1) {
                w->total += 16;  // inline
            } else {
                w->total += (ssize_t)(16 + _Alignof(uint64_t) - 1 + nlimbs * sizeof(uint64_t));
            }
            return 0;
        }
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM: {
            // F/O/I share the tagged stream-handle field wire form; look
            // up the exact suballoc cost via the registry (returns 8 +
            // path_len for TAG_PATH, 0 for empty).
            if (!PyLong_Check(obj)) {
                PyRAISE("Expected int for stream-handle, but got %s",
                        Py_TYPE(obj)->tp_name);
            }
            long long handle_ll = PyLong_AsLongLong(obj);
            if (handle_ll == -1 && PyErr_Occurred()) return -1;
            char* err = NULL;
            int64_t n = mlc_handle_path_len((int64_t)handle_ll, &err);
            if (n < 0) {
                PyErr_SetString(PyExc_RuntimeError,
                                err ? err : "mlc_handle_path_len failed");
                free(err);
                return -1;
            }
            w->total += (ssize_t)(sizeof(Array) + (size_t)n);
            return 0;
        }
        case MORLOC_STRING:
        case MORLOC_ARRAY: {
            if (schema->type == MORLOC_STRING && !(PyUnicode_Check(obj) || PyBytes_Check(obj) || PyByteArray_Check(obj) )) {
                PyRAISE("Expected str or bytes for MORLOC_STRING, but got %s", Py_TYPE(obj)->tp_name);
            }
            if (schema->type == MORLOC_ARRAY && idx == 0 && py_check_list_value(obj) != 0) return -1;

            const Schema* element_schema = py_resolve(schema->parameters[0]);
            if (element_schema == NULL) return -1;
            int per_element = !py_flat(w, element_schema);

            if (idx == 0) {
                // The header and worst-case cursor alignment padding for the
                // element data. String stays at natural element alignment (1
                // byte for chars); Array bumps to 64 for primitive numeric
                // elements (SIMD/BLAS).
                size_t buf_align = (schema->type == MORLOC_STRING)
                    ? schema->parameters[0]->alignment
                    : element_schema->data_alignment;
                // An empty array has no data region.
                int nd0 = py_is_ndarray(obj);
                if (nd0 < 0) return -1;
                Py_ssize_t n0 = nd0 ? (Py_ssize_t)PyArray_SIZE((PyArrayObject*)obj) : PyObject_Length(obj);
                if (n0 < 0) return -1;
                w->total += (ssize_t)(sizeof(Array) + (n0 > 0 ? buf_align - 1 : 0));

                if (PyList_Check(obj)) {
                    Py_ssize_t list_size = PyList_Size(obj);
                    size_t element_width = element_schema->width;
                    switch(element_schema->type){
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
                            w->total += (ssize_t)(list_size * element_width);
                            return 0;
                        case MORLOC_IFILE:
                        case MORLOC_OSTREAM:
                        case MORLOC_ISTREAM: {
                            // Batched suballoc-size lookup for arrays of
                            // stream handles: one registry lock for N
                            // handles instead of N.
                            int64_t* handles = (int64_t*)malloc(list_size * sizeof(int64_t));
                            if (!handles) {
                                PyINTERNAL_ABORT("get_shm_size: out of memory sizing stream-handle array");
                            }
                            if (extract_ifile_handles_pylist(obj, handles, list_size) != 0) {
                                free(handles);
                                return -1;
                            }
                            char* err = NULL;
                            int64_t paths_total = mlc_handles_path_lens(
                                handles, (size_t)list_size, NULL, &err);
                            free(handles);
                            if (paths_total < 0) {
                                PyErr_SetString(PyExc_RuntimeError,
                                    err ? err : "mlc_handles_path_lens failed");
                                free(err);
                                return -1;
                            }
                            w->total += (ssize_t)(list_size * element_width) + (ssize_t)paths_total;
                            return 0;
                        }
                        case MORLOC_STRING:
                        case MORLOC_ARRAY:
                        case MORLOC_TUPLE:
                        case MORLOC_MAP:
                        case MORLOC_OPTIONAL:
                        case MORLOC_INT:
                        case MORLOC_TABLE:
                        case MORLOC_RECUR:
                        case MORLOC_VARIANT:
                        default:
                            if (!per_element) {
                                for (Py_ssize_t i = 0; i < list_size; i++) {
                                    if (py_size_child(w, element_schema, PyList_GetItem(obj, i), 0) != 0) return -1;
                                }
                                return 0;
                            }
                            break;  // one compound element per visit, below
                    }
                } else if (schema->type == MORLOC_ARRAY && !PyBytes_Check(obj) && !PyByteArray_Check(obj)) {
                    PyArrayObject *arr = (PyArrayObject *)obj;
                    // A bulk or widening route copies `width` bytes per
                    // element; any other array is sized element by element.
                    npy_route_t route;
                    if (numpy_route(arr, element_schema, &route) != 0) return -1;
                    size_t total_elements = (size_t)PyArray_SIZE(arr);
                    if (route == NPY_ROUTE_EACH) {
                        if (!per_element) {
                            for (size_t i = 0; i < total_elements; i++) {
                                PyObject* item = PyArray_GETITEM(arr, PyArray_GETPTR1(arr, i));
                                if (!item) {
                                    PyRAISE("Failed to read element from numpy array");
                                }
                                int r = py_size_child(w, element_schema, item, 0);
                                Py_DECREF(item);
                                if (r != 0) return -1;
                            }
                            return 0;
                        }
                        // one compound element per visit, below
                    } else {
                        w->total += (ssize_t)(total_elements * element_schema->width);
                        return 0;
                    }
                } else if (PyBytes_Check(obj) || PyByteArray_Check(obj)) {
                    if (schema->type == MORLOC_ARRAY && !bytes_fit_elements(element_schema)) {
                        PyRAISE("bytes can stand for a list only of one-byte elements "
                                "(U8, I8, Bool, an enum or an alphabet)");
                    }
                    w->total += (ssize_t)(PyBytes_Check(obj) ? PyBytes_GET_SIZE(obj)
                                                             : PyByteArray_GET_SIZE(obj));
                    return 0;
                } else if (PyUnicode_Check(obj)) {
                    Py_ssize_t len = 0;
                    if (PyUnicode_AsUTF8AndSize(obj, &len) == NULL) {
                        if (!PyErr_ExceptionMatches(PyExc_UnicodeEncodeError)) {
                            return -1;
                        }
                        // FMT-10: the failure names the producing language.
                        PyObject *et, *ev, *tb;
                        PyErr_Fetch(&et, &ev, &tb);
                        PyObject* why = ev ? PyObject_Str(ev) : NULL;
                        PyErr_Format(PyExc_RuntimeError, "Python produced a Str that is not valid UTF-8: %S",
                                     why ? why : Py_None);
                        Py_XDECREF(why);
                        Py_XDECREF(et);
                        Py_XDECREF(ev);
                        Py_XDECREF(tb);
                        return -1;
                    }
                    w->total += (ssize_t)len;
                    return 0;
                } else {
                    PyRAISE("Unsupported data type");
                }
            }

            // A sequence of compound elements, one per visit.
            {
                int is_list = PyList_Check(obj);
                size_t n = is_list ? (size_t)PyList_Size(obj) : (size_t)PyArray_SIZE((PyArrayObject*)obj);
                if (idx >= n) return 0;
                PyObject* item;
                if (is_list) {
                    item = PyList_GetItem(obj, idx);
                } else {
                    item = PyArray_GETITEM((PyArrayObject*)obj, PyArray_GETPTR1((PyArrayObject*)obj, idx));
                    if (!item) {
                        PyRAISE("Failed to read element from numpy array");
                    }
                    if (py_keep(w, item) != 0) return -1;
                }
                if (idx + 1 < n && py_resume(w, idx + 1, NULL) != 0) return -1;
                return py_size_child(w, element_schema, item, 0);
            }
        }

        case MORLOC_TUPLE: {
            if (!PyTuple_Check(obj) && !PyList_Check(obj)) {
                PyRAISE("Expected tuple or list for MORLOC_TUPLE, but got %s", Py_TYPE(obj)->tp_name);
            }
            Py_ssize_t size = PyTuple_Check(obj) ? PyTuple_Size(obj) : PyList_Size(obj);
            if ((size_t)size != schema->size) {
                PyRAISE("Tuple/List size mismatch");
            }
            w->total += (ssize_t)schema->width;
            for (Py_ssize_t i = 0; i < size; ++i) {
                PyObject* item = PyTuple_Check(obj) ? PyTuple_GetItem(obj, i) : PyList_GetItem(obj, i);
                if (py_size_child(w, schema->parameters[i], item, 1) != 0) return -1;
            }
            return 0;
        }

        case MORLOC_MAP: {
            py_keyset_t* ks = py_record_set(w, schema);
            if (ks == NULL) return -1;
            if (py_check_record(ks, schema, obj) != 0) goto error;
            w->total += (ssize_t)schema->width;
            Py_ssize_t found = 0;
            for (size_t i = 0; i < schema->size; ++i) {
                PyObject* value = py_set_field(ks, obj, i, &found);
                if (value == NULL) return -1;
                if (py_size_child(w, schema->parameters[i], value, 1) != 0) return -1;
            }
            if (ks->cls == NULL && PyDict_Size(obj) != found) {
                py_names_error(ks, obj);
                return -1;
            }
            return 0;
        }

        case MORLOC_VARIANT: {
            // An instance of a constructor's class (GEN-12): the 16-byte
            // slot, worst-case padding before the payload, and the payload's
            // fields, laid out as a tuple. A constructor with no fields
            // needs only the slot.
            py_data_t* vd = py_data_of(w, schema);
            if (vd == NULL) return -1;
            ssize_t vtag = py_data_tag(vd, schema, obj);
            if (vtag < 0) return -1;
            const Schema* varm = schema->parameters[vtag];
            if (varm->size == 0) {
                w->total += (ssize_t)schema->width;
                return 0;
            }
            if (vd->nfields[vtag] != varm->size) {
                PyRAISE("the constructor %s has %zu fields in its class, %zu in its schema",
                        schema->keys[vtag], vd->nfields[vtag], varm->size);
            }
            size_t varm_align = varm->alignment;
            w->total += (ssize_t)schema->width + (ssize_t)(varm_align - 1) + (ssize_t)varm->width;
            for (size_t j = 0; j < varm->size; j++) {
                PyObject* value = py_data_field(vd, (size_t)vtag, obj, j);
                if (value == NULL) return -1;
                if (py_size_child(w, varm->parameters[j], value, 1) != 0) return -1;
            }
            return 0;
        }

        case MORLOC_OPTIONAL: {
            // Slot is sizeof(relptr) (= schema->width). Absent -> just the slot.
            // Present -> slot + worst-case alignment padding for the inner T +
            // T's own total size (which already includes inner.width and any
            // variable extras T contributes).
            if (obj == Py_None) {
                w->total += (ssize_t)schema->width;
                return 0;
            }
            const Schema* inner = py_resolve(schema->parameters[0]);
            if (inner == NULL) return -1;
            size_t inner_align = inner->alignment;
            w->total += (ssize_t)schema->width + (ssize_t)(inner_align - 1);
            return py_size_child(w, inner, obj, 0);
        }

        case MORLOC_TABLE:
        case MORLOC_RECUR:
        default:
            PyRAISE("Unsupported schema type %d in calc_required_size", (int)schema->type);
    }

    PyINTERNAL_ABORT("Reached the unreachable");

error:
    return -1;
}

// The bytes a value occupies in shared memory, or -1 with a Python error set.
ssize_t get_shm_size(const Schema* schema, PyObject* obj) {
    py_walk_t w;
    py_walk_init(&w, schema);
    ssize_t result = -1;
    if (py_size_child(&w, schema, obj, 0) != 0) goto done;
    for (;;) {
        int r = py_next(&w);
        if (r < 0) goto done;
        if (r == 0) break;
        if (w.cur.inline_slot) w.total -= (ssize_t)w.cur.schema->width;
        if (py_size_step(&w, w.cur.schema, w.cur.obj, w.cur.idx) != 0) goto done;
    }
    result = w.total;
done:
    py_walk_free(&w);
    return result;
}


// -- write pass -------------------------------------------------------------

#define HANDLE_SINT_TYPE(CTYPE, PYLONG_FUNC, MIN, MAX) \
    do { \
        if (!PyLong_Check(obj)) { \
            PyErr_Format(PyExc_TypeError, "Expected int for %s, but got %s", #CTYPE, Py_TYPE(obj)->tp_name); \
            goto error; \
        } \
        long long value = PYLONG_FUNC(obj); \
        if (value < MIN || value > MAX || PyErr_Occurred()) { \
            PyErr_Format(PyExc_OverflowError, "Integer overflow for %s", #CTYPE); \
            goto error; \
        } \
        *(CTYPE*)dest = (CTYPE)value; \
    } while(0)

#define HANDLE_UINT_TYPE(CTYPE, PYLONG_FUNC, MAX) \
    do { \
        if (!PyLong_Check(obj)) { \
            PyErr_Format(PyExc_TypeError, "Expected int for %s, but got %s", #CTYPE, Py_TYPE(obj)->tp_name); \
            goto error; \
        } \
        unsigned long long value = PYLONG_FUNC(obj); \
        if (value > MAX || PyErr_Occurred()) { \
            PyErr_Format(PyExc_OverflowError, "Integer overflow for %s", #CTYPE); \
            goto error; \
        } \
        *(CTYPE*)dest = (CTYPE)value; \
    } while(0)

static int py_write_step(py_walk_t* w, const Schema* schema, void* dest, PyObject* obj, size_t idx);

// Write a child into its slot: a leaf now, a compound node by call or by
// frame.
static int py_write_child(py_walk_t* w, const Schema* schema, void* dest, PyObject* obj) {
    if (obj == NULL) return py_vanished();
    const Schema* s = py_resolve(schema);
    if (s == NULL) return -1;
    // A child that may write a tail waits behind a deferred sibling.
    int later = w->deferring && !s->fixed_width;
    if (!later && py_flat(w, s)) {
        Py_INCREF(obj);
        int r = py_write_step(w, s, dest, obj, 0);
        Py_DECREF(obj);
        return r;
    }
    Py_INCREF(obj);
    if (py_keep(w, obj) != 0) return -1;
    py_frame_t f;
    memset(&f, 0, sizeof(f));
    f.schema = s;
    f.obj = obj;
    f.dest = dest;
    if (later) return py_defer(w, &f);
    if (w->in_step && w->base != NULL) {
        w->deferring = 1;
        return py_defer(w, &f);
    }
    return py_push(w, &f);
}

static int py_write_step(py_walk_t* w, const Schema* schema, void* dest, PyObject* obj, size_t idx) { MAYFAIL
    void** cursor = w->cursor;
    switch (schema->type) {
        case MORLOC_NIL:
            // A nil slot has no width; nothing is written for it.
            if (obj != Py_None) {
                PyRAISE("Expected None for MORLOC_NIL, but got %s", Py_TYPE(obj)->tp_name);
            }
            break;

        case MORLOC_BOOL:
            if (!PyBool_Check(obj)) {
                PyRAISE("Expected bool for MORLOC_BOOL, but got %s", Py_TYPE(obj)->tp_name);
            }
            *((bool*)dest) = (obj == Py_True);
            break;

        case MORLOC_SINT8:
            HANDLE_SINT_TYPE(int8_t, PyLong_AsLongLong, INT8_MIN, INT8_MAX);
            break;
        case MORLOC_SINT16:
            HANDLE_SINT_TYPE(int16_t, PyLong_AsLongLong, INT16_MIN, INT16_MAX);
            break;
        case MORLOC_SINT32:
            HANDLE_SINT_TYPE(int32_t, PyLong_AsLongLong, INT32_MIN, INT32_MAX);
            break;
        case MORLOC_SINT64:
            HANDLE_SINT_TYPE(int64_t, PyLong_AsLongLong, INT64_MIN, INT64_MAX);
            break;
        case MORLOC_UINT8:
            HANDLE_UINT_TYPE(uint8_t, PyLong_AsUnsignedLongLong, UINT8_MAX);
            break;
        case MORLOC_ENUM: {
            // A member of the type's enum.Enum (GEN-12).
            py_data_t* ed = py_data_of(w, schema);
            if (ed == NULL) goto error;
            ssize_t tag = py_data_tag(ed, schema, obj);
            if (tag < 0) goto error;
            *(uint8_t*)dest = (uint8_t)tag;
            break;
        }
        case MORLOC_ALPHABET: {
            // A member of the alphabet's enum.Enum, written as its symbol
            // (FMT-14).
            py_data_t* ad = py_data_of(w, schema);
            if (ad == NULL) goto error;
            ssize_t at = py_data_tag(ad, schema, obj);
            if (at < 0) goto error;
            *(uint8_t*)dest = ad->symbols[at];
            break;
        }
        case MORLOC_UINT16:
            HANDLE_UINT_TYPE(uint16_t, PyLong_AsUnsignedLongLong, UINT16_MAX);
            break;
        case MORLOC_UINT32:
            HANDLE_UINT_TYPE(uint32_t, PyLong_AsUnsignedLongLong, UINT32_MAX);
            break;
        case MORLOC_UINT64:
            HANDLE_UINT_TYPE(uint64_t, PyLong_AsUnsignedLongLong, UINT64_MAX);
            break;

        case MORLOC_FLOAT32:
            if (!PyFloat_Check(obj)) {
                PyRAISE("Expected float for MORLOC_FLOAT32, but got %s", Py_TYPE(obj)->tp_name);
            }
            {
                double d = PyFloat_AsDouble(obj);
                if (morloc_f32_from_f64(d, (float*)dest) != 0) {
                    // Python's error formatter has no float conversion.
                    char shown[32];
                    snprintf(shown, sizeof shown, "%g", d);
                    PyRAISE("value %s out of range for F32", shown);
                }
            }
            break;

        case MORLOC_FLOAT64:
            if(PyFloat_Check(obj))
            {
                *((double*)dest) = PyFloat_AsDouble(obj);
            } else if(PyLong_Check(obj)){
                double d = PyLong_AsDouble(obj);
                if (d == -1.0 && PyErr_Occurred()) { goto error; }
                *((double*)dest) = d;
            } else {
                PyRAISE("Expected float or int for MORLOC_FLOAT64, but got %s", Py_TYPE(obj)->tp_name);
            }
            break;

        case MORLOC_INT: {
            // Inline BigInt: [size:i64, value_or_relptr:i64]
            if (!PyLong_Check(obj)) {
                PyRAISE("Expected int for MORLOC_INT, but got %s", Py_TYPE(obj)->tp_name);
            }
            ssize_t limbs = py_int_limbs(obj);
            if (limbs < 0) { goto error; }
            size_t nlimbs = (size_t)limbs;

            int64_t* fields = (int64_t*)dest;
            if (nlimbs <= 1) {
                // Inline: write value directly
                fields[0] = 1;
                fields[1] = (int64_t)PyLong_AsLongLong(obj);
                if (PyErr_Occurred()) { goto error; }
            } else {
                // Overflow: allocate limb array, store relptr
                fields[0] = (int64_t)nlimbs;
                char* limbs = py_take(w, _Alignof(uint64_t), nlimbs * sizeof(uint64_t));
                if (limbs == NULL) goto error;
                if (py_rel(w, limbs, (relptr_t*)&fields[1]) != 0) goto error;
                memset(limbs, 0, nlimbs * sizeof(uint64_t));
                // Python 3.13 added a trailing `with_exceptions` argument to
                // _PyLong_AsByteArray; pass 1 to keep the exception-raising
                // behavior that older Pythons had implicitly.
#if PY_VERSION_HEX >= 0x030D0000
#  define MORLOC_ASBYTEARRAY_TAIL , 1
#else
#  define MORLOC_ASBYTEARRAY_TAIL
#endif
                if (_PyLong_AsByteArray((PyLongObject*)obj,
                                        (unsigned char*)limbs,
                                        nlimbs * sizeof(uint64_t),
                                        1, 1 MORLOC_ASBYTEARRAY_TAIL) < 0) {
                    goto error;
                }
#undef MORLOC_ASBYTEARRAY_TAIL
            }
            break;
        }

        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM: {
            if (!PyLong_Check(obj)) {
                PyRAISE("Expected int for stream-handle, but got %s",
                        Py_TYPE(obj)->tp_name);
            }
            long long handle_ll = PyLong_AsLongLong(obj);
            if (handle_ll == -1 && PyErr_Occurred()) { goto error; }
            PyTRY(mlc_write_handle_voidstar,
                  (int64_t)handle_ll, dest, cursor);
            break;
        }
        case MORLOC_STRING:
        case MORLOC_ARRAY: {
            if (schema->type == MORLOC_STRING && !(PyUnicode_Check(obj) || PyBytes_Check(obj)  || PyByteArray_Check(obj))) {
                PyRAISE("Expected str or bytes for MORLOC_STRING, but got %s", Py_TYPE(obj)->tp_name);
            }

            if (schema->type == MORLOC_ARRAY && idx == 0 && py_check_list_value(obj) != 0) goto error;

            const Schema* element_schema = py_resolve(schema->parameters[0]);
            if (element_schema == NULL) goto error;
            size_t width = element_schema->width;
            Array* result = (Array*)dest;

            if (idx > 0) {
                // A sequence of compound elements, one per visit.
                Py_ssize_t n = (Py_ssize_t)result->size;
                if ((Py_ssize_t)idx >= n) break;
                char* start = (char*)w->cur.aux;
                PyObject* item;
                if (PyList_Check(obj)) {
                    item = PyList_GetItem(obj, idx);
                } else {
                    item = PyArray_GETITEM((PyArrayObject*)obj, PyArray_GETPTR1((PyArrayObject*)obj, idx));
                    if (!item) { goto error; }
                    if (py_keep(w, item) != 0) goto error;
                }
                if ((Py_ssize_t)idx + 1 < n && py_resume(w, idx + 1, start) != 0) goto error;
                if (py_write_child(w, element_schema, start + width * idx, item) != 0) goto error;
                break;
            }

            {
                Py_ssize_t size;

                // "bytes" type is mutable, so it exposes a non-const pointer
                char* mutable_data = NULL;

                // strings type are immutable, so const
                const char* immutable_data = NULL;

                // Distinguish a numpy array we can memcpy bulk off
                // PyArray_DATA from one we must walk per-element via
                // PyArray_GETITEM. We must walk per-element when (a)
                // dtype=object (PyArray_DATA exposes PyObject* pointer
                // bytes, not payloads) or (b) the morloc element
                // schema is variable-width (its wire layout has a
                // header / sub-data that numpy's flat dtype storage
                // does not provide).
                bool numpy_per_element = false;
                npy_route_t np_route = NPY_ROUTE_BULK;
                if (PyList_Check(obj)) {
                    size = PyList_Size(obj);
                } else if (PyBytes_Check(obj) || PyByteArray_Check(obj)) {
                    if (PyBytes_Check(obj)) {
                        // This needs non-const data
                        PyBytes_AsStringAndSize(obj, &mutable_data, &size);
                    } else {
                        mutable_data = PyByteArray_AS_STRING(obj);
                        size = PyByteArray_GET_SIZE(obj);
                    }
                    if (schema->type == MORLOC_ARRAY) {
                        if (!bytes_fit_elements(element_schema)) {
                            PyRAISE("bytes can stand for a list only of one-byte elements "
                                    "(U8, I8, Bool, an enum or an alphabet)");
                        }
                        if (check_byte_elements(element_schema, (const unsigned char*)mutable_data, (size_t)size) != 0) {
                            goto error;
                        }
                    }
                } else if (schema->type == MORLOC_ARRAY) {
                    PyArrayObject* arr = (PyArrayObject*)obj;
                    size = PyArray_SIZE(arr);
                    if (numpy_route(arr, element_schema, &np_route) != 0) goto error;
                    if (np_route == NPY_ROUTE_EACH) {
                        // Leave immutable_data NULL and dispatch to the
                        // per-element path below, which converts and
                        // range-checks each value.
                        numpy_per_element = true;
                    } else if (np_route == NPY_ROUTE_BULK) {
                        immutable_data = PyArray_DATA(arr);
                        if (element_schema->width == 1
                            && check_byte_elements(element_schema, (const unsigned char*)immutable_data, (size_t)size) != 0) {
                            goto error;
                        }
                    }
                } else {
                    immutable_data = PyUnicode_AsUTF8AndSize(obj, &size);
                    if (immutable_data == NULL) goto error;
                }

                result->size = (size_t)size;

                if(result->size == 0){
                    result->data = py_empty_rel(w);
                    break;
                }

                // Element data: strings stay at natural element alignment
                // (1 byte for chars); arrays bump to 64 for primitive
                // numeric elements (SIMD/BLAS). Bytes and strings have
                // one-byte elements, so every branch fills size * width.
                size_t buf_align = (schema->type == MORLOC_STRING)
                    ? schema->parameters[0]->alignment
                    : element_schema->data_alignment;
                char* start = py_take(w, buf_align, (size_t)size * width);
                if (start == NULL) goto error;

                if (py_rel(w, start, &result->data) != 0) goto error;

                if (PyList_Check(obj) || numpy_per_element) {
                    // Per-element walk: works for Python lists and numpy
                    // arrays that need per-element handling (dtype=object,
                    // or any variable-width element schema where numpy's
                    // flat storage cannot stand in for the wire layout).
                    // Element access differs (PyList_GetItem vs
                    // PyArray_GETITEM), but the wire layout is identical.

                    PyArrayObject* arr = numpy_per_element ? (PyArrayObject*)obj : NULL;
                    // Batched stream-handle-array write: one registry lock for all N handles.
                    if ((element_schema->type == MORLOC_IFILE
                      || element_schema->type == MORLOC_OSTREAM
                      || element_schema->type == MORLOC_ISTREAM) && !numpy_per_element) {
                        int64_t* handles = (int64_t*)malloc(size * sizeof(int64_t));
                        if (!handles) {
                            PyErr_SetString(PyExc_MemoryError,
                                "to_voidstar: out of memory packing IFile array");
                            goto error;
                        }
                        if (extract_ifile_handles_pylist(obj, handles, size) != 0) {
                            free(handles);
                            goto error;
                        }
                        char* err = NULL;
                        int rc = mlc_write_handles_voidstar(
                            handles, (size_t)size, start, width, cursor, &err);
                        free(handles);
                        if (rc != 0) {
                            PyErr_SetString(PyExc_RuntimeError,
                                err ? err : "mlc_write_handles_voidstar failed");
                            free(err);
                            goto error;
                        }
                        break;
                    }
                    if (!py_flat(w, element_schema)) {
                        // One compound element per visit, starting here.
                        PyObject* item;
                        if (numpy_per_element) {
                            item = PyArray_GETITEM(arr, PyArray_GETPTR1(arr, 0));
                            if (!item) { goto error; }
                            if (py_keep(w, item) != 0) goto error;
                        } else {
                            item = PyList_GetItem(obj, 0);
                        }
                        if (size > 1 && py_resume(w, 1, start) != 0) goto error;
                        if (py_write_child(w, element_schema, start, item) != 0) goto error;
                        break;
                    }
                    for (Py_ssize_t i = 0; i < size; i++) {
                        PyObject* item;
                        if (numpy_per_element) {
                            // PyArray_GETITEM returns a NEW reference.
                            item = PyArray_GETITEM(arr, PyArray_GETPTR1(arr, i));
                            if (!item) {
                                goto error;
                            }
                        } else {
                            // PyList_GetItem returns a BORROWED reference.
                            item = PyList_GetItem(obj, i);
                        }
                        int rc = py_write_child(w, element_schema, start + width * i, item);
                        if (numpy_per_element) {
                            Py_DECREF(item);
                        }
                        if (rc != 0) {
                            goto error;
                        }
                    }

                } else if (PyBytes_Check(obj) || PyByteArray_Check(obj)){
                    if (schema->type == MORLOC_STRING) {
                        int64_t bad = mlc_utf8_check((const uint8_t*)mutable_data, (size_t)size);
                        if (bad >= 0) {
                            PyRAISE("Python produced a Str that is not valid UTF-8 (byte %lld of %zd)", (long long)bad, size);
                        }
                    }
                    memcpy(start, mutable_data, size);
                }
                else if (np_route == NPY_ROUTE_CAST) {
                    PyArrayObject* cast = (PyArrayObject*)PyArray_FromArray(
                        (PyArrayObject*)obj,
                        PyArray_DescrFromType(schema_to_npy_type(element_schema->type)),
                        NPY_ARRAY_CARRAY);
                    if (!cast) goto error;
                    memcpy(start, PyArray_DATA(cast), size * width);
                    Py_DECREF(cast);
                }
                else{
                    memcpy(start, immutable_data, size * width);
                }
            }
            break;
        }

        case MORLOC_TUPLE:
            if (!PyTuple_Check(obj) && !PyList_Check(obj)) {
                PyRAISE("Expected tuple or list for MORLOC_TUPLE, but got %s", Py_TYPE(obj)->tp_name);
            }

            {
                Py_ssize_t size = PyTuple_Check(obj) ? PyTuple_Size(obj) : PyList_Size(obj);
                if ((size_t)size != schema->size) {
                    PyRAISE("Tuple/List size mismatch");
                }
                for (Py_ssize_t i = 0; i < size; ++i) {
                    PyObject* item = PyTuple_Check(obj) ? PyTuple_GetItem(obj, i) : PyList_GetItem(obj, i);
                    if (py_write_child(w, schema->parameters[i], (char*)dest + schema->offsets[i], item) != 0) {
                        goto error;
                    }
                }
            }
            break;

        case MORLOC_MAP:
            {
                py_keyset_t* ks = py_record_set(w, schema);
                if (ks == NULL) goto error;
                if (py_check_record(ks, schema, obj) != 0) goto error;
                Py_ssize_t found = 0;
                for (size_t i = 0; i < schema->size; ++i) {
                    PyObject* value = py_set_field(ks, obj, i, &found);
                    if (value == NULL) goto error;
                    if (py_write_child(w, schema->parameters[i], (char*)dest + schema->offsets[i], value) != 0) {
                        goto error;
                    }
                }
                if (ks->cls == NULL && PyDict_Size(obj) != found) {
                    py_names_error(ks, obj);
                    goto error;
                }
            }
            break;

        case MORLOC_VARIANT: {
            // Tag byte, determined padding, then a relptr to the arm's
            // fields written at the cursor. A nullary arm writes RELNULL and
            // allocates nothing, matching the wire form.
            py_data_t* wd = py_data_of(w, schema);
            if (wd == NULL) goto error;
            ssize_t wtag = py_data_tag(wd, schema, obj);
            if (wtag < 0) goto error;
            const Schema* warm = schema->parameters[wtag];
            *((uint8_t*)dest) = (uint8_t)wtag;
            memset((char*)dest + 1, 0, MORLOC_VARIANT_PAYLOAD_OFFSET - 1);
            if (warm->size == 0) {
                *(relptr_t*)((char*)dest + MORLOC_VARIANT_PAYLOAD_OFFSET) = RELNULL;
            } else {
                if (wd->nfields[wtag] != warm->size) {
                    PyErr_Format(PyMorlocInternalError, "the constructor %s has %zu fields in its class, %zu in its schema",
                                 schema->keys[wtag], wd->nfields[wtag], warm->size);
                    goto error;
                }
                size_t warm_align = warm->alignment;
                void* arm_dest = py_take(w, warm_align, warm->width);
                if (arm_dest == NULL) goto error;
                if (py_rel(w, arm_dest, (relptr_t*)((char*)dest + MORLOC_VARIANT_PAYLOAD_OFFSET)) != 0) goto error;
                for (size_t j = 0; j < warm->size; j++) {
                    PyObject* value = py_data_field(wd, (size_t)wtag, obj, j);
                    if (value == NULL) goto error;
                    if (py_write_child(w, warm->parameters[j], (char*)arm_dest + warm->offsets[j], value) != 0) {
                        goto error;
                    }
                }
            }
            break;
        }

        case MORLOC_OPTIONAL:
            // The slot is a relptr. Absent -> write RELNULL. Present ->
            // align the cursor for the inner T, write the inner's relptr
            // into the slot, advance the cursor past T's width, then fill
            // T's body (T may push the cursor further for its own
            // variable-length payload).
            if (obj == Py_None) {
                *((relptr_t*)dest) = RELNULL;
            } else {
                const Schema* inner_schema = py_resolve(schema->parameters[0]);
                if (inner_schema == NULL) goto error;
                size_t inner_align = inner_schema->alignment;
                void* inner_dest = py_take(w, inner_align, inner_schema->width);
                if (inner_dest == NULL) goto error;
                if (py_rel(w, inner_dest, (relptr_t*)dest) != 0) goto error;
                if (py_write_child(w, inner_schema, inner_dest, obj) != 0) {
                    goto error;
                }
            }
            break;

        case MORLOC_TABLE:
        case MORLOC_RECUR:
        default:
            PyRAISE("Unsupported schema type %d in to_voidstar_inner", (int)schema->type);
    }

    return 0;

error:
    return -1;
}

// Write `obj` into the slot at `dest`, appending variable-length parts at
// the cursor, never past `end`. Returns 0, or -1 with a Python error set.
int to_voidstar_inner(void* dest, void** cursor, void* end, const Schema* schema, PyObject* obj) {
    py_walk_t w;
    py_walk_init(&w, schema);
    w.cursor = cursor;
    w.end = end;
    int result = -1;
    if (py_write_child(&w, schema, dest, obj) != 0) goto done;
    for (;;) {
        int r = py_next(&w);
        if (r < 0) goto done;
        if (r == 0) break;
        if (py_write_step(&w, w.cur.schema, w.cur.dest, w.cur.obj, w.cur.idx) != 0) goto done;
    }
    result = 0;
done:
    py_walk_free(&w);
    return result;
}

// Step the frames of a write walk to the end, laying out the children a
// step deferred after it returns (SLOT-36). 0, or -1 with a Python error.
static int py_write_run(py_walk_t* w) {
    for (;;) {
        int r = py_next(w);
        if (r < 0) return -1;
        if (r == 0) return 0;
        w->in_step = 1;
        w->deferring = 0;
        int s = py_write_step(w, w->cur.schema, w->cur.dest, w->cur.obj, w->cur.idx);
        w->in_step = 0;
        w->deferring = 0;
        if (s != 0) return -1;
        while (w->later_len > 0) {
            if (py_push(w, &w->later[--w->later_len]) != 0) return -1;
        }
    }
}

void* to_voidstar(const Schema* schema, PyObject* obj){ MAYFAIL
  void* dest = NULL;

  // calculate the required size of the shared memory object
  ssize_t shm_size = get_shm_size(schema, obj);
  if(shm_size == -1){
      if (PyErr_Occurred()) goto error;
      PyRAISE("Schema does not match object");
  }

  // allocate the required memory as a single block
  dest = PyTRY(shmalloc, (size_t)shm_size);

  // set the write location of variable size chunks
  void* cursor = (void*)((char*)dest + schema->width);

  // write the data to the block
  int result = to_voidstar_inner(dest, &cursor, (char*)dest + shm_size, schema, obj);
  if (result != 0) {
      goto error;
  }

  return dest;

error:
  if (dest != NULL) {
      char* free_errmsg = NULL;
      shfree(dest, &free_errmsg);
      free(free_errmsg);
  }
  return NULL;
}


// -- read pass --------------------------------------------------------------

// Give a freshly allocated pydantic v2 model the state model_construct
// gives one: a field dict, the set of fields given (all of them), and no
// extra or private attributes. Sets *fields to the field dict.
static int py_pydantic_prepare(PyObject* obj, py_keyset_t* ks, PyObject** fields) {
    PyObject* d = PyDict_New();
    if (d == NULL) return -1;
    PyObject* given = PySet_New(ks->given);
    if (given == NULL) { Py_DECREF(d); return -1; }
    static PyObject* names[4] = {NULL, NULL, NULL, NULL};
    static const char* spelled[4] = {"__dict__", "__pydantic_fields_set__", "__pydantic_extra__", "__pydantic_private__"};
    for (int j = 0; j < 4; j++) {
        if (names[j] == NULL && (names[j] = PyUnicode_InternFromString(spelled[j])) == NULL) {
            Py_DECREF(given);
            Py_DECREF(d);
            return -1;
        }
    }
    int r = PyObject_GenericSetAttr(obj, names[0], d);
    if (r == 0) r = PyObject_GenericSetAttr(obj, names[1], given);
    if (r == 0) r = PyObject_GenericSetAttr(obj, names[2], Py_None);
    if (r == 0) r = PyObject_GenericSetAttr(obj, names[3], Py_None);
    Py_DECREF(given);
    if (r != 0) { Py_DECREF(d); return -1; }
    *fields = d;
    Py_DECREF(d);
    return 0;
}

// Store a finished node into its parent's slot (or as the root). Steals
// `obj`; on failure it is released and -1 returned.
static int py_store(py_walk_t* w, unsigned char slot_kind, PyObject* parent, Py_ssize_t slot, const char* key, PyObject* obj) {
    switch (slot_kind) {
        case PY_SLOT_ROOT:
            w->result = obj;
            return 0;
        case PY_SLOT_TUPLE:
            PyTuple_SET_ITEM(parent, slot, obj);
            return 0;
        case PY_SLOT_LIST:
            PyList_SET_ITEM(parent, slot, obj);
            return 0;
        case PY_SLOT_DICT: {
            int r = PyDict_SetItemString(parent, key, obj);
            Py_DECREF(obj);
            return r;
        }
        case PY_SLOT_NPY: {
            // PyArray_SETITEM copies the PyObject* into the slot and bumps
            // its refcount on the way in; we drop our reference afterwards.
            int r = PyArray_SETITEM((PyArrayObject*)parent, PyArray_GETPTR1((PyArrayObject*)parent, slot), obj);
            Py_DECREF(obj);
            return r;
        }
        case PY_SLOT_OFFSET: {
            PyObject** field = (PyObject**)((char*)parent + slot);
            PyObject* old = *field;
            *field = obj;
            Py_XDECREF(old);
            return 0;
        }
    }
    Py_DECREF(obj);
    return -1;
}

static int py_read_step(py_walk_t* w, const Schema* schema, const void* data, size_t idx, unsigned char slot_kind, PyObject* parent, Py_ssize_t slot, const char* key);

// Read a child into its parent's slot: a leaf now, a compound node by call
// or by frame.
static int py_read_child(py_walk_t* w, const Schema* schema, const void* data, unsigned char slot_kind, PyObject* parent, Py_ssize_t slot, const char* key) {
    const Schema* s = py_resolve(schema);
    if (s == NULL) return -1;
    if (py_flat(w, s)) {
        return py_read_step(w, s, data, 0, slot_kind, parent, slot, key);
    }
    py_frame_t f;
    memset(&f, 0, sizeof(f));
    f.schema = s;
    f.dest = (void*)data;
    f.obj = parent;
    f.slot = slot;
    f.key = key;
    f.slot_kind = slot_kind;
    return py_push(w, &f);
}

static int py_read_step(py_walk_t* w, const Schema* schema, const void* data, size_t idx, unsigned char slot_kind, PyObject* parent, Py_ssize_t slot, const char* key) { MAYFAIL
    const morloc_space_t space = w->space;
    PyObject* obj = NULL;

    if (idx > 0) {
        // A sequence of compound elements, one per visit: `parent` is the
        // container built on the first visit.
        const Array* array = (const Array*)data;
        if (idx >= array->size) return 0;
        const Schema* element_schema = py_resolve(schema->parameters[0]);
        if (element_schema == NULL) return -1;
        const char* start = (const char*)w->cur.aux;
        if (idx + 1 < array->size && py_resume(w, idx + 1, w->cur.aux) != 0) return -1;
        return py_read_child(w, element_schema, start + element_schema->width * idx, slot_kind, parent, (Py_ssize_t)idx, NULL);
    }

    switch (schema->type) {
        case MORLOC_NIL:
            Py_INCREF(Py_None);
            obj = Py_None;
            break;
        case MORLOC_BOOL:
            obj = PyBool_FromLong(*(bool*)data);
            break;
        case MORLOC_SINT8:
            obj = PyLong_FromLong(*(int8_t*)data);
            break;
        case MORLOC_SINT16:
            obj = PyLong_FromLong(*(int16_t*)data);
            break;
        case MORLOC_SINT32:
            obj = PyLong_FromLong(*(int32_t*)data);
            break;
        case MORLOC_SINT64:
            obj = PyLong_FromLongLong(*(int64_t*)data);
            break;
        case MORLOC_UINT8:
            obj = PyLong_FromUnsignedLong(*(uint8_t*)data);
            break;
        // A member of the type's enum.Enum (GEN-12). A Vector of an enum is
        // read elsewhere, as a uint8 array.
        case MORLOC_ENUM: {
            py_data_t* ed = py_data_of(w, schema);
            if (ed == NULL) goto error;
            uint8_t etag = *(const uint8_t*)data;
            if ((size_t)etag >= ed->n) {
                PyErr_Format(reading_runtime_value ? PyMorlocInternalError : PyExc_RuntimeError,
                    "enum tag %u is out of range; the type has %zu constructors", (unsigned)etag, ed->n);
                goto error;
            }
            obj = ed->items[etag];
            Py_INCREF(obj);
            break;
        }
        case MORLOC_ALPHABET: {
            py_data_t* ad = py_data_of(w, schema);
            if (ad == NULL) goto error;
            uint8_t sym = *(const uint8_t*)data;
            if (ad->by_symbol[sym] < 0) {
                PyErr_Format(reading_runtime_value ? PyMorlocInternalError : PyExc_RuntimeError,
                    "byte %u is not a symbol of the alphabet %s", (unsigned)sym, schema->hint);
                goto error;
            }
            obj = ad->items[ad->by_symbol[sym]];
            Py_INCREF(obj);
            break;
        }
        case MORLOC_UINT16:
            obj = PyLong_FromUnsignedLong(*(uint16_t*)data);
            break;
        case MORLOC_UINT32:
            obj = PyLong_FromUnsignedLong(*(uint32_t*)data);
            break;
        case MORLOC_UINT64:
            obj = PyLong_FromUnsignedLongLong(*(uint64_t*)data);
            break;
        case MORLOC_FLOAT32:
            obj = PyFloat_FromDouble(*(float*)data);
            break;
        case MORLOC_FLOAT64:
            obj = PyFloat_FromDouble(*(double*)data);
            break;
        case MORLOC_INT: {
            // Inline BigInt: [size:i64, value_or_relptr:i64]
            int64_t* fields = (int64_t*)data;
            int64_t bigint_size = fields[0];
            if (bigint_size <= 1) {
                // Inline: second field is the value directly
                int64_t val = (bigint_size == 0) ? 0 : fields[1];
                obj = PyLong_FromLongLong(val);
            } else {
                // Overflow: second field is relptr to limb array
                void* limb_ptr = PyTRY_READ(resolve_array, *(relptr_t*)&fields[1], (size_t)bigint_size, sizeof(uint64_t), space);
                obj = _PyLong_FromByteArray(
                    (const unsigned char*)limb_ptr,
                    bigint_size * sizeof(uint64_t),
                    1, 1  // little-endian, signed
                );
            }
            break;
        }
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM: {
            uint8_t kind = (schema->type == MORLOC_IFILE)   ? MLC_KIND_IFILE
                         : (schema->type == MORLOC_OSTREAM) ? MLC_KIND_OSTREAM
                         :                                    MLC_KIND_ISTREAM;
            int64_t handle = PyTRY(mlc_read_handle_voidstar, data, space, kind, schema);
            obj = PyLong_FromLongLong((long long)handle);
            if (!obj) {
                PyINTERNAL_ABORT("Failed to wrap stream handle as PyLong");
            }
            break;
        }
        case MORLOC_STRING: {
            Array* str_array = (Array*)data;
            void* tmp_ptr = NULL;

            if (str_array->size != 0) {
                tmp_ptr = PyTRY_READ(resolve_array, str_array->data, str_array->size, 1, space);
            }

            if (schema->hint != NULL && strcmp(schema->hint, "bytes") == 0) {
                // load binary data as a python bytes object
                if (str_array->size == 0) {
                    obj = PyBytes_FromStringAndSize("", 0);  // empty bytes object
                } else {
                    obj = PyBytes_FromStringAndSize(tmp_ptr, str_array->size);
                }
                if (!obj) {
                    PyRAISE("Failed to parse data as bytes");
                }
            } else if (schema->hint != NULL && strcmp(schema->hint, "bytearray") == 0) {
                // load binary data as a python bytearray object
                if (str_array->size == 0) {
                    obj = PyByteArray_FromStringAndSize("", 0);  // empty bytearray object
                } else {
                    obj = PyByteArray_FromStringAndSize(tmp_ptr, str_array->size);
                }
                if (!obj) {
                    PyRAISE("Failed to parse data as bytearray");
                }
            } else {
                // otherwise, load this as a str type
                if (str_array->size == 0) {
                    obj = PyUnicode_New(0, 127);  // empty string object
                } else {
                    obj = PyUnicode_FromStringAndSize(tmp_ptr, str_array->size);
                }
                if (!obj) {
                    PyRAISE("Failed to parse data as string");
                }
            }
            break;
        }
        case MORLOC_ARRAY: {
            Array* array = (Array*)data;
            // Producer writes RELNULL into array->data for empty arrays
            // (see cppmorloc to_voidstar), so resolve only when non-empty.
            const Schema* element_schema = py_resolve(schema->parameters[0]);
            if (element_schema == NULL) goto error;
            size_t width = element_schema->width;
            void* absptr = NULL;
            if (array->size != 0) {
                absptr = PyTRY_READ(resolve_array, array->data, array->size, width, space);
            }
            // WIRE-15: every native form of an alphabet sequence holds only
            // symbols, including the views and copies below.
            if (element_schema->type == MORLOC_ALPHABET && array->size != 0
                && check_byte_elements(element_schema, (const unsigned char*)absptr, array->size) != 0) {
                if (reading_runtime_value) {
                    PyObject *etype, *evalue, *etb;
                    PyErr_Fetch(&etype, &evalue, &etb);
                    PyObject* msg = evalue ? PyObject_Str(evalue) : NULL;
                    PyErr_Format(PyMorlocInternalError, "%s", msg ? PyUnicode_AsUTF8(msg) : "a non-symbol in an alphabet sequence");
                    Py_XDECREF(msg);
                    Py_XDECREF(etype);
                    Py_XDECREF(evalue);
                    Py_XDECREF(etb);
                }
                goto error;
            }
            // The "numpy.ndarray" hint is authoritative: the user wants a
            // NumPy array, regardless of element type. For fixed-width
            // primitive elements we use the natural dtype (zero-copy / fast
            // memcpy). For everything else (MORLOC_INT BigInt, MORLOC_STRING,
            // nested tuples/arrays/records, MORLOC_NIL, MORLOC_OPTIONAL) we
            // build an `np.empty(n, dtype=object)` and fill it element by
            // element. This preserves Functor's container invariance: `map
            // asString ([1,2,3] :: Vector 3 Int)` stays a NumPy ndarray on
            // both sides, the dtype just shifts from int64 to object.
            int numpy_type_num = -1;
            if (schema->hint != NULL && strcmp(schema->hint, "numpy.ndarray") == 0) {
                numpy_type_num = numpy_type_of(element_schema);
            }
            unsigned char elem_slot_kind = PY_SLOT_LIST;
            if (numpy_type_num == NPY_OBJECT) {
                // Boxed path: build dtype=object array and fill it element
                // by element. Each slot stores a PyObject* pointer; SETITEM
                // handles INCREF/DECREF correctly.
                if (import_numpy() != 0) goto error;
                npy_intp dims[] = {array->size};
                obj = PyArray_SimpleNew(1, dims, NPY_OBJECT);
                if (obj == NULL) {
                    PyINTERNAL_ABORT("Failed to allocate numpy object array");
                }
                // Every numpy array is read-only (NATIVE-9); the slots are
                // filled through PyArray_SETITEM.
                PyArray_CLEARFLAGS((PyArrayObject*)obj, NPY_ARRAY_WRITEABLE);
                elem_slot_kind = PY_SLOT_NPY;
            } else if (numpy_type_num >= 0) {
                if (import_numpy() != 0) goto error;
                npy_intp dims[] = {array->size};
                // Own the buffer when the source is inline (packet buffer is
                // freed shortly after get_value returns; a view would see
                // recycled memory) or empty (no data to view). Otherwise take
                // a zero-copy view over SHM, which holds the block through
                // its owner (see shm view owners).
                if (space.base != NULL || array->size == 0) {
                    obj = PyArray_SimpleNew(1, dims, numpy_type_num);
                    if (obj == NULL) {
                        PyINTERNAL_ABORT("Failed to allocate numpy array");
                    }
                    if (array->size > 0) {
                        size_t nbytes = (size_t)array->size *
                                        (size_t)PyArray_ITEMSIZE((PyArrayObject*)obj);
                        memcpy(PyArray_DATA((PyArrayObject*)obj), absptr, nbytes);
                    }
                } else {
                    obj = PyArray_SimpleNewFromData(1, dims, numpy_type_num, absptr);
                    if(obj == NULL) {
                        PyRAISE("Failed to parse data");
                    }
                    // A view outside from_voidstar_owned has no block to
                    // own; every SHM read goes through it.
                    if (shm_view_ctx.block == NULL) {
                        PyRAISE("numpy view of shared memory read without an owner");
                    }
                    PyObject* owner = shm_view_owner();
                    if (owner == NULL) {
                        goto error;
                    }
                    Py_INCREF(owner);
                    if (PyArray_SetBaseObject((PyArrayObject*)obj, owner) < 0) {
                        Py_DECREF(owner);
                        goto error;
                    }
                }
                // Every numpy array is read-only, owned copy or view of shared
                // memory alike (NATIVE-9): a view aliases memory other pools
                // may be reading, and a write through it would corrupt their
                // data. A kernel that needs to modify it calls .copy().
                PyArray_CLEARFLAGS((PyArrayObject*)obj, NPY_ARRAY_WRITEABLE);
                // Note that we do not want to give ownership to Python.
                break;
            } else if (schema->hint != NULL && strcmp(schema->hint, "list") == 0) {
                obj = PyList_New(array->size);
                if(obj == NULL){
                    PyINTERNAL_ABORT("Failed to allocate list");
                }
            } else if (schema->hint != NULL && strcmp(schema->hint, "bytearray") == 0) {
                if (!bytes_fit_elements(element_schema)) {
                    PyErr_SetString(PyExc_TypeError,
                        "a list mapped to bytearray must have one-byte elements "
                        "(U8, I8, Bool, an enum or an alphabet)");
                    goto error;
                }
                obj = PyByteArray_FromStringAndSize((const char*)absptr, array->size);
                if (!obj) {
                    PyErr_SetString(PyExc_TypeError, "Failed to create bytearray");
                    goto error;
                }
                // Note: Similar to the numpy case, we don't want to give ownership to Python.
                // The bytearray is created from a copy of the data, so no additional handling is needed.
                break;
            } else if (schema->hint != NULL && strcmp(schema->hint, "bytes") == 0
                       && bytes_fit_elements(element_schema)) {
                // A newtype whose Python form is bytes. Any other "bytes"
                // hint is the post-pack form of a Packable outer type, and
                // its wire array is read as a list below.
                obj = PyBytes_FromStringAndSize((const char*)absptr, array->size);
                if (obj == NULL) {
                    PyRAISE("Failed to create bytes")
                }
                break;
            } else {
                // No hint OR an unrecognized hint (e.g. `<dict>` from a
                // Packable outer type like Map): materialize the wire form
                // as a Python list. The hint describes the POST-pack native
                // shape produced by generated code above this layer, not
                // the wire shape from_voidstar is decoding.
                obj = PyList_New(array->size);
                if(obj == NULL){
                    PyINTERNAL_ABORT("Failed to allocate list");
                }
            }
            // A list or object array: store it, then fill its elements.
            if (py_store(w, slot_kind, parent, slot, key, obj) != 0) return -1;
            if (array->size == 0) return 0;
            char* start = (char*)absptr;
            if (py_flat(w, element_schema)) {
                for (size_t i = 0; i < array->size; i++) {
                    if (py_read_child(w, element_schema, start + width * i, elem_slot_kind, obj, (Py_ssize_t)i, NULL) != 0) return -1;
                }
                return 0;
            }
            // One compound element per visit, starting here; later visits
            // find the container in `parent`.
            w->cur.obj = obj;
            w->cur.slot_kind = elem_slot_kind;
            if (array->size > 1 && py_resume(w, 1, start) != 0) return -1;
            return py_read_child(w, element_schema, start, elem_slot_kind, obj, 0, NULL);
        }
        case MORLOC_TUPLE: {
            obj = PyTuple_New(schema->size);
            if(obj == NULL){
                PyRAISE("Failed in tuple");
            }
            if (py_store(w, slot_kind, parent, slot, key, obj) != 0) return -1;
            for (size_t i = 0; i < schema->size; i++) {
                void* item_ptr = (char*)data + schema->offsets[i];
                if (py_read_child(w, schema->parameters[i], item_ptr, PY_SLOT_TUPLE, obj, (Py_ssize_t)i, NULL) != 0) return -1;
            }
            return 0;
        }
        case MORLOC_MAP: {
            py_keyset_t* ks = py_record_set(w, schema);
            if (ks == NULL) goto error;
            PyObject* fields_into = NULL;
            unsigned char field_slot = PY_SLOT_DICT;
            if (ks->cls == NULL) {
                obj = PyDict_New();
                if(obj == NULL){
                    PyRAISE("Failed in map");
                }
                fields_into = obj;
            } else {
                obj = ks->cls->tp_alloc(ks->cls, 0);
                if (obj == NULL) goto error;
                if (ks->kind == 0) {
                    fields_into = obj;
                    field_slot = PY_SLOT_OFFSET;
                } else if (py_pydantic_prepare(obj, ks, &fields_into) != 0) {
                    goto error;
                }
            }
            if (py_store(w, slot_kind, parent, slot, key, obj) != 0) return -1;
            for (size_t i = 0; i < schema->size; i++) {
                void* item_ptr = (char*)data + schema->offsets[i];
                Py_ssize_t field_at = field_slot == PY_SLOT_OFFSET ? ks->offsets[i] : 0;
                if (py_read_child(w, schema->parameters[i], item_ptr, field_slot, fields_into, field_at, schema->keys[i]) != 0) return -1;
            }
            return 0;
        }
        case MORLOC_VARIANT: {
            // A payload-bearing `data` value: a tag byte then a relptr to the
            // constructor's fields, read into an instance of its class
            // (GEN-12), stored before its fields are filled.
            py_data_t* rd = py_data_of(w, schema);
            if (rd == NULL) goto error;
            uint8_t tag = *(const uint8_t*)data;
            if ((size_t)tag >= schema->size) {
                PyErr_Format(reading_runtime_value ? PyMorlocInternalError : PyExc_RuntimeError,
                    "variant tag %u is out of range; the type has %zu arms",
                    (unsigned)tag, schema->size);
                goto error;
            }
            const Schema* arm = schema->parameters[tag];
            if (arm->size == 0) {
                obj = rd->items[tag];
                Py_INCREF(obj);
                break;
            }
            if (rd->nfields[tag] != arm->size) {
                PyErr_Format(PyMorlocInternalError, "the constructor %s has %zu fields in its class, %zu in its schema",
                             schema->keys[tag], rd->nfields[tag], arm->size);
                goto error;
            }
            obj = rd->types[tag]->tp_alloc(rd->types[tag], 0);
            if (obj == NULL) goto error;
            if (py_store(w, slot_kind, parent, slot, key, obj) != 0) return -1;
            // The instance now belongs to its parent; the error path must
            // not release it again.
            PyObject* inst = obj;
            obj = NULL;
            relptr_t vrelptr = *(const relptr_t*)((const char*)data + MORLOC_VARIANT_PAYLOAD_OFFSET);
            const void* payload = PyTRY_READ(resolve_region, vrelptr, arm->width, space);
            for (size_t j = 0; j < arm->size; j++) {
                const void* field_ptr = (const char*)payload + arm->offsets[j];
                if (py_read_child(w, arm->parameters[j], field_ptr, PY_SLOT_OFFSET, inst, rd->offsets[tag][j], NULL) != 0) return -1;
            }
            return 0;
        }
        case MORLOC_OPTIONAL: {
            // The Optional slot is a relptr (RELNULL = absent). Resolve and
            // read the inner T's body into this same slot when present.
            relptr_t relptr = *(const relptr_t*)data;
            if (relptr == RELNULL) {
                Py_INCREF(Py_None);
                obj = Py_None;
                break;
            }
            const Schema* inner = py_resolve(schema->parameters[0]);
            if (inner == NULL) goto error;
            const void* inner_abs = PyTRY_READ(resolve_region, relptr, inner->width, space);
            return py_read_child(w, schema->parameters[0], inner_abs, slot_kind, parent, slot, key);
        }
        case MORLOC_TABLE:
        case MORLOC_RECUR:
        default:
            PyRAISE("Unsupported schema type %d in from_voidstar", (int)schema->type);
    }

    if (obj == NULL) goto error;
    return py_store(w, slot_kind, parent, slot, key, obj);

error:
    Py_XDECREF(obj);
    return -1;
}

// Build the Python value at `data`, or NULL with a Python error set.
PyObject* from_voidstar(const Schema* schema, const void* data, morloc_space_t space){
    py_walk_t w;
    py_walk_init(&w, schema);
    w.space = space;
    if (py_read_child(&w, schema, data, PY_SLOT_ROOT, NULL, 0, NULL) != 0) goto error;
    for (;;) {
        int r = py_next(&w);
        if (r < 0) goto error;
        if (r == 0) break;
        if (py_read_step(&w, w.cur.schema, w.cur.dest, w.cur.idx, w.cur.slot_kind, w.cur.obj, w.cur.slot, w.cur.key) != 0) goto error;
    }
    {
        PyObject* result = w.result;
        w.result = NULL;
        py_walk_free(&w);
        return result;
    }

error:
    Py_CLEAR(w.result);
    py_walk_free(&w);
    return NULL;
}

// Read the value in shared-memory block `block`. Any view the value holds
// onto the block owns a reference of its own, so the caller's reference can
// be released as soon as this returns.
static PyObject* from_voidstar_owned(const Schema* schema, void* block) {
    shm_view_ctx_t saved = shm_view_ctx;
    shm_view_ctx.block = (absptr_t)block;
    shm_view_ctx.owner = NULL;
    PyObject* obj = from_voidstar(schema, block, morloc_shm_space());
    Py_XDECREF(shm_view_ctx.owner);
    shm_view_ctx = saved;
    return obj;
}


// -- log emission bridge to libmorloc.so ----------------------------------

static PyObject* pybinding__log_next_id(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    return PyLong_FromUnsignedLongLong((unsigned long long)morloc_log_next_id());
}

static PyObject* pybinding__log_emit(PyObject* self, PyObject* args) {
    const char* tmpl;
    const char* group;
    double runtime;
    unsigned long long call_id;
    // group accepts None as well as an empty string -- both mean "skip tee".
    if (!PyArg_ParseTuple(args, "szdK", &tmpl, &group, &runtime, &call_id)) {
        return NULL;
    }
    morloc_log_emit(tmpl, group, runtime, (uint64_t)call_id);
    Py_RETURN_NONE;
}

static PyObject* pybinding__bench_record(PyObject* self, PyObject* args) {
    const char* key;
    double seconds;
    (void)self;
    // key accepts None (an unmeasured label), which libmorloc treats as a no-op.
    if (!PyArg_ParseTuple(args, "zd", &key, &seconds)) {
        return NULL;
    }
    morloc_bench_record(key, seconds);
    Py_RETURN_NONE;
}


// -- cache bridge to libmorloc.so -----------------------------------------

static PyObject* pybinding__pool_hash(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    return PyLong_FromUnsignedLongLong((unsigned long long)morloc_pool_hash());
}

static PyObject* pybinding__cache_lookup(PyObject* self, PyObject* args) {
    unsigned long long key;
    const char* label;
    if (!PyArg_ParseTuple(args, "Ks", &key, &label)) {
        return NULL;
    }
    size_t size = 0;
    char* errmsg = NULL;
    uint8_t* data = morloc_cache_lookup((uint64_t)key, label, &size, &errmsg);
    if (!data) {
        if (errmsg) {
            PyErr_SetString(PyExc_RuntimeError, errmsg);
            free(errmsg);
            return NULL;
        }
        Py_RETURN_NONE; // cache miss
    }
    PyObject* result = PyBytes_FromStringAndSize((const char*)data, (Py_ssize_t)size);
    free(data);
    return result;
}

static PyObject* pybinding__cache_store(PyObject* self, PyObject* args) {
    unsigned long long key;
    const char* label;
    Py_buffer buf;
    Schema* schema;
    if (!PyArg_ParseTuple(args, "Ksy*O&", &key, &label, &buf, py_schema_arg, &schema)) {
        return NULL;
    }
    char* errmsg = NULL;
    bool ok = morloc_cache_store(
        (uint64_t)key, label,
        (const uint8_t*)buf.buf, (size_t)buf.len,
        schema,
        &errmsg
    );
    PyBuffer_Release(&buf);
    if (!ok) {
        if (errmsg) {
            PyErr_SetString(PyExc_RuntimeError, errmsg);
            free(errmsg);
        } else {
            PyErr_SetString(PyExc_RuntimeError, "morloc_cache_store failed");
        }
        return NULL;
    }
    Py_RETURN_NONE;
}

static PyObject* pybinding__cache_key_compute(PyObject* self, PyObject* args) {
    unsigned int midx;
    PyObject* bytes_list;
    PyObject* schema_list;
    if (!PyArg_ParseTuple(args, "IOO", &midx, &bytes_list, &schema_list)) {
        return NULL;
    }
    if (!PyList_Check(bytes_list) && !PyTuple_Check(bytes_list)) {
        PyErr_SetString(PyMorlocInternalError,
            "cache_key_compute: first arg must be a list/tuple of packet bytes");
        return NULL;
    }
    if (!PyList_Check(schema_list) && !PyTuple_Check(schema_list)) {
        PyErr_SetString(PyMorlocInternalError,
            "cache_key_compute: second arg must be a list/tuple of schema objects");
        return NULL;
    }
    Py_ssize_t n_args = PySequence_Fast_GET_SIZE(bytes_list);
    if (PySequence_Fast_GET_SIZE(schema_list) != n_args) {
        PyErr_SetString(PyMorlocInternalError,
            "cache_key_compute: packet list and schema list must have equal length");
        return NULL;
    }

    // Parallel arrays of packet pointers and schemas.
    Py_buffer* views = (Py_buffer*)calloc((size_t)n_args, sizeof(Py_buffer));
    const uint8_t** packet_ptrs = (const uint8_t**)calloc((size_t)n_args, sizeof(uint8_t*));
    const Schema** schema_ptrs = (const Schema**)calloc((size_t)n_args, sizeof(Schema*));
    if (!views || !packet_ptrs || !schema_ptrs) {
        free(views); free(packet_ptrs); free(schema_ptrs);
        PyErr_NoMemory();
        return NULL;
    }
    Py_ssize_t acquired = 0;
    for (Py_ssize_t i = 0; i < n_args; i++) {
        PyObject* packet_item = PySequence_Fast_GET_ITEM(bytes_list, i);
        PyObject* schema_item = PySequence_Fast_GET_ITEM(schema_list, i);

        if (PyObject_GetBuffer(packet_item, &views[i], PyBUF_SIMPLE) != 0) {
            for (Py_ssize_t j = 0; j < acquired; j++) {
                PyBuffer_Release(&views[j]);
            }
            free(views); free(packet_ptrs); free(schema_ptrs);
            return NULL;
        }
        acquired++;
        packet_ptrs[i] = (const uint8_t*)views[i].buf;

        Schema* item_schema = NULL;
        if (!py_schema_arg(schema_item, &item_schema)) {
            for (Py_ssize_t j = 0; j < acquired; j++) {
                PyBuffer_Release(&views[j]);
            }
            free(views); free(packet_ptrs); free(schema_ptrs);
            return NULL;
        }
        schema_ptrs[i] = item_schema;
    }

    char* errmsg = NULL;
    uint64_t key = morloc_cache_key_compute(
        (uint32_t)midx, packet_ptrs, schema_ptrs, (size_t)n_args, &errmsg
    );

    for (Py_ssize_t i = 0; i < acquired; i++) {
        PyBuffer_Release(&views[i]);
    }
    free(views); free(packet_ptrs); free(schema_ptrs);

    if (errmsg) {
        PyErr_SetString(PyExc_RuntimeError, errmsg);
        free(errmsg);
        return NULL;
    }

    return PyLong_FromUnsignedLongLong((unsigned long long)key);
}

static PyObject* pybinding__cache_record_hit(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    morloc_cache_record_hit();
    Py_RETURN_NONE;
}

static PyObject* pybinding__cache_record_miss(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    morloc_cache_record_miss();
    Py_RETURN_NONE;
}

static PyObject* pybinding__cache_record_store(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    morloc_cache_record_store();
    Py_RETURN_NONE;
}


// WPOOL-11
static PyObject* pybinding__available_cpus(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    return PyLong_FromSize_t(morloc_available_cpus());
}

static PyObject* pybinding__fork_generation(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    return PyLong_FromUnsignedLongLong((unsigned long long)morloc_fork_generation());
}

static PyObject*  pybinding__read_morloc_call_packet(PyObject* self, PyObject* args){ MAYFAIL
    char* packet;
    size_t packet_size;
    morloc_call_t* call_packet = NULL;
    PyObject* py_tuple = NULL;
    PyObject* py_args = NULL;
    PyObject* py_mid = NULL;

    PARSE_ARGS_OR_ABORT(args, "y#", &packet, &packet_size);
    call_packet = PyTRY(read_morloc_call_packet, (const uint8_t*)packet);

    py_tuple = PyTuple_New(2);
    if (!py_tuple) { PyINTERNAL_ABORT("Allocation failed (py_tuple)"); }
    py_args = PyList_New(call_packet->nargs);
    if (!py_args) { PyINTERNAL_ABORT("Allocation failed (py_args)"); }
    py_mid = PyLong_FromLong((long)call_packet->midx);
    if (!py_mid) { PyINTERNAL_ABORT("Allocation failed (py_mid)"); }
    for(size_t i = 0; i < call_packet->nargs; i++){
        size_t arg_packet_size = PyTRY(morloc_packet_size, call_packet->args[i]);
        PyObject* py_arg = PyBytes_FromStringAndSize(
            (char*)call_packet->args[i],
            arg_packet_size
        );
        PyList_SetItem(py_args, i, py_arg);
    }

    PyTuple_SetItem(py_tuple, 0, py_mid);
    PyTuple_SetItem(py_tuple, 1, py_args);
    py_mid = NULL;  // stolen by PyTuple_SetItem
    py_args = NULL;  // stolen by PyTuple_SetItem

    free_morloc_call(call_packet);

    return py_tuple;

error:
    if (call_packet) free_morloc_call(call_packet);
    Py_XDECREF(py_mid);
    Py_XDECREF(py_args);
    Py_XDECREF(py_tuple);
    return NULL;
}

// Send a dispatch's reply. What the dispatch still holds on this thread is
// released once the reply holds the caller's reference, before it is sent.
static PyObject*  pybinding__send_reply(PyObject* self, PyObject* args){ MAYFAIL
    int client_fd = 0;
    uint8_t* packet = NULL;
    size_t packet_size = 0;

    PARSE_ARGS_OR_ABORT(args, "iy#", &client_fd, &packet, &packet_size);

    // The GIL is released only around the blocking send, so threads the
    // user's code started keep running; error handling below re-holds it.
    size_t bytes_sent = 0;
    Py_BEGIN_ALLOW_THREADS
    bytes_sent = send_reply_to_foreign_server(client_fd, packet, shm_tracker_flush, &child_errmsg_);
    Py_END_ALLOW_THREADS
    if (child_errmsg_ != NULL) {
        char* prior_err = get_prior_err();
        if (prior_err == NULL) {
            PyErr_Format(PyExc_RuntimeError, "Error (%s:%d in %s):\n%s", __FILE__, __LINE__, __func__, child_errmsg_);
        } else {
            PyErr_Format(PyExc_RuntimeError, "%s\nError (%s:%d in %s):\n%s", prior_err, __FILE__, __LINE__, __func__, child_errmsg_);
            free(prior_err);
        }
        free(child_errmsg_);
        child_errmsg_ = NULL;
        goto error;
    }

    return PyLong_FromSize_t(bytes_sent);

error:
    return NULL;
}


static PyObject*  pybinding__stream_from_client(PyObject* self, PyObject* args){ MAYFAIL
    int client_fd = 0;
    uint8_t* packet = NULL;

    PARSE_ARGS_OR_ABORT(args, "i", &client_fd);

    // The GIL is released only around the blocking read.
    Py_BEGIN_ALLOW_THREADS
    packet = stream_from_client(client_fd, &child_errmsg_);
    Py_END_ALLOW_THREADS
    if (child_errmsg_ != NULL) {
        char* prior_err = get_prior_err();
        if (prior_err == NULL) {
            PyErr_Format(PyExc_RuntimeError, "Error (%s:%d in %s):\n%s", __FILE__, __LINE__, __func__, child_errmsg_);
        } else {
            PyErr_Format(PyExc_RuntimeError, "%s\nError (%s:%d in %s):\n%s", prior_err, __FILE__, __LINE__, __func__, child_errmsg_);
            free(prior_err);
        }
        free(child_errmsg_);
        child_errmsg_ = NULL;
        goto error;
    }

    size_t packet_size = PyTRY(morloc_packet_size, packet);

    PyObject* retval = PyBytes_FromStringAndSize((char*)packet, packet_size);

    free(packet);

    return retval;

error:
    FREE(packet)
    return NULL;
}




// {{{ fork pool

typedef struct {
    PyObject* worker_init;
    PyObject* serve;
    PyObject* before_retire;
    PyObject* worker_exit;
} py_fork_pool_ctx;

// Print the pending exception and say whether the worker must end. Never
// lets SystemExit reach PyErr_Print, which would finalize the interpreter.
static int py_fork_pool_failed(const char* where) {
    if (!PyErr_Occurred()) return 0;
    if (PyErr_ExceptionMatches(PyExc_SystemExit) || PyErr_ExceptionMatches(PyExc_KeyboardInterrupt)) {
        PyErr_Clear();
        fprintf(stderr, "morloc py pool worker: %s raised SystemExit or KeyboardInterrupt\n", where);
    } else {
        fprintf(stderr, "morloc py pool worker: %s raised:\n", where);
        PyErr_Print();
    }
    fflush(stderr);
    return MORLOC_PANIC_EXIT_STATUS;
}

static int py_fork_pool_call(PyObject* f, PyObject* args, const char* where) {
    if (f == NULL || f == Py_None) return 0;
    PyGILState_STATE g = PyGILState_Ensure();
    PyObject* r = PyObject_CallObject(f, args);
    Py_XDECREF(r);
    int status = r == NULL ? py_fork_pool_failed(where) : 0;
    PyGILState_Release(g);
    return status;
}

// The gated fork (FORK-6) between CPython's own fork handlers.
static pid_t py_fork_pool_fork(void* ctx) {
    (void)ctx;
    PyGILState_STATE g = PyGILState_Ensure();
    long threads = 0;
    int err = 0;
    PyOS_BeforeFork();
    pid_t pid = morloc_fork_worker(&threads, &err);
    if (pid == 0) {
        PyOS_AfterFork_Child();
    } else {
        PyOS_AfterFork_Parent();
    }
    PyGILState_Release(g);
    errno = err;
    return pid;
}

static int py_fork_pool_worker_init(void* ctx) {
    return py_fork_pool_call(((py_fork_pool_ctx*)ctx)->worker_init, NULL, "loading the worker");
}

static int py_fork_pool_serve(int client_fd, void* ctx) {
    PyGILState_STATE g = PyGILState_Ensure();
    PyObject* args = Py_BuildValue("(i)", client_fd);
    int status = 0;
    if (args == NULL) {
        status = py_fork_pool_failed("a call");
    } else {
        PyObject* r = PyObject_CallObject(((py_fork_pool_ctx*)ctx)->serve, args);
        Py_DECREF(args);
        Py_XDECREF(r);
        if (r == NULL) status = py_fork_pool_failed("a call");
    }
    PyGILState_Release(g);
    return status;
}

static void py_fork_pool_before_retire(void* ctx) {
    (void)py_fork_pool_call(((py_fork_pool_ctx*)ctx)->before_retire, NULL, "preparing to retire");
}

static void py_fork_pool_worker_exit(void* ctx, int status) {
    PyGILState_STATE g = PyGILState_Ensure();
    PyObject* args = Py_BuildValue("(i)", status);
    if (args != NULL) {
        PyObject* r = PyObject_CallObject(((py_fork_pool_ctx*)ctx)->worker_exit, args);
        Py_DECREF(args);
        Py_XDECREF(r);
    }
    if (PyErr_Occurred()) PyErr_Clear();
    PyGILState_Release(g);
}

// fork_pool_run(socket_path, tmpdir, shm_basename, worker_init, serve,
//               before_retire, worker_exit) -> exit status
static PyObject* pybinding__fork_pool_run(PyObject* self, PyObject* args) {
    const char* socket_path;
    const char* tmpdir;
    const char* shm_basename;
    py_fork_pool_ctx ctx;
    if (!PyArg_ParseTuple(args, "sssOOOO", &socket_path, &tmpdir, &shm_basename,
                          &ctx.worker_init, &ctx.serve, &ctx.before_retire, &ctx.worker_exit)) {
        return NULL;
    }
    morloc_fork_pool_t cfg = {
        .lang = "py",
        .ctx = &ctx,
        .fork = py_fork_pool_fork,
        .worker_init = py_fork_pool_worker_init,
        .serve = py_fork_pool_serve,
        .before_retire = ctx.before_retire == Py_None ? NULL : py_fork_pool_before_retire,
        .worker_exit = py_fork_pool_worker_exit,
    };
    int status;
    Py_BEGIN_ALLOW_THREADS
    status = morloc_fork_pool_run(socket_path, tmpdir, shm_basename, &cfg);
    Py_END_ALLOW_THREADS
    return PyLong_FromLong(status);
}

// }}} fork pool

static PyObject*  pybinding__close_socket(PyObject* self, PyObject* args){
    int socket_id = 0;

    PARSE_ARGS_OR_ABORT(args, "i", &socket_id);

    close_socket(socket_id);

    Py_RETURN_NONE;

error:
    return NULL;
}

// -- Arrow export via the PyCapsule interface --------------------------------

// Move a C Data Interface struct out of a capsule: copy the struct and mark
// the capsule's copy released so the capsule destructor does not free the
// buffers a second time.
static bool py_move_capsule(PyObject* cap, const char* name, void* dst, size_t size) {
    void* src = PyCapsule_GetPointer(cap, name);
    if (!src) return false;
    memcpy(dst, src, size);
    // Every C Data Interface struct places `release` at the same position
    // relative to its end; clearing it marks the source as moved-from.
    if (strcmp(name, "arrow_schema") == 0) {
        ((struct ArrowSchema*)src)->release = NULL;
    } else if (strcmp(name, "arrow_array") == 0) {
        ((struct ArrowArray*)src)->release = NULL;
    } else {
        ((struct ArrowArrayStream*)src)->release = NULL;
    }
    return true;
}

// Export any object that speaks the Arrow PyCapsule interface (pyarrow,
// polars, pandas >= 2.2, duckdb, ...) into a fresh SHM table block. The
// array form is preferred; a stream producer is drained and concatenated.
// Returns RELNULL with either `*errmsg` set or a Python exception pending.
static relptr_t py_export_arrow_to_shm(PyObject* obj, const Schema* schema, char** errmsg) {
    if (PyObject_HasAttrString(obj, "__arrow_c_array__")) {
        PyObject* caps = PyObject_CallMethod(obj, "__arrow_c_array__", NULL);
        if (!caps) return RELNULL;
        if (!PyTuple_Check(caps) || PyTuple_Size(caps) != 2) {
            Py_DECREF(caps);
            PyErr_SetString(PyExc_TypeError, "__arrow_c_array__ must return (schema_capsule, array_capsule)");
            return RELNULL;
        }
        struct ArrowSchema arrow_schema;
        struct ArrowArray arrow_array;
        bool ok = py_move_capsule(PyTuple_GET_ITEM(caps, 0), "arrow_schema", &arrow_schema, sizeof(arrow_schema))
               && py_move_capsule(PyTuple_GET_ITEM(caps, 1), "arrow_array", &arrow_array, sizeof(arrow_array));
        Py_DECREF(caps);
        if (!ok) return RELNULL;
        relptr_t relptr = arrow_to_shm_typed(&arrow_array, &arrow_schema, schema, errmsg);
        if (arrow_schema.release) arrow_schema.release(&arrow_schema);
        return relptr;
    }
    if (PyObject_HasAttrString(obj, "__arrow_c_stream__")) {
        PyObject* cap = PyObject_CallMethod(obj, "__arrow_c_stream__", NULL);
        if (!cap) return RELNULL;
        struct ArrowArrayStream* stream = (struct ArrowArrayStream*)malloc(sizeof(struct ArrowArrayStream));
        bool ok = stream && py_move_capsule(cap, "arrow_array_stream", stream, sizeof(*stream));
        Py_DECREF(cap);
        if (!ok) { free(stream); return RELNULL; }
        // The runtime moves the stream out of this shell and releases it
        // when drained; only the shell is ours to free.
        relptr_t relptr = arrow_stream_to_shm_typed(stream, schema, errmsg);
        free(stream);
        return relptr;
    }
    PyErr_SetString(PyExc_TypeError,
        "table value does not implement the Arrow PyCapsule interface "
        "(__arrow_c_array__ or __arrow_c_stream__)");
    return RELNULL;
}


// Transforms a value into a message ready for the socket. With the
// optional third argument true the packet is self-contained -- the value
// travels inside it rather than as a reference to a shared-memory block
// -- for a value that must outlive this dispatch's blocks, such as a
// closure's captured value applied back later from another pool.
static PyObject* pack_value(PyObject* self, PyObject* args){ MAYFAIL
    uint8_t* packet = NULL;
    Schema* schema = NULL;
    void* voidstar = NULL;
    size_t packet_size = 0;
    bool tracked = false;

    PyObject* obj;
    int self_contained = 0;

    PARSE_ARGS_OR_ABORT(args, "OO&|p", &obj, py_schema_arg, &schema, &self_contained);

    // Arrow dispatch: schema marker `T` (MORLOC_TABLE) routes through the
    // Arrow C Data Interface. The legacy `<arrow>` hint has been retired;
    // the schema type itself now signals the dispatch.
    if (schema->type == MORLOC_TABLE) {
        char* errmsg = NULL;
        relptr_t relptr = py_export_arrow_to_shm(obj, schema, &errmsg);
        if (errmsg) {
            PyErr_SetString(PyExc_RuntimeError, errmsg);
            free(errmsg);
            return NULL;
        }
        if (PyErr_Occurred()) {
            return NULL;
        }

        // The block is this pool's own until the next dispatch releases it.
        char* resolve_err = NULL;
        void* shm_ptr = rel2abs(relptr, &resolve_err);
        if (resolve_err) { free(resolve_err); }
        if (shm_ptr) {
            shm_tracker_push((absptr_t)shm_ptr);
        }

        if (self_contained) {
            packet = PyTRY_INFRA(make_inline_data_packet, shm_ptr, schema);
            // The packet carries a copy of the table, so the block is not
            // needed past this call.
            shm_tracker_release_one((absptr_t)shm_ptr);
        } else {
            packet = make_arrow_data_packet(relptr, schema);
        }
        if (!packet) {
            PyINTERNAL_ABORT("Failed to create arrow data packet");
        }

        packet_size = PyTRY(morloc_packet_size, packet);
        PyObject* retval = PyBytes_FromStringAndSize((char*)packet, packet_size);
        free(packet);
        return retval;
    }

    voidstar = to_voidstar(schema, obj);
    PyTRACE(voidstar == NULL)

    // convert to a relative pointer conserved between language servers
    relptr_t relptr = PyTRY(abs2rel, voidstar);

    if (self_contained) {
        packet = PyTRY_INFRA(make_inline_data_packet, voidstar, schema);
    } else {
        packet = PyTRY_INFRA(make_data_packet_auto, voidstar, relptr, schema);
    }

    {
        const morloc_packet_header_t* hdr = (const morloc_packet_header_t*)packet;
        if (hdr->command.data.source == PACKET_SOURCE_RPTR) {
            // SHM referenced by packet -- track for deferred cleanup
            shm_tracker_push((absptr_t)voidstar);
            tracked = true;
        } else {
            // Data inlined in packet -- free SHM immediately.
            char* free_err = NULL;
            shfree((absptr_t)voidstar, &free_err);
            if (free_err) { free(free_err); }
            voidstar = NULL;
        }
    }

    packet_size = PyTRY(morloc_packet_size, packet);

    {
        PyObject* retval = PyBytes_FromStringAndSize((char*)packet, packet_size);
        free(packet);
        return retval;
    }

error:
    FREE(packet)
    if (!tracked && voidstar) {
        char* free_err = NULL;
        shfree((absptr_t)voidstar, &free_err);
        if (free_err) { free(free_err); }
    }
    return NULL;
}

static PyObject* pybinding__put_value(PyObject* self, PyObject* args) {
    PyObject* packet = pack_value(self, args);
    if (packet == NULL) conversion_failed();
    return packet;
}

// Use a key to retrieve a value
static PyObject* read_packet(PyObject* self, PyObject* args){ MAYFAIL
    uint8_t* voidstar = NULL;
    Schema* schema = NULL;
    PyObject* obj = NULL;

    const char* packet;
    size_t packet_size;

    PARSE_ARGS_OR_ABORT(args, "y#O&", &packet, &packet_size, py_schema_arg, &schema);
    if (!morloc_packet_fits((const uint8_t*)packet, packet_size)) {
        PyRAISE("a %zu-byte packet is shorter than its header claims", packet_size);
    }

    const morloc_packet_header_t* header = (const morloc_packet_header_t*)packet;
    uint8_t source = header->command.data.source;
    uint8_t format = header->command.data.format;

    // Arrow dispatch: a table-typed value is a block. It arrives by
    // reference (an Arrow packet) or in a form the runtime materializes
    // into a block of this pool's own (a cached result read back from a
    // file, a captured value carried inline).
    if (schema->type == MORLOC_TABLE) {
        bool materialized = (source != PACKET_SOURCE_RPTR);
        // PANIC-13: a value read from a file or carried inline is input;
        // PANIC-14: one another pool built is not.
        if (materialized) {
            voidstar = PyTRY(get_morloc_data_packet_value, (uint8_t*)packet, schema);
        } else {
            voidstar = PyTRY_INFRA(get_morloc_data_packet_value, (uint8_t*)packet, schema);
        }

        const arrow_shm_header_t* arrow_hdr = (const arrow_shm_header_t*)voidstar;

        char* validate_err = NULL;
        if (arrow_validate(arrow_hdr, schema, &validate_err) != 0) {
            if (materialized) {
                char* ferr = NULL;
                shfree((absptr_t)voidstar, &ferr);
                if (ferr) { free(ferr); }
            }
            PyErr_SetString(PyExc_RuntimeError, validate_err ? validate_err : "arrow table failed validation");
            free(validate_err);
            goto error;
        }

        // The batch holds the block for exactly as long as pyarrow reads
        // it: a table that arrived by reference takes one of its own,
        // while a block this pool materialized passes its only reference
        // to the view.
        struct ArrowSchema arrow_schema;
        struct ArrowArray arrow_array;
        char* arrow_err = NULL;
        if (arrow_from_shm_owned(arrow_hdr, materialized ? 0 : 1,
                                 &arrow_schema, &arrow_array, &arrow_err) != 0) {
            if (materialized) {
                char* ferr = NULL;
                shfree((absptr_t)voidstar, &ferr);
                if (ferr) { free(ferr); }
            }
            PyErr_SetString(PyExc_RuntimeError, arrow_err ? arrow_err : "cannot view the table's block");
            free(arrow_err);
            goto error;
        }

        PyObject* pyarrow_mod = PyImport_ImportModule("pyarrow");
        if (!pyarrow_mod) {
            if (arrow_schema.release) arrow_schema.release(&arrow_schema);
            if (arrow_array.release) arrow_array.release(&arrow_array);
            PyRAISE("pyarrow is required for arrow-typed data");
        }

        PyObject* rb_class = PyObject_GetAttrString(pyarrow_mod, "RecordBatch");
        Py_DECREF(pyarrow_mod);
        if (!rb_class) {
            if (arrow_schema.release) arrow_schema.release(&arrow_schema);
            if (arrow_array.release) arrow_array.release(&arrow_array);
            PyINTERNAL_ABORT("Failed to get pyarrow.RecordBatch");
        }

        // RecordBatch._import_from_c(array_ptr, schema_ptr) moves both
        // structs and, on every path known, releases them itself when it
        // fails. The releases below are then no-ops; they hold only if an
        // import fails without releasing.
        obj = PyObject_CallMethod(rb_class, "_import_from_c",
            "nn", (Py_ssize_t)&arrow_array, (Py_ssize_t)&arrow_schema);
        Py_DECREF(rb_class);
        if (arrow_schema.release) arrow_schema.release(&arrow_schema);
        if (arrow_array.release) arrow_array.release(&arrow_array);

        if (!obj) return NULL;
        return obj;
    }
    if (format == PACKET_FORMAT_ARROW) {
        PyRAISE("Arrow packet received for a non-table type");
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
        const uint8_t* payload = (const uint8_t*)packet + sizeof(morloc_packet_header_t) + header->offset;
        if (header->length < schema->width) {
            PyRAISE("a %zu-byte inline payload cannot hold its %zu-byte value", (size_t)header->length, schema->width);
        }
        obj = from_voidstar(schema, (const void*)payload, morloc_payload_space(payload, (size_t)header->length));
        PyTRACE(obj == NULL)
        return obj;
    }

    // Stream ingest: FILE+DATA pointing at a stream-packet file. Nexus
    // emits this shape for `[a]` receivers; peek here to distinguish
    // stream from ordinary data-indirection. Each chunk's SHM is
    // shfree'd before the next @next, so peak SHM stays at one
    // sub-packet.
    if (source == PACKET_SOURCE_FILE && format == PACKET_FORMAT_DATA) {
        size_t payload_len = header->length;
        char path[PATH_MAX];
        if (payload_len >= sizeof(path)) {
            PyErr_SetString(PyExc_RuntimeError, "stream ingest: path exceeds PATH_MAX");
            return NULL;
        }
        memcpy(path,
               (const char*)packet + sizeof(morloc_packet_header_t) + header->offset,
               payload_len);
        path[payload_len] = '\0';
        if (file_is_stream_packet(path)) {
            char* stream_err = NULL;
            PyObject* result = NULL;
            int64_t handle = mlc_open_finished_istream(schema, path, &stream_err);
            if (stream_err) goto stream_error;
            result = PyList_New(0);
            if (!result) goto stream_error;
            while (1) {
                int32_t eof = 0;
                void* chunk = mlc_next_frame(handle, &eof, &stream_err);
                if (stream_err) goto stream_error;
                if (eof || chunk == NULL) break;
                // An empty sub-packet is an empty batch, not the end.
                Array* arr = (Array*)chunk;
                if (arr->size == 0) {
                    char* ferr = NULL; shfree(chunk, &ferr);
                    if (ferr) free(ferr);
                    continue;
                }
                PyObject* chunk_py = from_voidstar_owned(schema, chunk);
                char* ferr = NULL; shfree(chunk, &ferr);
                if (ferr) free(ferr);
                if (chunk_py == NULL) goto stream_error;
                int rc = PyList_SetSlice(result,
                                         PyList_GET_SIZE(result),
                                         PyList_GET_SIZE(result),
                                         chunk_py);
                Py_DECREF(chunk_py);
                if (rc < 0) goto stream_error;
            }
            {
                char* cerr = NULL;
                Py_BEGIN_ALLOW_THREADS
                mlc_close(handle, &cerr);
                Py_END_ALLOW_THREADS
                if (cerr) free(cerr);
            }
            return result;

        stream_error:
            {
                char* cerr = NULL;
                Py_BEGIN_ALLOW_THREADS
                mlc_close(handle, &cerr);
                Py_END_ALLOW_THREADS
                if (cerr) free(cerr);
            }
            Py_XDECREF(result);
            if (stream_err) {
                PyErr_SetString(PyExc_RuntimeError, stream_err);
                free(stream_err);
            }
            return NULL;
        }
        // Not a stream file -- fall through to legacy FILE+DATA handling.
    }

    // SHM paths (RPTR, or an inline or file packet)
    bool is_rptr = (source == PACKET_SOURCE_RPTR);

    // PANIC-13, PANIC-14
    if (is_rptr) {
        voidstar = PyTRY_INFRA(get_morloc_data_packet_value, (uint8_t*)packet, schema);
    } else {
        voidstar = PyTRY(get_morloc_data_packet_value, (uint8_t*)packet, schema);
    }

    // A value that arrived by reference is read under a reference of this
    // pool's own. Whoever handed over the packet keeps it alive meanwhile --
    // a caller blocked in its call, or the donated reference a foreign
    // call's result carries -- so a refusal means the block is already gone.
    // A payload that did not arrive by reference was materialized into a
    // block of this pool's own. Either way the reference is released once
    // the value is read: a view onto the block holds one of its own.
    if (is_rptr) {
        char* incref_err = NULL;
        bool acquired = shincref((absptr_t)voidstar, &incref_err);
        if (incref_err) { free(incref_err); }
        if (!acquired) {
            PyINTERNAL_ABORT("received value's shared-memory block is no longer live");
        }
    }

    reading_runtime_value = is_rptr;
    obj = from_voidstar_owned(schema, voidstar);
    reading_runtime_value = 0;
    {
        char* free_err = NULL;
        shfree((absptr_t)voidstar, &free_err);
        if (free_err) { free(free_err); }
    }
    PyTRACE(obj == NULL)

    return obj;

error:
    return NULL;
}

static PyObject* pybinding__get_value(PyObject* self, PyObject* args) {
    PyObject* value = read_packet(self, args);
    if (value == NULL) conversion_failed();
    return value;
}

static PyObject* pybinding__conversion_failed(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* e;
    PARSE_ARGS_OR_ABORT(args, "O", &e);
    raise_conversion_failure(e);
error:
    return NULL;
}

static PyObject* pybinding__note_conversion_failure(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* text;
    PARSE_ARGS_OR_ABORT(args, "U", &text);
    {
        PyObject* bytes = text_bytes(text);
        if (bytes == NULL) return NULL;
        morloc_note_conversion_failure(PyBytes_AS_STRING(bytes));
        Py_DECREF(bytes);
    }
    Py_RETURN_NONE;
error:
    return NULL;
}

static PyObject* pybinding__quiet_conversions(PyObject* self, PyObject* args) {
    int quiet;
    if (!PyArg_ParseTuple(args, "p", &quiet)) return NULL;
    return PyBool_FromLong(morloc_quiet_conversions(quiet != 0));
}


// Free tracked SHM allocations from put_value calls.
// Called at dispatch start to free result SHM from previous dispatch.
static PyObject* pybinding__shm_live_bytes(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    return PyLong_FromLongLong((long long)morloc_shm_live_bytes());
}

static PyObject* pybinding__shm_tracker_flush(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    shm_tracker_flush();
    Py_RETURN_NONE;
}


// Debug-trace bindings -- forwarded straight to the Rust runtime in
// libmorloc.so. The pool's run_job and per-manifold catch blocks call
// these via the morloc Python module.

// debug_record_frame(midx, name, srcloc, lang, packets_list, schemas_list) --
// name, srcloc, and lang are per-manifold string metadata baked into
// the codegen'd catch block ("" when the compiler had nothing to
// attach; the Rust runtime treats empty and NULL the same way).
static PyObject* pybinding__debug_record_frame(PyObject* self, PyObject* args) {
    (void)self;
    unsigned long midx_arg;
    const char* name_arg;
    const char* srcloc_arg;
    const char* lang_arg;
    PyObject* packets_list;
    PyObject* schemas_list;
    if (!PyArg_ParseTuple(args, "ksssOO", &midx_arg, &name_arg, &srcloc_arg,
                          &lang_arg, &packets_list, &schemas_list)) {
        return NULL;
    }
    if (!PyList_Check(packets_list) || !PyList_Check(schemas_list)) {
        PyErr_SetString(PyMorlocInternalError, "debug_record_frame: packets and schemas must be lists");
        return NULL;
    }
    Py_ssize_t n_pkts = PyList_Size(packets_list);
    Py_ssize_t n_sch = PyList_Size(schemas_list);
    if (n_pkts != n_sch) {
        PyErr_SetString(PyMorlocInternalError,
            "debug_record_frame: packets and schemas must have the same length");
        return NULL;
    }
    if (n_pkts == 0) {
        morloc_debug_record_frame((uint32_t)midx_arg, name_arg, srcloc_arg,
                                  lang_arg, NULL, NULL, 0);
        Py_RETURN_NONE;
    }
    const uint8_t** pkt_arr = (const uint8_t**)calloc((size_t)n_pkts, sizeof(uint8_t*));
    const Schema** sch_arr = (const Schema**)calloc((size_t)n_pkts, sizeof(Schema*));
    if (!pkt_arr || !sch_arr) {
        free(pkt_arr); free(sch_arr);
        PyErr_NoMemory();
        return NULL;
    }
    for (Py_ssize_t i = 0; i < n_pkts; i++) {
        PyObject* p = PyList_GetItem(packets_list, i);
        PyObject* s = PyList_GetItem(schemas_list, i);
        Schema* schema = NULL;
        if (!PyBytes_Check(p)) {
            free(pkt_arr); free(sch_arr);
            PyErr_SetString(PyExc_TypeError, "packets must be bytes");
            return NULL;
        }
        if (!py_schema_arg(s, &schema)) {
            free(pkt_arr); free(sch_arr);
            return NULL;
        }
        sch_arr[i] = schema;
        pkt_arr[i] = (const uint8_t*)PyBytes_AsString(p);
    }
    morloc_debug_record_frame((uint32_t)midx_arg, name_arg, srcloc_arg,
                              lang_arg, pkt_arr, sch_arr, (size_t)n_pkts);
    free(pkt_arr);
    free(sch_arr);
    Py_RETURN_NONE;
}

// debug_drain_frames() -> Optional[str] -- returns None when no frames
// were recorded (clean run or --debug not compiled in).
static PyObject* pybinding__debug_drain_frames(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    char* trace = morloc_debug_drain_frames();
    if (trace == NULL) {
        Py_RETURN_NONE;
    }
    PyObject* result = PyUnicode_FromString(trace);
    free(trace);
    return result;
}


// Reset per-dispatch debug state (recursion counters, write counter,
// frame stack). Called by the pool's run_job at the start of each
// new top-level call.
static PyObject* pybinding__debug_flush_dispatch(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    morloc_debug_flush_dispatch();
    Py_RETURN_NONE;
}

// Reclaim any stdio singleton claim this dispatch left open (e.g. an
// exception unwound past @close). Called by the pool's run_job after each
// dispatch so a leaked @stdout claim does not wedge the next open.
static PyObject* pybinding__reclaim_stdio_after_dispatch(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    // SLOT-37
    Py_BEGIN_ALLOW_THREADS
    mlc_reclaim_stdio_after_dispatch();
    Py_END_ALLOW_THREADS
    Py_RETURN_NONE;
}



// Release the SHM ref owned by a put_value-produced packet. The codegen
// inserts this call at the end of a serialize let's scope so the tracker
// entry is dropped as soon as the packet is no longer needed, instead of
// accumulating until the dispatch boundary. No-op for inline packets
// (those don't carry an SHM relptr), so callers can invoke unconditionally.
static PyObject* pybinding__release_packet_shm(PyObject* self, PyObject* args) { MAYFAIL
    const char* packet;
    Py_ssize_t packet_size;

    PARSE_ARGS_OR_ABORT(args, "y#", &packet, &packet_size);

    if ((size_t)packet_size < sizeof(morloc_packet_header_t)) {
        Py_RETURN_NONE;
    }

    if (((const morloc_packet_header_t*)packet)->command.data.source == PACKET_SOURCE_RPTR) {
        absptr_t block = mlc_tracked_block((const uint8_t*)packet);
        if (block) {
            shm_tracker_release_one(block);
        }
    }

    Py_RETURN_NONE;

error:
    return NULL;
}


// Make a foreign call
//
// Arguments:
//   1. socket path
//   2. midx
//   3. list of arguments, each is bytestring packet
static PyObject* pybinding__foreign_call(PyObject* self, PyObject* args) { MAYFAIL
    char* socket_path;
    int mid;
    PyObject* py_args;
    const uint8_t** arg_packets = NULL;
    Py_ssize_t nargs;
    Py_ssize_t i;
    uint8_t* packet = NULL;
    uint8_t* result = NULL;
    size_t result_length = 0;

    // Parse arguments: string, integer, and sequence
    if (!PyArg_ParseTuple(args, "siO", &socket_path, &mid, &py_args)) {
        PyRAISE("Failed to parse argument")
    }

    // Verify third argument is a sequence
    if (!PySequence_Check(py_args)) {
        PyRAISE("Third argument must be a sequence");
    }

    // Get sequence size and allocate C arrays
    nargs = PySequence_Size(py_args);
    arg_packets = (const uint8_t**)calloc(nargs, sizeof(uint8_t*));
    if (!arg_packets) {
        PyErr_NoMemory();
        goto error;
    }

    // Convert Python bytes to C buffers
    for (i = 0; i < nargs; i++) {
        PyObject* item = PySequence_GetItem(py_args, i);
        if (!PyBytes_Check(item)) {
            Py_DECREF(item);
            free(arg_packets);
            arg_packets = NULL;
            PyRAISE("All arguments must be bytes objects");
        }
        arg_packets[i] = (const uint8_t*)PyBytes_AsString(item);
        Py_DECREF(item);
    }

    packet = PyTRY_INFRA(make_morloc_local_call_packet, (uint32_t)mid, arg_packets, (size_t)nargs);

    free(arg_packets);
    arg_packets = NULL;

    // The GIL is released only around the blocking round trip to the
    // foreign pool; the error handling re-holds it.
    Py_BEGIN_ALLOW_THREADS
    result = send_and_receive_over_socket(socket_path, packet, &child_errmsg_);
    Py_END_ALLOW_THREADS
    if (child_errmsg_ != NULL) {
        morloc_exit_if_shared_memory_lost(child_errmsg_);
        char* prior_err = get_prior_err();
        if (prior_err == NULL) {
            PyErr_Format(PyMorlocInternalError, "morloc internal error (Py pool, %s:%d in %s):\n%s", __FILE__, __LINE__, __func__, child_errmsg_);
        } else {
            PyErr_Format(PyMorlocInternalError, "%s\nmorloc internal error (Py pool, %s:%d in %s):\n%s", prior_err, __FILE__, __LINE__, __func__, child_errmsg_);
            free(prior_err);
        }
        free(child_errmsg_);
        child_errmsg_ = NULL;
        goto error;
    }
    free(packet);
    packet = NULL;

    // If the foreign pool returned a fail packet, surface it as a Python
    // exception. Without this the raw fail-packet bytes get returned to
    // the autogen caller which then tries to deserialize them as data,
    // producing a confusing downstream error or crashing the worker.
    if (raise_failed_reply(result)) {
        free(result);
        goto error;
    }

    // Track the result's shared memory: the reference the callee donated
    // with it is this pool's now.
    {
        char* refused = NULL;
        absptr_t res_block = mlc_packet_block(result, &refused);
        if (refused) {
            morloc_exit_if_shared_memory_lost(refused);
            PyErr_Format(PyMorlocInternalError, "morloc internal error (Py pool, %s): %s", __func__, refused);
            free(refused);
            free(result);
            result = NULL;
            goto error;
        }
        if (res_block) {
            // SHM-3, SHM-8
            shm_tracker_push(res_block);
        }
    }

    result_length = PyTRY(morloc_packet_size, result);

    PyObject* retval = PyBytes_FromStringAndSize((char*)result, result_length);

    free(result);

    return retval;

error:
    FREE(arg_packets)
    FREE(packet)
    return NULL;
}


static PyObject* pybinding__remote_call(PyObject* self, PyObject* args) { MAYFAIL
    int midx;
    char* socket_base;
    char* cache_path;
    PyObject* res_struct; // python struct that is converted to a resource_t struct
    PyObject* arg_packets_obj; // python list of bytes types
    const uint8_t** arg_packets = NULL;
    uint8_t* result = NULL;

    PARSE_ARGS_OR_ABORT(args, "issOO", &midx, &socket_base, &cache_path, &res_struct, &arg_packets_obj);

    if (!PyBytes_Check(res_struct)) {
        PyRAISE("res_struct must be a bytes object from struct.pack()");
    }

    // Ensure the resources struct is the right size
    if (PyBytes_Size(res_struct) != sizeof(resources_t)) {
        PyRAISE("Struct size mismatch");
    }

    resources_t* res = (resources_t*)PyBytes_AsString(res_struct);
    PyTRACE(res == NULL)

    Py_ssize_t nargs = PyList_Size(arg_packets_obj);

    arg_packets = calloc(nargs, sizeof(uint8_t*));
    if (arg_packets == NULL) {
        PyINTERNAL_ABORT("Memory allocation failed");
    }

    for (Py_ssize_t i = 0; i < nargs; i++) {
        PyObject* packet_obj = PyList_GetItem(arg_packets_obj, i);
        if (!PyBytes_Check(packet_obj)) {
            PyRAISE("Packets must be bytes");
        }
        arg_packets[i] = (uint8_t*)PyBytes_AsString(packet_obj);
    }

    result = PyTRY(
        remote_call,
        midx,
        socket_base,
        cache_path,
        res,
        arg_packets,
        (size_t)nargs
    );

    free(arg_packets);

    arg_packets = NULL;

    if (result == NULL) Py_RETURN_NONE;
    if (raise_failed_reply(result)) goto error;
    size_t result_length = PyTRY(morloc_packet_size, result);
    PyObject* py_result = PyBytes_FromStringAndSize((char*)result, result_length);
    free(result);
    return py_result;

error:
    if (result != NULL){
        free(result);
    }
    if (arg_packets != NULL){
        // The elements are handled by Python and should not be freed
        free(arg_packets);
    }
    return NULL;
}


static PyObject* pybinding__exit_if_forked(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    morloc_exit_if_forked();
    Py_RETURN_NONE;
}

static PyObject* pybinding__is_ping(PyObject* self, PyObject* args) { MAYFAIL
    char* packet;
    size_t packet_size;

    PARSE_ARGS_OR_ABORT(args, "y#", &packet, &packet_size);

    bool is_ping = PyTRY(packet_is_ping, (uint8_t*)packet);

    PyObject* obj = PyBool_FromLong((long)is_ping);

    return obj;

error:
    return NULL;
}


static PyObject* pybinding__is_local_call(PyObject* self, PyObject* args) { MAYFAIL
    char* packet;
    size_t packet_size;

    PARSE_ARGS_OR_ABORT(args, "y#", &packet, &packet_size);

    bool is_local_call = PyTRY(packet_is_local_call, (uint8_t*)packet);

    PyObject* obj = PyBool_FromLong((long)is_local_call);

    return obj;

error:
    return NULL;
}

static PyObject* pybinding__is_remote_call(PyObject* self, PyObject* args) { MAYFAIL
    char* packet;
    size_t packet_size;

    PARSE_ARGS_OR_ABORT(args, "y#", &packet, &packet_size);

    bool is_remote_call = PyTRY(packet_is_remote_call, (uint8_t*)packet);

    PyObject* obj = PyBool_FromLong((long)is_remote_call);

    return obj;

error:
    return NULL;
}


static PyObject* pybinding__pong(PyObject* self, PyObject* args) { MAYFAIL
    char* packet;
    size_t packet_size;
    uint8_t* pong = NULL;

    PARSE_ARGS_OR_ABORT(args, "y#", &packet, &packet_size);

    pong = PyTRY(return_ping, (uint8_t*)packet);

    size_t pong_size = PyTRY(morloc_packet_size, pong);

    {
        PyObject* retval = PyBytes_FromStringAndSize((char*)pong, pong_size);
        free(pong);
        return retval;
    }

error:
    FREE(pong)
    return NULL;
}

static PyObject* pybinding__set_fallback_dir(PyObject* self, PyObject* args) {
    const char* dir;
    if (!PyArg_ParseTuple(args, "s", &dir)) {
        return NULL;
    }
    shm_set_fallback_dir(dir);
    Py_RETURN_NONE;
}

static PyObject* pybinding__shinit(PyObject* self, PyObject* args) { MAYFAIL
    shm_t* shm = NULL;
    
    const char* shm_basename;
    size_t shm_default_size;

    PARSE_ARGS_OR_ABORT(args, "sk", &shm_basename, &shm_default_size);

    shm = PyTRY(
        shinit,
        shm_basename,
        shm_default_size
    );

    return PyCapsule_New(shm, "shm_t", NULL);

error:
    FREE(shm)
    return NULL;
}


static PyObject* pybinding__make_fail_packet(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* text;
    PyObject* bytes = NULL;
    uint8_t* packet = NULL;

    PARSE_ARGS_OR_ABORT(args, "U", &text);

    bytes = text_bytes(text);
    if (bytes == NULL) return NULL;
    packet = make_fail_packet(PyBytes_AS_STRING(bytes));
    Py_DECREF(bytes);

    size_t packet_size = PyTRY(morloc_packet_size, packet);

    {
        PyObject* retval = PyBytes_FromStringAndSize((char*)packet, packet_size);
        free(packet);
        return retval;
    }

error:
    FREE(packet)
    return NULL;
}

static PyObject* pybinding__make_pipe_closed_packet(PyObject* self, PyObject* args) { MAYFAIL
    const char* packet_errmsg;
    uint8_t* packet = NULL;

    PARSE_ARGS_OR_ABORT(args, "s", &packet_errmsg);

    packet = make_pipe_closed_packet(packet_errmsg);

    size_t packet_size = PyTRY(morloc_packet_size, packet);

    {
        PyObject* retval = PyBytes_FromStringAndSize((char*)packet, packet_size);
        free(packet);
        return retval;
    }

error:
    FREE(packet)
    return NULL;
}

// Order two values of one schema: -1, 0 or 1 (@eq, @le).
static PyObject* pybinding__mlc_compare(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* a_obj;
    PyObject* b_obj;
    Schema* schema = NULL;
    void* va = NULL;
    void* vb = NULL;
    int order = 0;

    PARSE_ARGS_OR_ABORT(args, "OOO&", &a_obj, &b_obj, py_schema_arg, &schema);

    va = to_voidstar(schema, a_obj);
    PyTRACE(va == NULL)
    vb = to_voidstar(schema, b_obj);
    PyTRACE(vb == NULL)

    order = PyTRY(mlc_compare, va, vb, schema);

    {
        char* shfree_errmsg = NULL;
        shfree(va, &shfree_errmsg);
        free(shfree_errmsg);
        shfree_errmsg = NULL;
        shfree(vb, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return PyLong_FromLong(order);

error:
    if (va) {
        char* shfree_errmsg = NULL;
        shfree(va, &shfree_errmsg);
        free(shfree_errmsg);
    }
    if (vb) {
        char* shfree_errmsg = NULL;
        shfree(vb, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

static PyObject* pybinding__mlc_hash(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* obj;
    Schema* schema = NULL;
    void* voidstar = NULL;
    char* hex = NULL;

    PARSE_ARGS_OR_ABORT(args, "OO&", &obj, py_schema_arg, &schema);

    voidstar = to_voidstar(schema, obj);
    PyTRACE(voidstar == NULL)

    hex = PyTRY(mlc_hash, voidstar, schema);

    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }

    {
        PyObject* retval = PyUnicode_FromString(hex);
        free(hex);
        return retval;
    }

error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    FREE(hex)
    return NULL;
}

static PyObject* pybinding__mlc_save_voidstar(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* obj;
    long long level_ll;
    const char* path;
    Schema* schema = NULL;
    void* voidstar = NULL;

    // Args: (value, schema, level, path). level is the zstd preset
    // (0 = uncompressed, 1-9 = increasing ratio).
    PARSE_ARGS_OR_ABORT(args, "OO&Ls", &obj, py_schema_arg, &schema, &level_ll, &path);

    voidstar = to_voidstar(schema, obj);
    PyTRACE(voidstar == NULL)

    PyTRY(mlc_save_voidstar, voidstar, schema, level_ll, path);

    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    Py_RETURN_NONE;

error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

static PyObject* pybinding__mlc_save_json(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* obj;
    long long level_ll;
    const char* path;
    Schema* schema = NULL;
    void* voidstar = NULL;

    // Args: (value, schema, level, path). level accepted for ABI uniformity.
    PARSE_ARGS_OR_ABORT(args, "OO&Ls", &obj, py_schema_arg, &schema, &level_ll, &path);

    voidstar = to_voidstar(schema, obj);
    PyTRACE(voidstar == NULL)

    PyTRY(mlc_save_json, voidstar, schema, level_ll, path);

    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    Py_RETURN_NONE;

error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

static PyObject* pybinding__mlc_show(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* obj;
    Schema* schema = NULL;
    void* voidstar = NULL;
    char* json = NULL;

    PARSE_ARGS_OR_ABORT(args, "OO&", &obj, py_schema_arg, &schema);

    voidstar = to_voidstar(schema, obj);
    PyTRACE(voidstar == NULL)

    json = PyTRY(mlc_show, voidstar, schema);

    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }

    {
        PyObject* retval = PyUnicode_FromString(json);
        free(json);
        return retval;
    }

error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    FREE(json)
    return NULL;
}

// @unpack: decode a morloc packet held as bytes (or as a list of ints), as
// an argument packet is decoded.
static PyObject* pybinding__mlc_unpack(PyObject* self, PyObject* args) {
    PyObject* schema_obj;
    PyObject* data;
    Schema* schema = NULL;
    if (!PyArg_ParseTuple(args, "OO", &schema_obj, &data) || !py_schema_arg(schema_obj, &schema)) {
        return NULL;
    }
    PyObject* packet = PyBytes_FromObject(data);
    if (packet == NULL) {
        return NULL;
    }
    if ((size_t)PyBytes_GET_SIZE(packet) < sizeof(morloc_packet_header_t)) {
        Py_DECREF(packet);
        PyErr_SetString(PyExc_RuntimeError, "@unpack: packet is shorter than its header");
        return NULL;
    }
    // PANIC-14: only a pool passes a value by reference.
    if (((const morloc_packet_header_t*)PyBytes_AS_STRING(packet))->command.data.source == PACKET_SOURCE_RPTR) {
        Py_DECREF(packet);
        PyErr_SetString(PyExc_RuntimeError, "@unpack: the bytes are a reference into shared memory, not a value");
        return NULL;
    }
    PyObject* inner = Py_BuildValue("(OO)", packet, schema_obj);
    Py_DECREF(packet);
    if (inner == NULL) {
        return NULL;
    }
    PyObject* result = read_packet(self, inner);
    Py_DECREF(inner);
    return result;
}

// @widen / @narrow: a value read as a type of the same layout (INTR-10,
// INTR-11); a narrowing first checks each byte that lands in an alphabet.
static PyObject* pybinding__mlc_convert(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* obj;
    Schema* src = NULL;
    Schema* dst = NULL;
    int check = 0;
    void* voidstar = NULL;

    PARSE_ARGS_OR_ABORT(args, "OO&O&i", &obj, py_schema_arg, &src, py_schema_arg, &dst, &check);

    voidstar = to_voidstar(src, obj);
    PyTRACE(voidstar == NULL)

    if (check) {
        char* check_err = NULL;
        mlc_narrow_check(voidstar, src, dst, &check_err);
        if (check_err != NULL) {
            PyErr_SetString(PyMorlocException != NULL ? PyMorlocException : PyExc_RuntimeError, check_err);
            free(check_err);
            goto error;
        }
    }

    {
        PyObject* out = from_voidstar_owned(dst, voidstar);
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
        return out;
    }

error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

static PyObject* pybinding__mlc_read(PyObject* self, PyObject* args) { MAYFAIL
    const char* json_str;
    Schema* schema = NULL;
    void* voidstar = NULL;
    char* read_err = NULL;

    PARSE_ARGS_OR_ABORT(args, "O&s", py_schema_arg, &schema, &json_str);

    voidstar = mlc_read(json_str, schema, &read_err);

    // PANIC-13
    if (voidstar == NULL && read_err == NULL) {
        PyINTERNAL_ABORT("@read: the runtime failed without giving a reason");
    }
    if (voidstar == NULL) {
        if (PyMorlocException != NULL) {
            PyErr_Format(PyMorlocException, "@read: %s", read_err);
        } else {
            PyErr_Format(PyExc_RuntimeError, "@read: %s", read_err);
        }
        if (read_err != NULL) free(read_err);
        return NULL;
    }
    if (read_err != NULL) { free(read_err); read_err = NULL; }

    {
        // The numpy fast-path in from_voidstar (shared-memory space) returns a
        // Any view of the block holds it through its owner; the block's own
        // reference is released as soon as the value is read.
        PyObject* obj = from_voidstar_owned(schema, voidstar);
        {
            char* shfree_errmsg = NULL;
            shfree(voidstar, &shfree_errmsg);
            free(shfree_errmsg);
        }
        if (obj == NULL) {
            return NULL;
        }
        return obj;
    }

error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

// A literal built in this pool, given the native form the decoder gives a
// value received at the same schema (NATIVE-8). Only a "numpy.ndarray" form is
// chosen by the decoder; any other value is returned as it is, for the type's
// packer to build. Elements are checked as the encoder checks them.
static PyObject* pybinding__mlc_conform(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* obj;
    Schema* schema = NULL;
    PyObject* items = NULL;
    PyObject* result = NULL;
    py_walk_t w;
    py_walk_init(&w, NULL);

    PARSE_ARGS_OR_ABORT(args, "OO&", &obj, py_schema_arg, &schema);

    if (schema->type != MORLOC_ARRAY || schema->hint == NULL
        || strcmp(schema->hint, "numpy.ndarray") != 0) {
        Py_INCREF(obj);
        return obj;
    }
    if (import_numpy() != 0) goto error;
    items = PySequence_Fast(obj, "a Vector literal must be a sequence");
    if (items == NULL) goto error;
    {
        // A back-reference names a compound type, which is boxed.
        const Schema* element_schema = schema->parameters[0];
        int type_num = numpy_type_of(element_schema);
        Py_ssize_t n = PySequence_Fast_GET_SIZE(items);
        npy_intp dims[] = {n};
        result = PyArray_SimpleNew(1, dims, type_num);
        if (result == NULL) goto error;
        for (Py_ssize_t i = 0; i < n; i++) {
            PyObject* item = PySequence_Fast_GET_ITEM(items, i);
            void* slot = PyArray_GETPTR1((PyArrayObject*)result, i);
            if (type_num == NPY_OBJECT) {
                if (PyArray_SETITEM((PyArrayObject*)result, slot, item) < 0) goto error;
            } else if (py_write_step(&w, element_schema, slot, item, 0) != 0) {
                goto error;
            }
        }
    }
    Py_DECREF(items);
    py_walk_free(&w);
    PyArray_CLEARFLAGS((PyArrayObject*)result, NPY_ARRAY_WRITEABLE);
    return result;

error:
    Py_XDECREF(items);
    Py_XDECREF(result);
    py_walk_free(&w);
    return NULL;
}

// Whether any part of `schema` may read as a value that views the bytes it
// was read from (a NumPy array or an Arrow table); a schema nested deeper
// than `depth` counts.
static bool schema_has_view(const Schema* schema, int depth){
    if (depth <= 0 || schema->type == MORLOC_TABLE) {
        return true;
    }
    if (schema->hint != NULL && strcmp(schema->hint, "numpy.ndarray") == 0) {
        return true;
    }
    switch (schema->type) {
        // An enum's size counts constructors and it has no parameters.
        case MORLOC_ENUM:
            return false;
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
        case MORLOC_STRING:
        case MORLOC_ARRAY:
        case MORLOC_TUPLE:
        case MORLOC_MAP:
        case MORLOC_OPTIONAL:
        case MORLOC_INT:
        case MORLOC_TABLE:
        case MORLOC_ALPHABET:
        case MORLOC_RECUR:
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM:
        case MORLOC_VARIANT:
            break;
    }
    for (size_t i = 0; i < schema->size; i++) {
        if (schema_has_view(schema->parameters[i], depth - 1)) {
            return true;
        }
    }
    return false;
}

// A whole-list @load decoded one sub-packet at a time where it lies
// (SLOT-25), into one Python list.
typedef struct {
    const Schema* schema;
    PyObject* acc;
    Py_ssize_t at;
} py_slice_t;

static int32_t py_slice_begin(void* c, uint64_t n){
    py_slice_t* d = (py_slice_t*)c;
    if (n > (uint64_t)PY_SSIZE_T_MAX) {
        PyErr_SetString(PyExc_MemoryError, "@load: the list is longer than a Python list can be");
        return 1;
    }
    d->acc = PyList_New((Py_ssize_t)n);
    return d->acc == NULL ? 1 : 0;
}

static int32_t py_slice_decode(void* c, const void* data, morloc_space_t space){
    py_slice_t* d = (py_slice_t*)c;
    PyObject* run = from_voidstar(d->schema, data, space);
    if (run == NULL) {
        return 1;
    }
    if (!PyList_Check(run) || d->acc == NULL
        || d->at + PyList_GET_SIZE(run) > PyList_GET_SIZE(d->acc)) {
        Py_DECREF(run);
        PyErr_SetString(PyExc_RuntimeError, "@load: a part of the list does not fit the list's length");
        return 1;
    }
    for (Py_ssize_t i = 0; i < PyList_GET_SIZE(run); i++) {
        PyObject* x = PyList_GET_ITEM(run, i);
        Py_INCREF(x);
        PyList_SET_ITEM(d->acc, d->at++, x);
    }
    Py_DECREF(run);
    return 0;
}

// The list stored in the stream file at `path`, read as its whole IFile
// slice. Returns false, with no exception set, when the file does not open
// as an IFile of `schema`; otherwise true, with `*out` the list or NULL
// and an exception set.
static bool py_load_in_place(const Schema* schema, const char* path, PyObject** out){
    *out = NULL;
    char* errmsg = NULL;
    int64_t h;
    Py_BEGIN_ALLOW_THREADS
    h = mlc_open_ifile(schema, path, &errmsg);
    Py_END_ALLOW_THREADS
    if (errmsg != NULL || h < 0) {
        free(errmsg);
        if (h >= 0) {
            char* close_err = NULL;
            Py_BEGIN_ALLOW_THREADS
            mlc_close(h, &close_err);
            Py_END_ALLOW_THREADS
            free(close_err);
        }
        return false;
    }
    py_slice_t ctx = {schema, NULL, 0};
    mlc_ifile_walk_arg bounds[2];
    memset(bounds, 0, sizeof(bounds));
    int32_t rc = mlc_ifile_slice_with(h, bounds, py_slice_begin, py_slice_decode, &ctx, &errmsg);
    char* close_err = NULL;
    int close_rc;
    Py_BEGIN_ALLOW_THREADS
    close_rc = mlc_close(h, &close_err);
    Py_END_ALLOW_THREADS
    if (rc < 0 || (rc == 0 && (close_rc != 0 || close_err != NULL))) {
        const char* why = rc < 0 ? errmsg : close_err;
        PyErr_Format(PyMorlocException != NULL ? PyMorlocException : PyExc_RuntimeError,
                     "@load: %s", why != NULL ? why : "reading the file failed");
        Py_CLEAR(ctx.acc);
    } else if (rc == 0 && ctx.acc != NULL && ctx.at != PyList_GET_SIZE(ctx.acc)) {
        PyErr_SetString(PyExc_RuntimeError, "@load: the file held fewer elements than its index");
        Py_CLEAR(ctx.acc);
    } else if (rc == 0 && ctx.acc == NULL) {
        ctx.acc = PyList_New(0);
    } else if (rc != 0) {
        Py_CLEAR(ctx.acc);
    }
    free(errmsg);
    free(close_err);
    *out = ctx.acc;
    return true;
}

static PyObject* pybinding__mlc_load(PyObject* self, PyObject* args) { MAYFAIL
    const char* path;
    Schema* schema = NULL;
    void* voidstar = NULL;
    char* load_err = NULL;

    PARSE_ARGS_OR_ABORT(args, "O&s", py_schema_arg, &schema, &path);

    if (schema->type == MORLOC_ARRAY && schema->hint == NULL && !schema_has_view(schema, 64)) {
        PyObject* loaded = NULL;
        if (py_load_in_place(schema, path, &loaded)) {
            return loaded;
        }
    }

    voidstar = mlc_load(path, schema, &load_err);

    // PANIC-13
    if (voidstar == NULL && load_err == NULL) {
        PyINTERNAL_ABORT("@load: the runtime failed without giving a reason");
    }
    if (voidstar == NULL) {
        if (PyMorlocException != NULL) {
            PyErr_SetString(PyMorlocException,
                            load_err);
        } else {
            PyErr_SetString(PyExc_RuntimeError,
                            load_err);
        }
        if (load_err != NULL) free(load_err);
        return NULL;
    }
    if (load_err != NULL) { free(load_err); load_err = NULL; }

    {
        // The numpy fast-path in from_voidstar (shared-memory space) returns a
        // Any view of the block holds it through its owner; the block's own
        // reference is released as soon as the value is read.
        PyObject* obj = from_voidstar_owned(schema, voidstar);
        {
            char* shfree_errmsg = NULL;
            shfree(voidstar, &shfree_errmsg);
            free(shfree_errmsg);
        }
        if (obj == NULL) {
            return NULL;
        }
        return obj;
    }

error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

// -- Stream-handle bindings ----------------------------------------------

// _mlc_open_ifile(schema, path) -> handle
static PyObject* pybinding__mlc_open_ifile(PyObject* self, PyObject* args) { MAYFAIL
    Schema* schema = NULL;
    const char* path;
    PARSE_ARGS_OR_ABORT(args, "O&s", py_schema_arg, &schema, &path);
    int64_t handle = PyTRY(mlc_open_ifile, schema, path);
    return PyLong_FromLongLong((long long)handle);
error:
    return NULL;
}

static PyObject* pybinding__mlc_close(PyObject* self, PyObject* args) { MAYFAIL
    long long handle_ll;
    PARSE_ARGS_OR_ABORT(args, "L", &handle_ll);
    int32_t rc_ = 0;
    PyTRY_NOGIL(rc_, mlc_close, (int64_t)handle_ll);
    if (rc_ == MLC_RESULT_PIPE_CLOSED) {
        PyErr_SetString(PyMorlocPipeClosed, PIPE_CLOSED_MESSAGE);
        goto error;
    }
    Py_RETURN_NONE;
error:
    return NULL;
}

static PyObject* pybinding__mlc_throw(PyObject* self, PyObject* args) { MAYFAIL
    const char* msg;
    PARSE_ARGS_OR_ABORT(args, "s", &msg);
    PyErr_SetString(PyMorlocException, msg);
error:
    return NULL;
}

// The pool's function that renders a failure as text with its trace
// (DIAG-5); NULL until the pool registers it.
static PyObject* mlc_failure_message_fn = NULL;

static PyObject* pybinding__set_failure_message(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* fn;
    PARSE_ARGS_OR_ABORT(args, "O", &fn);
    if (!PyCallable_Check(fn)) {
        PyErr_SetString(PyExc_TypeError, "set_failure_message takes a function");
        return NULL;
    }
    Py_INCREF(fn);
    Py_XSETREF(mlc_failure_message_fn, fn);
    Py_RETURN_NONE;
error:
    return NULL;
}

// A failure as text: the registered renderer's, else its str(), else a fixed
// text. Never fails with an exception set; NULL only when out of memory.
static PyObject* mlc_failure_text(PyObject* evalue) {
    PyObject* msg = NULL;
    if (mlc_failure_message_fn != NULL) {
        msg = PyObject_CallFunctionObjArgs(mlc_failure_message_fn, evalue, NULL);
        if (msg != NULL && !PyUnicode_Check(msg)) {
            Py_CLEAR(msg);
        }
        PyErr_Clear();
    }
    if (msg == NULL) {
        msg = PyObject_Str(evalue);
        PyErr_Clear();
    }
    if (msg == NULL) {
        msg = PyUnicode_FromString("a failure whose message cannot be read");
    }
    return msg;
}

static PyObject* pybinding__failure_message(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* e;
    PARSE_ARGS_OR_ABORT(args, "O", &e);
    return mlc_failure_text(e);
error:
    return NULL;
}

// @catch: evaluate fallible; on any Exception subclass, evaluate fallback.
// Fallible-first order matches the intrinsic type `@catch fallible fallback`.
// Narrows to Exception (not BaseException) so KeyboardInterrupt / SystemExit
// / GeneratorExit propagate as the user expects.
// @try body: run the thunk and convert the outcome to data. `ok` wraps the
// value, `err` the message; codegen supplies both because only it knows how
// this Try is represented in Python.
//
// The catch is narrowed to Exception, so KeyboardInterrupt, SystemExit and
// PyMorlocInternalError -- all BaseException-derived -- propagate instead of
// becoming an Err arm.
static PyObject* pybinding__mlc_try(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* body; PyObject* ok; PyObject* err;
    PARSE_ARGS_OR_ABORT(args, "OOO", &body, &ok, &err);
    PyObject* v = PyObject_CallObject(body, NULL);
    if (v != NULL) {
        PyObject* wrapped = PyObject_CallFunctionObjArgs(ok, v, NULL);
        Py_DECREF(v);
        return wrapped;
    }
    if (!PyErr_ExceptionMatches(PyExc_Exception)) {
        return NULL;
    }
    PyObject *etype, *evalue, *etrace;
    PyErr_Fetch(&etype, &evalue, &etrace);
    PyErr_NormalizeException(&etype, &evalue, &etrace);
    if (evalue != NULL && etrace != NULL) {
        PyException_SetTraceback(evalue, etrace);
    }
    PyObject* msg;
    if (evalue == NULL) {
        msg = PyUnicode_FromString("");
    } else {
        msg = mlc_failure_text(evalue);
        PyException_SetTraceback(evalue, Py_None);
    }
    Py_XDECREF(etype); Py_XDECREF(evalue); Py_XDECREF(etrace);
    if (msg == NULL) {
        return NULL;
    }
    PyObject* wrapped = PyObject_CallFunctionObjArgs(err, msg, NULL);
    Py_DECREF(msg);
    return wrapped;
error:
    return NULL;
}

static PyObject* pybinding__mlc_fschema(PyObject* self, PyObject* args) { MAYFAIL
    const char* path;
    PARSE_ARGS_OR_ABORT(args, "s", &path);
    char* s = PyTRY(mlc_fschema, path);
    if (s == NULL) {
        PyINTERNAL_ABORT("mlc_fschema returned NULL (libmorloc contract violation)");
    }
    PyObject* obj = PyUnicode_FromString(s);
    free(s);
    return obj;
error:
    return NULL;
}

// @ifile_walk: unified IFile pattern walker. Python signature:
//   mlc_ifile_walk(schema, handle, path, args)
// where `args` is a Python list of (None | int) values matching the
// path's bracket steps. Field steps consume no args; bracket-index
// consumes 1; bracket-slice consumes 3 (start, stop, step).
static PyObject* pybinding__mlc_ifile_walk(PyObject* self, PyObject* args) { MAYFAIL
    long long handle_ll;
    const char* path;
    PyObject* args_list;
    Schema* schema = NULL;
    void* voidstar = NULL;
    mlc_ifile_walk_arg* packed = NULL;

    PARSE_ARGS_OR_ABORT(args, "O&LsO", py_schema_arg, &schema, &handle_ll, &path, &args_list);
    if (!PyList_Check(args_list)) {
        PyRAISE("mlc_ifile_walk: args must be a list");
    }
    Py_ssize_t n = PyList_GET_SIZE(args_list);
    if (n > 0) {
        packed = (mlc_ifile_walk_arg*)calloc((size_t)n, sizeof(mlc_ifile_walk_arg));
        if (packed == NULL) PyINTERNAL_ABORT("mlc_ifile_walk: alloc failed (OOM)");
        for (Py_ssize_t i = 0; i < n; i++) {
            PyObject* a = PyList_GET_ITEM(args_list, i);
            if (a == Py_None) {
                packed[i].has = 0;
                packed[i].value = 0;
            } else {
                long long v = PyLong_AsLongLong(a);
                if (PyErr_Occurred()) {
                    free(packed); packed = NULL;
                    PyRAISE("mlc_ifile_walk: arg must be int or None");
                }
                packed[i].has = 1;
                packed[i].value = (int64_t)v;
            }
        }
    }
    voidstar = PyTRY(mlc_ifile_walk,
                     (int64_t)handle_ll,
                     path,
                     packed,
                     (uint64_t)n);
    free(packed); packed = NULL;
    if (voidstar == NULL) {
        Py_RETURN_NONE;
    }
    {
        // Any view of the block holds it through its owner; the block's own
        // reference is released as soon as the value is read.
        PyObject* obj = from_voidstar_owned(schema, voidstar);
        {
            char* shfree_errmsg = NULL;
            shfree(voidstar, &shfree_errmsg);
            free(shfree_errmsg);
        }
        if (obj == NULL) {
            return NULL;
        }
        return obj;
    }
error:
    free(packed);
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

static PyObject* pybinding__mlc_ifile_length(PyObject* self, PyObject* args) { MAYFAIL
    long long handle_ll;
    PARSE_ARGS_OR_ABORT(args, "L", &handle_ll);
    int64_t n = PyTRY(mlc_ifile_length, (int64_t)handle_ll);
    return PyLong_FromLongLong((long long)n);
error:
    return NULL;
}

// _mlc_next(schema, handle) -> Python list of materialised elements.
// Mirrors _mlc_ifile_walk's shfree-deferred pattern so from_voidstar
// can produce numpy views that outlive this call.
static PyObject* pybinding__mlc_next(PyObject* self, PyObject* args) { MAYFAIL
    long long handle_ll;
    Schema* schema = NULL;
    void* voidstar = NULL;
    PARSE_ARGS_OR_ABORT(args, "O&L", py_schema_arg, &schema, &handle_ll);
    PyTRY_NOGIL(voidstar, mlc_next, (int64_t)handle_ll);
    if (voidstar == NULL) {
        Py_RETURN_NONE;
    }
    {
        // Any view of the block holds it through its owner; the block's own
        // reference is released as soon as the value is read.
        PyObject* obj = from_voidstar_owned(schema, voidstar);
        {
            char* shfree_errmsg = NULL;
            shfree(voidstar, &shfree_errmsg);
            free(shfree_errmsg);
        }
        if (obj == NULL) {
            return NULL;
        }
        return obj;
    }
error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

// _mlc_stream_layout(schema, handle) -> list of (element_offset,
// element_count, uncompressed_size) tuples. Mirrors _mlc_next's
// shfree-deferred pattern.
static PyObject* pybinding__mlc_stream_layout(PyObject* self, PyObject* args) { MAYFAIL
    long long handle_ll;
    Schema* schema = NULL;
    void* voidstar = NULL;
    PARSE_ARGS_OR_ABORT(args, "O&L", py_schema_arg, &schema, &handle_ll);
    voidstar = PyTRY(mlc_stream_layout, (int64_t)handle_ll);
    if (voidstar == NULL) {
        Py_RETURN_NONE;
    }
    {
        // Any view of the block holds it through its owner; the block's own
        // reference is released as soon as the value is read.
        PyObject* obj = from_voidstar_owned(schema, voidstar);
        {
            char* shfree_errmsg = NULL;
            shfree(voidstar, &shfree_errmsg);
            free(shfree_errmsg);
        }
        if (obj == NULL) {
            return NULL;
        }
        return obj;
    }
error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

static PyObject* pybinding__mlc_stream(PyObject* self, PyObject* args) { MAYFAIL
    long long ifile_handle_ll;
    PARSE_ARGS_OR_ABORT(args, "L", &ifile_handle_ll);
    int64_t h = PyTRY(mlc_stream, (int64_t)ifile_handle_ll);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

// _mlc_open_ostream(schema, path) -> handle
static PyObject* pybinding__mlc_open_ostream(PyObject* self, PyObject* args) { MAYFAIL
    Schema* schema = NULL;
    const char* path;
    PARSE_ARGS_OR_ABORT(args, "O&s", py_schema_arg, &schema, &path);
    int64_t h = PyTRY(mlc_open_ostream, schema, path);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

// _mlc_open_istream(schema, path) -> handle
static PyObject* pybinding__mlc_open_istream(PyObject* self, PyObject* args) { MAYFAIL
    Schema* schema = NULL;
    const char* path;
    PARSE_ARGS_OR_ABORT(args, "O&s", py_schema_arg, &schema, &path);
    int64_t h = 0;
    PyTRY_NOGIL(h, mlc_open_istream, schema, path);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

// _mlc_open_stdin/stdout/stderr(schema) -> handle
// Nullary intrinsics that bind stdio to a typed stream handle. The
// nexus is the sole owner of fd 0/1/2; these register a slot in the
// SHM registry and route @next / @write through the pool-nexus RPC.
static PyObject* pybinding__mlc_open_stdin(PyObject* self, PyObject* args) { MAYFAIL
    Schema* schema = NULL;
    PARSE_ARGS_OR_ABORT(args, "O&", py_schema_arg, &schema);
    int64_t h = 0;
    PyTRY_NOGIL(h, mlc_open_stdin, schema);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

static PyObject* pybinding__mlc_open_stdout(PyObject* self, PyObject* args) { MAYFAIL
    Schema* schema = NULL;
    PARSE_ARGS_OR_ABORT(args, "O&", py_schema_arg, &schema);
    int64_t h = 0;
    PyTRY_NOGIL(h, mlc_open_stdout, schema);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

static PyObject* pybinding__mlc_open_stderr(PyObject* self, PyObject* args) { MAYFAIL
    Schema* schema = NULL;
    PARSE_ARGS_OR_ABORT(args, "O&", py_schema_arg, &schema);
    int64_t h = 0;
    PyTRY_NOGIL(h, mlc_open_stderr, schema);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

// The result of an mlc_write_* call: 0, or -1 with a Python error set.
static int py_stream_result(int32_t rc, char* err) {
    if (rc == MLC_RESULT_PIPE_CLOSED) {
        free(err);
        PyErr_SetString(PyMorlocPipeClosed, PIPE_CLOSED_MESSAGE);
        return -1;
    }
    if (err != NULL) {
        PyErr_SetString(PyExc_RuntimeError, err);
        free(err);
        return -1;
    }
    if (rc != 0) {
        PyErr_SetString(PyMorlocInternalError, "an in-place @write call failed without a reason");
        return -1;
    }
    return 0;
}

// Whether an Int element is written as its slot alone (one limb).
// 1 or 0, or -1 with a Python error set.
static int py_int_inline(PyObject* obj) {
    if (!PyLong_Check(obj)) return 1; // the write pass reports the type
    ssize_t limbs = py_int_limbs(obj);
    return limbs < 0 ? -1 : limbs == 1;
}

// SLOT-37: before the first wait, a shallow copy of the batch's list
// replaces it, so that a batch is one state of its list. 0, or -1 with a
// Python error set.
static int py_snapshot(PyObject** list, PyObject** snapshot) {
    if (*snapshot != NULL) return 0;
    *snapshot = PyList_GetSlice(*list, 0, PyList_GET_SIZE(*list));
    if (*snapshot == NULL) return -1;
    *list = *snapshot;
    return 0;
}

// SLOT-37: wait, with the GIL released, for the queue room a placement
// lacked. 0, or -1 with a Python error set (the batch is then aborted).
static int py_write_wait(const uint8_t* reached) {
    char* err = NULL;
    int32_t rc;
    Py_BEGIN_ALLOW_THREADS
    rc = mlc_write_wait(reached, &err);
    Py_END_ALLOW_THREADS
    return py_stream_result(rc, err);
}

// Size one element with the batch's walk. -1 with a Python error set.
static ssize_t py_size_element(py_walk_t* w, const Schema* elem, PyObject* obj) {
    w->total = 0;
    if (py_size_child(w, elem, obj, 0) != 0) return -1;
    for (;;) {
        int r = py_next(w);
        if (r < 0) return -1;
        if (r == 0) return w->total;
        if (w->cur.inline_slot) w->total -= (ssize_t)w->cur.schema->width;
        if (py_size_step(w, w->cur.schema, w->cur.obj, w->cur.idx) != 0) return -1;
    }
}

// Whether a buffer's item format holds the wire number `t` byte for byte:
// native or little-endian order, the same kind and width.
static int py_format_holds(const char* format, Py_ssize_t itemsize, morloc_serial_type t) {
    const char* f = format == NULL ? "B" : format;
    if (*f == '@' || *f == '=' || *f == '<') f++;
    if (f[0] == '\0' || f[1] != '\0') return 0;
    const char c = f[0];
    const int is_signed = c == 'b' || c == 'h' || c == 'i' || c == 'l' || c == 'q';
    const int is_unsigned = c == 'B' || c == 'H' || c == 'I' || c == 'L' || c == 'Q';
    switch (t) {
        case MORLOC_SINT8: return is_signed && itemsize == 1;
        case MORLOC_SINT16: return is_signed && itemsize == 2;
        case MORLOC_SINT32: return is_signed && itemsize == 4;
        case MORLOC_SINT64: return is_signed && itemsize == 8;
        case MORLOC_UINT8: return is_unsigned && itemsize == 1;
        case MORLOC_UINT16: return is_unsigned && itemsize == 2;
        case MORLOC_UINT32: return is_unsigned && itemsize == 4;
        case MORLOC_UINT64: return is_unsigned && itemsize == 8;
        case MORLOC_FLOAT32: return c == 'f' && itemsize == 4;
        case MORLOC_FLOAT64: return c == 'd' && itemsize == 8;
        case MORLOC_NIL:
        case MORLOC_BOOL:
        case MORLOC_STRING:
        case MORLOC_ARRAY:
        case MORLOC_TUPLE:
        case MORLOC_MAP:
        case MORLOC_OPTIONAL:
        case MORLOC_INT:
        case MORLOC_TABLE:
        case MORLOC_ALPHABET:
        case MORLOC_RECUR:
        case MORLOC_IFILE:
        case MORLOC_OSTREAM:
        case MORLOC_ISTREAM:
        case MORLOC_ENUM:
        case MORLOC_VARIANT:
        default: return 0;
    }
}

// SLOT-36: write `x` as a leaf the runtime writes whole when it is one: a
// str (known UTF-8) or a bytes or bytearray for a Str, or a bytes,
// bytearray or one-dimensional C-contiguous ndarray whose items are exactly
// the element's wire numbers, with the GIL held (SLOT-37). 1 when written,
// 0 when `x` is not such a leaf, 2 when the placement would wait, -1 with a
// Python error set (a Str that is not text has aborted the batch).
static int py_place_leaf(const Schema* elem, PyObject* x, const uint8_t** reached) {
    const uint8_t* src = NULL;
    Py_ssize_t n = 0;
    uint32_t flags = 0;
    Py_buffer view;
    int have_view = 0;
    if (elem->type == MORLOC_STRING) {
        if (PyUnicode_Check(x)) {
            src = (const uint8_t*)PyUnicode_AsUTF8AndSize(x, &n);
            if (src == NULL) {
                // A lone surrogate: the walk reports it.
                PyErr_Clear();
                return 0;
            }
            flags = MLC_PLACE_VALID_TEXT;
        } else if (PyBytes_Check(x) || PyByteArray_Check(x)) {
            if (PyObject_GetBuffer(x, &view, PyBUF_SIMPLE) != 0) return -1;
            have_view = 1;
            src = (const uint8_t*)view.buf;
            n = view.len;
        } else {
            return 0;
        }
    } else if (elem->type == MORLOC_ARRAY) {
        const Schema* p = elem->parameters[0];
        // Only what the walk takes as a list (py_check_list_value): a bytes,
        // a bytearray, or a one-dimensional ndarray; anything else the walk
        // takes or refuses.
        int nd = PyBytes_Check(x) || PyByteArray_Check(x) ? 1 : py_is_ndarray(x);
        if (nd < 0) return -1;
        if (nd != 1) return 0;
        if (PyObject_GetBuffer(x, &view, PyBUF_C_CONTIGUOUS | PyBUF_FORMAT) != 0) {
            PyErr_Clear();
            return 0;
        }
        have_view = 1;
        if (view.ndim != 1 || view.itemsize != (Py_ssize_t)p->width || !py_format_holds(view.format, view.itemsize, p->type)) {
            PyBuffer_Release(&view);
            return 0;
        }
        src = (const uint8_t*)view.buf;
        n = view.len / view.itemsize;
    } else {
        return 0;
    }
    const uint8_t* end = NULL;
    int64_t bad = -1;
    char* err = NULL;
    int32_t rc = mlc_write_place_bytes(src, (uint64_t)n, flags, *reached, &end, &bad, &err);
    if (have_view) PyBuffer_Release(&view);
    if (rc == MLC_WRITE_WOULD_BLOCK) return 2;
    if (rc == MLC_WRITE_NOT_TEXT) {
        free(err);
        PyErr_Format(PyExc_RuntimeError, "Python produced a Str that is not valid UTF-8 (byte %lld of %zd)", (long long)bad, n);
        return -1;
    }
    if (py_stream_result(rc, err) != 0) return -1;
    *reached = end;
    return 1;
}

// SLOT-36, SLOT-37: write a list batch in place in an output file's
// buffer. 1 when written, 0 when the stream takes a voidstar copy, -1 with
// a Python error set.
static int py_write_in_place(const Schema* schema, long long level, PyObject* list, int64_t handle) {
    const Schema* elem = schema->parameters[0];
    if (elem->type == MORLOC_TABLE) return 0;
    if (mlc_write_open()) {
        PyErr_SetString(PyExc_RuntimeError,
            "@write: a batch is already being written on this thread (a @write from code run while encoding one)");
        return -1;
    }
    char* err = NULL;
    int32_t rc;
    Py_BEGIN_ALLOW_THREADS
    rc = mlc_write_begin(level, handle, MLC_WRITE_NOWAIT, &err);
    Py_END_ALLOW_THREADS
    if (rc == MLC_WRITE_FALLBACK) return 0;
    if (py_stream_result(rc, err) != 0) return -1;

    py_walk_t w;
    py_walk_init(&w, elem);
    void* cursor = NULL;
    w.cursor = &cursor;
    const uint8_t* reached = NULL;
    const size_t width = elem->width;
    const int run = (elem->fixed_width || elem->type == MORLOC_INT) && width > 0;
    PyObject* x = NULL;
    // The list as it was at the first wait, which other threads may change.
    PyObject* snapshot = NULL;
    // The end of the stretch of inline Ints found at the last scan.
    Py_ssize_t stretch_end = 0;
    for (Py_ssize_t i = 0; i < PyList_GET_SIZE(list);) {
        int inline_int = 1;
        if (run && elem->type == MORLOC_INT && i >= stretch_end) {
            stretch_end = i;
            while (stretch_end < PyList_GET_SIZE(list)) {
                int in = py_int_inline(PyList_GET_ITEM(list, stretch_end));
                if (in < 0) goto error;
                if (!in) break;
                stretch_end++;
            }
            inline_int = stretch_end > i;
        }
        if (run && inline_int) {
            // The stretch from i that the run may take.
            Py_ssize_t k = (elem->type == MORLOC_INT ? stretch_end : PyList_GET_SIZE(list)) - i;
            if (k < 1) k = 1;
            uint8_t* slots = NULL;
            uint64_t placed = 0;
            rc = mlc_write_place_run((uint64_t)k, reached, &slots, &placed, &err);
            if (rc == MLC_WRITE_WOULD_BLOCK) {
                if (py_snapshot(&list, &snapshot) != 0 || py_write_wait(reached) != 0) goto error;
                stretch_end = i;
                continue;
            }
            if (py_stream_result(rc, err) != 0) goto error;
            w.base = NULL;
            w.origin = NULL;
            w.end = NULL;
            for (uint64_t j = 0; j < placed; j++) {
                if (i + (Py_ssize_t)j >= PyList_GET_SIZE(list)) { py_vanished(); goto error; }
                x = PyList_GET_ITEM(list, i + (Py_ssize_t)j);
                Py_INCREF(x);
                if (py_write_child(&w, elem, slots + j * width, x) != 0) goto error;
                if (py_write_run(&w) != 0) goto error;
                Py_CLEAR(x);
                Py_CLEAR(w.keep);
            }
            reached = slots + placed * width;
            i += (Py_ssize_t)placed;
            continue;
        }
        if (i >= PyList_GET_SIZE(list)) { py_vanished(); goto error; }
        x = PyList_GET_ITEM(list, i);
        Py_INCREF(x);
        int leaf = py_place_leaf(elem, x, &reached);
        if (leaf < 0) goto error;
        if (leaf == 2) {
            Py_CLEAR(x);
            if (py_snapshot(&list, &snapshot) != 0 || py_write_wait(reached) != 0) goto error;
            stretch_end = i;
            continue;
        }
        if (leaf == 1) {
            Py_CLEAR(x);
            i++;
            continue;
        }
        ssize_t size = py_size_element(&w, elem, x);
        if (size < 0) goto error;
        mlc_room_t room;
        rc = mlc_write_place((uint64_t)size, reached, &room, &err);
        if (rc == MLC_WRITE_WOULD_BLOCK) {
            Py_CLEAR(x);
            Py_CLEAR(w.keep);
            if (py_snapshot(&list, &snapshot) != 0 || py_write_wait(reached) != 0) goto error;
            stretch_end = i;
            continue;
        }
        if (py_stream_result(rc, err) != 0) goto error;
        cursor = room.data;
        w.end = room.end;
        w.base = (char*)room.base;
        w.origin = (char*)room.origin;
        if (py_write_child(&w, elem, room.slot, x) != 0) goto error;
        if (py_write_run(&w) != 0) goto error;
        reached = (const uint8_t*)cursor;
        Py_CLEAR(x);
        Py_CLEAR(w.keep);
        i++;
    }
    py_walk_free(&w);
    Py_XDECREF(snapshot);
    Py_BEGIN_ALLOW_THREADS
    rc = mlc_write_commit(reached, &err);
    Py_END_ALLOW_THREADS
    if (py_stream_result(rc, err) != 0) return -1;
    return 1;
error:
    Py_XDECREF(x);
    Py_XDECREF(snapshot);
    py_walk_free(&w);
    // SLOT-37: the abort runs the closes deferred during the batch.
    Py_BEGIN_ALLOW_THREADS
    mlc_write_abort();
    Py_END_ALLOW_THREADS
    return -1;
}

// _mlc_write(schema, level, value_obj, handle) -> None
// A list batch to an output file is written in place; any other value or
// stream takes a voidstar copy, which the runtime lays out.
static PyObject* pybinding__mlc_write(PyObject* self, PyObject* args) { MAYFAIL
    long long level_ll;
    PyObject* value_obj;
    long long handle_ll;
    Schema* schema = NULL;
    void* voidstar = NULL;
    PARSE_ARGS_OR_ABORT(args, "O&LOL", py_schema_arg, &schema, &level_ll, &value_obj, &handle_ll);
    if (schema->type == MORLOC_ARRAY && PyList_Check(value_obj)) {
        int placed = py_write_in_place(schema, level_ll, value_obj, (int64_t)handle_ll);
        if (placed < 0) goto error;
        if (placed == 1) {
            Py_RETURN_NONE;
        }
    }
    ssize_t bytes = get_shm_size(schema, value_obj);
    if (bytes < 0) { goto error; }
    voidstar = PyTRY(shmalloc, (size_t)bytes);
    void* cursor = (uint8_t*)voidstar + schema->width;
    if (to_voidstar_inner(voidstar, &cursor, (uint8_t*)voidstar + bytes, schema, value_obj) != 0) {
        goto error;
    }
    {
        int32_t rc_ = 0;
        PyTRY_NOGIL(rc_, mlc_write, level_ll, (int64_t)handle_ll, voidstar);
        if (rc_ == MLC_RESULT_PIPE_CLOSED) {
            PyErr_SetString(PyMorlocPipeClosed, PIPE_CLOSED_MESSAGE);
            goto error;
        }
    }
    {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    Py_RETURN_NONE;
error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

// _mlc_append(schema, path) -> handle
static PyObject* pybinding__mlc_append(PyObject* self, PyObject* args) { MAYFAIL
    Schema* schema = NULL;
    const char* path;
    PARSE_ARGS_OR_ABORT(args, "O&s", py_schema_arg, &schema, &path);
    int64_t h = PyTRY(mlc_append, schema, path);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

// _mlc_concat(paths_list, dest) -> None
static PyObject* pybinding__mlc_concat(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* paths_list;
    const char* dest;
    PARSE_ARGS_OR_ABORT(args, "Os", &paths_list, &dest);
    if (!PyList_Check(paths_list)) {
        PyRAISE("mlc_concat: paths must be a list");
    }
    Py_ssize_t n = PyList_GET_SIZE(paths_list);
    const char** raw = NULL;
    if (n > 0) {
        raw = (const char**)malloc((size_t)n * sizeof(char*));
        if (!raw) PyINTERNAL_ABORT("mlc_concat: out of memory");
        for (Py_ssize_t i = 0; i < n; i++) {
            PyObject* p = PyList_GET_ITEM(paths_list, i);
            if (!PyUnicode_Check(p)) {
                free(raw);
                PyRAISE("mlc_concat: paths[%zd] is not a string", i);
            }
            raw[i] = PyUnicode_AsUTF8(p);
        }
    }
    int rc;
    {
        char* child_errmsg_ = NULL;
        rc = mlc_concat(raw, (size_t)n, dest, &child_errmsg_);
        if (child_errmsg_ != NULL) {
            free(raw);
            PyErr_Format(PyExc_RuntimeError, "mlc_concat: %s", child_errmsg_);
            free(child_errmsg_);
            goto error;
        }
    }
    free(raw);
    if (rc != 0) {
        PyINTERNAL_ABORT("mlc_concat: failed with no errmsg (libmorloc contract violation)");
    }
    Py_RETURN_NONE;
error:
    return NULL;
}

// mlc_open_channel(schema) -> handle. A channel is one handle for both
// ends: a streamed @parse argument's producer writes it, its reader reads it.
static PyObject* pybinding__mlc_open_channel(PyObject* self, PyObject* args) { MAYFAIL
    Schema* schema = NULL;
    PARSE_ARGS_OR_ABORT(args, "O&", py_schema_arg, &schema);
    int64_t h = PyTRY(mlc_open_channel, schema);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}


// mlc_settle(handle) -> None. Release the channel; raises the producer's
// failure, unchanged, if a reader was handed it.
static PyObject* pybinding__mlc_settle(PyObject* self, PyObject* args) { MAYFAIL
    long long handle_ll;
    PARSE_ARGS_OR_ABORT(args, "L", &handle_ll);
    mlc_settle((int64_t)handle_ll, &child_errmsg_);
    if (child_errmsg_ != NULL) {
        PyErr_SetString(PyMorlocException, child_errmsg_);
        free(child_errmsg_);
        return NULL;
    }
    Py_RETURN_NONE;
error:
    return NULL;
}

// mlc_spawn(socket_path, mid, packets, handle) -> None. Send the call
// without waiting for it; its outcome is recorded on the channel.
static PyObject* pybinding__mlc_spawn(PyObject* self, PyObject* args) { MAYFAIL
    const char* socket_path;
    int mid;
    PyObject* py_args;
    long long handle_ll;
    const uint8_t** arg_packets = NULL;
    PARSE_ARGS_OR_ABORT(args, "siOL", &socket_path, &mid, &py_args, &handle_ll);
    if (!PyList_Check(py_args)) {
        PyRAISE("mlc_spawn: packets must be a list");
    }
    Py_ssize_t nargs = PyList_GET_SIZE(py_args);
    arg_packets = (const uint8_t**)calloc(nargs > 0 ? nargs : 1, sizeof(uint8_t*));
    if (!arg_packets) PyINTERNAL_ABORT("mlc_spawn: out of memory");
    for (Py_ssize_t i = 0; i < nargs; i++) {
        PyObject* item = PyList_GET_ITEM(py_args, i);
        if (!PyBytes_Check(item)) {
            free(arg_packets);
            PyRAISE("mlc_spawn: every packet must be bytes");
        }
        arg_packets[i] = (const uint8_t*)PyBytes_AS_STRING(item);
    }
    {
        bool ok_ = false;
        Py_BEGIN_ALLOW_THREADS
        ok_ = mlc_spawn(socket_path, (uint32_t)mid, arg_packets, (size_t)nargs, (int64_t)handle_ll, &child_errmsg_);
        Py_END_ALLOW_THREADS
        (void)ok_;
    }
    free(arg_packets);
    if (child_errmsg_ != NULL) {
        morloc_exit_if_shared_memory_lost(child_errmsg_);
        PyErr_Format(PyMorlocInternalError, "morloc internal error (Py pool, %s:%d in %s):\n%s", __FILE__, __LINE__, __func__, child_errmsg_);
        free(child_errmsg_);
        return NULL;
    }
    Py_RETURN_NONE;
error:
    return NULL;
}

// _mlc_flush(handle) -> None. Force the OStream's SHM buffer to
// flush as a sub-packet now (instead of waiting for full / @close).
static PyObject* pybinding__mlc_flush(PyObject* self, PyObject* args) { MAYFAIL
    long long handle_ll;
    PARSE_ARGS_OR_ABORT(args, "L", &handle_ll);
    int32_t rc_ = 0;
    PyTRY_NOGIL(rc_, mlc_flush, (int64_t)handle_ll);
    if (rc_ == MLC_RESULT_PIPE_CLOSED) {
        PyErr_SetString(PyMorlocPipeClosed, PIPE_CLOSED_MESSAGE);
        goto error;
    }
    Py_RETURN_NONE;
error:
    return NULL;
}

// mlc_tell() -> int. Elements written to the @stdout OStream so far (0 when
// no @stdout is open).
static PyObject* pybinding__mlc_tell(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    char* errmsg = NULL;
    uint64_t n = mlc_tell(&errmsg);
    if (errmsg != NULL) {
        PyErr_SetString(PyExc_RuntimeError, errmsg);
        free(errmsg);
        return NULL;
    }
    return PyLong_FromUnsignedLongLong((unsigned long long)n);
}

// mlc_tmpfile() -> str. Create a temp file (removed when the pool call ends)
// and return its path.
static PyObject* pybinding__mlc_tmpfile(PyObject* self, PyObject* args) { MAYFAIL
    (void)self; (void)args;
    char* path = PyTRY(mlc_tmpfile);
    PyObject* result = PyUnicode_FromString(path);
    free(path);
    return result;
error:
    return NULL;
}

// mlc_unlink_tmp(path) -> None. Unlink a registered temp file; errors if the
// path was not created by mlc_tmpfile in this call.
static PyObject* pybinding__mlc_unlink_tmp(PyObject* self, PyObject* args) { MAYFAIL
    const char* path;
    PARSE_ARGS_OR_ABORT(args, "s", &path);
    PyTRY(mlc_unlink_tmp, path);
    Py_RETURN_NONE;
error:
    return NULL;
}

// mlc_replay(schema, handle, fn) -> None. Call `fn` on every frame
// (sub-packet) of the stream, in order, each as the list it holds. An empty
// frame is an empty list; only the end of the stream stops the loop.
static PyObject* pybinding__mlc_replay(PyObject* self, PyObject* args) { MAYFAIL
    long long handle_ll;
    PyObject* fn;
    Schema* schema = NULL;
    PARSE_ARGS_OR_ABORT(args, "O&LO", py_schema_arg, &schema, &handle_ll, &fn);
    while (1) {
        int32_t eof = 0;
        void* voidstar = PyTRY(mlc_next_frame, (int64_t)handle_ll, &eof);
        if (eof) break;
        // Any view of the block holds it through its owner; the block's own
        // reference is released as soon as the value is read.
        PyObject* frame = from_voidstar_owned(schema, voidstar);
        {
            char* shfree_errmsg = NULL;
            shfree(voidstar, &shfree_errmsg);
            free(shfree_errmsg);
        }
        if (frame == NULL) {
            goto error;
        }
        PyObject* r = PyObject_CallFunctionObjArgs(fn, frame, NULL);
        Py_DECREF(frame);
        if (r == NULL) goto error;
        Py_DECREF(r);
    }
    Py_RETURN_NONE;
error:
    return NULL;
}

// -- Native gathers (model/runtime/side.md) ------------------------------
// A gather keeps the batches put into it in one Python list. Each batch is
// first given the form @load would give it (NATIVE-9): a batch already in
// that form is kept as it is, and any other is packed and decoded.

#define PY_GATHER_DEPTH 64

static int py_int_in(PyObject* x, long long lo, unsigned long long hi) {
#if PY_VERSION_HEX >= 0x030C0000
    if (PyUnstable_Long_IsCompact((PyLongObject*)x)) {
        Py_ssize_t c = PyUnstable_Long_CompactValue((PyLongObject*)x);
        return c >= lo && (c < 0 || (unsigned long long)c <= hi);
    }
#endif
    int overflow = 0;
    long long v = PyLong_AsLongLongAndOverflow(x, &overflow);
    if (overflow > 0) {
        if (hi < ULLONG_MAX) return 0;
        unsigned long long u = PyLong_AsUnsignedLongLong(x);
        if (u == (unsigned long long)-1 && PyErr_Occurred()) { PyErr_Clear(); return 0; }
        return 1;
    }
    if (overflow < 0) return 0;
    if (v == -1 && PyErr_Occurred()) { PyErr_Clear(); return 0; }
    if (v < lo) return 0;
    return v < 0 || (unsigned long long)v <= hi;
}

// 1 when `x` is exactly what decoding a value of `schema` gives, 0 when it
// is not (it may still encode).
static int py_exact(const Schema* schema, PyObject* x, int depth) {
    if (depth > PY_GATHER_DEPTH) return 0;
    if (schema->hint != NULL
        && !(schema->type == MORLOC_ARRAY && strcmp(schema->hint, "list") == 0)
        && !(schema->type == MORLOC_MAP && strcmp(schema->hint, "dict") == 0)) return 0;
    switch (schema->type) {
        case MORLOC_NIL: return x == Py_None;
        case MORLOC_BOOL: return PyBool_Check(x);
        case MORLOC_SINT8: return PyLong_CheckExact(x) && py_int_in(x, INT8_MIN, INT8_MAX);
        case MORLOC_SINT16: return PyLong_CheckExact(x) && py_int_in(x, INT16_MIN, INT16_MAX);
        case MORLOC_SINT32: return PyLong_CheckExact(x) && py_int_in(x, INT32_MIN, INT32_MAX);
        case MORLOC_SINT64: return PyLong_CheckExact(x) && py_int_in(x, INT64_MIN, INT64_MAX);
        case MORLOC_UINT8: return PyLong_CheckExact(x) && py_int_in(x, 0, UINT8_MAX);
        case MORLOC_UINT16: return PyLong_CheckExact(x) && py_int_in(x, 0, UINT16_MAX);
        case MORLOC_UINT32: return PyLong_CheckExact(x) && py_int_in(x, 0, UINT32_MAX);
        case MORLOC_UINT64: return PyLong_CheckExact(x) && py_int_in(x, 0, UINT64_MAX);
        case MORLOC_INT: return PyLong_CheckExact(x);
        case MORLOC_FLOAT64: return PyFloat_CheckExact(x);
        case MORLOC_FLOAT32: {
            if (!PyFloat_CheckExact(x)) return 0;
            double d = PyFloat_AS_DOUBLE(x);
            return d != d || isinf(d) || (fabs(d) <= FLT_MAX && (double)(float)d == d);
        }
        case MORLOC_STRING: {
            if (!PyUnicode_CheckExact(x)) return 0;
            int kind = PyUnicode_KIND(x);
            if (kind == PyUnicode_1BYTE_KIND) return 1;
            const void* data = PyUnicode_DATA(x);
            Py_ssize_t n = PyUnicode_GET_LENGTH(x);
            for (Py_ssize_t i = 0; i < n; i++) {
                Py_UCS4 c = PyUnicode_READ(kind, data, i);
                if (c >= 0xD800 && c <= 0xDFFF) return 0;
            }
            return 1;
        }
        case MORLOC_ARRAY: {
            if (!PyList_CheckExact(x)) return 0;
            const Schema* e = schema->parameters[0];
            Py_ssize_t n = PyList_GET_SIZE(x);
            for (Py_ssize_t i = 0; i < n; i++) {
                if (!py_exact(e, PyList_GET_ITEM(x, i), depth + 1)) return 0;
            }
            return 1;
        }
        case MORLOC_TUPLE: {
            if (!PyTuple_CheckExact(x) || (size_t)PyTuple_GET_SIZE(x) != schema->size) return 0;
            for (size_t i = 0; i < schema->size; i++) {
                if (!py_exact(schema->parameters[i], PyTuple_GET_ITEM(x, (Py_ssize_t)i), depth + 1)) return 0;
            }
            return 1;
        }
        case MORLOC_MAP: {
            if (!PyDict_CheckExact(x) || (size_t)PyDict_GET_SIZE(x) != schema->size) return 0;
            Py_ssize_t pos = 0;
            PyObject* k;
            PyObject* v;
            for (size_t i = 0; i < schema->size; i++) {
                if (!PyDict_Next(x, &pos, &k, &v)) return 0;
                if (!PyUnicode_CheckExact(k) || PyUnicode_CompareWithASCIIString(k, schema->keys[i]) != 0) return 0;
                if (!py_exact(schema->parameters[i], v, depth + 1)) return 0;
            }
            return 1;
        }
        case MORLOC_OPTIONAL:
            return x == Py_None || py_exact(schema->parameters[0], x, depth + 1);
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
}

// mlc_gather_new(acc) -> handle. `acc` is the list batches are added to
// (SIDE-5).
static PyObject* pybinding__mlc_gather_new(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* acc;
    PARSE_ARGS_OR_ABORT(args, "O!", &PyList_Type, &acc);
    int64_t h = PyTRY(mlc_side_new, (void*)acc);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

typedef struct {
    PyObject* batch;
    int failed;
} py_gather_item_t;

// SIDE-5
static void py_gather_append(void* container, void* item) {
    py_gather_item_t* it = (py_gather_item_t*)item;
    PyObject* acc = (PyObject*)container;
    Py_ssize_t n = PyList_GET_SIZE(acc);
    if (PyList_SetSlice(acc, n, n, it->batch) != 0) it->failed = 1;
}

// The batch in the form @load would give it: itself when it is already in
// that form, else packed and decoded.
static PyObject* py_gather_form(const Schema* schema, PyObject* batch) {
    if (py_exact(schema, batch, 0)) {
        Py_INCREF(batch);
        return batch;
    }
    void* voidstar = to_voidstar(schema, batch);
    if (voidstar == NULL) return NULL;
    PyObject* obj = from_voidstar_owned(schema, voidstar);
    char* shfree_errmsg = NULL;
    shfree(voidstar, &shfree_errmsg);
    free(shfree_errmsg);
    return obj;
}

// mlc_gather_put(handle, schema, batch) -> None. SIDE-4: a gather id puts
// to its record, a stream handle to its stream.
static PyObject* py_gather_put(PyObject* self, PyObject* args) { MAYFAIL
    long long h_ll;
    PyObject* schema_obj;
    Schema* schema = NULL;
    PyObject* batch;
    PyObject* formed = NULL;
    void* voidstar = NULL;
    PARSE_ARGS_OR_ABORT(args, "LOO", &h_ll, &schema_obj, &batch);
    if (!py_schema_arg(schema_obj, &schema)) goto error;
    if (h_ll >= 0) {
        PyObject* wargs = Py_BuildValue("(OLOL)", schema_obj, 0LL, batch, h_ll);
        if (wargs == NULL) goto error;
        PyObject* written = pybinding__mlc_write(self, wargs);
        Py_DECREF(wargs);
        return written;
    }
    int32_t r = PyTRY(mlc_side_route, (int64_t)h_ll);
    if (r == 1) {
        formed = py_gather_form(schema, batch);
        if (formed == NULL) goto error;
        py_gather_item_t item = {formed, 0};
        r = PyTRY(mlc_side_with_native, (int64_t)h_ll, 0, py_gather_append, (void*)&item);
        if (item.failed) goto error;
    }
    if (r == 0) {
        voidstar = to_voidstar(schema, batch);
        PyTRACE(voidstar == NULL)
        PyTRY(mlc_side_put, (int64_t)h_ll, schema, voidstar);
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
        voidstar = NULL;
    }
    Py_XDECREF(formed);
    Py_RETURN_NONE;
error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    Py_XDECREF(formed);
    return NULL;
}

// mlc_gather_take(handle, schema, acc) -> acc, with every batch forked
// children sent added after the native ones, in order.
static PyObject* pybinding__mlc_gather_take(PyObject* self, PyObject* args) { MAYFAIL
    long long h_ll;
    Schema* schema = NULL;
    PyObject* acc;
    void* reader = NULL;
    PARSE_ARGS_OR_ABORT(args, "LO&O!", &h_ll, py_schema_arg, &schema, &PyList_Type, &acc);
    reader = PyTRY(mlc_side_take, (int64_t)h_ll);
    while (1) {
        int32_t eof = 0;
        void* voidstar = PyTRY(mlc_side_next, reader, schema, &eof);
        if (eof) break;
        PyObject* batch = from_voidstar_owned(schema, voidstar);
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
        if (batch == NULL) goto error;
        Py_ssize_t n = PyList_GET_SIZE(acc);
        int rc = PyList_SetSlice(acc, n, n, batch);
        Py_DECREF(batch);
        if (rc != 0) goto error;
    }
    mlc_side_reader_free(reader);
    Py_INCREF(acc);
    return acc;
error:
    if (reader) mlc_side_reader_free(reader);
    return NULL;
}

// mlc_side_drop(handle) -> None: end a gather without reading it.
static PyObject* pybinding__mlc_side_drop(PyObject* self, PyObject* args) {
    long long h_ll;
    if (!PyArg_ParseTuple(args, "L", &h_ll)) return NULL;
    mlc_side_drop((int64_t)h_ll);
    Py_RETURN_NONE;
}

// -- Native folds (model/runtime/fold.md) --------------------------------
// FOLD-1, FOLD-6

static void* py_fold_fresh(void* init) {
    Py_INCREF((PyObject*)init);
    return init;
}

static void py_fold_release(void** values, size_t n) {
    for (size_t i = 0; i < n; i++) Py_DECREF((PyObject*)values[i]);
    free(values);
}

// mlc_fold_new(init) -> handle. FOLD-6, FOLD-10
static PyObject* pybinding__mlc_fold_new(PyObject* self, PyObject* args) { MAYFAIL
    PyObject* init;
    PARSE_ARGS_OR_ABORT(args, "O", &init);
    int64_t h = PyTRY(mlc_fold_new, (void*)init, py_fold_fresh);
    return PyLong_FromLongLong((long long)h);
error:
    return NULL;
}

// mlc_fold_checkout(h) -> (True, value, fresh) with this thread's value
// (fresh: init itself, to be copied), or (False, None, False) for the side
// file.
static PyObject* pybinding__mlc_fold_checkout(PyObject* self, PyObject* args) { MAYFAIL
    long long h_ll;
    void* value = NULL;
    int32_t fresh = 0;
    PARSE_ARGS_OR_ABORT(args, "L", &h_ll);
    int32_t r = PyTRY(mlc_fold_checkout, (int64_t)h_ll, &value, &fresh);
    if (r == 0) return Py_BuildValue("(OOO)", Py_False, Py_None, Py_False);
    PyObject* out = Py_BuildValue("(OOO)", Py_True, (PyObject*)value, fresh ? Py_True : Py_False);
    Py_DECREF((PyObject*)value);
    return out;
error:
    return NULL;
}

// mlc_fold_store(h, value) -> None
static PyObject* pybinding__mlc_fold_store(PyObject* self, PyObject* args) { MAYFAIL
    long long h_ll;
    PyObject* value;
    PARSE_ARGS_OR_ABORT(args, "LO", &h_ll, &value);
    Py_INCREF(value);
    char* errmsg = NULL;
    if (mlc_fold_store((int64_t)h_ll, (void*)value, &errmsg) != 0) {
        Py_DECREF(value);
        PyErr_SetString(PyMorlocException, errmsg ? errmsg : "@fold: storing a step failed");
        free(errmsg);
        return NULL;
    }
    Py_RETURN_NONE;
error:
    return NULL;
}

// SIDE-12: a put that raised fails its sink, so a producer that catches the
// error cannot finish with the batch missing.
static void py_sink_failed_on_error(PyObject* args) {
    PyObject *type, *value, *tb;
    PyErr_Fetch(&type, &value, &tb);
    if (PyTuple_Check(args) && PyTuple_GET_SIZE(args) > 0) {
        long long h = PyLong_AsLongLong(PyTuple_GET_ITEM(args, 0));
        if (!(h == -1 && PyErr_Occurred())) mlc_sink_failed((int64_t)h);
        PyErr_Clear();
    }
    PyErr_Restore(type, value, tb);
}

static PyObject* pybinding__mlc_gather_put(PyObject* self, PyObject* args) {
    PyObject* r = py_gather_put(self, args);
    if (r == NULL) py_sink_failed_on_error(args);
    return r;
}

// FORK-17: exit_forked()
static PyObject* pybinding__exit_forked(PyObject* self, PyObject* args) {
    (void)self; (void)args;
    mlc_exit_forked();
    Py_RETURN_NONE;
}

// mlc_sink_failed(h) -> None
static PyObject* pybinding__mlc_sink_failed(PyObject* self, PyObject* args) {
    long long h_ll;
    if (!PyArg_ParseTuple(args, "L", &h_ll)) return NULL;
    mlc_sink_failed((int64_t)h_ll);
    Py_RETURN_NONE;
}

// mlc_fold_failed(h) -> None
static PyObject* pybinding__mlc_fold_failed(PyObject* self, PyObject* args) {
    long long h_ll;
    if (!PyArg_ParseTuple(args, "L", &h_ll)) return NULL;
    mlc_fold_failed((int64_t)h_ll);
    Py_RETURN_NONE;
}

// mlc_fold_take(h, schema, k) -> the stored values, after k is applied to
// each side batch in order. With a schema of None, a batch in the side
// file fails the take.
static PyObject* pybinding__mlc_fold_take(PyObject* self, PyObject* args) { MAYFAIL
    long long h_ll;
    PyObject* schema_obj;
    PyObject* k;
    Schema* schema = NULL;
    void* reader = NULL;
    void** values = NULL;
    size_t n = 0;
    PyObject* out = NULL;
    char* errmsg = NULL;
    PARSE_ARGS_OR_ABORT(args, "LOO", &h_ll, &schema_obj, &k);
    reader = mlc_fold_take((int64_t)h_ll, &values, &n, &errmsg);
    out = PyList_New((Py_ssize_t)n);
    if (out == NULL) {
        py_fold_release(values, n);
        free(errmsg);
        if (reader) mlc_side_reader_free(reader);
        return NULL;
    }
    for (size_t i = 0; i < n; i++) PyList_SET_ITEM(out, (Py_ssize_t)i, (PyObject*)values[i]);
    free(values);
    if (reader == NULL) {
        PyErr_SetString(PyMorlocException, errmsg ? errmsg : "@fold: the take failed");
        free(errmsg);
        Py_DECREF(out);
        return NULL;
    }
    if (schema_obj != Py_None && !py_schema_arg(schema_obj, &schema)) goto error;
    while (1) {
        int32_t eof = 0;
        void* voidstar = PyTRY(mlc_side_next, reader, schema, &eof);
        if (eof) break;
        PyObject* v = from_voidstar_owned(schema, voidstar);
        {
            char* shfree_errmsg = NULL;
            shfree(voidstar, &shfree_errmsg);
            free(shfree_errmsg);
        }
        if (v == NULL) goto error;
        PyObject* r = PyObject_CallFunctionObjArgs(k, v, NULL);
        Py_DECREF(v);
        if (r == NULL) goto error;
        Py_DECREF(r);
    }
    mlc_side_reader_free(reader);
    return out;
error:
    if (reader) mlc_side_reader_free(reader);
    Py_XDECREF(out);
    return NULL;
}

// mlc_fold_drop(h) -> None: end a fold unread.
static PyObject* pybinding__mlc_fold_drop(PyObject* self, PyObject* args) {
    long long h_ll;
    if (!PyArg_ParseTuple(args, "L", &h_ll)) return NULL;
    void** values = NULL;
    size_t n = 0;
    mlc_fold_drop((int64_t)h_ll, &values, &n);
    py_fold_release(values, n);
    Py_RETURN_NONE;
}

// mlc_side_put(id, schema, batch) -> None. A schema of None (no wire form)
// fails the fold (SIDE-10).
static PyObject* pybinding__mlc_side_put(PyObject* self, PyObject* args) { MAYFAIL
    long long id_ll;
    PyObject* schema_obj;
    PyObject* value_obj;
    Schema* schema = NULL;
    void* voidstar = NULL;
    PARSE_ARGS_OR_ABORT(args, "LOO", &id_ll, &schema_obj, &value_obj);
    if (schema_obj != Py_None) {
        if (!py_schema_arg(schema_obj, &schema)) goto error;
        voidstar = to_voidstar(schema, value_obj);
        PyTRACE(voidstar == NULL)
    }
    PyTRY(mlc_side_put, (int64_t)id_ll, schema, voidstar);
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    Py_RETURN_NONE;
error:
    if (voidstar) {
        char* shfree_errmsg = NULL;
        shfree(voidstar, &shfree_errmsg);
        free(shfree_errmsg);
    }
    return NULL;
}

static PyMethodDef Methods[] = {
    {"register_class", pybinding__register_class, METH_VARARGS, "Register a generated record class by its schema hint"},
    {"register_data", pybinding__register_data, METH_VARARGS, "Register a generated `data` type's classes by its schema hint"},
    {"log_next_id", pybinding__log_next_id, METH_NOARGS, "Allocate a fresh log call id"},
    {"log_emit", pybinding__log_emit, METH_VARARGS, "Emit a formatted log line via libmorloc"},
    {"bench_record", pybinding__bench_record, METH_VARARGS, "Record one benchmark timing via libmorloc"},
    {"pool_hash", pybinding__pool_hash, METH_NOARGS, "Return the pool's source fingerprint"},
    {"cache_lookup", pybinding__cache_lookup, METH_VARARGS, "Cache lookup; returns bytes or None"},
    {"cache_store", pybinding__cache_store, METH_VARARGS, "Atomically store packet bytes in cache"},
    {"cache_key_compute", pybinding__cache_key_compute, METH_VARARGS, "Compute cache key from midx + per-arg bytes"},
    {"cache_record_hit", pybinding__cache_record_hit, METH_NOARGS, "Increment the cache hit counter"},
    {"cache_record_miss", pybinding__cache_record_miss, METH_NOARGS, "Increment the cache miss counter"},
    {"cache_record_store", pybinding__cache_record_store, METH_NOARGS, "Increment the cache store counter"},
    {"set_fallback_dir", pybinding__set_fallback_dir, METH_VARARGS, "Set fallback directory for file-backed shared memory"},
    {"shinit", pybinding__shinit, METH_VARARGS, "Open the shared memory pool"},
    {"fork_generation", pybinding__fork_generation, METH_NOARGS, "This process's fork generation"},
    {"available_cpus", pybinding__available_cpus, METH_NOARGS, "The CPUs this process may run on, read at most once a second"},
    {"read_morloc_call_packet", pybinding__read_morloc_call_packet, METH_VARARGS, "Parse a morloc call packet"},
    {"send_reply", pybinding__send_reply, METH_VARARGS, "Send a dispatch's reply, releasing what the dispatch holds first"},
    // The name pools built by earlier compilers call.
    {"stream_from_client", pybinding__stream_from_client, METH_VARARGS, "Stream data from the client"},
    {"fork_pool_run", pybinding__fork_pool_run, METH_VARARGS, "Run this pool's coordinator and forked workers until the pool ends"},
    {"close_socket", pybinding__close_socket, METH_VARARGS, "Close the socket"},
    {"shm_live_bytes", pybinding__shm_live_bytes, METH_NOARGS, "Bytes of shared memory the program holds now (-1 unless MORLOC_SHM_STATS_PATH is set)"},
    {"shm_tracker_flush", pybinding__shm_tracker_flush, METH_NOARGS, "Free tracked SHM allocations from put_value calls"},
    {"release_packet_shm", pybinding__release_packet_shm, METH_VARARGS, "Release the SHM ref owned by a put_value-produced packet"},
    {"debug_record_frame", pybinding__debug_record_frame, METH_VARARGS, "Append a manifold's args to the debug-trace stack"},
    {"debug_drain_frames", pybinding__debug_drain_frames, METH_NOARGS, "Drain the debug-trace stack and return as a string, or None"},
    {"debug_flush_dispatch", pybinding__debug_flush_dispatch, METH_NOARGS, "Reset per-dispatch debug state (recursion counters etc.)"},
    {"reclaim_stdio_after_dispatch", pybinding__reclaim_stdio_after_dispatch, METH_NOARGS, "Reclaim any stdio claim this dispatch left open"},
    {"foreign_call", pybinding__foreign_call, METH_VARARGS, "Send a call packet to a foreign pool"},
    {"schema_table", pybinding__schema_table, METH_VARARGS, "Parse a pool's schema table once into schema objects"},
    {"get_value", pybinding__get_value, METH_VARARGS, "Convert a packet to a Python value"},
    {"put_value", pybinding__put_value, METH_VARARGS, "Convert a Python value to a packet"},
    {"is_ping", pybinding__is_ping, METH_VARARGS, "Packet is a ping"},
    {"exit_if_forked", pybinding__exit_if_forked, METH_NOARGS, "Exit if this process was forked during the current call"},
    {"exit_forked", pybinding__exit_forked, METH_NOARGS, "FORK-17"},
    {"is_local_call", pybinding__is_local_call, METH_VARARGS, "Packet is a local call"},
    {"is_remote_call", pybinding__is_remote_call, METH_VARARGS, "Packet is a remote call"},
    {"pong", pybinding__pong, METH_VARARGS, "Return a ping"},
    {"make_fail_packet", pybinding__make_fail_packet, METH_VARARGS, "Create a fail packet from an error message"},
    {"conversion_failed", pybinding__conversion_failed, METH_VARARGS, "Raise an exception as a failed conversion between languages"},
    {"note_conversion_failure", pybinding__note_conversion_failure, METH_VARARGS, "Record that a conversion failed since the request arrived"},
    {"quiet_conversions", pybinding__quiet_conversions, METH_VARARGS, "Whether this thread records no failed conversion; returns what it was"},
    {"make_pipe_closed_packet", pybinding__make_pipe_closed_packet, METH_VARARGS, "Create a fail packet for a closed downstream pipe"},
    {"remote_call", pybinding__remote_call, METH_VARARGS, "Make a call to a remote cluster"},
    {"mlc_hash", pybinding__mlc_hash, METH_VARARGS, "Hash a value using xxhash"},
    {"mlc_convert", pybinding__mlc_convert, METH_VARARGS, "Read a value as a type of the same layout"},
    {"mlc_compare", pybinding__mlc_compare, METH_VARARGS, "Order two values of one schema"},
    {"mlc_save_voidstar", pybinding__mlc_save_voidstar, METH_VARARGS, "Save a value to file in flat voidstar binary format"},
    {"mlc_save_json", pybinding__mlc_save_json, METH_VARARGS, "Save a value to file in JSON format"},
    {"mlc_load", pybinding__mlc_load, METH_VARARGS, "Load a value from file"},
    {"mlc_show", pybinding__mlc_show, METH_VARARGS, "Serialize a value to JSON string"},
    {"mlc_read", pybinding__mlc_read, METH_VARARGS, "Deserialize a JSON string to a value"},
    {"mlc_conform", pybinding__mlc_conform, METH_VARARGS, "Give a literal the native form of a received value"},
    {"mlc_unpack", pybinding__mlc_unpack, METH_VARARGS, "Decode a packet held as bytes"},
    {"mlc_open_ifile", pybinding__mlc_open_ifile, METH_VARARGS, "Open an IFile handle for the given schema + path"},
    {"mlc_close", pybinding__mlc_close, METH_VARARGS, "Close any stream/file handle"},
    {"mlc_fschema", pybinding__mlc_fschema, METH_VARARGS, "Read a file's element schema without typed open"},
    {"mlc_ifile_walk", pybinding__mlc_ifile_walk, METH_VARARGS, "Unified IFile pattern walker"},
    {"mlc_ifile_length", pybinding__mlc_ifile_length, METH_VARARGS, "Total element count of an IFile handle"},
    {"mlc_next", pybinding__mlc_next, METH_VARARGS, "Materialise an IStream's current sub-packet and advance the cursor"},
    {"mlc_stream_layout", pybinding__mlc_stream_layout, METH_VARARGS, "Per-sub-packet layout of an IFile as (element_offset, element_count, uncompressed_size) triples"},
    {"mlc_stream", pybinding__mlc_stream, METH_VARARGS, "Derive an IStream handle from an open IFile handle"},
    {"mlc_open_ostream", pybinding__mlc_open_ostream, METH_VARARGS, "Open a fresh OStream handle for the given schema + path"},
    {"mlc_open_istream", pybinding__mlc_open_istream, METH_VARARGS, "Open an IStream handle for the given schema + path (file or stdin sentinel)"},
    {"mlc_open_stdin",  pybinding__mlc_open_stdin,  METH_VARARGS, "Open @stdin :: IStream a as a typed handle (nullary)"},
    {"mlc_open_stdout", pybinding__mlc_open_stdout, METH_VARARGS, "Open @stdout :: OStream a as a typed handle (nullary)"},
    {"mlc_open_stderr", pybinding__mlc_open_stderr, METH_VARARGS, "Open @stderr :: OStream a as a typed handle (nullary)"},
    {"mlc_write", pybinding__mlc_write, METH_VARARGS, "Emit one sub-packet of [a] to an OStream handle"},
    {"mlc_append", pybinding__mlc_append, METH_VARARGS, "Open an existing stream file for append"},
    {"mlc_concat", pybinding__mlc_concat, METH_VARARGS, "Concatenate stream files"},
    {"mlc_flush", pybinding__mlc_flush, METH_VARARGS, "Force OStream buffer to flush as a sub-packet"},
    {"mlc_open_channel", pybinding__mlc_open_channel, METH_VARARGS, "Open a channel for a streamed @parse argument"},
    {"mlc_settle", pybinding__mlc_settle, METH_VARARGS, "Release a channel, raising the failure its reader saw"},
    {"mlc_spawn", pybinding__mlc_spawn, METH_VARARGS, "Start a producer on a channel without waiting for it"},
    {"mlc_tell", pybinding__mlc_tell, METH_NOARGS, "Elements written to @stdout so far"},
    {"mlc_tmpfile", pybinding__mlc_tmpfile, METH_NOARGS, "Create a temp file for the whole-form gather"},
    {"mlc_unlink_tmp", pybinding__mlc_unlink_tmp, METH_VARARGS, "Unlink a registered temp file"},
    {"mlc_replay", pybinding__mlc_replay, METH_VARARGS, "Call a function on every element of an IStream"},
    {"mlc_gather_new", pybinding__mlc_gather_new, METH_VARARGS, "Start a native gather"},
    {"mlc_gather_put", pybinding__mlc_gather_put, METH_VARARGS, "Add a batch to a native gather"},
    {"mlc_sink_failed", pybinding__mlc_sink_failed, METH_VARARGS, "Fail a sink whose put raised"},
    {"mlc_gather_take", pybinding__mlc_gather_take, METH_VARARGS, "End a native gather"},
    {"mlc_side_drop", pybinding__mlc_side_drop, METH_VARARGS, "End a gather without reading it"},
    {"mlc_side_put", pybinding__mlc_side_put, METH_VARARGS, "Send a fold batch to the side file"},
    {"mlc_fold_new", pybinding__mlc_fold_new, METH_VARARGS, "Start a native fold"},
    {"mlc_fold_checkout", pybinding__mlc_fold_checkout, METH_VARARGS, "Check this thread's fold slot out"},
    {"mlc_fold_store", pybinding__mlc_fold_store, METH_VARARGS, "Store this thread's stepped fold slot"},
    {"mlc_fold_failed", pybinding__mlc_fold_failed, METH_VARARGS, "Mark this thread's fold step failed"},
    {"mlc_fold_take", pybinding__mlc_fold_take, METH_VARARGS, "End a native fold"},
    {"mlc_fold_drop", pybinding__mlc_fold_drop, METH_VARARGS, "End a native fold unread"},
    {"mlc_throw", pybinding__mlc_throw, METH_VARARGS, "Raise a MorlocException with the given message"},
    {"mlc_try", pybinding__mlc_try, METH_VARARGS, "Evaluate body; wrap the value with ok, or a caught message with err"},
    {"set_failure_message", pybinding__set_failure_message, METH_VARARGS, "Register the function that renders a failure as text"},
    {"failure_message", pybinding__failure_message, METH_VARARGS, "A failure as text, with its trace"},
    {NULL, NULL, 0, NULL} // this is a sentinel value
};

static struct PyModuleDef pymorloc = {
    PyModuleDef_HEAD_INIT,
    "pymorloc",
    "Python interface to Morloc binary data",
    -1,
    Methods
};

#ifndef MORLOC_BINDING_BUILD_ID
#error "MORLOC_BINDING_BUILD_ID is set by morloc init (LIFE-6)"
#endif
PyMODINIT_FUNC PyInit_pymorloc(void) {
    morloc_require_build(MORLOC_BINDING_BUILD_ID);
    morloc_install_panic_hook(NULL);
    PyObject* m = PyModule_Create(&pymorloc);
    if (m == NULL) return NULL;
    if (PyModule_AddIntConstant(m, "PRIMARY_VOLUME", MORLOC_PRIMARY_VOLUME) < 0) {
        Py_DECREF(m);
        return NULL;
    }

    PyMorlocException = PyErr_NewException("pymorloc.MorlocException", PyExc_RuntimeError, NULL);
    if (PyMorlocException == NULL) {
        Py_DECREF(m);
        return NULL;
    }
    Py_INCREF(PyMorlocException);
    if (PyModule_AddObject(m, "MorlocException", PyMorlocException) < 0) {
        Py_DECREF(PyMorlocException);
        Py_DECREF(m);
        return NULL;
    }
    PyMorlocInternalError = PyErr_NewException(
        "pymorloc.MorlocInternalError", PyExc_BaseException, NULL);
    if (PyMorlocInternalError == NULL) {
        Py_DECREF(m);
        return NULL;
    }
    Py_INCREF(PyMorlocInternalError);
    if (PyModule_AddObject(m, "MorlocInternalError", PyMorlocInternalError) < 0) {
        Py_DECREF(PyMorlocInternalError);
        Py_DECREF(m);
        return NULL;
    }
    PyMorlocPipeClosed = PyErr_NewException("pymorloc.MorlocPipeClosed", PyExc_BaseException, NULL);
    if (PyMorlocPipeClosed == NULL) {
        Py_DECREF(m);
        return NULL;
    }
    Py_INCREF(PyMorlocPipeClosed);
    if (PyModule_AddObject(m, "MorlocPipeClosed", PyMorlocPipeClosed) < 0) {
        Py_DECREF(PyMorlocPipeClosed);
        Py_DECREF(m);
        return NULL;
    }
    PyMorlocConversionFailure = PyErr_NewException("pymorloc.MorlocConversionFailure", PyExc_BaseException, NULL);
    if (PyMorlocConversionFailure == NULL) {
        Py_DECREF(m);
        return NULL;
    }
    Py_INCREF(PyMorlocConversionFailure);
    if (PyModule_AddObject(m, "MorlocConversionFailure", PyMorlocConversionFailure) < 0) {
        Py_DECREF(PyMorlocConversionFailure);
        Py_DECREF(m);
        return NULL;
    }
    if (PyType_Ready(&PySchemaType) < 0) {
        Py_DECREF(m);
        return NULL;
    }
    Py_INCREF(&PySchemaType);
    if (PyModule_AddObject(m, "Schema", (PyObject*)&PySchemaType) < 0) {
        Py_DECREF(&PySchemaType);
        Py_DECREF(m);
        return NULL;
    }
    return m;
}
