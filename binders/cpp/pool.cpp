#include <string>
#include <iostream>
#include <sstream>
// A thread being cancelled unwinds with an exception a catch must raise
// again unchanged.
#if defined(__GLIBC__)
#include <cxxabi.h>
#define MLC_CATCH_FORCED_UNWIND(saved) \
    catch (abi::__forced_unwind&) { mlc::frame_restore(saved); throw; }
#else
#define MLC_CATCH_FORCED_UNWIND(saved)
#endif
#include <functional>
#include <tuple>
#include <vector>
#include <algorithm>
#include <iterator>
#include <climits>
#include <stdexcept>
#include <exception>
#include <optional>
#include <atomic>
#include <fstream>
#include <system_error>
#include <unordered_map>
#include <sys/stat.h>
#include <sys/mman.h>
#include <csignal>

// needed for foreign interface
#include <cstdlib>
#include <cstdio>
#include <cstdint>
#include <cstring>
#include <unistd.h>

#include <limits>
#include <utility>
#include <typeinfo>
#include <chrono>

char* g_tmpdir;

static constexpr const char* MLC_POOL_SOCKET_PREFIX = "pipe-";

static inline std::string mlc_pool_socket(const std::string& lang) {
    return MLC_POOL_SOCKET_PREFIX + lang;
}

uint8_t* foreign_call(const char* socket_filename, size_t mid, ...) __attribute__((sentinel));
uint8_t* foreign_call_v(const char* socket_filename, size_t mid, const uint8_t** args_array, size_t nargs);

#include <memory>
#include <type_traits>

// CPP-8: the user-facing API, before the sourced headers.
#include "cppmorloc_api.hpp"

// AUTO include statements start
// <<<BREAK>>>
// AUTO include statements end

// Proper linking of cppmorloc requires it be included AFTER the custom modules
#include "mlc_arrow.hpp"
#include "cppmorloc.hpp"

// Defines mlc::Unit, which the generator emits for do-blocks whose final
// expression is void-returning (e.g. @save/@savej). Needs to follow
// the user-source includes so foreign code can use mlc::Unit too.
#include "mlccpptypes/prelude.hpp"

// Defined here (before PROPAGATE_ERROR and every throw site) so it is a
// COMPLETE type wherever it is thrown -- throwing an incomplete type is
// ill-formed C++ ([except.throw]/2); clang rejects it (g++ was lenient).
// MorlocException is the user-catchable class (@catch intercepts). Compiler
// / invariant bugs go through _mlc_internal_abort (below), which bypasses
// @catch. It carries a @throw / catchable-intrinsic-failure message across
// the pool call stack; also used by _mlc_read/_mlc_load/_mlc_throw below.
class MorlocException : public std::runtime_error {
public:
    using std::runtime_error::runtime_error;
};

// MorlocPipeClosed signals that the downstream consumer closed @stdout /
// @stderr (a broken pipe). It is an <IO> condition, NOT a user-recoverable
// <Err>: `@try` lets it propagate, and it is not a std::exception, so a
// sourced `catch (const std::exception&)` does not hold it either
// (PANIC-13). The pool's top-level dispatch converts it to a distinguished
// fail packet (the nexus, which owns fd 1 and already saw the EPIPE,
// decides the exit status).
class MorlocPipeClosed {
public:
    explicit MorlocPipeClosed(std::string msg) : msg_(std::move(msg)) {}
    const char* what() const noexcept { return msg_.c_str(); }
private:
    std::string msg_;
};

// FAIL-7: on a thread user code started it is an ordinary exception, which a
// handler there may take; the run ends anyway.
[[noreturn, gnu::noinline, gnu::cold]] static void _mlc_throw_conversion_failure(std::string text) {
    if (morloc_note_conversion_failure(text.c_str())) throw mlc::conversion_failure(std::move(text));
    throw MorlocException(text);
}

// FAIL-7: called from the catch around a conversion between languages.
// Whatever failed in it is raised again as the failure no `@try` catches.
[[noreturn, gnu::noinline, gnu::cold]] static void _mlc_conversion_failed() {
    std::string text;
    try {
        throw;
    }
    catch (const MorlocPipeClosed&) { throw; }
    catch (const mlc::conversion_failure&) { throw; }
#if defined(__GLIBC__)
    catch (abi::__forced_unwind&) { throw; }
#endif
    catch (const std::exception& e) { text = e.what(); }
    catch (const char* e) { text = e ? e : "An unknown error occurred"; }
    catch (const std::string& e) { text = e; }
    catch (...) { text = "An unknown error occurred"; }
    text += mlc::closure_labels();
    _mlc_throw_conversion_failure(std::move(text));
}

// FAIL-7: a value that has no form in another language.
[[noreturn, gnu::noinline, gnu::cold]] static void _mlc_refuse_conversion(const char* why) {
    _mlc_throw_conversion_failure(why);
}

// Records a failing call's arguments for --debug. One that cannot be packed
// is left out: its failure is not the call's.
template <typename F>
void _mlc_record_arguments(F&& record) {
    bool quiet = morloc_quiet_conversions(true);
    try {
        record();
    } catch (...) {
    }
    morloc_quiet_conversions(quiet);
}

// Calls a packer on a value that crosses between languages. The value is
// evaluated by the caller: its own failure is not the conversion's.
template <typename F, typename T>
auto _mlc_cross(F&& pack, T&& value) {
    try {
        mlc::fork_guard _mlc_fork;
        return pack(std::forward<T>(value));
    } catch (...) {
        _mlc_conversion_failed();
    }
}

#define PROPAGATE_ERROR(errmsg) \
    if(errmsg != NULL) { \
      char errmsg_buffer[MAX_ERRMSG_SIZE] = { 0 }; \
      snprintf(errmsg_buffer, MAX_ERRMSG_SIZE, "Error C++ pool (%s:%d in %s):\n%s" , __FILE__, __LINE__, __func__, errmsg); \
      free(errmsg); \
      throw MorlocException(errmsg_buffer); \
    }

// PANIC-5: a failure of the machinery that carries values between pools
// (IPC, packet construction and decode, shared-memory resolution) ends the
// pool where it happens, so no catch in user code or in `@try` can hold it.
#define PROPAGATE_INFRA_ERROR(errmsg) \
    if(errmsg != NULL) { \
      std::string infra_msg_(errmsg); \
      free(errmsg); \
      MLC_INTERNAL_ABORT(infra_msg_.c_str()); \
    }

// Terminal helper for morloc-compiler / runtime invariant violations
// (unreachable branches, contract violations from libmorloc, arity
// mismatches emitted by codegen). Prints a diagnostic to stderr, then
// aborts the pool process. The nexus sees the pool crash and treats
// it as a fatal error -- @catch never gets a chance to intercept.
// Use this only for genuine bugs: any error attributable to user data,
// paths, ascriptions, or foreign-function behavior must go through
// PROPAGATE_ERROR / MorlocException instead so @catch works.
[[noreturn]] static inline void _mlc_internal_abort(
    const char* file, int line, const char* func, const char* msg
) {
    mlc_runtime_defect(std::string(file) + ":" + std::to_string(line) + " in " + func + ":\n  " + msg);
}

#define MLC_INTERNAL_ABORT(msg) _mlc_internal_abort(__FILE__, __LINE__, __func__, (msg))

#define PROPAGATE_FAIL_PACKET(errmsg) \
    if(errmsg != NULL){ \
        uint8_t* fail_packet_ = make_fail_packet(errmsg); \
        free(errmsg); \
        return fail_packet_; \
    }


// AUTO serialization statements start
// <<<BREAK>>>
// AUTO serialization statements end



std::string interweave_strings(const std::vector<std::string>& first, const std::vector<std::string>& second)
{
    // Validate sizes - errors here indicate a bug in the morloc compiler
    if (first.size() != second.size() + 1) {
        MLC_INTERNAL_ABORT(
            "interweave_strings: first list must have exactly 1 more element than second list"
        );
    }

    // Pre-calculate total size to avoid reallocations
    size_t total_size = 0;
    for (const auto& s : first) total_size += s.size();
    for (const auto& s : second) total_size += s.size();

    std::string result;
    result.reserve(total_size);

    // Interweave the strings
    for (size_t i = 0; i < second.size(); ++i) {
        result += first[i];
        result += second[i];
    }
    result += first.back();  // Append the final element from first list

    return result;
}

// Thread-local list of the shared-memory references this thread holds for
// packets it built (_put_value, _dup_packet) or received as call results
// (foreign_call_v). An entry ends when its packet is released
// (_release_packet, mlc::Packet), and whatever remains is released once the
// dispatch's reply holds the caller's own reference to its value, before the
// reply is sent (release_dispatch).
struct ShmEntry { absptr_t ptr; };
// Releasing the entries is shared by the ordinary flush and by thread
// teardown, so it is written once and takes the container explicitly.
static void _shm_release_entries(std::vector<ShmEntry>& entries) {
    for (auto& e : entries) {
        char* err = NULL;
        shfree(e.ptr, &err);
        if (err) { free(err); }
    }
    entries.clear();
}

// The tracker releases what it still holds when its thread ends: entries
// left by a non-dispatch use of the thread, which would otherwise wait for a
// next dispatch the thread will never run. Making the container itself own
// the teardown avoids depending on the destruction order of two thread-local
// objects.
struct ShmTracker : std::vector<ShmEntry> {
    uint64_t gen = 0;
    ~ShmTracker() {
        if (gen == morloc_fork_generation()) {
            _shm_release_entries(*this);
        }
    }
};

thread_local ShmTracker _shm_tracker_store;

static ShmTracker& _shm_tracker_live() {
    uint64_t g = morloc_fork_generation();
    if (_shm_tracker_store.gen != g) {
        _shm_tracker_store.clear();
        _shm_tracker_store.gen = g;
    }
    return _shm_tracker_store;
}

// Owns a block this pool materialized from a packet, releasing it unless
// ownership is handed elsewhere. Deserialization can throw, and a throwing
// dispatch is answered with a fail packet rather than ending the pool, so a
// block dropped on that path is lost once per bad request rather than once.
struct ShmOwned {
    absptr_t ptr;
    explicit ShmOwned(void* p) : ptr((absptr_t)p) {}
    ShmOwned(const ShmOwned&) = delete;
    ShmOwned& operator=(const ShmOwned&) = delete;
    ~ShmOwned() {
        if (ptr != nullptr) {
            char* err = NULL;
            shfree(ptr, &err);
            if (err) { free(err); }
        }
    }
};

static void _shm_tracker_flush() {
    _shm_release_entries(_shm_tracker_live());
}

// Drop one tracker entry matching ptr (swap-with-last) and shfree the
// block. Used by _release_packet to free
// a _put_value-tracked packet's SHM as soon as its codegen-determined
// scope ends, rather than waiting for the next dispatch flush.
static bool _shm_tracker_release_one(absptr_t ptr) {
    ShmTracker& tracker = _shm_tracker_live();
    for (size_t i = 0; i < tracker.size(); i++) {
        if (tracker[i].ptr == ptr) {
            tracker[i] = tracker.back();
            tracker.pop_back();
            char* err = NULL;
            shfree(ptr, &err);
            if (err) { free(err); }
            return true;
        }
    }
    return false;
}

// A copy of an argument packet for a manifold to return as its result.
// The argument itself lives in the call the dispatcher frees before it
// sends and frees the result, so it cannot be returned; the copy holds its
// own reference to any shared memory the packet names, tracked like every
// other packet this pool returns.
static uint8_t* _dup_packet(const uint8_t* packet) {
    absptr_t block = NULL;
    char* err = NULL;
    uint8_t* copy = morloc_dup_packet(packet, &block, &err);
    if (err != NULL) {
        std::string msg(err);
        free(err);
        MLC_INTERNAL_ABORT(msg.c_str());
    }
    if (block != NULL) {
        _shm_tracker_live().push_back({block});
    }
    return copy;
}

// Finish with a packet: give back the shared memory it names, if it
// names any, and free the packet itself when nothing built from it can
// still be reading it. The codegen inserts this call where a packet's
// scope ends, which is the last moment anything can know the packet is
// done with -- a pool answering requests for as long as it is asked to
// has no later one.
//
// `owned` is false where the value read out of the packet is a function
// value. A function value that came from another pool carries the
// packets of whatever it captured, so that it can be applied later or
// handed on again; those bytes are the packet's. Every other value is
// read out into storage of its own. Callers may invoke this
// unconditionally.
static void _release_packet(const uint8_t* packet, bool owned) {
    if (packet == nullptr) return;
    if (((const morloc_packet_header_t*)packet)->command.data.source == PACKET_SOURCE_RPTR) {
        absptr_t block = mlc_tracked_block(packet);
        if (block) {
            _shm_tracker_release_one(block);
        }
    }
    if (owned) free((void*)packet);
}

namespace mlc {
// A packet this pool built, or received as a call's result, for one use:
// going out of scope frees it and drops the shared-memory reference it
// names, including when an exception unwinds past it. A temporary lives to
// the end of the full expression that made it, so `Packet(x).get()` passed
// to a call is released once the call has returned.
class Packet {
    uint8_t* p_;
public:
    explicit Packet(uint8_t* p) : p_(p) {}
    Packet(const Packet&) = delete;
    Packet& operator=(const Packet&) = delete;
    Packet(Packet&& o) noexcept : p_(o.p_) { o.p_ = nullptr; }
    Packet& operator=(Packet&&) = delete;
    ~Packet() { _release_packet(p_, true); }
    const uint8_t* get() const { return p_; }
};
}

// Transforms a serialized value into a message ready for the socket. A
// self-contained packet carries the value inside it rather than a
// reference to a shared-memory block, for a value that must outlive this
// dispatch's blocks, such as a closure's captured value applied back later
// from another pool.
template <typename T>
uint8_t* _pack_value(const T& value, Schema* schema, bool self_contained) {
    if constexpr (std::is_same_v<T, mlc::ArrowTable>) {
        // Arrow export: move table data into SHM, build packet.
        // const_cast is safe here: the value is always a temporary from
        // a manifold call, never a truly const object.
        mlc::ArrowTable& tbl = const_cast<mlc::ArrowTable&>(value);
        relptr_t relptr = tbl.move_to_shm(schema);

        void* shm_ptr = rel2abs_cpp(relptr);
        char* err = nullptr;

        uint8_t* packet = nullptr;
        if (self_contained) {
            // The packet carries a copy of the table, so the block is not
            // needed past this call.
            ShmOwned owned(shm_ptr);
            packet = make_inline_data_packet(shm_ptr, schema, &err);
            if (err) { PROPAGATE_INFRA_ERROR(err); }
        } else {
            // The packet names the block, which is this pool's own until the
            // packet is released or the next dispatch begins.
            if (shm_ptr) { _shm_tracker_live().push_back({(absptr_t)shm_ptr}); }
            packet = make_arrow_data_packet(relptr, schema);
        }
        if (!packet) { MLC_INTERNAL_ABORT("failed to create arrow data packet"); }
        return packet;
    } else {
        // Arrow dispatch: schema marker `T` (MORLOC_TABLE) routes through
        // mlc::ArrowTable. The legacy `<arrow>` hint has been retired.
        if (schema->type == MORLOC_TABLE) {
            MLC_INTERNAL_ABORT("table schema but C++ type is not mlc::ArrowTable");
        }

        void* voidstar = nullptr;
        try {
            voidstar = to_voidstar(schema, value);
            relptr_t relptr = abs2rel_cpp(voidstar);

            char* errmsg = nullptr;
            uint8_t* packet = self_contained
                ? make_inline_data_packet(voidstar, schema, &errmsg)
                : make_data_packet_auto(voidstar, relptr, schema, &errmsg);
            PROPAGATE_INFRA_ERROR(errmsg);

            const morloc_packet_header_t* hdr = (const morloc_packet_header_t*)packet;
            if (hdr->command.data.source == PACKET_SOURCE_RPTR) {
                // SHM referenced by packet -- track for deferred cleanup
                _shm_tracker_live().push_back({(absptr_t)voidstar});
            } else {
                // Data inlined in packet -- free SHM immediately.
                char* free_err = NULL;
                shfree((absptr_t)voidstar, &free_err);
                if (free_err) { free(free_err); }
            }
            return packet;
        } catch (...) {
            if (voidstar) shfree_cpp(voidstar);
            throw;
        }
    }
}


// FAIL-7
template <typename T>
uint8_t* _put_value(const T& value, Schema* schema, bool self_contained = false) {
    try {
        return _pack_value(value, schema, self_contained);
    } catch (...) {
        _mlc_conversion_failed();
    }
}

// Use a key to retrieve a value
template <typename T>
T _read_packet(const uint8_t* packet, Schema* schema){
    const morloc_packet_header_t* header = (const morloc_packet_header_t*)packet;
    uint8_t source = header->command.data.source;
    uint8_t format = header->command.data.format;

    if constexpr (std::is_same_v<T, mlc::ArrowTable>) {
        // A table is a block. It arrives by reference, or in a form the
        // runtime materializes into a block of this pool's own: the file
        // an argument names, a cached result read back, or a captured
        // value carried inline.
        bool materialized = (source != PACKET_SOURCE_RPTR);
        char* errmsg = nullptr;
        uint8_t* raw = get_morloc_data_packet_value(packet, schema, &errmsg);
        // PANIC-13: a value read from a file or carried inline is input;
        // PANIC-14: one another pool built is not.
        if (errmsg && materialized) { PROPAGATE_ERROR(errmsg); }
        if (errmsg) { PROPAGATE_INFRA_ERROR(errmsg); }
        // A materialized block is released here unless the tracker takes
        // it; a referenced one belongs to its sender until acquired.
        ShmOwned owned(materialized ? (void*)raw : nullptr);

        const arrow_shm_header_t* hdr = (const arrow_shm_header_t*)raw;
        char* verr = nullptr;
        if (arrow_validate(hdr, schema, &verr) != 0) {
            if (verr == nullptr) MLC_INTERNAL_ABORT("arrow table validation failed without a reason");
            std::string msg(verr);
            free(verr);
            throw MorlocException(msg);
        }

        // The table holds the block for exactly as long as it reads it: a
        // table that arrived by reference takes one of its own, while a
        // block this pool materialized passes its only reference to the
        // view.
        struct ArrowSchema as;
        struct ArrowArray aa;
        char* aerr = nullptr;
        if (arrow_from_shm_owned(hdr, materialized ? 0 : 1, &as, &aa, &aerr) != 0) {
            // PANIC-13, PANIC-14
            if (aerr && materialized) { PROPAGATE_ERROR(aerr); }
            PROPAGATE_INFRA_ERROR(aerr);
        }
        owned.ptr = nullptr;
        return mlc::ArrowTable(&as, &aa);
    } else {
        if (format == PACKET_FORMAT_ARROW) {
            MLC_INTERNAL_ABORT("arrow data but C++ type is not mlc::ArrowTable");
        }

        // Stream ingest: FILE+DATA pointing at a stream-packet file. Nexus
        // emits this shape for `[a]` receivers; peek here to distinguish
        // stream from ordinary data-indirection. Each chunk's SHM is
        // shfree'd before the next @next, so peak SHM stays at one
        // sub-packet. Non-vector T instantiations throw at runtime as
        // defence-in-depth (nexus rejects such receivers upstream).
        if (source == PACKET_SOURCE_FILE && format == PACKET_FORMAT_DATA) {
            size_t payload_len = header->length;
            char path[PATH_MAX];
            if (payload_len >= sizeof(path)) {
                throw MorlocException("stream ingest: path exceeds PATH_MAX");
            }
            std::memcpy(path,
                        packet + sizeof(morloc_packet_header_t) + header->offset,
                        payload_len);
            path[payload_len] = '\0';
            if (file_is_stream_packet(path)) {
                if constexpr (is_std_vector<T>::value) {
                    char* open_err = nullptr;
                    int64_t handle = mlc_open_finished_istream(schema, path, &open_err);
                    if (open_err) { PROPAGATE_ERROR(open_err); }
                    // Preallocate via the stream's element_count (from
                    // StreamDiag) so vector::insert never reallocates.
                    char* len_err = nullptr;
                    int64_t total = mlc_ifile_length(handle, &len_err);
                    T result;
                    if (!len_err && total > 0) {
                        result.reserve((size_t)total);
                    }
                    if (len_err) free(len_err);
                    try {
                        while (true) {
                            char* nerr = nullptr;
                            int32_t eof = 0;
                            void* chunk = mlc_next_frame(handle, &eof, &nerr);
                            if (nerr) {
                                char* cerr = nullptr;
                                mlc_close(handle, &cerr);
                                if (cerr) free(cerr);
                                PROPAGATE_ERROR(nerr);
                            }
                            if (eof || chunk == nullptr) break;
                            // An empty sub-packet is an empty batch, not the end.
                            Array* arr = (Array*)chunk;
                            if (arr->size == 0) {
                                char* ferr = nullptr;
                                shfree((absptr_t)chunk, &ferr);
                                if (ferr) free(ferr);
                                continue;
                            }
                            T* dummy = nullptr;
                            T chunk_vec = from_voidstar(schema, chunk, dummy);
                            char* ferr = nullptr;
                            shfree((absptr_t)chunk, &ferr);
                            if (ferr) free(ferr);
                            result.insert(result.end(),
                                          std::make_move_iterator(chunk_vec.begin()),
                                          std::make_move_iterator(chunk_vec.end()));
                        }
                    } catch (...) {
                        char* cerr = nullptr;
                        mlc_close(handle, &cerr);
                        if (cerr) free(cerr);
                        throw;
                    }
                    char* cerr = nullptr;
                    mlc_close(handle, &cerr);
                    if (cerr) free(cerr);
                    return result;
                } else {
                    MLC_INTERNAL_ABORT(
                        "stream indirection packet received for a "
                        "non-list receiver type; nexus should have rejected this upstream"
                    );
                }
            }
        }

        // Fast path: inline voidstar -- read directly from packet, no SHM
        // needed. A payload that is compressed or encrypted cannot be walked
        // where it lies, so it falls through to the general path, which
        // expands the body and re-enters. Testing for the plain values rather
        // than against the known transforms keeps a future one from being
        // read as raw bytes.
        if (source == PACKET_SOURCE_MESG && format == PACKET_FORMAT_VOIDSTAR
            && header->command.data.compression == PACKET_COMPRESSION_NONE
            && header->command.data.encryption == PACKET_ENCRYPTION_NONE) {
            return mlc_read_inline_packet<T>(packet, schema);
        }

        // SHM paths (RPTR, or an inline or file packet)
        bool is_rptr = (source == PACKET_SOURCE_RPTR);

        char* errmsg = NULL;
        uint8_t* voidstar = get_morloc_data_packet_value(packet, schema, &errmsg);
        // PANIC-13, PANIC-14
        if (errmsg != NULL && !is_rptr) {
            PROPAGATE_ERROR(errmsg)
        }
        if (errmsg != NULL) {
            PROPAGATE_INFRA_ERROR(errmsg)
        }

        // A value that arrived by reference is read under a reference of this
        // pool's own, taken here and dropped once the value is copied out:
        // from_voidstar copies (a table, the one type read in place, takes a
        // reference of its own above). Whoever handed over the packet keeps
        // it alive meanwhile -- a caller blocked in its call, or the donated
        // reference a foreign call's result carries -- so a refusal means the
        // block is already gone. A payload that did not arrive by reference
        // was materialized into a block of this pool's own, one allocation
        // covering the whole value, and nothing else will ever free it.
        if (is_rptr) {
            char* incref_err = NULL;
            bool acquired = shincref((absptr_t)voidstar, &incref_err);
            if (incref_err) { free(incref_err); }
            if (!acquired) {
                MLC_INTERNAL_ABORT("received value's shared-memory block is no longer live");
            }
        }
        ShmOwned owned((void*)voidstar);

        T* dummy = nullptr;
        MlcRuntimeValueRead reading(is_rptr);
        return from_voidstar(schema, (void*)voidstar, dummy);
    }
}

// FAIL-7
template <typename T>
T _get_value(const uint8_t* packet, Schema* schema) {
    try {
        return _read_packet<T>(packet, schema);
    } catch (...) {
        _mlc_conversion_failed();
    }
}


// Hash a value, returning a 16-char hex string
template <typename T>
std::string _mlc_hash(const T& value, Schema* schema) {
    void* voidstar = to_voidstar(schema, value);
    char* errmsg = NULL;
    char* hex = mlc_hash(voidstar, schema, &errmsg);
    shfree_cpp(voidstar);
    if (errmsg != NULL) {
        PROPAGATE_ERROR(errmsg)
    }
    std::string result(hex);
    free(hex);
    return result;
}

// The runtime's check of @narrow over a value as its wire form: the error
// naming the first byte that is not a symbol (INTR-11), if there is one.
template <typename T>
std::optional<std::string> _mlc_narrow_wire_msg(const T& value, Schema* src, Schema* dst) {
    void* voidstar = to_voidstar(src, value);
    char* errmsg = NULL;
    int rc = mlc_narrow_check(voidstar, src, dst, &errmsg);
    shfree_cpp(voidstar);
    if (rc == 0) return std::nullopt;
    std::string msg(errmsg != NULL ? errmsg : "@narrow failed");
    free(errmsg);
    return msg;
}

// The bytes of a run of bytes: a Str, or a list of U8 or of an alphabet.
inline const uint8_t* _mlc_byte_run(const std::string& x) { return reinterpret_cast<const uint8_t*>(x.data()); }
template <typename E>
const uint8_t* _mlc_byte_run(const std::vector<E>& x) {
    static_assert(sizeof(E) == 1, "a run of bytes has one-byte elements");
    return reinterpret_cast<const uint8_t*>(x.data());
}

// Whether every byte is a symbol of the alphabet a list schema holds.
inline bool _mlc_bytes_fit(const uint8_t* p, size_t n, Schema* dst) {
    return dst->type != MORLOC_ARRAY || mlc_alphabet_run_fits(dst->parameters[0], p, n);
}

// A run of bytes as the run type Out (@widen): a value handed over of type
// Out is kept, any other is copied once.
template <typename Out, typename InRef>
Out _mlc_widen_bytes(InRef&& value) {
    using In = std::decay_t<InRef>;
    if constexpr (std::is_same_v<Out, In>) {
        return Out(std::forward<InRef>(value));
    } else {
        auto first = reinterpret_cast<const typename Out::value_type*>(_mlc_byte_run(value));
        return Out(first, first + value.size());
    }
}

// @narrow between runs of bytes: one check pass, then as @widen.
template <typename Out, typename InRef, typename Ok, typename Err>
auto _mlc_narrow_bytes(InRef&& value, Schema* src, Schema* dst, Ok ok, Err err) -> decltype(err(std::string())) {
    if (!_mlc_bytes_fit(_mlc_byte_run(value), value.size(), dst)) {
        if (auto msg = _mlc_narrow_wire_msg(value, src, dst)) return err(std::move(*msg));
    }
    return ok(_mlc_widen_bytes<Out>(std::forward<InRef>(value)));
}

// A value as a type of the same layout (@widen): where both are one C++
// type the value is kept, else it goes through its wire form.
template <typename Out, typename InRef>
Out _mlc_widen(InRef&& value, Schema* src, Schema* dst) {
    using In = std::decay_t<InRef>;
    if constexpr (std::is_same_v<Out, In>) {
        return Out(std::forward<InRef>(value));
    } else {
        void* voidstar = to_voidstar(src, value);
        Out* dummy = nullptr;
        Out result = from_voidstar(dst, voidstar, dummy);
        shfree_cpp(voidstar);
        return result;
    }
}

// @narrow of a value of any shape: a type the target shares is checked in
// place, any other through its wire form; a failure is named over the wire.
template <typename Out, typename InRef, typename Ok, typename Err>
auto _mlc_narrow(InRef&& value, Schema* src, Schema* dst, Ok ok, Err err) -> decltype(err(std::string())) {
    using In = std::decay_t<InRef>;
    if constexpr (std::is_same_v<Out, In>) {
        if (!mlc_alphabets_fit(dst, value)) {
            if (auto msg = _mlc_narrow_wire_msg(value, src, dst)) return err(std::move(*msg));
        }
        return ok(Out(std::forward<InRef>(value)));
    } else {
        void* voidstar = to_voidstar(src, value);
        char* errmsg = NULL;
        if (mlc_narrow_check(voidstar, src, dst, &errmsg) != 0) {
            shfree_cpp(voidstar);
            std::string msg(errmsg != NULL ? errmsg : "@narrow failed");
            free(errmsg);
            return err(std::move(msg));
        }
        Out* dummy = nullptr;
        Out result = from_voidstar(dst, voidstar, dummy);
        shfree_cpp(voidstar);
        return ok(std::move(result));
    }
}

// Order two values of one schema: -1, 0 or 1 (@eq, @le)
template <typename T>
int _mlc_compare(const T& a, const T& b, Schema* schema) {
    void* va = to_voidstar(schema, a);
    void* vb = nullptr;
    try {
        vb = to_voidstar(schema, b);
    } catch (...) {
        shfree_cpp(va);
        throw;
    }
    char* errmsg = NULL;
    int order = mlc_compare(va, vb, schema, &errmsg);
    shfree_cpp(va);
    shfree_cpp(vb);
    if (errmsg != NULL) {
        PROPAGATE_ERROR(errmsg)
    }
    return order;
}

// Save a value to file in flat voidstar binary format. `level` is the
// zstd preset (0 = uncompressed, 1-9 = increasing ratio); the runtime
// stamps PACKET_COMPRESSION_ZSTD into the packet header when level > 0.
template <typename T>
void _mlc_save_voidstar(const T& value, Schema* schema, int64_t level, const std::string& path) {
    void* voidstar = to_voidstar(schema, value);
    char* errmsg = NULL;
    mlc_save_voidstar(voidstar, schema, level, path.c_str(), &errmsg);
    shfree_cpp(voidstar);
    if (errmsg != NULL) {
        PROPAGATE_ERROR(errmsg)
    }
}

// Save a value to file in JSON format. `level` accepted for ABI uniformity.
template <typename T>
void _mlc_save_json(const T& value, Schema* schema, int64_t level, const std::string& path) {
    void* voidstar = to_voidstar(schema, value);
    char* errmsg = NULL;
    mlc_save_json(voidstar, schema, level, path.c_str(), &errmsg);
    shfree_cpp(voidstar);
    if (errmsg != NULL) {
        PROPAGATE_ERROR(errmsg)
    }
}

// Serialize a value to a JSON string
template <typename T>
std::string _mlc_show(const T& value, Schema* schema) {
    void* voidstar = to_voidstar(schema, value);
    char* errmsg = NULL;
    char* json = mlc_show(voidstar, schema, &errmsg);
    shfree_cpp(voidstar);
    if (errmsg != NULL) {
        PROPAGATE_ERROR(errmsg)
    }
    std::string result(json);
    free(json);
    return result;
}

// (MorlocException is defined near the top of this file, before its first
// throw site -- see the note there.)

// Throw the distinguished broken-pipe exception when a stdio C-ABI call
// returns the reserved pipe-closed code. Shared by @write/@flush/@close.
static inline void _mlc_throw_if_pipe_closed(int rc) {
    if (rc == MLC_RESULT_PIPE_CLOSED) {
        throw MorlocPipeClosed("@stdout: downstream pipe closed");
    }
}

// Deserialize a JSON string to a typed value.
// @read :: Str -> <Err> a. Parse failure throws MorlocException, which
// `@try` catches.
template <typename T>
T _mlc_read(Schema* schema, const std::string& json_str) {
    char* errmsg = NULL;
    void* voidstar = mlc_read(json_str.c_str(), schema, &errmsg);
    if (errmsg != NULL) {
        std::string msg(errmsg);
        free(errmsg);
        throw MorlocException(std::string("@read: ") + msg);
    }
    if (voidstar == NULL) {
        MLC_INTERNAL_ABORT("@read: the runtime failed without giving a reason");
    }
    T* dummy = nullptr;
    T result = from_voidstar(schema, voidstar, dummy);
    shfree_cpp(voidstar);
    return result;
}

// Decode a morloc packet held as bytes, exactly as an argument packet is
// decoded. @unpack is synthesized for `@parse` commands only.
template <typename T>
T _mlc_unpack(Schema* schema, const std::vector<uint8_t>& packet) {
    if (packet.size() < sizeof(morloc_packet_header_t)) {
        throw MorlocException("@unpack: packet is shorter than its header");
    }
    // PANIC-14: only a pool passes a value by reference.
    if (((const morloc_packet_header_t*)packet.data())->command.data.source == PACKET_SOURCE_RPTR) {
        throw MorlocException("@unpack: the bytes are a reference into shared memory, not a value");
    }
    return _read_packet<T>(packet.data(), schema);
}

// Load a value from file, auto-detecting format.
// @load :: Str -> <IO, Err> a. Missing file / decode failure throws
// MorlocException, which `@try` catches.
template <typename T>
T _mlc_ifile_slice(Schema* schema, int64_t handle, std::optional<int64_t> start, std::optional<int64_t> stop);

template <typename T>
T _mlc_load(Schema* schema, const std::string& path) {
    // A stream file of this list type is read as its whole IFile slice,
    // each sub-packet decoded where it lies (SLOT-25); any other file, or
    // one that does not open as an IFile, takes the general load below.
    if constexpr (is_std_vector<T>::value) {
        char* open_err = NULL;
        int64_t h = mlc_open_ifile(schema, path.c_str(), &open_err);
        if (open_err == NULL && h >= 0) {
            struct Opened {
                int64_t h;
                ~Opened() {
                    if (h < 0) return;
                    char* e = NULL;
                    mlc_close(h, &e);
                    free(e);
                }
            } opened{h};
            T result = _mlc_ifile_slice<T>(schema, h, std::nullopt, std::nullopt);
            char* close_err = NULL;
            int rc = mlc_close(h, &close_err);
            opened.h = -1;
            if (rc != 0 || close_err != NULL) {
                std::string msg(close_err ? close_err : "closing the file failed");
                free(close_err);
                throw MorlocException(std::string("@load: ") + msg);
            }
            return result;
        }
        free(open_err);
    }
    char* errmsg = NULL;
    void* voidstar = mlc_load(path.c_str(), schema, &errmsg);
    if (errmsg != NULL) {
        std::string msg(errmsg);
        free(errmsg);
        throw MorlocException(std::string("@load: ") + msg);
    }
    if (voidstar == NULL) {
        MLC_INTERNAL_ABORT("@load: the runtime failed without giving a reason");
    }
    T* dummy = nullptr;
    T result = from_voidstar(schema, voidstar, dummy);
    shfree_cpp(voidstar);
    return result;
}

// -- Stream-handle wrappers -------------------------------------------------
// @close: returns void; the runtime bumps generation and frees the slot.
inline void _mlc_close(int64_t handle) {
    char* errmsg = NULL;
    int rc = mlc_close(handle, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    _mlc_throw_if_pipe_closed(rc);
}

// _mlc_throw returns a universal-conversion helper so that
// `<cond> ? _mlc_throw(msg) : someInt` type-checks in either branch of a
// conditional (both arms of morloc's `?`/`:` lower to lambdas of the same
// return type). The constructor throws, so control never reaches the
// operator T() bodies; std::terminate is just a defence in depth.
struct _MlcThrowHelper {
    template<typename T> operator T() const { std::terminate(); }
};
inline _MlcThrowHelper _mlc_throw(const std::string& msg) {
    throw MorlocException(msg);
}
// A raise whose result type is known, for a position the catch-all
// conversion above cannot fill unambiguously.
template <typename T>
T _mlc_throw_as(const std::string& msg) {
    throw MorlocException(msg);
}
// @catch: run `fallible()`; on a recoverable error, run `fallback()` and
// return its result. Template deduction picks the return type from the
// fallible thunk. The fallback must return the same type.
//
// @try body: run the thunk and convert the outcome to data. `ok` wraps the
// value, `err` the message; codegen supplies both because only it knows how
// this Try is represented in C++.
//
// MorlocPipeClosed is re-thrown ahead of the broad catch: a broken pipe is
// an <IO> condition, not a user-recoverable error, so it escapes rather than
// becoming an Err arm. All other exceptions (@throw, foreign helpers that
// raise) become Err. A failed conversion between languages escapes too
// (FAIL-7).
// The return type is deduced from `err` rather than `ok`: a Unit-returning
// intrinsic's body is `void`, so `ok(body())` is ill-formed as a deduction
// context even though the void branch never evaluates it.

template<typename MlcBody, typename MlcOk, typename MlcErr>
auto _mlc_try(MlcBody&& body, MlcOk&& ok, MlcErr&& err) -> decltype(err(std::string())) {
    // STATE-6
    size_t saved = mlc::frame_depth();
    try {
        if constexpr (std::is_void_v<decltype(body())>) {
            body();
            return ok(mlc::Unit{});
        } else {
            return ok(body());
        }
    }
    catch (const MorlocPipeClosed&) { mlc::frame_restore(saved); throw; }
    catch (const mlc::conversion_failure&) { mlc::closure_trace_add(saved); throw; }
    MLC_CATCH_FORCED_UNWIND(saved)
    catch (const std::exception& e) {
        std::string trace = mlc::failure_trace(saved);
        return err(std::string(e.what()) + trace);
    }
    catch (const char* e) {
        std::string trace = mlc::failure_trace(saved);
        return err(std::string(e ? e : "An unknown error occurred") + trace);
    }
    catch (const std::string& e) {
        std::string trace = mlc::failure_trace(saved);
        return err(e + trace);
    }
    catch (...) {
        std::string trace = mlc::failure_trace(saved);
        return err(std::string("An unknown error occurred") + trace);
    }
}

// STATE-6: the catch of a closure, which code outside morloc may call and
// whose failure it may catch. Called from that catch, so `throw;` raises the
// failure being handled, as it was thrown.
[[noreturn, gnu::noinline, gnu::cold]] static void _mlc_closure_rethrow(size_t saved) {
    try {
        throw;
    }
    catch (const MorlocPipeClosed&) { mlc::frame_restore(saved); throw; }
    MLC_CATCH_FORCED_UNWIND(saved)
    catch (...) {
        mlc::closure_trace_add(saved);
        throw;
    }
}

// STATE-5: the catch of a named leaf. Called from that catch.
[[noreturn, gnu::noinline, gnu::cold]] static void _mlc_leaf_unwind(const char* line) {
    mlc::leaf_label_add(line);
    throw;
}

// STATE-6: the catch of a leaf closure, whose `line` is null when it is
// unnamed. Called from that catch.
[[noreturn, gnu::noinline, gnu::cold]] static void _mlc_leaf_closure_unwind(const char* line) {
    size_t saved = mlc::frame_enter();
    if (line != nullptr) mlc::leaf_label_add(line);
    _mlc_closure_rethrow(saved);
}
// @fschema: read a file's element schema string without opening it.
inline std::string _mlc_fschema(const std::string& path) {
    char* errmsg = NULL;
    char* s = mlc_fschema(path.c_str(), &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    std::string out(s ? s : "");
    if (s) free(s);
    return out;
}
// @flen: total element count of an IFile (`length f`). Cheap; reads
// from the cached StreamDiag at open time.
inline int64_t _mlc_ifile_length(int64_t handle) {
    char* errmsg = NULL;
    int64_t n = mlc_ifile_length(handle, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    return n;
}

// `.[start:stop]` of a list-valued IFile, each sub-packet's part decoded
// where it lies onto the end of the list (SLOT-25).
template <typename T>
T _mlc_ifile_slice(Schema* schema, int64_t handle, std::optional<int64_t> start, std::optional<int64_t> stop) {
    struct Sliced {
        Schema* schema;
        T acc;
        T scratch;
        std::exception_ptr error;
    } ctx{schema, T{}, T{}, nullptr};
    mlc_slice_begin_fn begin = [](void* c, uint64_t n) -> int32_t {
        Sliced* d = static_cast<Sliced*>(c);
        try {
            d->acc.reserve((size_t)n);
            return 0;
        } catch (...) {
            d->error = std::current_exception();
            return 1;
        }
    };
    mlc_next_decode_fn decode = [](void* c, const void* data, morloc_space_t space) -> int32_t {
        Sliced* d = static_cast<Sliced*>(c);
        try {
            mlc_append_from_voidstar(d->schema, data, space, d->acc, d->scratch);
            return 0;
        } catch (...) {
            d->error = std::current_exception();
            return 1;
        }
    };
    mlc_ifile_walk_arg bounds[2] = {};
    if (start.has_value()) { bounds[0].has = 1; bounds[0].value = *start; }
    if (stop.has_value()) { bounds[1].has = 1; bounds[1].value = *stop; }
    char* errmsg = NULL;
    int32_t rc = mlc_ifile_slice_with(handle, bounds, begin, decode, &ctx, &errmsg);
    if (rc < 0) { PROPAGATE_ERROR(errmsg) }
    if (ctx.error) { std::rethrow_exception(ctx.error); }
    return std::move(ctx.acc);
}

// @ifile_walk: unified IFile pattern walker. The `path` encodes the
// walk-step chain (".[]", ".[:]", ".1.foo", etc.); `args` carries the
// runtime bracket bounds (Python-style optional ints; absent slots
// take the default). T is the materialized result type the wrapper
// converts the returned voidstar into.
template <typename T>
T _mlc_ifile_walk(
    Schema* schema, int64_t handle,
    const std::string& path,
    std::initializer_list<std::optional<int64_t>> args
) {
    if constexpr (is_std_vector<T>::value) {
        const std::optional<int64_t>* a = args.begin();
        if (path == ".[:]" && args.size() == 3 && (!a[2].has_value() || *a[2] == 1)) {
            return _mlc_ifile_slice<T>(schema, handle, a[0], a[1]);
        }
    }
    // Pack the optional<int64_t> args into the C-ABI struct array. The
    // struct is fixed-size (16 bytes) so a contiguous vector is the
    // natural marshal target. Empty initializer -> nullptr / n_args=0.
    std::vector<mlc_ifile_walk_arg> packed;
    packed.reserve(args.size());
    for (const auto& a : args) {
        mlc_ifile_walk_arg w{};
        if (a.has_value()) { w.has = 1; w.value = *a; }
        packed.push_back(w);
    }
    char* errmsg = NULL;
    void* voidstar = mlc_ifile_walk(
        handle, path.c_str(),
        packed.empty() ? nullptr : packed.data(),
        (uint64_t)packed.size(),
        &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    T* dummy = nullptr;
    T result = from_voidstar(schema, voidstar, dummy);
    shfree_cpp(voidstar);
    return result;
}

// @next: decode the IStream's current sub-packet as `[a]` where it lies
// and advance the cursor (SLOT-25). Empty list at EOF.
template <typename T>
T _mlc_next(Schema* schema, int64_t handle) {
    struct Decoded {
        Schema* schema;
        std::optional<T> value;
        std::exception_ptr error;
    } ctx{schema, std::nullopt, nullptr};
    mlc_next_decode_fn decode = [](void* c, const void* data, morloc_space_t space) -> int32_t {
        Decoded* d = static_cast<Decoded*>(c);
        try {
            T* dummy = nullptr;
            d->value.emplace(from_voidstar(d->schema, data, dummy, space));
            return 0;
        } catch (...) {
            d->error = std::current_exception();
            return 1;
        }
    };
    char* errmsg = NULL;
    int32_t rc = mlc_next_with(handle, decode, &ctx, &errmsg);
    if (rc < 0) { PROPAGATE_ERROR(errmsg) }
    if (ctx.error) { std::rethrow_exception(ctx.error); }
    return std::move(*ctx.value);
}

// @streamLayout: per-sub-packet layout of an IFile as `[(U64,U64,U64)]`.
// Each triple is (element_offset, element_count, uncompressed_size). T is
// the materialized result type (e.g. std::vector<std::tuple<...>>).
template <typename T>
T _mlc_stream_layout(Schema* schema, int64_t handle) {
    char* errmsg = NULL;
    void* voidstar = mlc_stream_layout(handle, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    T* dummy = nullptr;
    T result = from_voidstar(schema, voidstar, dummy);
    shfree_cpp(voidstar);
    return result;
}

// @stream: derive an IStream handle from an open IFile handle.
inline int64_t _mlc_stream(int64_t ifile_handle) {
    char* errmsg = NULL;
    int64_t h = mlc_stream(ifile_handle, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    return h;
}

// Stream opens take the table entry's root; the runtime writes its text.
template <typename Open>
inline int64_t _mlc_open_checked(Open open) {
    char* errmsg = NULL;
    int64_t h = open(&errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    if (h < 0) MLC_INTERNAL_ABORT("a stream open failed without giving a reason");
    return h;
}
inline int64_t _mlc_open_ostream(Schema* schema, const std::string& path) {
    return _mlc_open_checked([&](char** e) { return mlc_open_ostream(schema, path.c_str(), e); });
}
inline int64_t _mlc_open_istream(Schema* schema, const std::string& path) {
    return _mlc_open_checked([&](char** e) { return mlc_open_istream(schema, path.c_str(), e); });
}
inline int64_t _mlc_open_ifile(Schema* schema, const std::string& path) {
    return _mlc_open_checked([&](char** e) { return mlc_open_ifile(schema, path.c_str(), e); });
}

// @stdin / @stdout / @stderr: nullary intrinsics; the nexus owns fd 0/1/2
// and services @next / @write over the RPC socket.
inline int64_t _mlc_open_stdin(Schema* schema) {
    return _mlc_open_checked([&](char** e) { return mlc_open_stdin(schema, e); });
}
inline int64_t _mlc_open_stdout(Schema* schema) {
    return _mlc_open_checked([&](char** e) { return mlc_open_stdout(schema, e); });
}
inline int64_t _mlc_open_stderr(Schema* schema) {
    return _mlc_open_checked([&](char** e) { return mlc_open_stderr(schema, e); });
}

// The result of an mlc_write_* call: an errmsg is a recoverable error, the
// pipe-closed code its own condition.
#define MLC_WRITE_RESULT(rc, errmsg, what) \
    do { \
        if ((errmsg) != NULL) { PROPAGATE_ERROR(errmsg) } \
        _mlc_throw_if_pipe_closed(rc); \
        if ((rc) != 0) { \
            MLC_INTERNAL_ABORT(what " returned non-zero without setting errmsg (libmorloc contract violation)"); \
        } \
    } while (0)

// @write from a voidstar copy of the batch, which the runtime lays out;
// `known` is its size when the caller has it, else 0.
template <typename T>
inline void _mlc_write_copy(Schema* schema, int64_t level, const T& value, int64_t handle, size_t known = 0, MlcConverted* converted = nullptr) {
    char* errmsg = NULL;
    MlcConverted own;
    if (converted == nullptr) converted = &own;
    size_t bytes = known != 0 ? known : get_shm_size(schema, value, converted);
    void* voidstar = shmalloc_cpp(bytes);
    void* cursor = (uint8_t*)voidstar + schema->width;
    try {
        to_voidstar(voidstar, &cursor, schema, value, converted);
    } catch (...) {
        shfree_cpp(voidstar);
        throw;
    }
    if (static_cast<uint8_t*>(cursor) > static_cast<uint8_t*>(voidstar) + bytes) {
        mlc_runtime_defect("@write: a value was written past the size computed for it");
    }
    int rc = mlc_write(level, handle, voidstar, &errmsg);
    shfree_cpp(voidstar);
    MLC_WRITE_RESULT(rc, errmsg, "mlc_write");
}

// SLOT-37: aborts the open in-place batch unless `open` was cleared.
struct MlcWriteTxn {
    bool open = true;
    ~MlcWriteTxn() {
        if (open) mlc_write_abort();
    }
};

// Element `i` of a batch. std::vector<bool>::operator[] may return a bit
// proxy, whose address the walks would take, so a Bool is read out as bool.
template <typename E>
inline decltype(auto) mlc_batch_elem(const std::vector<E>& xs, size_t i) {
    if constexpr (std::is_same_v<E, bool>) {
        return static_cast<bool>(xs[i]);
    } else {
        return xs[i];
    }
}

// The morloc number a C++ type holds byte for byte, or -1.
template <typename T>
constexpr int mlc_wire_type() {
    if constexpr (std::is_same_v<T, int8_t>) return MORLOC_SINT8;
    else if constexpr (std::is_same_v<T, int16_t>) return MORLOC_SINT16;
    else if constexpr (std::is_same_v<T, int32_t>) return MORLOC_SINT32;
    else if constexpr (std::is_same_v<T, int64_t>) return MORLOC_SINT64;
    else if constexpr (std::is_same_v<T, uint8_t>) return MORLOC_UINT8;
    else if constexpr (std::is_same_v<T, uint16_t>) return MORLOC_UINT16;
    else if constexpr (std::is_same_v<T, uint32_t>) return MORLOC_UINT32;
    else if constexpr (std::is_same_v<T, uint64_t>) return MORLOC_UINT64;
    else if constexpr (std::is_same_v<T, float>) return MORLOC_FLOAT32;
    else if constexpr (std::is_same_v<T, double>) return MORLOC_FLOAT64;
    else return -1;
}

// Whether a C++ type can be a leaf: a std::string, or a vector of a type
// some morloc number holds byte for byte (not std::vector<bool>, whose bits
// have no data()).
template <typename E>
constexpr bool mlc_leaf_type() {
    if constexpr (std::is_same_v<E, std::string>) {
        return true;
    } else if constexpr (is_std_vector<E>::value) {
        return mlc_wire_type<typename E::value_type>() >= 0;
    } else {
        return false;
    }
}

// Whether a batch element of type E is a leaf the runtime writes whole from
// its bytes (SLOT-36): a std::string for a Str, a vector of numbers whose
// type is exactly the element's wire type, or a vector of uint8_t for an
// alphabet, whose symbols the runtime checks.
template <typename E>
inline bool mlc_leaf_elem(const Schema* elem) {
    if constexpr (std::is_same_v<E, std::string>) {
        return elem->type == MORLOC_STRING;
    } else if constexpr (is_std_vector<E>::value) {
        using T = typename E::value_type;
        if constexpr (mlc_wire_type<T>() >= 0) {
            const Schema* p = elem->type == MORLOC_ARRAY ? elem->parameters[0] : nullptr;
            if (p != nullptr && p->type == MORLOC_ALPHABET) return std::is_same_v<T, uint8_t> && p->width == 1;
            return p != nullptr && static_cast<int>(p->type) == mlc_wire_type<T>() && p->width == sizeof(T);
        } else {
            return false;
        }
    } else {
        return false;
    }
}

// Whether a batch element of type E is a list of leaves the runtime writes
// whole from its leaves' bytes (SLOT-36).
template <typename E>
inline bool mlc_leaf_list_elem(const Schema* elem) {
    if constexpr (is_std_vector<E>::value) {
        using L = typename E::value_type;
        if constexpr (mlc_leaf_type<L>()) {
            return elem->type == MORLOC_ARRAY && mlc_leaf_elem<L>(resolve_recur(elem->parameters[0]));
        }
    }
    return false;
}

// WIRE-15: the error for the byte at `at` of an alphabet leaf.
template <typename L>
inline std::string mlc_not_symbol(size_t at, const L& leaf) {
    std::ostringstream oss;
    oss << "a value is not a symbol of its alphabet (element " << at << ", byte " << static_cast<int>(leaf[at]) << ")";
    return oss.str();
}

// Write the batch `xs` in place (SLOT-36), or from a voidstar copy when
// the stream refuses. Each element is sized before the batch opens, except
// leaves and lists of leaves, which the runtime sizes and writes.
template <typename E>
inline void _mlc_write_batch(Schema* schema, int64_t level, const std::vector<E>& xs, int64_t handle) {
    const Schema* elem = resolve_recur(schema->parameters[0]);
    const size_t n = xs.size();
    const size_t w = elem->width;
    const bool run = (elem->fixed_width || elem->type == MORLOC_INT) && w > 0;
    const bool leaf = !run && mlc_leaf_elem<E>(elem);
    const bool pieces = !run && !leaf && mlc_leaf_list_elem<E>(elem);
    // A table element has no voidstar size; the stream refuses it in place.
    const bool sized = !run && !leaf && !pieces && elem->type != MORLOC_TABLE;
    std::vector<size_t> sizes;
    MlcConverted converted;
    if (sized) {
        MlcSizeWalk sw(elem, &converted);
        sizes.reserve(n);
        for (size_t i = 0; i < n; i++) {
            sw.total = 0;
            sw.keep.clear();
            sw.child(elem, mlc_batch_elem(xs, i), false);
            sizes.push_back(static_cast<size_t>(sw.run()));
        }
    }
    char* errmsg = NULL;
    int rc = mlc_write_begin(level, handle, 0, &errmsg);
    if (rc == MLC_WRITE_FALLBACK) {
        // The list's own size: its header, the data's alignment slack, and
        // each element's.
        size_t known = 0;
        if (sized) {
            known = schema->width + (n > 0 ? elem->data_alignment - 1 : 0);
            for (size_t s : sizes) known += s;
        }
        _mlc_write_copy(schema, level, xs, handle, known, &converted);
        return;
    }
    MLC_WRITE_RESULT(rc, errmsg, "mlc_write_begin");
    if (!run && !sized && !leaf && !pieces) mlc_runtime_defect("@write: a table batch was opened in place");
    MlcWriteTxn txn;
    const uint8_t* reached = nullptr;
    MlcWriteWalk ww(elem, nullptr, &converted);
    if (run) {
        void* no_cursor = nullptr;
        ww.place(&no_cursor, nullptr, nullptr);
        for (size_t i = 0; i < n;) {
            uint8_t* slots = nullptr;
            uint64_t k = 0;
            rc = mlc_write_place_run(n - i, reached, &slots, &k, &errmsg);
            MLC_WRITE_RESULT(rc, errmsg, "mlc_write_place_run");
            char* at = reinterpret_cast<char*>(slots);
            if constexpr (mlc_is_leaf_v<E>) {
                mlc_write_leaves(ww, elem, at, xs, i, k);
            } else {
                for (size_t j = 0; j < k; j++) ww.child(elem, at + j * w, mlc_batch_elem(xs, i + j));
                ww.run();
                ww.keep.clear();
            }
            reached = slots + k * w;
            i += k;
        }
    } else if (leaf) {
        if constexpr (mlc_leaf_type<E>()) {
            for (size_t i = 0; i < n; i++) {
                const E& x = xs[i];
                const uint8_t* end = nullptr;
                int64_t bad = -1;
                rc = mlc_write_place_bytes(reinterpret_cast<const uint8_t*>(x.data()), x.size(), 0, reached, &end, &bad, &errmsg);
                if (rc == MLC_WRITE_NOT_TEXT) {
                    // SLOT-36
                    free(errmsg);
                    txn.open = false;
                    std::ostringstream oss;
                    oss << "C++ produced a Str that is not valid UTF-8 (byte " << bad << " of " << x.size() << ")";
                    throw std::runtime_error(oss.str());
                }
                if (rc == MLC_WRITE_NOT_SYMBOL) {
                    // SLOT-36, WIRE-15
                    free(errmsg);
                    txn.open = false;
                    throw std::runtime_error(mlc_not_symbol(static_cast<size_t>(bad), x));
                }
                MLC_WRITE_RESULT(rc, errmsg, "mlc_write_place_bytes");
                reached = end;
            }
        }
    } else if (pieces) {
        if constexpr (is_std_vector<E>::value) {
            using L = typename E::value_type;
            if constexpr (mlc_leaf_type<L>()) {
                std::vector<mlc_piece_t> ps;
                for (size_t i = 0; i < n; i++) {
                    const E& x = xs[i];
                    ps.resize(x.size());
                    for (size_t j = 0; j < x.size(); j++) {
                        ps[j] = mlc_piece_t{reinterpret_cast<const uint8_t*>(x[j].data()), static_cast<uint64_t>(x[j].size())};
                    }
                    const uint8_t* end = nullptr;
                    int64_t bad_piece = -1;
                    int64_t bad = -1;
                    rc = mlc_write_place_pieces(ps.data(), ps.size(), 0, reached, &end, &bad_piece, &bad, &errmsg);
                    if (rc == MLC_WRITE_NOT_TEXT) {
                        // SLOT-36
                        free(errmsg);
                        txn.open = false;
                        std::ostringstream oss;
                        oss << "C++ produced a Str that is not valid UTF-8 (byte " << bad << " of " << x[static_cast<size_t>(bad_piece)].size() << ")";
                        throw std::runtime_error(oss.str());
                    }
                    if (rc == MLC_WRITE_NOT_SYMBOL) {
                        // SLOT-36, WIRE-15
                        free(errmsg);
                        txn.open = false;
                        throw std::runtime_error(mlc_not_symbol(static_cast<size_t>(bad), x[static_cast<size_t>(bad_piece)]));
                    }
                    MLC_WRITE_RESULT(rc, errmsg, "mlc_write_place_pieces");
                    reached = end;
                }
            }
        }
    } else {
        for (size_t i = 0; i < n; i++) {
            mlc_room_t room;
            rc = mlc_write_place(sizes[i], reached, &room, &errmsg);
            MLC_WRITE_RESULT(rc, errmsg, "mlc_write_place");
            void* cursor = room.data;
            ww.place(&cursor, reinterpret_cast<char*>(room.base), reinterpret_cast<char*>(room.origin));
            ww.child(elem, room.slot, mlc_batch_elem(xs, i));
            ww.run();
            reached = static_cast<const uint8_t*>(cursor);
        }
    }
    txn.open = false;
    rc = mlc_write_commit(reached, &errmsg);
    MLC_WRITE_RESULT(rc, errmsg, "mlc_write_commit");
}

// SIDE-12: a put that raises fails its sink, so a producer that catches the
// error cannot finish with the batch missing.
struct MlcSinkPut {
    int64_t h;
    bool done = false;
    ~MlcSinkPut() { if (!done) mlc_sink_failed(h); }
};

// @write: emit one batch. An output file's batch is encoded in place
// (SLOT-37); other streams take a voidstar copy.
template <typename T>
inline void _mlc_write(Schema* schema, int64_t level, const T& value, int64_t handle) {
    if constexpr (is_std_vector<T>::value) {
        _mlc_write_batch(schema, level, value, handle);
    } else if constexpr (is_non_vector_container_v<T>) {
        _mlc_write_batch(schema, level, to_vector(value), handle);
    } else {
        _mlc_write_copy(schema, level, value, handle);
    }
}

// SIDE-12, SLOT-35: a sink's write that throws fails its stream.
template <typename T>
inline void _mlc_sink_write(Schema* schema, int64_t level, const T& value, int64_t handle) {
    MlcSinkPut put{handle};
    _mlc_write(schema, level, value, handle);
    put.done = true;
}

// @append: open existing file for append; schema must match.
inline int64_t _mlc_append(Schema* schema, const std::string& path) {
    return _mlc_open_checked([&](char** e) { return mlc_append(schema, path.c_str(), e); });
}

// @concat: byte-level concat of stream files via sendfile.
inline void _mlc_concat(const std::vector<std::string>& paths, const std::string& dest) {
    char* errmsg = NULL;
    std::vector<const char*> raw_paths;
    raw_paths.reserve(paths.size());
    for (const auto& p : paths) {
        raw_paths.push_back(p.c_str());
    }
    int rc = mlc_concat(
        raw_paths.empty() ? nullptr : raw_paths.data(),
        raw_paths.size(),
        dest.c_str(),
        &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    if (rc != 0) {
        MLC_INTERNAL_ABORT("mlc_concat returned non-zero without setting errmsg (libmorloc contract violation)");
    }
}

// @flush: force buffered writes to be emitted as a sub-packet now.
inline void _mlc_flush(int64_t handle) {
    char* errmsg = NULL;
    int rc = mlc_flush(handle, &errmsg);
    MLC_WRITE_RESULT(rc, errmsg, "mlc_flush");
}

// @tell: elements written to @stdout so far (its element_count).
inline uint64_t _mlc_tell() {
    char* errmsg = NULL;
    uint64_t n = mlc_tell(&errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    return n;
}

// @tmpfile: create a fresh temp file (removed when the pool call ends) and
// return its path. Used by the whole-list with:/render: gather.
inline std::string _mlc_tmpfile() {
    char* errmsg = NULL;
    char* path = mlc_tmpfile(&errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    std::string result(path);
    free(path);
    return result;
}

// @close on a Str path: unlink a registered temp file. Errors if the path
// was not created by _mlc_tmpfile in this call.
inline void _mlc_unlink_tmp(const std::string& path) {
    char* errmsg = NULL;
    mlc_unlink_tmp(path.c_str(), &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
}

template <typename T>
T _mlc_from_voidstar_freed(Schema* schema, void* voidstar) {
    struct Freed {
        void* p;
        ~Freed() { shfree_cpp(p); }
    } freed{voidstar};
    T* dummy = nullptr;
    return from_voidstar(schema, voidstar, dummy);
}

// @replay: call `fn` on every frame (sub-packet) of the stream, in order,
// each as the list it holds. An empty frame is an empty list; only the end
// of the stream stops the loop.
template <typename E, typename F>
mlc::Unit _mlc_replay(Schema* schema, int64_t handle, F fn) {
    while (true) {
        char* errmsg = NULL;
        int32_t eof = 0;
        void* voidstar = mlc_next_frame(handle, &eof, &errmsg);
        if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
        if (eof) break;
        std::vector<E> frame = _mlc_from_voidstar_freed<std::vector<E>>(schema, voidstar);
        ((void)mlc::fork_guard{}, fn(frame));
    }
    return mlc::Unit{};
}

// -- Gathers (model/runtime/side.md) -------------------------------------

struct MlcGatherBase {
    const std::type_info* type;
};

template <typename L>
struct MlcGatherList : MlcGatherBase {
    std::vector<L> batches;
    MlcGatherList() : MlcGatherBase{&typeid(L)} {}
};

template <typename L>
void _mlc_gather_append(void* container, void* item) noexcept {
    auto* base = static_cast<MlcGatherBase*>(container);
    if (*base->type != typeid(L)) {
        MLC_INTERNAL_ABORT("@gather: a batch was put with another type than its gather's");
    }
    try {
        static_cast<MlcGatherList<L>*>(base)->batches.push_back(std::move(*static_cast<L*>(item)));
    } catch (...) {
        MLC_INTERNAL_ABORT("@gather: holding a batch failed");
    }
}

struct MlcSideReader {
    void* reader;
    ~MlcSideReader() { mlc_side_reader_free(reader); }
};

template <typename L, typename F>
void _mlc_side_each(Schema* schema, void* reader, F each) {
    MlcSideReader guard{reader};
    while (true) {
        char* errmsg = NULL;
        int32_t eof = 0;
        void* voidstar = mlc_side_next(reader, schema, &eof, &errmsg);
        if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
        if (eof) break;
        L batch = _mlc_from_voidstar_freed<L>(schema, voidstar);
        each(batch);
    }
}

// SIDE-6
template <typename L, typename F>
L _mlc_gather_native(Schema* schema, F f) {
    MlcGatherList<L> list;
    char* errmsg = NULL;
    int64_t h = mlc_side_new(static_cast<MlcGatherBase*>(&list), &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    try {
        ((void)mlc::fork_guard{}, f((uint64_t)h));
    } catch (...) {
        mlc_side_drop(h);
        throw;
    }
    void* reader = mlc_side_take(h, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    _mlc_side_each<L>(schema, reader, [&](L& b) { list.batches.push_back(std::move(b)); });
    if (list.batches.size() == 1) {
        return std::move(list.batches[0]);
    }
    size_t n = 0;
    for (const auto& b : list.batches) n += b.size();
    L xs;
    xs.reserve(n);
    for (auto& b : list.batches) {
        xs.insert(xs.end(), std::make_move_iterator(b.begin()), std::make_move_iterator(b.end()));
    }
    return xs;
}

// SIDE-4: a gather id puts to its record, a stream handle to its stream.
template <typename L>
void _mlc_gather_put_unguarded(Schema* schema, uint64_t h, L batch) {
    if ((int64_t)h >= 0) {
        _mlc_write(schema, 0, batch, (int64_t)h);
        return;
    }
    char* errmsg = NULL;
    int32_t r = mlc_side_with_native((int64_t)h, 0, &_mlc_gather_append<L>, &batch, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    if (r == 0) {
        void* voidstar = to_voidstar(schema, batch);
        mlc_side_put((int64_t)h, schema, voidstar, &errmsg);
        shfree_cpp(voidstar);
        if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    }
}

template <typename L>
mlc::Unit _mlc_gather_put(Schema* schema, uint64_t h, L batch) {
    MlcSinkPut put{(int64_t)h};
    _mlc_gather_put_unguarded(schema, h, std::move(batch));
    put.done = true;
    return mlc::Unit{};
}

// The handle is the stream.
template <typename L, typename F>
L _mlc_gather_file(Schema* schema, F f) {
    std::string path = _mlc_tmpfile();
    int64_t o = _mlc_open_ostream(schema, path);
    ((void)mlc::fork_guard{}, f((uint64_t)o));
    _mlc_close(o);
    L xs = _mlc_load<L>(schema, path);
    _mlc_unlink_tmp(path);
    return xs;
}

// -- Native folds (model/runtime/fold.md) --------------------------------

struct MlcFoldValueBase {
    const std::type_info* type;
};

template <typename B>
struct MlcFoldValue : MlcFoldValueBase {
    B value;
    explicit MlcFoldValue(const B& v) : MlcFoldValueBase{&typeid(B)}, value(v) {}
};

template <typename B, typename T>
T* _mlc_fold_cast(void* p) {
    auto* base = static_cast<MlcFoldValueBase*>(p);
    if (*base->type != typeid(B)) {
        MLC_INTERNAL_ABORT("@fold: a batch was put with another accumulator type than its fold's");
    }
    return static_cast<T*>(base);
}

template <typename B>
MlcFoldValue<B>* _mlc_fold_value(void* p) {
    return _mlc_fold_cast<B, MlcFoldValue<B>>(p);
}

// FOLD-6, FOLD-10: the fold's init, held by its bracket and by each put
// that copies it.
template <typename B>
struct MlcFoldInit : MlcFoldValueBase {
    std::atomic<size_t> refs{1};
    const B value;
    explicit MlcFoldInit(const B& v) : MlcFoldValueBase{&typeid(B)}, value(v) {}
};

template <typename B>
struct MlcFoldInitRef {
    MlcFoldInit<B>* init;
    ~MlcFoldInitRef() {
        if (init->refs.fetch_sub(1, std::memory_order_acq_rel) == 1) delete init;
    }
};

// FOLD-6
template <typename B>
void* _mlc_fold_fresh(void* init) noexcept {
    static_cast<MlcFoldInit<B>*>(init)->refs.fetch_add(1, std::memory_order_relaxed);
    return init;
}

template <typename B>
MlcFoldInit<B>* _mlc_fold_init(void* p) {
    return _mlc_fold_cast<B, MlcFoldInit<B>>(p);
}

template <typename B>
struct MlcFoldValues {
    void** values = NULL;
    size_t n = 0;
    ~MlcFoldValues() {
        for (size_t i = 0; i < n; i++) delete _mlc_fold_value<B>(values[i]);
        free(values);
    }
};

// FOLD-2..4: the slots, and the side records `replay` steps from a fresh
// init, combined; an empty fold is its init.
template <typename B, typename C, typename F, typename R>
B _mlc_fold_with(const B& init, C combine, F f, R replay) {
    char* errmsg = NULL;
    MlcFoldInitRef<B> ctx{new MlcFoldInit<B>(init)};
    int64_t h = mlc_fold_new(ctx.init, &_mlc_fold_fresh<B>, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    try {
        ((void)mlc::fork_guard{}, f((uint64_t)h));
    } catch (...) {
        MlcFoldValues<B> dropped;
        mlc_fold_drop(h, &dropped.values, &dropped.n);
        throw;
    }
    MlcFoldValues<B> vs;
    void* reader = mlc_fold_take(h, &vs.values, &vs.n, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    std::optional<B> side = replay(reader);
    std::optional<B> acc;
    for (size_t i = 0; i < vs.n; i++) {
        B& v = _mlc_fold_value<B>(vs.values[i])->value;
        if (acc) acc = ((void)mlc::fork_guard{}, combine(std::move(*acc), std::move(v))); else acc.emplace(std::move(v));
    }
    if (side) {
        if (acc) acc = ((void)mlc::fork_guard{}, combine(std::move(*acc), std::move(*side))); else acc.emplace(std::move(*side));
    }
    return acc ? std::move(*acc) : init;
}

template <typename B, typename L, typename S, typename C, typename F>
B _mlc_fold(Schema* schema, const B& init, S step, C combine, F f) {
    return _mlc_fold_with(init, combine, f, [&](void* reader) {
        std::optional<B> side;
        _mlc_side_each<L>(schema, reader, [&](L& b) {
            if (!side) side.emplace(init);
            side = ((void)mlc::fork_guard{}, step(std::move(*side), b));
        });
        return side;
    });
}

// SIDE-10: a schemaless side file holds only poison records.
template <typename B, typename L, typename S, typename C, typename F>
B _mlc_fold_schemaless(const B& init, S, C combine, F f) {
    return _mlc_fold_with(init, combine, f, [](void* reader) {
        MlcSideReader guard{reader};
        char* errmsg = NULL;
        int32_t eof = 0;
        mlc_side_next(reader, NULL, &eof, &errmsg);
        if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
        return std::optional<B>();
    });
}

// FOLD-1: step this thread's slot, or hand the batch to `side`.
template <typename B, typename L, typename S, typename P>
mlc::Unit _mlc_fold_step(S step, uint64_t h, const L& batch, P side) {
    char* errmsg = NULL;
    void* p = NULL;
    int32_t fresh = 0;
    int32_t r = mlc_fold_checkout((int64_t)h, &p, &fresh, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    if (r == 0) {
        side();
        return mlc::Unit{};
    }
    std::unique_ptr<MlcFoldValue<B>> v;
    try {
        if (fresh) {
            MlcFoldInitRef<B> init{_mlc_fold_init<B>(p)};
            v.reset(new MlcFoldValue<B>(init.init->value));
        } else {
            v.reset(_mlc_fold_value<B>(p));
        }
        v->value = ((void)mlc::fork_guard{}, step(std::move(v->value), batch));
    } catch (...) {
        mlc_fold_failed((int64_t)h);
        throw;
    }
    if (mlc_fold_store((int64_t)h, v.get(), &errmsg) == 0) v.release();
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    return mlc::Unit{};
}

// FOLD-1, FOLD-9: a fold id steps its slot, a stream handle takes the batch.
template <typename B, typename L, typename S>
mlc::Unit _mlc_fold_put(Schema* schema, S step, uint64_t h, const L& batch) {
    MlcSinkPut put{(int64_t)h};
    if ((int64_t)h >= 0) {
        char* errmsg = NULL;
        void* voidstar = to_voidstar(schema, batch);
        int32_t rc = mlc_put_batch((int64_t)h, voidstar, &errmsg);
        shfree_cpp(voidstar);
        MLC_WRITE_RESULT(rc, errmsg, "mlc_put_batch");
    } else {
        _mlc_fold_step<B>(step, h, batch, [&]() {
            char* errmsg = NULL;
            void* voidstar = to_voidstar(schema, batch);
            mlc_side_put((int64_t)h, schema, voidstar, &errmsg);
            shfree_cpp(voidstar);
            if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
        });
    }
    put.done = true;
    return mlc::Unit{};
}

// SIDE-10: a batch with no wire form poisons the side file.
template <typename B, typename L, typename S>
mlc::Unit _mlc_fold_put_schemaless(S step, uint64_t h, const L& batch) {
    MlcSinkPut put{(int64_t)h};
    if ((int64_t)h >= 0) {
        throw MorlocException("@fold: this fold reads its batches from a stream, but its batch type has no wire form in C++");
    }
    _mlc_fold_step<B>(step, h, batch, [&]() {
        char* errmsg = NULL;
        mlc_side_put((int64_t)h, NULL, NULL, &errmsg);
        if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    });
    put.done = true;
    return mlc::Unit{};
}

// The reply to a call: a failure it reports is thrown, and the block it
// names is tracked.
static uint8_t* _mlc_call_result(uint8_t* result) {
    {
        char* fail_check_err = NULL;
        char* fail_msg = get_morloc_data_packet_error_message(
            (const uint8_t*)result, &fail_check_err);
        if (fail_check_err != NULL) { free(fail_check_err); }
        if (fail_msg != NULL) {
            std::string msg(fail_msg);
            free(fail_msg);
            bool pipe_closed = morloc_packet_is_pipe_closed(result);
            bool conversion_failed = morloc_packet_is_conversion_failure(result);
            free(result);
            if (pipe_closed) {
                throw MorlocPipeClosed(msg);
            }
            if (conversion_failed) {
                _mlc_throw_conversion_failure(std::move(msg));
            }
            throw MorlocException(msg);
        }
    }

    // SHM-13: the result's block, checked.
    {
        char* resolve_err = NULL;
        absptr_t res_block = mlc_packet_block(result, &resolve_err);
        if (resolve_err) { free(result); }
        PROPAGATE_INFRA_ERROR(resolve_err)
        if (res_block) {
            // SHM-3, SHM-8
            _shm_tracker_live().push_back({res_block});
        }
    }

    return result;
}

// Array-based foreign call: send a local-call packet carrying a runtime-sized
// list of argument packets to the pool listening on `socket_filename`. Used by
// the variadic `foreign_call` below and by defunctionalized-closure reflection,
// where the captured-argument count is only known at runtime. The caller owns
// `args_array`. A failure the callee reports is thrown, so the caller's
// container unwinds; a failure to reach the callee ends the pool (PANIC-5).
uint8_t* foreign_call_v(const char* socket_filename, size_t mid, const uint8_t** args_array, size_t nargs) {
    char* errmsg = NULL;

    std::string socket_path = std::string(g_tmpdir) + "/" + socket_filename;

    uint8_t* packet = make_morloc_local_call_packet((uint32_t)mid, args_array, nargs, &errmsg);
    PROPAGATE_INFRA_ERROR(errmsg)

    uint8_t* result = send_and_receive_over_socket(socket_path.c_str(), packet, &errmsg);

    free(packet);
    PROPAGATE_INFRA_ERROR(errmsg)

    return _mlc_call_result(result);
}

// A call sent to run as a job of its own.
uint8_t* _mlc_remote_call(int mid, const char* socket, const char* cache, const resources_t* resources, const uint8_t** args, size_t nargs) {
    char* errmsg = NULL;
    uint8_t* result = remote_call(mid, socket, cache, resources, args, nargs, &errmsg);
    PROPAGATE_ERROR(errmsg)
    return _mlc_call_result(result);
}

// Variadic wrapper over foreign_call_v: gather a compile-time NULL-terminated
// argument list into an array and delegate. The array is freed on both the
// normal-return and the throw path so no ownership leaks across foreign_call_v.
uint8_t* foreign_call(const char* socket_filename, size_t mid, ...) {
    va_list args;
    size_t nargs = 0;

    // Count arguments (must be NULL-terminated)
    va_start(args, mid);
    while (va_arg(args, uint8_t*) != NULL) nargs++;
    va_end(args);

    // Allocate and populate args array
    const uint8_t** args_array = (const uint8_t**)malloc((nargs + 1) * sizeof(uint8_t*));
    if (!args_array) MLC_INTERNAL_ABORT("malloc failed in foreign_call (OOM)");

    va_start(args, mid);
    for (size_t i = 0; i < nargs; i++) {
        args_array[i] = va_arg(args, uint8_t*);
    }
    args_array[nargs] = NULL;  // Sentinel
    va_end(args);

    uint8_t* result;
    try {
        result = foreign_call_v(socket_filename, mid, args_array, nargs);
    } catch (...) {
        free(args_array);
        throw;
    }
    free(args_array);
    return result;
}


// Defunctionalized-closure support (C++ producer side). A morloc function value
// is a std::function that actually holds a MorlocClosure functor carrying the
// manifold id and a reifier for its captured values. Applying it forwards to
// the wrapped native call (intra-language cost unchanged); reifying it (when it
// crosses a language boundary) recovers (home_language, mid, captured_packets)
// so the far side can call back via foreign_call on the mid. The value is stored
// through std::function so cppTypeOf is unchanged -- recovery is via target<>.
// A closure value has the concrete signature 'R(A...)'. It is callable
// (operator() forwards to the wrapped native bind -- intra-language cost is one
// extra indirection, no different from a std::function) so it works both when
// stored in a std::function<R(A...)> and when a template HOF deduces its type
// directly; and it carries the manifold id + captured-value reifier so that,
// when it crosses a boundary, reify can recover (home_language, mid, captured).
// A closure reflected from another pool is a MorlocClosure too, whose
// `home` names that pool: reifying it hands back the origin it came with.
//
// `apply1`, when set, applies the closure to its first argument the way
// morloc does ('mlc_apply1'): a staged closure runs its stage when it has
// the arguments before the stage point, and any closure that can cross keeps
// its origin, with the argument appended to its captured values.
template <class R, class... A> struct mlc_apply1_slot { using type = bool; };
template <class R, class A1, class... A> struct mlc_apply1_slot<R, A1, A...> {
    using type = std::function<std::function<R(A...)>(const A1&)>;
};

template <class Sig> struct MorlocClosure;
template <class R, class... A>
struct MorlocClosure<R(A...)> {
    std::function<R(A...)> fn;
    int64_t mid;
    std::function<std::vector<std::vector<uint8_t>>()> reify_captured;
    std::string home = "cpp";
    typename mlc_apply1_slot<R, A...>::type apply1{};
    // Each argument is forwarded as the signature passes it (CPP-7).
    R operator()(A... args) const { return fn(std::forward<A>(args)...); }
};

// Serialize one captured native value into a SELF-CONTAINED packet for the
// closure wire form: the value is embedded in the packet
// (PACKET_SOURCE_MESG) rather than left as a shared-memory relptr
// (PACKET_SOURCE_RPTR), which would dangle once the producing manifold's
// SHM is reclaimed -- before the crossed closure is applied back. The
// returned byte vector owns its bytes and is portable across pools (and
// --no-shm).
template <typename T>
std::vector<uint8_t> _mlc_reify_capture(const T& value, Schema* schema) {
    uint8_t* packet = _put_value(value, schema, true);
    const morloc_packet_header_t* h = (const morloc_packet_header_t*)packet;
    size_t n = sizeof(morloc_packet_header_t) + h->offset + h->length;
    std::vector<uint8_t> bytes(packet, packet + n);
    free(packet);
    return bytes;
}

// Reify a crossing closure into its wire tuple (home_language, mid, captured).
template <class R, class... A>
std::tuple<std::string, int64_t, std::vector<std::vector<uint8_t>>>
_mlc_reify(const std::function<R(A...)>& f) {
    const auto* clo = f.template target<MorlocClosure<R(A...)>>();
    if (clo == nullptr) {
        _mlc_refuse_conversion("cannot reify a non-morloc C++ closure");
    }
    return std::make_tuple(clo->home, clo->mid, clo->reify_captured());
}

// Serialize an argument appended to a closure's captured values; a function
// argument is reified first.
template <typename T>
std::vector<uint8_t> _mlc_reify_arg(const T& value, Schema* schema) {
    return _mlc_reify_capture(value, schema);
}
template <class R, class... A>
std::vector<uint8_t> _mlc_reify_arg(const std::function<R(A...)>& f, Schema* schema) {
    return _mlc_reify_capture(_mlc_reify(f), schema);
}

typedef std::vector<std::vector<uint8_t>> mlc_captured_t;

// Streamed @parse argument: a channel is one handle for both ends. The
// producer writes it as its OStream and the reader reads it as an IStream.
inline int64_t _mlc_open_channel(Schema* schema) {
    return _mlc_open_checked([&](char** e) { return mlc_open_channel(schema, e); });
}

// Start the producer `f` on the channel as a separate dispatch in its home
// pool, without waiting for it. `schema` encodes the handle as the
// producer's OStream argument.
template <class R, class H>
mlc::Unit _mlc_spawn(const std::function<R(H)>& f, int64_t handle, Schema* schema) {
    auto [home, mid, captured] = _mlc_reify(f);
    captured.push_back(_mlc_reify_capture(handle, schema));
    std::vector<const uint8_t*> args;
    for (const auto& c : captured) args.push_back(c.data());
    std::string sock = std::string(g_tmpdir) + "/" + mlc_pool_socket(home);
    char* errmsg = NULL;
    mlc_spawn(sock.c_str(), (uint32_t)mid, args.data(), args.size(), handle, &errmsg);
    if (errmsg != NULL) { PROPAGATE_ERROR(errmsg) }
    return mlc::Unit{};
}

// Release the channel. Raises the producer's failure if the reader saw it.
inline mlc::Unit _mlc_settle(int64_t handle) {
    char* errmsg = NULL;
    mlc_settle(handle, &errmsg);
    if (errmsg != NULL) {
        std::string msg(errmsg);
        free(errmsg);
        throw MorlocException(msg);
    }
    return mlc::Unit{};
}

// A closure that can cross, applied to its first arguments one at a time,
// stays a closure of the same manifold: the arguments join its captured
// values. `encoders` turn each remaining argument into its packet, used
// only if it is reified.
// A closure applied to its first argument `x`: the thunk that reifies it
// (the argument appended to the captured values) and the schemas of the
// arguments it still takes.
typedef std::function<std::vector<uint8_t>(const void*)> mlc_arg_encoder;

template <class X>
std::pair<std::function<mlc_captured_t()>, std::vector<mlc_arg_encoder>>
mlc_pap_step(const std::function<mlc_captured_t()>& reify, const std::vector<mlc_arg_encoder>& encoders, const X& x) {
    mlc_arg_encoder e = encoders.empty() ? mlc_arg_encoder() : encoders.front();
    std::vector<mlc_arg_encoder> rest;
    if (!encoders.empty()) rest.assign(encoders.begin() + 1, encoders.end());
    std::function<mlc_captured_t()> reify2 = [reify, x, e]() {
        if (!e) _mlc_refuse_conversion("cannot reify a closure whose argument has no wire form");
        mlc_captured_t v = reify();
        v.push_back(e(&x));
        return v;
    };
    return {reify2, rest};
}

template <class R, class... A> struct mlc_pap;
template <class R> struct mlc_pap<R> {
    static MorlocClosure<R()> make(std::function<R()> fn, int64_t mid,
                                   std::function<mlc_captured_t()> reify,
                                   std::string home, std::vector<mlc_arg_encoder>) {
        return MorlocClosure<R()>{fn, mid, reify, home};
    }
};
template <class R, class A1, class... A> struct mlc_pap<R, A1, A...> {
    static MorlocClosure<R(A1, A...)> make(std::function<R(A1, A...)> fn, int64_t mid,
                                           std::function<mlc_captured_t()> reify,
                                           std::string home, std::vector<mlc_arg_encoder> schemas) {
        MorlocClosure<R(A1, A...)> c{fn, mid, reify, home};
        c.apply1 = [fn, mid, reify, home, schemas](const A1& x) -> std::function<R(A...)> {
            auto [reify2, rest] = mlc_pap_step(reify, schemas, x);
            std::function<R(A...)> fn2 = [fn, x](A... r) { return fn(x, std::forward<A>(r)...); };
            return mlc_pap<R, A...>::make(fn2, mid, reify2, home, rest);
        };
        return c;
    }
};

// A staged closure: after its arguments `First` it runs `stage` (its stage
// entry, bound to its captured values), once, and the closure of `Rest`
// that the stage returns is the result.
template <class... T> struct mlc_types {};
template <class R, class First, class Rest> struct mlc_staged;
template <class R, class F1, class... F, class... Rest>
struct mlc_staged<R, mlc_types<F1, F...>, mlc_types<Rest...>> {
    typedef std::function<std::function<R(Rest...)>(F1, F...)> stage_t;
    static MorlocClosure<R(F1, F..., Rest...)> make(std::function<R(F1, F..., Rest...)> fn, int64_t mid,
                                                    std::function<mlc_captured_t()> reify,
                                                    std::string home, std::vector<mlc_arg_encoder> schemas,
                                                    stage_t stage) {
        MorlocClosure<R(F1, F..., Rest...)> c{fn, mid, reify, home};
        c.apply1 = [fn, mid, reify, home, schemas, stage](const F1& x) -> std::function<R(F..., Rest...)> {
            if constexpr (sizeof...(F) == 0) {
                return stage(x);
            } else {
                auto [reify2, rest] = mlc_pap_step(reify, schemas, x);
                std::function<R(F..., Rest...)> fn2 = [fn, x](F... f, Rest... r) { return fn(x, f..., r...); };
                std::function<std::function<R(Rest...)>(F...)> stage2 = [stage, x](F... f) { return stage(x, f...); };
                return mlc_staged<R, mlc_types<F...>, mlc_types<Rest...>>::make(fn2, mid, reify2, home, rest, stage2);
            }
        };
        return c;
    }
};

// The closures of a function signature, by the number of arguments before
// the stage point of a staged one.
template <size_t K, class Done, class Todo, bool = (K == 0)> struct mlc_split;
template <size_t K, class Done, class Todo> struct mlc_split<K, Done, Todo, true> {
    typedef Done first;
    typedef Todo rest;
};
template <size_t K, class... D, class T1, class... T>
struct mlc_split<K, mlc_types<D...>, mlc_types<T1, T...>, false>
    : mlc_split<K - 1, mlc_types<D..., T1>, mlc_types<T...>> {};

template <class Sig> struct mlc_pap_sig;
template <class R, class... A> struct mlc_pap_sig<R(A...)> : mlc_pap<R, A...> {};

template <size_t K, class Sig> struct mlc_staged_sig;
template <size_t K, class R, class... A>
struct mlc_staged_sig<K, R(A...)>
    : mlc_staged<R, typename mlc_split<K, mlc_types<>, mlc_types<A...>>::first,
                 typename mlc_split<K, mlc_types<>, mlc_types<A...>>::rest> {};

// Apply a function value to its first argument. A closure morloc made
// knows how (its `apply1`); any other function keeps the argument.
template <class R, class A1, class... A>
std::function<R(A...)> mlc_apply1(const std::function<R(A1, A...)>& f, const A1& x) {
    const auto* clo = f.template target<MorlocClosure<R(A1, A...)>>();
    if (clo != nullptr && clo->apply1) {
        return clo->apply1(x);
    }
    return [f, x](A... r) { return f(x, std::forward<A>(r)...); };
}

// The reify thunk of a closure that never crosses.
inline mlc_captured_t mlc_unreifiable() {
    _mlc_refuse_conversion("cannot reify a non-morloc C++ closure");
}






#include <variant>

namespace mlc {
// OWN-8: the result of a manifold that may return what its caller lent it,
// or a value of its own. Read in place with get(); own() takes it, copying
// only a lent value.
template <class T>
class lent_or {
  public:
    template <class U>
      requires (!std::is_same_v<std::remove_cvref_t<U>, lent_or>) && std::is_constructible_v<T, U&&>
    lent_or(U&& x) : v_(std::in_place_index<1>, std::forward<U>(x)) {}
    lent_or(lent_or&&) = default;
    lent_or& operator=(lent_or&&) = default;
    lent_or(const lent_or&) = delete;
    lent_or& operator=(const lent_or&) = delete;
    static lent_or lend(const T& x) { return lent_or(&x); }
    static lent_or lend(const T&&) = delete;
    const T& get() const { return v_.index() == 0 ? *std::get<0>(v_) : std::get<1>(v_); }
    T take() && {
        if (v_.index() == 0) return *std::get<0>(v_);
        return std::move(std::get<1>(v_));
    }
  private:
    explicit lent_or(const T* p) : v_(std::in_place_index<0>, p) {}
    std::variant<const T*, T> v_;
};

template <class T> lent_or<T> lent(const T& x) { return lent_or<T>::lend(x); }
template <class T> lent_or<T> lent(const T&&) = delete;
template <class T> T own(lent_or<T>&& r) { return std::move(r).take(); }
template <class T> const T& place(const T& x) { return x; }
template <class T> const T& place(const T&&) = delete;
}

// AUTO signatures statements start
// <<<BREAK>>>
// AUTO signatures statements end



// AUTO manifolds statements start
// <<<BREAK>>>
// AUTO manifolds statements end



// AUTO dispatch start
// <<<BREAK>>>
// AUTO dispatch end


// The fail packet of a failure that escaped a dispatch: its message, the
// trace of named calls it unwound through (DIAG-5, STATE-6), and under
// --debug the drained debug trace.
static uint8_t* make_fail_packet_with_trace(const char* msg0, size_t saved) {
    std::string withTrace = mlc::failure_trace(saved);
    withTrace.insert(0, msg0);
    if (saved == 0) mlc::closure_traces_drop_thread();
    const char* msg = withTrace.c_str();
    char* trace = morloc_debug_drain_frames();
    if (trace == NULL) {
        return make_fail_packet(msg);
    }
    std::string combined;
    combined.reserve(strlen(msg) + strlen(trace) + 2);
    combined.append(msg);
    combined.append("\n");
    combined.append(trace);
    free(trace);
    return make_fail_packet(combined.c_str());
}

// STATE-6: a dispatch left normally finds the depth it saved.
static inline uint8_t* _mlc_dispatch_balanced(uint8_t* result, size_t saved) {
    if (mlc::frame_depth() != saved) {
        mlc_runtime_defect("frame stack depth " + std::to_string(mlc::frame_depth())
            + " at the end of a dispatch that began at " + std::to_string(saved));
    }
    if (saved == 0) mlc::closure_traces_drop_thread();
    return result;
}

// Wrappers to adapt compiler-generated dispatch functions to pool_dispatch_fn_t.
// These catch C++ exceptions so the C pool_main never sees them. External
// linkage so the (member-agnostic) host translation unit can register them.
uint8_t* cpp_local_dispatch(uint32_t mid, const uint8_t** args,
                                    size_t nargs, void* ctx) {
    (void)nargs; (void)ctx;
    // Anything a non-dispatch use of this thread left behind; a dispatch's
    // own entries are released as its reply is sent (release_dispatch).
    _shm_tracker_flush();
    morloc_debug_flush_dispatch();
    size_t saved = 0;
    try {
        saved = mlc::frame_enter();
        return _mlc_dispatch_balanced(local_dispatch(mid, args), saved);
    } catch (const MorlocPipeClosed& e) {
        mlc::frame_restore(saved);
        // Broken pipe: a distinguished, non-abort failure. The nexus owns
        // fd 1 and decides the pipeline exit status.
        return make_pipe_closed_packet(e.what());
    } catch (const mlc::conversion_failure& e) {
        morloc_note_conversion_failure(e.what());
        return make_fail_packet_with_trace(e.what(), saved);
    } catch (const std::exception& e) {
        return make_fail_packet_with_trace(e.what(), saved);
    } catch (const char* e) {
        return make_fail_packet_with_trace(e ? e : "An unknown error occurred", saved);
    } catch (const std::string& e) {
        return make_fail_packet_with_trace(e.c_str(), saved);
    } catch (...) {
        return make_fail_packet_with_trace("An unknown error occurred", saved);
    }
}

uint8_t* cpp_remote_dispatch(uint32_t mid, const uint8_t** args,
                                     size_t nargs, void* ctx) {
    (void)nargs; (void)ctx;
    // Every entry in the tracker is a reference this pool owns: a block it
    // allocated, an argument it took a reference on, or a result reference
    // inherited from a callee. Anyone holding a packet that left this pool
    // holds a separate reference taken before it was sent. So releasing at
    // a dispatch boundary is safe here for the same reason it is safe in
    // the local dispatcher, and the two should not differ.
    _shm_tracker_flush();
    morloc_debug_flush_dispatch();
    size_t saved = 0;
    try {
        saved = mlc::frame_enter();
        return _mlc_dispatch_balanced(remote_dispatch(mid, args), saved);
    } catch (const MorlocPipeClosed& e) {
        mlc::frame_restore(saved);
        // Broken pipe: a distinguished, non-abort failure. The nexus owns
        // fd 1 and decides the pipeline exit status.
        return make_pipe_closed_packet(e.what());
    } catch (const mlc::conversion_failure& e) {
        morloc_note_conversion_failure(e.what());
        return make_fail_packet_with_trace(e.what(), saved);
    } catch (const std::exception& e) {
        return make_fail_packet_with_trace(e.what(), saved);
    } catch (const char* e) {
        return make_fail_packet_with_trace(e ? e : "An unknown error occurred", saved);
    } catch (const std::string& e) {
        return make_fail_packet_with_trace(e.c_str(), saved);
    } catch (...) {
        return make_fail_packet_with_trace("An unknown error occurred", saved);
    }
}


// WPOOL-3: what a parallel helper's job-end hook reads of this translation
// unit's thread-local state.
static size_t _mlc_par_tracker_size() { return _shm_tracker_live().size(); }
static void _mlc_par_tracker_move(std::vector<absptr_t>& out) {
    ShmTracker& t = _shm_tracker_live();
    for (const ShmEntry& e : t) out.push_back(e.ptr);
    t.clear();
}
static void _mlc_par_tracker_add(const std::vector<absptr_t>& in) {
    ShmTracker& t = _shm_tracker_live();
    for (absptr_t p : in) t.push_back({p});
}
static bool _mlc_par_reading_runtime_value() { return mlc_reading_runtime_value; }
static bool _mlc_par_pipe_closed() {
    try {
        throw;
    } catch (const MorlocPipeClosed&) {
        return true;
    } catch (...) {
        return false;
    }
}
static const mlc::par_tracker_ops _mlc_par_ops = {
    _mlc_par_tracker_size, _mlc_par_tracker_move, _mlc_par_tracker_add,
    _mlc_par_reading_runtime_value, _mlc_par_pipe_closed,
};

// Registration entry called by the member-agnostic host translation unit.
// The host owns main() and the pool_main loop; this hook wires the C++
// member's dispatchers, tmpdir, and schema table into the pool config.
// cpp_local_dispatch/cpp_remote_dispatch, g_tmpdir and _init_schemas all live in this (member) translation unit.
void cpp_register(pool_config_t* config, const char* tmpdir) {
    g_tmpdir = strdup(tmpdir);
    config->local_dispatch = cpp_local_dispatch;
    config->remote_dispatch = cpp_remote_dispatch;
    config->dispatch_ctx = NULL;
    config->release_dispatch = _shm_tracker_flush;
    mlc::par_register(&_mlc_par_ops);
    _init_schemas();
}
