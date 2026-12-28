#ifndef __CPPMORLOC_HPP__
#define __CPPMORLOC_HPP__

#include <vector>
#include <map>
#include <unordered_map>
#include <typeinfo>
#include <memory>
#include <stack>
#include <list>
#include <forward_list>
#include <queue>
#include <deque>
#include <optional>
#include <variant>

#include <algorithm>
#include <tuple>
#include <stdexcept>
#include <cstring>
#include <string>
#include <sstream>
#include <limits>
#include <cmath>
#include <type_traits>
#include <atomic>

#include "morloc.h"
#include "mlc_rec.hpp"

// Every switch over a serial type names each kind, so a new kind cannot
// fall into a default written before it existed.
#pragma GCC diagnostic push
#pragma GCC diagnostic error "-Wswitch-enum"

extern "C" const char* mlc_frame_enter(const char* frame);
extern "C" void mlc_frame_leave(const char* prev);
extern "C" const char* mlc_current_frame(size_t* len);

namespace mlc {
// Under --debug, marks the manifold this thread is executing for the
// duration of a scope, so a fatal signal is reported against it.
struct frame_scope {
    const char* prev;
    explicit frame_scope(const char* frame) noexcept : prev(mlc_frame_enter(frame)) {}
    ~frame_scope() { mlc_frame_leave(prev); }
    frame_scope(const frame_scope&) = delete;
    frame_scope& operator=(const frame_scope&) = delete;
};

// The thread's frame stack (STATE-5): base[1..depth] are the trace lines of
// the named calls recorded on it, outermost first.
struct frame_stack {
    const char** base;
    size_t cap;
    size_t depth;
};
// A pool links libcppmorloc.a into its executable, so on ELF the stack is
// addressed at a fixed offset from the thread pointer and a push holds no
// register across the calls that follow it.
#if defined(__ELF__)
extern thread_local constinit frame_stack frames_ __attribute__((tls_model("local-exec")));
#else
extern thread_local constinit frame_stack frames_;
#endif

// Reserves the calling thread's stack. A thread reaches generated code only
// through a boundary, which calls this first ('frame_enter').
void frame_init();

// The reservation holds more calls than the thread's machine stack can, so
// a push needs no check; a guard page follows it.
inline void frame_push(const char* line) {
    size_t depth = frames_.depth + 1;
    frames_.base[depth] = line;
    std::atomic_signal_fence(std::memory_order_seq_cst);
    frames_.depth = depth;
}

// STATE-6: a boundary's entry; the depth it saves.
inline size_t frame_enter() {
    if (frames_.base == nullptr) [[unlikely]] frame_init();
    return frames_.depth;
}

inline void frame_pop() noexcept { frames_.depth--; }

inline size_t frame_depth() noexcept { return frames_.depth; }

inline void frame_restore(size_t saved) noexcept { frames_.depth = saved; }

// STATE-6: restores `saved` and returns the lines above it, innermost first.
std::string frame_take(size_t saved);
// FORK-17
extern std::atomic<uint64_t> fork_count;
struct fork_guard {
    uint64_t at = fork_count.load(std::memory_order_relaxed);
    ~fork_guard() {
        if (fork_count.load(std::memory_order_relaxed) != at) mlc_exit_forked();
    }
};
// FAIL-7: a value could not be converted between languages. It is not a
// std::exception, so neither `@try` nor code that catches those holds it.
class conversion_failure {
public:
    explicit conversion_failure(std::string msg) : msg_(std::move(msg)) {}
    const char* what() const noexcept { return msg_.c_str(); }
private:
    std::string msg_;
};
// STATE-6: a closure's catch: restores `saved` and keeps the labels above it
// beside the failure being handled.
void closure_trace_add(size_t saved) noexcept;
// STATE-5, STATE-6: a leaf's label, for the failure being handled.
void leaf_label_add(const char* line) noexcept;
// STATE-6: the labels kept beside the failure being handled, once.
std::string closure_labels() noexcept;
// STATE-6: a report's trace: those labels, then the calls above `saved`,
// which it restores.
std::string failure_trace(size_t saved) noexcept;
// STATE-6: at the end of a thread's outermost dispatch.
void closure_traces_drop_thread() noexcept;
// STATE-8: no release is in progress and none is deferred.
bool arm_idle() noexcept;
// WPOOL-3: the pool translation unit's tracker and flags, for the job-end
// hook of a parallel helper; registered once, at cpp_register.
struct par_tracker_ops {
    size_t (*size)();
    void (*move_to)(std::vector<absptr_t>& out);
    void (*add)(const std::vector<absptr_t>& in);
    bool (*reading_runtime_value)();
    bool (*pipe_closed)();
};
void par_register(const par_tracker_ops* ops);
}

// ============================================================
// Type traits for container dispatch
// ============================================================

template<typename T> struct is_std_vector : std::false_type {};
template<typename T, typename A> struct is_std_vector<std::vector<T, A>> : std::true_type {};

template<typename T> struct is_std_list : std::false_type {};
template<typename T, typename A> struct is_std_list<std::list<T, A>> : std::true_type {};

template<typename T> struct is_std_forward_list : std::false_type {};
template<typename T, typename A> struct is_std_forward_list<std::forward_list<T, A>> : std::true_type {};

template<typename T> struct is_std_deque : std::false_type {};
template<typename T, typename A> struct is_std_deque<std::deque<T, A>> : std::true_type {};

template<typename T> struct is_std_stack : std::false_type {};
template<typename T, typename C> struct is_std_stack<std::stack<T, C>> : std::true_type {};

template<typename T> struct is_std_queue : std::false_type {};
template<typename T, typename C> struct is_std_queue<std::queue<T, C>> : std::true_type {};

template<typename T> struct is_std_tuple : std::false_type {};
template<typename... Args> struct is_std_tuple<std::tuple<Args...>> : std::true_type {};

template<typename T> struct is_std_pair : std::false_type {};
template<typename A, typename B> struct is_std_pair<std::pair<A, B>> : std::true_type {};

template<typename T> struct is_std_optional : std::false_type {};
template<typename T> struct is_std_optional<std::optional<T>> : std::true_type {};

// shared_ptr<T> is the C++ surface form for a `?T` field at a recursive
// cycle position (T's body would be incomplete inside its own
// definition). `nullptr == absent`. The marshalling layer detects this
// shape and handles the wire-format relptr at the field's slot.
template<typename T> struct is_std_shared_ptr : std::false_type {};
template<typename T> struct is_std_shared_ptr<std::shared_ptr<T>> : std::true_type {};

template<typename T>
inline constexpr bool is_non_vector_container_v =
    is_std_list<T>::value || is_std_forward_list<T>::value ||
    is_std_deque<T>::value || is_std_stack<T>::value ||
    is_std_queue<T>::value;

// ============================================================
// Field representation dispatch (D1)
// ============================================================
//
// The morloc encoding rule for `?T` at C++ field positions:
//   - `?T` -> std::optional<T> everywhere sizeof(T) is known.
//   - `?T` -> some pointer-shape (null == absent) at recursive-cycle
//     positions where sizeof(T) is not yet known.
//
// The pointer-shape is std::shared_ptr<const T> (CPP-6). The codegen emits
// generic wrap/deref calls; the value/pointer axis is enforced by
// static_assert: a user-supplied struct that puts optional<T> where the rule
// says pointer (or vice versa) gets a clear error.

namespace mlc {

// A list literal of type C, written `mlc::list_of<C>{a, b}.value`. Each
// element is copy-initialized (no explicit constructors), then appended.
template <typename T, typename A>
T list_elem(A&& a) {
    return std::forward<A>(a);
}

template <typename T, typename C, typename A>
void push_one(C& c, A&& a) {
    if constexpr (std::is_same_v<std::remove_cvref_t<A>, T>) {
        c.push_back(std::forward<A>(a));
    } else {
        c.push_back(list_elem<T>(std::forward<A>(a)));
    }
}

template <typename C>
struct list_of {
    C value;
    template <typename... A>
    list_of(A&&... a) : value(build(std::forward<A>(a)...)) {}

    template <typename... A>
    static C build(A&&... a) {
        if constexpr (requires { typename C::value_type; }) {
            using T = typename C::value_type;
            if constexpr (requires(C& c, T&& t) { c.push_back(std::move(t)); }) {
                C c;
                if constexpr (requires { c.reserve(sizeof...(A)); }) {
                    c.reserve(sizeof...(A));
                }
                (push_one<T>(c, std::forward<A>(a)), ...);
                return c;
            } else if constexpr (requires(C& c, T&& t) { c.insert(std::move(t)); }) {
                C c;
                (c.insert(list_elem<T>(std::forward<A>(a))), ...);
                return c;
            } else {
                return C{std::forward<A>(a)...};
            }
        } else {
            return C{std::forward<A>(a)...};
        }
    }
};

template<typename T> using is_pointer_shape = is_std_shared_ptr<T>;

// Pointer-shape traits. Primary intentionally undefined; only
// recognized pointer kinds get specializations.
template<typename FieldT> struct pointer_traits;

template<typename T>
struct pointer_traits<std::shared_ptr<T>> {
    static_assert(std::is_const_v<T>,
        "CPP-6: a recursive record field is a std::shared_ptr<const T>");
    using inner = std::remove_const_t<T>;
    static std::shared_ptr<T> wrap(inner&& v)          { return mlc::make_arm<inner>(std::move(v)); }
    static std::shared_ptr<T> wrap(const inner& v)     { return mlc::make_arm<inner>(v); }
    static std::shared_ptr<T> absent()                 { return nullptr; }
    static const inner& deref(const std::shared_ptr<T>& p) { return *p; }
    static bool has_value(const std::shared_ptr<T>& p) { return p != nullptr; }
};

template<typename FieldT>
FieldT wrap_field_absent() {
    if constexpr (is_pointer_shape<FieldT>::value) {
        return pointer_traits<FieldT>::absent();
    } else if constexpr (is_std_optional<FieldT>::value) {
        return std::nullopt;
    } else {
        static_assert(sizeof(FieldT) == 0,
            "wrap_field_absent called on a non-nullable field type. "
            "Only pointer-shapes and std::optional<T> can be absent.");
        return FieldT{};
    }
}

// Generic field-construction entry point: the codegen emits
//   {a, mlc::wrap_field<decltype(rec_t::field)>(value)}
// at every aggregate-init / field-assign site. The static_assert
// enforces the value/pointer axis of the encoding rule: ?T at a
// recursive-cycle position must be pointer-shaped; ?T everywhere
// else must be std::optional<T>; non-optional fields pass through.
//
// The `Inner = std::optional<T>` branch handles the case where the
// codegen emits a typed empty optional (e.g. `std::optional<T>{}`
// for a Null literal). At a pointer-shape field that means "absent";
// at an optional field it's a direct copy. The codegen uses the
// typed empty-optional form so foreign-call argument positions
// retain template-argument deducibility (bare `std::nullopt` has
// type `nullopt_t` and cannot pin a template parameter).
template<typename FieldT, typename Inner>
FieldT wrap_field(Inner&& v) {
    using InnerBare = std::remove_cv_t<std::remove_reference_t<Inner>>;
    static_assert(
        is_pointer_shape<FieldT>::value
            || std::is_same_v<FieldT, std::optional<InnerBare>>
            || is_std_optional<InnerBare>::value
            || std::is_constructible_v<FieldT, Inner>,
        "Field type doesn't match the morloc encoding rule. "
        "?T at a recursive-cycle position expects "
        "std::shared_ptr<const T> (CPP-6); "
        "?T everywhere else expects std::optional<T>; "
        "non-optional fields expect T directly."
    );
    if constexpr (std::is_same_v<InnerBare, FieldT>) {
        return std::forward<Inner>(v);
    } else if constexpr (is_std_optional<InnerBare>::value) {
        if (!v.has_value()) return wrap_field_absent<FieldT>();
        if constexpr (is_pointer_shape<FieldT>::value) {
            return pointer_traits<FieldT>::wrap(std::move(*v));
        } else if constexpr (is_std_optional<FieldT>::value) {
            return FieldT(std::move(*v));
        } else {
            return FieldT(std::move(*v));
        }
    } else if constexpr (is_pointer_shape<FieldT>::value) {
        return pointer_traits<FieldT>::wrap(std::forward<Inner>(v));
    } else if constexpr (is_std_optional<FieldT>::value) {
        return FieldT(std::forward<Inner>(v));
    } else {
        return FieldT(std::forward<Inner>(v));
    }
}

// Null-literal overload: morloc's `Null` codegens to `std::nullopt`,
// which then flows into the field-construction site. For an optional
// field that's just an assignment; for a pointer-shape field it must
// resolve to nullptr. This overload routes both through
// wrap_field_absent so the right "absent" value is constructed for
// the field's actual type.
template<typename FieldT>
FieldT wrap_field(std::nullopt_t) {
    return wrap_field_absent<FieldT>();
}

// Generic field-read entry point. Returns the underlying value by
// const-reference, dispatching on whether the field is wrapped.
template<typename FieldT>
decltype(auto) deref_field(const FieldT& f) {
    if constexpr (is_pointer_shape<FieldT>::value) {
        return pointer_traits<FieldT>::deref(f);
    } else if constexpr (is_std_optional<FieldT>::value) {
        return (*f);
    } else {
        return (f);
    }
}

template<typename FieldT>
bool field_has_value(const FieldT& f) {
    if constexpr (is_pointer_shape<FieldT>::value) {
        return pointer_traits<FieldT>::has_value(f);
    } else if constexpr (is_std_optional<FieldT>::value) {
        return f.has_value();
    } else {
        return true;
    }
}

// The value form of a field read (CPP-6): a `?T` stored as a pointer-shape
// at a recursive-cycle position reads as the std::optional<T> every other
// `?T` value is. Any other field is passed on as it was given, an lvalue
// as the same lvalue and an rvalue moved.
template<typename F>
decltype(auto) read_field(F&& f) {
    using FieldT = std::remove_cvref_t<F>;
    if constexpr (is_pointer_shape<FieldT>::value) {
        using T = typename pointer_traits<FieldT>::inner;
        return field_has_value(f) ? std::optional<T>(deref_field(f)) : std::optional<T>();
    } else if constexpr (std::is_lvalue_reference_v<F>) {
        return (f);
    } else {
        return FieldT(std::move(f));
    }
}

} // namespace mlc


// ============================================================
// Container-to-vector conversion
// ============================================================

template<typename Container>
auto to_vector(const Container& c) {
    using T = typename Container::value_type;
    if constexpr (is_std_stack<Container>::value) {
        std::vector<T> v;
        auto copy = c;
        while (!copy.empty()) { v.push_back(copy.top()); copy.pop(); }
        std::reverse(v.begin(), v.end());
        return v;
    } else if constexpr (is_std_queue<Container>::value) {
        std::vector<T> v;
        auto copy = c;
        while (!copy.empty()) { v.push_back(copy.front()); copy.pop(); }
        return v;
    } else {
        return std::vector<T>(c.begin(), c.end());
    }
}


// ============================================================
// C runtime wrappers (implementations in cppmorloc.cpp)
// ============================================================

absptr_t rel2abs_cpp(relptr_t ptr);
relptr_t abs2rel_cpp(absptr_t ptr);
// A defect in this runtime: report it and end the pool (PANIC-5).
[[noreturn]] void mlc_runtime_defect(const std::string& msg);
// Ends the pool with the reason a runtime call gave, and frees it.
[[noreturn]] void mlc_defect_take(char* errmsg);

// PANIC-14: set while a value another pool built is read.
static thread_local bool mlc_reading_runtime_value = false;

struct MlcRuntimeValueRead {
    bool prev;
    explicit MlcRuntimeValueRead(bool on) : prev(mlc_reading_runtime_value) { mlc_reading_runtime_value = on; }
    ~MlcRuntimeValueRead() { mlc_reading_runtime_value = prev; }
};

// Resolve `relptr` to `extent` readable bytes in `space`, throwing when the
// region is not there (see resolve_region in morloc.h).
static inline void* resolve_region_cpp(relptr_t relptr, size_t extent, morloc_space_t space) {
    char* err = NULL;
    void* p = resolve_region(relptr, extent, space, &err);
    if (p == NULL) {
        if (err == NULL) mlc_runtime_defect("relptr did not resolve, and the runtime gave no reason");
        std::string msg(err);
        free(err);
        if (mlc_reading_runtime_value) mlc_runtime_defect(msg);
        throw std::runtime_error(msg);
    }
    return p;
}

// Resolve the data of an array of `n` elements of `width` bytes.
static inline void* resolve_array_cpp(relptr_t relptr, size_t n, size_t width, morloc_space_t space) {
    char* err = NULL;
    void* p = resolve_array(relptr, n, width, space, &err);
    if (p == NULL) {
        if (err == NULL) mlc_runtime_defect("relptr did not resolve, and the runtime gave no reason");
        std::string msg(err);
        free(err);
        if (mlc_reading_runtime_value) mlc_runtime_defect(msg);
        throw std::runtime_error(msg);
    }
    return p;
}
bool shfree_cpp(absptr_t ptr);
void* shmalloc_cpp(size_t size);


// ============================================================
// Recursive-record env (named-schema stack)
// ============================================================
//
// Mirror of the C-side stack in pymorloc.c / rmorloc.c: when walking
// a Schema that may contain MORLOC_RECUR back-references, every
// declaration (a non-Recur schema with `name != nullptr`) is pushed
// onto a thread-local stack while its subtree is walked, and a
// back-reference resolves to the nearest declaration of its name. The
// marshalling walks below push and pop as they visit frames.
struct CppRecurEntry {
    const char* name;
    const Schema* schema;
};

inline std::vector<CppRecurEntry>& recur_env() {
    thread_local std::vector<CppRecurEntry> stack;
    return stack;
}

inline const Schema* recur_env_lookup(const char* name) {
    if (name == nullptr) return nullptr;
    auto& stack = recur_env();
    for (auto it = stack.rbegin(); it != stack.rend(); ++it) {
        if (it->name != nullptr && std::strcmp(it->name, name) == 0) {
            return it->schema;
        }
    }
    return nullptr;
}

// Resolve a Recur schema to the named declaration on the env stack.
// Returns the original schema unchanged when not a Recur (so callers
// can use it as an unconditional normaliser at the top of a walker).
// Throws when a Recur is unresolvable, since downstream reads would
// otherwise dereference an empty parameter list.
inline const Schema* resolve_recur(const Schema* schema) {
    if (schema == nullptr || schema->type != MORLOC_RECUR) {
        return schema;
    }
    const Schema* target = recur_env_lookup(schema->name);
    if (target == nullptr) {
        std::ostringstream oss;
        oss << "Recur back-reference to undeclared schema name '"
            << (schema->name ? schema->name : "?") << "'";
        mlc_runtime_defect(oss.str());
    }
    return target;
}

// True iff a std::vector<T> with this element schema is byte-identical to the
// voidstar element layout, so the whole data region can be bulk-copied. Both
// T's numeric KIND (float / signed-int / unsigned-int) AND width must match the
// schema element -- not merely "both are equal-size primitive numerics", which
// would let a float-vs-int or signed-vs-unsigned pairing memcpy raw bits and
// skip the per-element value-cast / range-check the scalar to_voidstar applies.
// Excludes the variable-width BigInt (MORLOC_INT) and non-arithmetic T.
template <typename T>
inline bool vector_is_bulk_copyable(const Schema* elem) {
    if (static_cast<size_t>(elem->width) != sizeof(T)) return false;
    if constexpr (std::is_floating_point_v<T>) {
        return elem->type == MORLOC_FLOAT32 || elem->type == MORLOC_FLOAT64;
    } else if constexpr (std::is_integral_v<T> && std::is_signed_v<T>) {
        return elem->type == MORLOC_SINT8 || elem->type == MORLOC_SINT16
            || elem->type == MORLOC_SINT32 || elem->type == MORLOC_SINT64;
    } else if constexpr (std::is_integral_v<T> && std::is_unsigned_v<T>) {
        return elem->type == MORLOC_UINT8 || elem->type == MORLOC_UINT16
            || elem->type == MORLOC_UINT32 || elem->type == MORLOC_UINT64;
    } else {
        return false;
    }
}

// ============================================================
// Marshalling walks
// ============================================================
//
// A value is marshalled in three passes -- size, write, read -- and each is
// an explicit-stack traversal rather than a recursive one, so a value's depth
// is bounded by memory and not by the worker thread's stack. A frame names
// one compound node (the schema, the native object, and for write/read the
// wire slot); the driver pops a frame, keeps the recursion environment in
// step with it, and calls the node's step, which does the node's own work
// and pushes its compound children. Leaves -- primitives, enums, strings --
// are handled inline by the parent's step.
//
// Every marshallable type has an MlcNode<T> with three steps. The primary
// template covers the standard containers with `if constexpr`; generated
// records, variant wrappers and arm structs are explicit specializations
// emitted by the code generator. An unsupported type fails to compile.
//
// Arrays are walked one element per visit: a step that has more elements
// re-pushes its own frame beneath the element's, so the frame stack stays
// proportional to depth rather than to element count.
//
// A frame is only needed where the schema can describe a value of unbounded
// depth, which is where it holds a back-reference. A child whose schema has
// none is stepped by calling its step from the parent's: the depth of that
// call chain is the schema's own height. A walk whose root has none frames
// nothing at all.

struct MlcSizeWalk;
struct MlcWriteWalk;
struct MlcReadWalk;

template<typename T> struct MlcNode;

// A leaf is handled by the parent's step without a frame of its own.
template<typename T>
inline constexpr bool mlc_is_leaf_v =
    std::is_arithmetic_v<T> || std::is_enum_v<T>
    || std::is_same_v<T, std::nullptr_t> || std::is_same_v<T, std::string>
    || std::is_same_v<T, const char*>;

// A compound schema must reach a container node. A scalar-sized leaf at a
// compound schema means a Packable value was serialized without its pack
// wrapper -- fail loudly instead of under-allocating shared memory (which
// writes the payload past the block and crashes the reader).
inline void guard_scalar_schema(const Schema* schema, const char* fn) {
    if (schema->type == MORLOC_ARRAY
     || schema->type == MORLOC_TUPLE
     || schema->type == MORLOC_MAP) {
        mlc_runtime_defect(
            std::string(fn) + ": compound schema reached a scalar-sized type -- "
            "a Packable value was serialized without its pack wrapper");
    }
}

// Range-check a value before narrowing to a fixed-width wire integer.
// Catches the case where a C++ source produces a value too large for the
// declared morloc type (e.g. `int` returning 200 declared as `Int8`),
// which would otherwise truncate silently into the wire payload.
template<typename Wire, typename Src>
[[noreturn, gnu::cold, gnu::noinline]] void mlc_out_of_range(Src v, const char* name) {
    using Lim = std::numeric_limits<Wire>;
    std::ostringstream oss;
    oss << "Integer overflow: value " << +v << " out of range for " << name
        << " (range " << +Lim::min() << " to " << +Lim::max() << ")";
    throw std::overflow_error(oss.str());
}

template<typename Wire, typename Src>
Wire check_range_narrow(const Src& data, const char* name) {
    static_assert(std::is_integral_v<Wire> && std::is_integral_v<Src>);
    // Kept by the conversion there and back, and by its sign.
    const Wire w = static_cast<Wire>(data);
    if (static_cast<Src>(w) != data || (w < Wire(0)) != (data < Src(0))) [[unlikely]] {
        mlc_out_of_range<Wire>(data, name);
    }
    return w;
}

// NATIVE-11: whether a number type holds the values of another's kind: an
// integer an integer of any width, checked where they meet, and a floating
// type one no wider than itself.
template<typename Holder, typename Held>
inline constexpr bool mlc_same_number_kind =
    std::is_arithmetic_v<Holder> && std::is_arithmetic_v<Held>
    && !std::is_same_v<Holder, bool> && !std::is_same_v<Held, bool>
    && std::is_integral_v<Holder> == std::is_integral_v<Held>
    && (std::is_integral_v<Holder> || sizeof(Holder) >= sizeof(Held));

[[noreturn]] inline void mlc_not_a_form() {
    throw std::runtime_error("a number reached a C++ type that cannot hold every value of its kind exactly (NATIVE-11)");
}

// A number of C++ type T as the wire's W (NATIVE-11). A real leaving as an
// F32 is rounded to the nearest one.
template<typename W, typename T>
W mlc_native_to_wire(const T& v, const char* name) {
    if constexpr (mlc_same_number_kind<W, T>) {
        if constexpr (std::is_integral_v<W>) return check_range_narrow<W>(v, name);
        else return static_cast<W>(v);
    } else {
        mlc_not_a_form();
    }
}

namespace mlc {

template<typename From>
[[noreturn, gnu::cold, gnu::noinline]] void mlc_inexact(From v) {
    std::ostringstream oss;
    oss << "the number " << +v << " has no exact value in the C++ type it is given to (NATIVE-11)";
    throw std::overflow_error(oss.str());
}

// Whether converting an integer to a floating type, or the reverse, keeps it.
template<typename To, typename From>
bool kind_change_is_exact(From v) {
    if constexpr (std::is_floating_point_v<From>) {
        // 2^digits is the first integer past the range, exact in From.
        const From end = std::ldexp(From(1), std::numeric_limits<To>::digits);
        return v < end && v >= (std::is_signed_v<To> ? -end : From(0)) && std::trunc(v) == v;
    } else {
        To r = static_cast<To>(v);
        return r < std::ldexp(To(1), std::numeric_limits<From>::digits) && static_cast<From>(r) == v;
    }
}

// A number as another number type, an error when it is not that number. A
// double becomes the nearest float.
template<typename To, typename From>
To num_as(const From& v) {
    if constexpr (std::is_arithmetic_v<To> && std::is_arithmetic_v<From>
                  && !std::is_same_v<To, bool> && !std::is_same_v<From, bool>
                  && std::is_integral_v<To> != std::is_integral_v<From>) {
        if (!kind_change_is_exact<To>(v)) {
            mlc_inexact(v);
        }
        return static_cast<To>(v);
    } else
    if constexpr (std::is_integral_v<To> && std::is_integral_v<From>
                  && !std::is_same_v<To, bool> && !std::is_same_v<From, bool>
                  && !std::is_same_v<To, From>) {
        return check_range_narrow<To>(v, "the native integer type");
    } else {
        return static_cast<To>(v);
    }
}

// A number argument that converts itself to the type of the parameter.
template<typename T>
struct checked_num {
    const T& v;
    template<typename U> requires std::is_arithmetic_v<U>
    operator U() const {
        static_assert(!std::is_same_v<U, bool> || std::is_same_v<T, bool>,
            "NATIVE-11: a morloc number is given to a C++ parameter of type bool");
        static_assert(!std::is_floating_point_v<U> || !std::is_floating_point_v<T> || sizeof(U) >= sizeof(T),
            "NATIVE-11: a morloc Real is given to a C++ parameter of a narrower floating type; declare it F32 in morloc or double in C++");
        return num_as<U>(v);
    }
};
template<typename T> checked_num(const T&) -> checked_num<T>;

// The first of the number types that a call takes braced, so without
// narrowing, as the argument that Probe stands for; void if it takes none.
template<typename Probe, typename... Us>
struct first_taken { using type = void; };
template<typename Probe, typename U, typename... Us>
struct first_taken<Probe, U, Us...> {
    using type = typename std::conditional_t<Probe{}(std::type_identity<U>{}), std::type_identity<U>, first_taken<Probe, Us...>>::type;
};

// A number argument of a call. Where C++ picks between overloads no type
// asks for the checked value, so the parameter's type is found by the
// number types the call takes; a call that takes none in braces deduces the
// type it is given.
template<bool Checked, typename Probe, typename T>
decltype(auto) number_arg(Probe, T&& v) {
    using V = std::remove_cvref_t<T>;
    if constexpr (Checked) {
        return checked_num<V>{v};
    } else if constexpr (Probe{}(std::type_identity<V>{})) {
        return static_cast<T&&>(v);
    } else {
        using U = typename first_taken<Probe, int64_t, uint64_t, int32_t, uint32_t, int16_t, uint16_t, int8_t, uint8_t, double, float, bool>::type;
        if constexpr (std::is_void_v<U>) return static_cast<T&&>(v);
        else return static_cast<U>(checked_num<V>{v});
    }
}

// REC-8: whether a field of type F of a user's struct may hold a value of
// the C++ type T that its morloc type has.
template<typename F, typename T>
inline constexpr bool field_holds_v =
    std::is_same_v<F, T> || std::is_same_v<F, std::shared_ptr<const T>> || mlc_same_number_kind<F, T>;
template<typename F, typename T>
inline constexpr bool field_holds_v<F, std::optional<T>> =
    std::is_same_v<F, std::optional<T>> || std::is_same_v<F, std::shared_ptr<const T>>;

template<typename F>
const auto& held_value(const F& f) {
    if (f == nullptr) throw std::runtime_error("an empty C++ pointer holds no value of a morloc type that is not optional");
    return *f;
}

// A field of a user's struct read as T, its morloc type in C++: in place
// where the struct outlives the read and holds a T, plainly or shared.
template<typename T, typename F>
decltype(auto) field_get(F&& f) {
    using FieldT = std::remove_cvref_t<F>;
    if constexpr (std::is_same_v<FieldT, std::shared_ptr<const T>>) {
        if constexpr (std::is_lvalue_reference_v<F>) {
            return held_value(f);
        } else {
            return T(held_value(f));
        }
    } else if constexpr (mlc_same_number_kind<FieldT, T> && !std::is_same_v<FieldT, T>) {
        return num_as<T>(f);
    } else {
        return read_field(std::forward<F>(f));
    }
}

// The field of type F that holds the T that `make` returns, built in place
// where they are one type.
template<typename F, typename T, typename Make>
F field_set(Make&& make) {
    if constexpr (std::is_same_v<F, T>) {
        return make();
    } else if constexpr (std::is_same_v<F, std::shared_ptr<const T>>) {
        return mlc::make_arm<T>(make());
    } else {
        return num_as<F>(make());
    }
}

} // namespace mlc

// ------------------------------------------------------------
// Leaves
// ------------------------------------------------------------

// Size of a leaf, including any variable-length tail it appends.
template<typename T>
size_t mlc_leaf_size(const Schema* schema, const T& data) {
    if (schema->type == MORLOC_NIL) {
        return schema->width;
    }
    if constexpr (std::is_same_v<T, std::string> || std::is_same_v<T, const char*>) {
        size_t n;
        if constexpr (std::is_same_v<T, std::string>) n = data.size(); else n = strlen(data);
        size_t slack = (schema->type == MORLOC_ARRAY && n > 0) ? schema->parameters[0]->data_alignment - 1 : 0;
        return schema->width + slack + n;
    } else if constexpr (std::is_same_v<T, std::nullptr_t>) {
        return schema->width;
    } else {
        if (schema->type == MORLOC_INT) {
            // Inline BigInt: [size, value] = 16 bytes (C++ values always fit inline)
            return 16;
        }
        if (schema->type == MORLOC_IFILE
         || schema->type == MORLOC_OSTREAM
         || schema->type == MORLOC_ISTREAM) {
            // Stream-handle field: look up the exact suballoc cost via the
            // registry (returns 8 + path_len for TAG_PATH, 0 for empty).
            if constexpr (std::is_arithmetic_v<T>) {
                char* err = NULL;
                int64_t n = mlc_handle_path_len(static_cast<int64_t>(data), &err);
                if (err) {
                    std::string msg(err);
                    free(err);
                    throw std::runtime_error("mlc_handle_path_len: " + msg);
                }
                return schema->width + static_cast<size_t>(n);
            } else {
                throw std::runtime_error(
                    "get_shm_size: stream-handle schema requires an arithmetic handle type"
                );
            }
        }
        guard_scalar_schema(schema, "get_shm_size");
        return schema->width;
    }
}

// A Str leaves C++ only as valid UTF-8 (BASE-5). `[U8]` bytes are not checked.
inline void mlc_check_str(const Schema* schema, const uint8_t* data, size_t size) {
    if (schema->type != MORLOC_STRING) {
        return;
    }
    int64_t bad = mlc_utf8_check(data, size);
    if (bad >= 0) {
        std::ostringstream oss;
        oss << "C++ produced a Str that is not valid UTF-8 (byte " << bad << " of " << size << ")";
        throw std::runtime_error(oss.str());
    }
}

// Write raw bytes as an array: the header at dest, the bytes at the walk's
// cursor, aligned as an array's data when the schema is an array.
template<typename W>
inline void bytes_to_voidstar(void* dest, W& w, const Schema* schema, const uint8_t* data, size_t size) {
    Array* result = static_cast<Array*>(dest);
    result->size = size;
    if(size == 0){
        result->data = w.empty_rel();
        return;
    }
    const Schema* elem = schema->parameters[0];
    if (schema->type == MORLOC_ARRAY) w.align(elem->data_alignment);
    char* data_ptr = static_cast<char*>(*w.cursor);
    result->data = w.rel(data_ptr);
    *w.cursor = data_ptr + size * elem->width;
    memcpy(data_ptr, data, size);
}

// Write a leaf at schema width, so the wire form matches the morloc type
// regardless of the C++ concrete type's width.
template<typename T, typename W>
void mlc_leaf_write(void* dest, W& w, const Schema* schema, const T& data) {
    // A nil slot has no width; the wire carries nothing for it.
    if (schema->type == MORLOC_NIL) {
        return;
    }
    if constexpr (std::is_same_v<T, std::string>) {
        mlc_check_str(schema, (const uint8_t*)data.c_str(), data.size());
        bytes_to_voidstar(dest, w, schema, (const uint8_t*)data.c_str(), data.size());
    } else if constexpr (std::is_same_v<T, const char*>) {
        size_t n = strlen(data);
        mlc_check_str(schema, (const uint8_t*)data, n);
        bytes_to_voidstar(dest, w, schema, (const uint8_t*)data, n);
    } else if constexpr (std::is_same_v<T, std::nullptr_t>) {
        // Nothing else has a nil schema.
    } else if constexpr (std::is_enum_v<T>) {
        // A morloc enum is its one-byte wire tag; a host enum standing in
        // for an integer is written at the integer's width.
        if (schema->type == MORLOC_ENUM) {
            auto tag = static_cast<std::underlying_type_t<T>>(data);
            if (!(tag >= 0 && static_cast<size_t>(tag) < schema->size)) {
                throw std::runtime_error("an enum tag names no constructor of its type");
            }
            *((uint8_t*)dest) = static_cast<uint8_t>(tag);
        } else if (schema->type == MORLOC_ALPHABET) {
            // WIRE-15: an alphabet value is its symbol (FMT-14).
            long long sym = static_cast<long long>(static_cast<std::underlying_type_t<T>>(data));
            if (!(sym >= 0 && sym <= 255 && morloc_alphabet_has(schema, static_cast<uint8_t>(sym)))) {
                throw std::runtime_error("a value is not a symbol of its alphabet");
            }
            *((uint8_t*)dest) = static_cast<uint8_t>(sym);
        } else {
            mlc_leaf_write(dest, w, schema, static_cast<std::underlying_type_t<T>>(data));
        }
    } else {
        guard_scalar_schema(schema, "to_voidstar");
        switch(schema->type) {
            case MORLOC_IFILE:
            case MORLOC_OSTREAM:
            case MORLOC_ISTREAM: {
                char* err = NULL;
                if (mlc_write_handle_voidstar(
                        static_cast<int64_t>(data), dest, w.cursor, &err) != 0) {
                    if (err == NULL) mlc_runtime_defect("mlc_write_handle_voidstar failed without a reason");
                    std::string msg(err);
                    free(err);
                    throw std::runtime_error(msg);
                }
                break;
            }
            case MORLOC_SINT8:   *(int8_t*)dest   = mlc_native_to_wire<int8_t>(data, "I8");    break;
            case MORLOC_SINT16:  *(int16_t*)dest  = mlc_native_to_wire<int16_t>(data, "I16");  break;
            case MORLOC_SINT32:  *(int32_t*)dest  = mlc_native_to_wire<int32_t>(data, "I32");  break;
            case MORLOC_SINT64:  *(int64_t*)dest  = mlc_native_to_wire<int64_t>(data, "I64");  break;
            case MORLOC_UINT8:   *(uint8_t*)dest  = mlc_native_to_wire<uint8_t>(data, "U8");   break;
            case MORLOC_UINT16:  *(uint16_t*)dest = mlc_native_to_wire<uint16_t>(data, "U16"); break;
            case MORLOC_UINT32:  *(uint32_t*)dest = mlc_native_to_wire<uint32_t>(data, "U32"); break;
            case MORLOC_UINT64:  *(uint64_t*)dest = mlc_native_to_wire<uint64_t>(data, "U64"); break;
            case MORLOC_FLOAT32:
                if constexpr (std::is_same_v<T, float>) {
                    *(float*)dest = data;
                } else if constexpr (!std::is_floating_point_v<T>) {
                    mlc_not_a_form();
                } else if (morloc_f32_from_f64(static_cast<double>(data), (float*)dest) != 0) {
                    throw std::overflow_error("value out of range for F32");
                }
                break;
            case MORLOC_FLOAT64: *(double*)dest   = mlc_native_to_wire<double>(data, "F64"); break;
            case MORLOC_INT: {
                // Inline BigInt: [size=1, value] -- no allocation, no relptr
                int64_t* fields = static_cast<int64_t*>(dest);
                fields[0] = 1;
                fields[1] = mlc_native_to_wire<int64_t>(data, "Int");
                break;
            }
            case MORLOC_BOOL:
                if constexpr (std::is_same_v<T, bool>) {
                    *(uint8_t*)dest = data ? 1 : 0;
                    break;
                } else {
                    mlc_not_a_form();
                }
            // An enum tag is one byte, whatever the width of the number
            // standing in for it, and only its valid values fit.
            case MORLOC_ENUM:
                if (!(data >= 0 && static_cast<size_t>(data) < schema->size)) {
                    throw std::runtime_error("an enum tag names no constructor of its type");
                }
                *(uint8_t*)dest = static_cast<uint8_t>(data);
                break;
            case MORLOC_ALPHABET:
                // WIRE-15: an alphabet value is its symbol (FMT-14).
                if constexpr (std::is_integral_v<T>) {
                    if (!(data >= 0 && data <= 255 && morloc_alphabet_has(schema, static_cast<uint8_t>(data)))) {
                        throw std::runtime_error("a value is not a symbol of its alphabet");
                    }
                    *(uint8_t*)dest = static_cast<uint8_t>(data);
                    break;
                } else {
                    throw std::runtime_error("cannot write a number where the schema holds a non-numeric type");
                }
            case MORLOC_NIL: case MORLOC_STRING: case MORLOC_ARRAY: case MORLOC_TUPLE:
            case MORLOC_MAP: case MORLOC_OPTIONAL: case MORLOC_TABLE: case MORLOC_RECUR:
            case MORLOC_VARIANT:
                throw std::runtime_error("cannot write a number where the schema holds a non-numeric type");
        }
    }
}

// A wire number as the native type T: an integral T must hold it exactly
// (NUM-4), and a number of another kind has no exact form in T (NATIVE-11).
template<typename T, typename W>
T mlc_wire_to_native(W v) {
    if constexpr (!mlc_same_number_kind<T, W>) {
        mlc_not_a_form();
    } else if constexpr (std::is_integral_v<T>) {
        return check_range_narrow<T>(v, "the native integer type");
    } else {
        return static_cast<T>(v);
    }
}

// Read a leaf at schema width and convert to the C++ type, so a narrow
// concrete type (e.g. `int` for Int) works with a wider schema.
template<typename T>
T mlc_leaf_read(const Schema* schema, const void* data, morloc_space_t space) {
    if (schema->type == MORLOC_NIL) {
        return T{};
    }
    if constexpr (std::is_same_v<T, bool>) {
        if (schema->type != MORLOC_BOOL) mlc_not_a_form();
        // NOTE: do NOT load as bool: a wire byte outside {0,1} is UB
        return *(const uint8_t*)data == 1;
    } else if constexpr (std::is_same_v<T, std::string>) {
        const Array* array = (const Array*)data;
        if(array->size > 0){
            return std::string((char*)resolve_array_cpp(array->data, array->size, 1, space), array->size);
        }
        return std::string("");
    } else if constexpr (std::is_same_v<T, std::nullptr_t>) {
        return nullptr;
    } else if constexpr (std::is_enum_v<T>) {
        if (schema->type == MORLOC_ENUM) {
            // CPP-9: a tag read from the wire names a constructor.
            uint8_t tag = *(const uint8_t*)data;
            if (!(static_cast<size_t>(tag) < schema->size)) {
                throw std::runtime_error("an enum tag names no constructor of its type");
            }
            return static_cast<T>(tag);
        }
        if (schema->type == MORLOC_ALPHABET) {
            // WIRE-15
            return static_cast<T>(*(const uint8_t*)data);
        }
        return static_cast<T>(mlc_leaf_read<std::underlying_type_t<T>>(schema, data, space));
    } else {
        switch(schema->type) {
            case MORLOC_IFILE:
            case MORLOC_OSTREAM:
            case MORLOC_ISTREAM: {
                char* err = NULL;
                uint8_t kind = (schema->type == MORLOC_IFILE)   ? MLC_KIND_IFILE
                             : (schema->type == MORLOC_OSTREAM) ? MLC_KIND_OSTREAM
                             :                                    MLC_KIND_ISTREAM;
                int64_t handle = mlc_read_handle_voidstar(data, space, kind, schema, &err);
                if (err || handle < 0) {
                    if (err == NULL) mlc_runtime_defect("mlc_read_handle_voidstar failed without a reason");
                    std::string msg(err);
                    free(err);
                    throw std::runtime_error(msg);
                }
                return static_cast<T>(handle);
            }
            case MORLOC_SINT8:   return mlc_wire_to_native<T>(*(const int8_t*)data);
            case MORLOC_SINT16:  return mlc_wire_to_native<T>(*(const int16_t*)data);
            case MORLOC_SINT32:  return mlc_wire_to_native<T>(*(const int32_t*)data);
            case MORLOC_SINT64:  return mlc_wire_to_native<T>(*(const int64_t*)data);
            case MORLOC_UINT8:   return mlc_wire_to_native<T>(*(const uint8_t*)data);
            case MORLOC_UINT16:  return mlc_wire_to_native<T>(*(const uint16_t*)data);
            case MORLOC_UINT32:  return mlc_wire_to_native<T>(*(const uint32_t*)data);
            case MORLOC_UINT64:  return mlc_wire_to_native<T>(*(const uint64_t*)data);
            case MORLOC_FLOAT32: return mlc_wire_to_native<T>(*(const float*)data);
            case MORLOC_FLOAT64: return mlc_wire_to_native<T>(*(const double*)data);
            case MORLOC_INT: {
                if constexpr (!mlc_same_number_kind<T, int64_t>) mlc_not_a_form();
                // Inline BigInt: [size, value_or_relptr]
                const int64_t* fields = (const int64_t*)data;
                int64_t size = fields[0];
                if (size <= 1) {
                    int64_t val = (size == 0) ? 0 : fields[1];
                    // NATIVE-11
                    if constexpr (std::is_integral_v<T>) {
                        bool fits;
                        if constexpr (std::is_signed_v<T>) {
                            fits = val >= static_cast<int64_t>(std::numeric_limits<T>::min())
                                && val <= static_cast<int64_t>(std::numeric_limits<T>::max());
                        } else {
                            fits = val >= 0
                                && static_cast<uint64_t>(val) <= static_cast<uint64_t>(std::numeric_limits<T>::max());
                        }
                        if (!fits) {
                            std::ostringstream oss;
                            oss << "Integer overflow: value " << val
                                << " does not fit in " << (sizeof(T) * 8) << "-bit type"
                                << " (range " << +std::numeric_limits<T>::min()
                                << " to " << +std::numeric_limits<T>::max() << ")";
                            throw std::overflow_error(oss.str());
                        }
                    }
                    return static_cast<T>(val);
                } else {
                    // Multi-limb integer, cannot fit in any C++ primitive
                    std::ostringstream oss;
                    oss << "Integer overflow: " << size << "-limb integer"
                        << " (" << (size * 64) << " bits)"
                        << " does not fit in " << (sizeof(T) * 8) << "-bit type";
                    if constexpr (std::is_integral_v<T>) {
                        oss << " (range " << +std::numeric_limits<T>::min()
                            << " to " << +std::numeric_limits<T>::max() << ")";
                    }
                    throw std::overflow_error(oss.str());
                }
            }
            case MORLOC_BOOL: return static_cast<T>(*(const uint8_t*)data == 1);
            case MORLOC_ENUM: return static_cast<T>(*(const uint8_t*)data);
            // WIRE-15
            case MORLOC_ALPHABET:
                if constexpr (std::is_integral_v<T>) return static_cast<T>(*(const uint8_t*)data);
                break;
            case MORLOC_NIL: case MORLOC_STRING: case MORLOC_ARRAY: case MORLOC_TUPLE:
            case MORLOC_MAP: case MORLOC_OPTIONAL: case MORLOC_TABLE: case MORLOC_RECUR:
            case MORLOC_VARIANT:
                break;
        }
        throw std::runtime_error("cannot read a number where the schema holds a non-numeric type");
    }
}

// The 64-bit words of a std::vector<bool>, element i at bit i % 64 of word
// i / 64, or nullptr where the library does not expose them or the byte
// order is not the one the bit packing below assumes.
inline uint64_t* mlc_bool_words(std::vector<bool>& v) {
#if defined(__GLIBCXX__) && !defined(_GLIBCXX_DEBUG) && defined(__BYTE_ORDER__) && __BYTE_ORDER__ == __ORDER_LITTLE_ENDIAN__
    if constexpr (sizeof(std::_Bit_type) == sizeof(uint64_t)) {
        return reinterpret_cast<uint64_t*>(v.begin()._M_p);
    }
#endif
    (void)v;
    return nullptr;
}

inline const uint64_t* mlc_bool_words(const std::vector<bool>& v) {
    return mlc_bool_words(const_cast<std::vector<bool>&>(v));
}

// Bit k of the result is set iff byte k of `x` is 1.
inline uint64_t mlc_bytes_eq1_to_bits(uint64_t x) {
    const uint64_t lo7 = 0x7f7f7f7f7f7f7f7full;
    uint64_t m = x ^ 0x0101010101010101ull;
    uint64_t nonzero = ((m & lo7) + lo7) | m;
    uint64_t ones = (~nonzero >> 7) & 0x0101010101010101ull;
    return (ones * 0x0102040810204080ull) >> 56;
}

// Byte k of the result is bit k of `bits` (0 or 1).
inline uint64_t mlc_bits_to_bytes(uint64_t bits) {
    const uint64_t lo7 = 0x7f7f7f7f7f7f7f7full;
    uint64_t y = ((bits & 0xff) * 0x0101010101010101ull) & 0x8040201008040201ull;
    return ((((y & lo7) + lo7) | y) >> 7) & 0x0101010101010101ull;
}

template<typename T, bool = std::is_enum_v<T>>
struct mlc_is_unsigned_byte_enum : std::false_type {};
template<typename T>
struct mlc_is_unsigned_byte_enum<T, true>
    : std::bool_constant<sizeof(T) == 1 && std::is_unsigned_v<std::underlying_type_t<T>>> {};

// Whether the bytes of a run of `n` one-byte `data` values may cross in
// one copy: true when every one is a tag of the enum or a symbol of the
// alphabet `elem` (WIRE-15), an exception naming the first that is not.
// False for any other element and for a short run, which the per-element
// path handles.
inline bool mlc_check_byte_run(const Schema* elem, const uint8_t* bytes, size_t n) {
    if (n < 64) return false;
    uint8_t ok[256];
    if (elem->type == MORLOC_ALPHABET) {
        for (int b = 0; b < 256; b++) ok[b] = morloc_alphabet_has(elem, (uint8_t)b) ? 1 : 0;
    } else if (elem->type == MORLOC_ENUM) {
        for (int b = 0; b < 256; b++) ok[b] = (size_t)b < elem->size ? 1 : 0;
    } else {
        return false;
    }
    uint8_t all = 1;
    for (size_t i = 0; i < n; i++) all &= ok[bytes[i]];
    if (!all) {
        for (size_t i = 0; i < n; i++) {
            if (!ok[bytes[i]]) {
                throw std::runtime_error(std::string(elem->type == MORLOC_ALPHABET
                    ? "a value is not a symbol of its alphabet"
                    : "an enum tag names no constructor of its type")
                    + " (element " + std::to_string(i) + ", byte " + std::to_string(bytes[i]) + ")");
            }
        }
    }
    return true;
}

// Read `n` leaves of `elem` at stride `elem->width` into `out` (already of
// size n) with one type dispatch for the whole run. False when the element
// type has no such loop; the caller then reads each leaf. An element a loop
// cannot take as it is (an Int out of range) is read by mlc_leaf_read, which
// throws as it would for that element alone.
template<typename ElemT>
bool mlc_read_leaf_run(const Schema* elem, const char* start, size_t n, std::vector<ElemT>& out, morloc_space_t space) {
    const size_t width = elem->width;
    if constexpr (std::is_same_v<ElemT, bool>) {
        if (elem->type != MORLOC_BOOL) return false;
        uint64_t* words = mlc_bool_words(out);
        size_t i = 0;
        if (words != nullptr && width == 1) {
            for (; i + 64 <= n; i += 64) {
                uint64_t word = 0;
                for (int k = 0; k < 8; k++) {
                    uint64_t x;
                    std::memcpy(&x, start + i + 8 * k, 8);
                    word |= mlc_bytes_eq1_to_bits(x) << (8 * k);
                }
                words[i / 64] = word;
            }
        }
        for (; i < n; i++) out[i] = *(const uint8_t*)(start + i * width) == 1;
        return true;
    } else if constexpr (std::is_arithmetic_v<ElemT>) {
        auto run = [&](auto wire) {
            using W = decltype(wire);
            for (size_t i = 0; i < n; i++) {
                W v;
                std::memcpy(&v, start + i * width, sizeof(W));
                out[i] = mlc_wire_to_native<ElemT>(v);
            }
            return true;
        };
        switch (elem->type) {
            case MORLOC_SINT8:   return run(int8_t{});
            case MORLOC_SINT16:  return run(int16_t{});
            case MORLOC_SINT32:  return run(int32_t{});
            case MORLOC_SINT64:  return run(int64_t{});
            case MORLOC_UINT8:   return run(uint8_t{});
            case MORLOC_UINT16:  return run(uint16_t{});
            case MORLOC_UINT32:  return run(uint32_t{});
            case MORLOC_UINT64:  return run(uint64_t{});
            case MORLOC_FLOAT32: return run(float{});
            case MORLOC_FLOAT64: return run(double{});
            case MORLOC_INT:
                for (size_t i = 0; i < n; i++) {
                    const char* slot = start + i * width;
                    int64_t fields[2];
                    std::memcpy(fields, slot, sizeof fields);
                    int64_t val = fields[0] == 0 ? 0 : fields[1];
                    bool fits = fields[0] <= 1;
                    if constexpr (std::is_integral_v<ElemT>) {
                        if constexpr (std::is_signed_v<ElemT>) {
                            fits = fits && val >= static_cast<int64_t>(std::numeric_limits<ElemT>::min())
                                        && val <= static_cast<int64_t>(std::numeric_limits<ElemT>::max());
                        } else {
                            fits = fits && val >= 0
                                        && static_cast<uint64_t>(val) <= static_cast<uint64_t>(std::numeric_limits<ElemT>::max());
                        }
                    }
                    fits = fits && mlc_same_number_kind<ElemT, int64_t>;
                    out[i] = fits ? static_cast<ElemT>(val) : mlc_leaf_read<ElemT>(elem, slot, space);
                }
                return true;
            // WIRE-15
            case MORLOC_ALPHABET:
                if constexpr (std::is_integral_v<ElemT>) {
                    if (sizeof(ElemT) == 1 && width == 1) {
                        if (n > 0) std::memcpy(out.data(), start, n);
                        return true;
                    }
                    return run(uint8_t{});
                }
                return false;
            case MORLOC_NIL: case MORLOC_BOOL: case MORLOC_STRING: case MORLOC_ARRAY:
            case MORLOC_TUPLE: case MORLOC_MAP: case MORLOC_OPTIONAL: case MORLOC_TABLE:
            case MORLOC_RECUR: case MORLOC_IFILE: case MORLOC_OSTREAM: case MORLOC_ISTREAM:
            case MORLOC_ENUM: case MORLOC_VARIANT:
            default:
                return false;
        }
    } else if constexpr (mlc_is_unsigned_byte_enum<ElemT>::value) {
        if (width != 1) return false;
        // WIRE-15
        if (elem->type != MORLOC_ALPHABET && !mlc_check_byte_run(elem, (const uint8_t*)start, n)) return false;
        if (n > 0) std::memcpy(out.data(), start, n);
        return true;
    } else {
        return false;
    }
}

// Write `n` leaves of `data`, from element `from` on, as `elem` at stride
// `elem->width` from `start`, with one type dispatch for the whole run; false
// when the element type has no such loop. Range checks are those of
// mlc_leaf_write.
template<typename ElemT>
bool mlc_write_leaf_run(const Schema* elem, char* start, const std::vector<ElemT>& all, size_t from, size_t n) {
    const size_t width = elem->width;
    if constexpr (std::is_same_v<ElemT, bool>) {
        if (elem->type != MORLOC_BOOL) return false;
        const uint64_t* words = mlc_bool_words(all);
        size_t i = 0;
        if (words != nullptr && width == 1) {
            for (; i < n && (from + i) % 64 != 0; i++) *(uint8_t*)(start + i) = all[from + i] ? 1 : 0;
            for (; i + 64 <= n; i += 64) {
                uint64_t word = words[(from + i) / 64];
                for (int k = 0; k < 8; k++) {
                    uint64_t x = mlc_bits_to_bytes(word >> (8 * k));
                    std::memcpy(start + i + 8 * k, &x, 8);
                }
            }
        }
        for (; i < n; i++) *(uint8_t*)(start + i * width) = all[from + i] ? 1 : 0;
        return true;
    } else if constexpr (std::is_arithmetic_v<ElemT>) {
        const ElemT* data = all.data() + from;
        auto run = [&](auto wire, const char* name) {
            using W = decltype(wire);
            for (size_t i = 0; i < n; i++) {
                W v = mlc_native_to_wire<W>(data[i], name);
                std::memcpy(start + i * width, &v, sizeof(W));
            }
            return true;
        };
        switch (elem->type) {
            case MORLOC_SINT8:   return run(int8_t{}, "I8");
            case MORLOC_SINT16:  return run(int16_t{}, "I16");
            case MORLOC_SINT32:  return run(int32_t{}, "I32");
            case MORLOC_SINT64:  return run(int64_t{}, "I64");
            case MORLOC_UINT8:   return run(uint8_t{}, "U8");
            case MORLOC_UINT16:  return run(uint16_t{}, "U16");
            case MORLOC_UINT32:  return run(uint32_t{}, "U32");
            case MORLOC_UINT64:  return run(uint64_t{}, "U64");
            case MORLOC_FLOAT64:
                for (size_t i = 0; i < n; i++) {
                    double v = mlc_native_to_wire<double>(data[i], "F64");
                    std::memcpy(start + i * width, &v, sizeof v);
                }
                return true;
            case MORLOC_INT:
                for (size_t i = 0; i < n; i++) {
                    int64_t fields[2] = {1, mlc_native_to_wire<int64_t>(data[i], "Int")};
                    std::memcpy(start + i * width, fields, sizeof fields);
                }
                return true;
            // WIRE-15: a short run, or a wider number, goes element by element.
            case MORLOC_ALPHABET:
                if constexpr (std::is_integral_v<ElemT> && sizeof(ElemT) == 1) {
                    if (width != 1 || !mlc_check_byte_run(elem, reinterpret_cast<const uint8_t*>(data), n)) return false;
                    if (n > 0) std::memcpy(start, data, n);
                    return true;
                }
                return false;
            case MORLOC_NIL: case MORLOC_BOOL: case MORLOC_FLOAT32: case MORLOC_STRING:
            case MORLOC_ARRAY: case MORLOC_TUPLE: case MORLOC_MAP: case MORLOC_OPTIONAL:
            case MORLOC_TABLE: case MORLOC_RECUR: case MORLOC_IFILE: case MORLOC_OSTREAM:
            case MORLOC_ISTREAM: case MORLOC_ENUM: case MORLOC_VARIANT:
            default:
                return false;
        }
    } else if constexpr (mlc_is_unsigned_byte_enum<ElemT>::value) {
        if (width != 1 || !mlc_check_byte_run(elem, (const uint8_t*)(all.data() + from), n)) return false;
        if (n > 0) std::memcpy(start, all.data() + from, n);
        return true;
    } else {
        return false;
    }
}

// Write the leaves `xs[from, from + n)` as `elem` at stride `elem->width`
// from `start`.
template<typename ElemT, typename W>
void mlc_write_leaves(W& w, const Schema* elem, char* start, const std::vector<ElemT>& xs, size_t from, size_t n) {
    const size_t width = elem->width;
    if constexpr (std::is_arithmetic_v<ElemT> && !std::is_same_v<ElemT, bool>) {
        // A fixed-width primitive packs identically to the wire layout.
        if (vector_is_bulk_copyable<ElemT>(elem)) {
            std::memcpy(start, xs.data() + from, n * width);
            return;
        }
    }
    if (mlc_write_leaf_run<ElemT>(elem, start, xs, from, n)) return;
    for (size_t i = 0; i < n; ++i) {
        if constexpr (std::is_same_v<ElemT, bool>) {
            // std::vector<bool>::operator[] is a bit proxy.
            mlc_leaf_write(start + width * i, w, elem, static_cast<bool>(xs[from + i]));
        } else {
            mlc_leaf_write(start + width * i, w, elem, xs[from + i]);
        }
    }
}

// True iff a back-reference occurs anywhere under `schema`. A schema without
// one has a fixed height, so a value of it can be stepped by direct call
// (each compound child's step invoked from its parent's) with no frame and
// no recursion environment: the walk then costs what a plain recursive walk
// does. A schema with one may describe a value of any depth, and only a
// framed walk keeps its stack bounded.
inline bool mlc_schema_has_recur(const Schema* schema) {
    if (schema == nullptr) return false;
    if (schema->type == MORLOC_RECUR) return true;
    // An enum's size counts constructors and it has no parameters.
    if (schema->parameters == nullptr) return false;
    for (size_t i = 0; i < schema->size; i++) {
        if (mlc_schema_has_recur(schema->parameters[i])) return true;
    }
    return false;
}

// Which nodes of a walk's schema tree a step may visit by direct call:
// those with no back-reference below them. Computed once per walk so the
// question costs a lookup per child rather than a scan of the child's
// subtree.
struct MlcFlatSet {
    std::vector<const Schema*> shallow;   // sorted by address
    bool trivial = true;                  // no back-reference anywhere

    explicit MlcFlatSet(const Schema* root) {
        index(root);
        std::sort(shallow.begin(), shallow.end());
    }

    // A node the walk did not index counts as deep: a frame is cheap and a
    // direct call could recurse without bound.
    bool flat(const Schema* s) const {
        if (trivial) return true;
        return std::binary_search(shallow.begin(), shallow.end(), s);
    }

private:
    bool index(const Schema* s) {
        if (s == nullptr) return false;
        if (s->type == MORLOC_RECUR) { trivial = false; return true; }
        bool deep = false;
        if (s->parameters != nullptr) {
            for (size_t i = 0; i < s->size; i++) deep |= index(s->parameters[i]);
        }
        if (!deep) shallow.push_back(s);
        return deep;
    }
};

// ------------------------------------------------------------
// Walk drivers
// ------------------------------------------------------------

// The recursion environment is kept in step with the walk: when a frame for
// a named declaration is first visited its name is pushed, and a sentinel
// frame (null step) pushed beneath the node's children pops it once the
// subtree is done. An exception unwinds the env to its depth at entry.
#define MLC_WALK_RUN(BODY)                                                    \
    size_t env_depth_ = recur_env().size();                                   \
    try {                                                                     \
        while (!stack.empty()) {                                              \
            Frame f = stack.back();                                           \
            stack.pop_back();                                                 \
            if (f.step == nullptr) {                                          \
                recur_env().pop_back();                                       \
                continue;                                                     \
            }                                                                 \
            const Schema* s = resolve_recur(f.schema);                        \
            if (!f.env_pushed && s->name != nullptr &&                        \
                (recur_env().empty() || recur_env().back().schema != s)) {    \
                recur_env().push_back({s->name, s});                          \
                stack.push_back(Frame{});                                     \
                f.env_pushed = true;                                          \
            }                                                                 \
            cur = f;                                                          \
            BODY                                                              \
        }                                                                     \
    } catch (...) {                                                           \
        recur_env().resize(env_depth_);                                       \
        stack.clear();                                                        \
        throw;                                                                \
    }

// GEN-14: the converted value of a packed field, made by the size walk and
// written by the write walk.
struct MlcConverted {
    struct Key {
        const void* field;
        const void* which;
        bool operator==(const Key& o) const { return field == o.field && which == o.which; }
    };
    struct KeyHash {
        size_t operator()(const Key& k) const {
            return std::hash<const void*>()(k.field) * 31 + std::hash<const void*>()(k.which);
        }
    };
    struct Made {
        std::shared_ptr<void> value;
        const std::type_info* type;
    };
    std::unordered_map<Key, Made, KeyHash> made;
    // A size walk has filled the table.
    bool sized = false;
};

// How the field `I` of an instance `R` of a generated template converts to
// the form it is written in. Every instance has its own specialisation, so
// one that has none does not compile.
template<typename R, size_t I>
struct MlcFieldConv;

// The identity of field `I` of `R` (or, with `I` unused, of a copy of an
// `R`) in a walk's table of converted values.
template<typename R, size_t I>
inline constexpr char mlc_field_tag = 0;

// GEN-14: the converted value of the field at `field`, identified with the
// record type and field by `which`: the one already made when there is one,
// else a new one.
// GEN-14: a write walk that misses a value of variable width a size walk
// filled the table without is a defect.
template<typename Raw, typename W, typename F>
const Raw& mlc_converted(W& w, const Schema* schema, const void* field, const void* which, F&& convert) {
    MlcConverted* converted = w.converted;
    std::vector<std::shared_ptr<void>>& keep = w.keep;
    if (converted != nullptr) {
        auto it = converted->made.find({field, which});
        if (it != converted->made.end()) {
            if (*it->second.type != typeid(Raw)) mlc_runtime_defect("a converted value was found under another type's key");
            return *static_cast<const Raw*>(it->second.value.get());
        }
    }
    if constexpr (W::writes) {
        if (converted != nullptr && converted->sized && !resolve_recur(schema)->fixed_width) {
            mlc_runtime_defect("a write walk met a converted value its size walk did not make");
        }
    }
    auto v = std::make_shared<Raw>(convert());
    if (converted != nullptr) {
        converted->made.emplace(MlcConverted::Key{field, which}, MlcConverted::Made{v, &typeid(Raw)});
    } else {
        keep.push_back(v);
    }
    return *v;
}

// The schema nodes that may hold an alphabet below them: a back-reference
// counts as one.
struct MlcAlphaSet {
    std::unordered_map<const Schema*, bool> below;

    explicit MlcAlphaSet(const Schema* root) { index(root); }

    // A node not indexed counts as holding one.
    bool has(const Schema* s) const {
        auto it = below.find(s);
        return it == below.end() || it->second;
    }

private:
    bool index(const Schema* s) {
        if (s == nullptr) return false;
        bool b = s->type == MORLOC_ALPHABET || s->type == MORLOC_RECUR;
        for (size_t i = 0; s->parameters != nullptr && i < s->size; i++) b |= index(s->parameters[i]);
        below[s] = b;
        return b;
    }
};

// Whether every byte of a run lies in the alphabet `alpha`, if it is one.
inline bool mlc_alphabet_run_fits(const Schema* alpha, const uint8_t* p, size_t n) {
    if (alpha->type != MORLOC_ALPHABET) return true;
    bool ok[256];
    for (int b = 0; b < 256; b++) ok[b] = morloc_alphabet_has(alpha, static_cast<uint8_t>(b));
    bool all = true;
    for (size_t i = 0; i < n; i++) all &= ok[p[i]];
    return all;
}

struct MlcSizeWalk {
    using Step = void (*)(MlcSizeWalk&, const Schema*, const void*, size_t);
    struct Frame {
        Step step = nullptr;
        const Schema* schema = nullptr;
        const void* obj = nullptr;
        size_t idx = 0;
        bool inline_slot = false;   // the parent already counted this node's width
        bool env_pushed = false;
    };
    std::vector<Frame> stack;
    Frame cur;
    std::vector<std::shared_ptr<void>> keep;   // values a step made, alive until the walk ends
    int64_t total = 0;
    MlcFlatSet flats;   // which nodes a step may visit by direct call
    MlcConverted* converted = nullptr;
    // INTR-11: when set, the walk checks that each byte landing in an
    // alphabet is one of its symbols instead of counting; `fits` false may
    // also mean it could not tell.
    const MlcAlphaSet* narrowing = nullptr;
    bool fits = true;

    static constexpr bool writes = false;

    explicit MlcSizeWalk(const Schema* root, MlcConverted* converted_) : flats(root), converted(converted_) {
        if (converted != nullptr) converted->sized = true;
    }

    // A child of a schema that cannot describe unbounded depth is stepped
    // by call.
    bool flat(const Schema* schema) const {
        return flats.flat(schema);
    }

    template<typename T>
    static void thunk(MlcSizeWalk& w, const Schema* s, const void* obj, size_t idx) {
        MlcNode<T>::size_step(w, s, *static_cast<const T*>(obj), idx);
    }

    // Account for a child. A leaf is summed here; a compound child is
    // stepped by call or by frame. `inline_slot` says the child's fixed
    // width lies inside the parent's (tuple and record fields), so only its
    // tail is added.
    template<typename T>
    void child(const Schema* schema, const T& v, bool inline_slot) {
        if (narrowing != nullptr) {
            narrow_child(schema, v);
            return;
        }
        if constexpr (mlc_is_leaf_v<T>) {
            const Schema* s = resolve_recur(schema);
            total += static_cast<int64_t>(mlc_leaf_size(s, v));
            if (inline_slot) total -= static_cast<int64_t>(s->width);
        } else if (flat(schema)) {
            if (inline_slot) total -= static_cast<int64_t>(schema->width);
            MlcNode<T>::size_step(*this, schema, v, 0);
        } else {
            stack.push_back(Frame{&thunk<T>, schema, &v, 0, inline_slot, false});
        }
    }

    template<typename T>
    void narrow_child(const Schema* schema, const T& v) {
        if (!fits || !narrowing->has(schema)) return;
        if constexpr (std::is_same_v<T, uint8_t>) {
            const Schema* s = resolve_recur(schema);
            fits = s->type != MORLOC_ALPHABET || morloc_alphabet_has(s, static_cast<uint8_t>(v));
        } else if constexpr (mlc_is_leaf_v<T>) {
            fits = false;
        } else if (flat(schema)) {
            MlcNode<T>::size_step(*this, schema, v, 0);
        } else {
            stack.push_back(Frame{&thunk<T>, schema, &v, 0, false, false});
        }
    }

    // Visit the current node again for element `idx`.
    void resume(size_t idx) {
        Frame f = cur;
        f.idx = idx;
        f.inline_slot = false;
        f.env_pushed = true;
        stack.push_back(f);
    }

    // A variant slot plus the out-of-line payload of one arm.
    template<typename T>
    void variant_payload(const Schema* schema, const Schema* arm, const T& payload) {
        const Schema* a = resolve_recur(arm);
        size_t align = a->alignment;
        total += static_cast<int64_t>(schema->width + (align - 1));
        child(a, payload, false);
    }

    int64_t run() {
        MLC_WALK_RUN({
            if (f.inline_slot) total -= static_cast<int64_t>(s->width);
            f.step(*this, s, f.obj, f.idx);
        })
        return total;
    }
};

struct MlcWriteWalk {
    using Step = void (*)(MlcWriteWalk&, const Schema*, void*, const void*, size_t);
    struct Frame {
        Step step = nullptr;
        const Schema* schema = nullptr;
        void* dest = nullptr;
        const void* obj = nullptr;
        size_t idx = 0;
        bool env_pushed = false;
    };
    std::vector<Frame> stack;
    Frame cur;
    std::vector<std::shared_ptr<void>> keep;
    void** cursor;
    MlcFlatSet flats;
    // Pointers are written relative to `base` and parts aligned relative to
    // `origin`, as the runtime lays out a value in a stream's buffer
    // (SLOT-36); null for shared-memory relptrs at absolute alignment.
    char* base = nullptr;
    char* origin = nullptr;
    // SLOT-36: deferred child frames, for the layout in a stream's buffer.
    std::vector<Frame> later;
    bool in_step = false;
    bool deferring = false;

    MlcConverted* converted = nullptr;

    static constexpr bool writes = true;

    MlcWriteWalk(const Schema* root, void** cursor_, MlcConverted* converted_)
        : cursor(cursor_), flats(root), converted(converted_) {}

    // Write the next value into a stream buffer's room.
    void place(void** cursor_, char* base_, char* origin_) {
        cursor = cursor_;
        base = base_;
        origin = origin_;
        keep.clear();
        later.clear();
        in_step = false;
        deferring = false;
    }

    bool flat(const Schema* schema) const {
        return flats.flat(schema);
    }

    relptr_t rel(const void* p) const {
        if (base != nullptr) return static_cast<relptr_t>(static_cast<const char*>(p) - base);
        return abs2rel_cpp(const_cast<absptr_t>(p));
    }

    char* at(relptr_t r) const {
        if (base != nullptr) return base + r;
        return static_cast<char*>(rel2abs_cpp(r));
    }

    // The data pointer of an empty array or string.
    relptr_t empty_rel() const {
        return base != nullptr ? 0 : RELNULL;
    }

    void align(size_t a) {
        uintptr_t c = reinterpret_cast<uintptr_t>(*cursor);
        if (origin != nullptr) {
            uintptr_t o = reinterpret_cast<uintptr_t>(origin);
            *cursor = reinterpret_cast<void*>(o + ALIGN_UP(c - o, a));
        } else {
            *cursor = reinterpret_cast<void*>(ALIGN_UP(c, a));
        }
    }

    template<typename T>
    static void thunk(MlcWriteWalk& w, const Schema* s, void* dest, const void* obj, size_t idx) {
        if constexpr (mlc_is_leaf_v<T>) {
            mlc_leaf_write(dest, w, s, *static_cast<const T*>(obj));
        } else {
            MlcNode<T>::write_step(w, s, dest, *static_cast<const T*>(obj), idx);
        }
    }

    // Write a child into its slot: a leaf now, a compound node by call or
    // by frame.
    template<typename T>
    void child(const Schema* schema, void* dest, const T& v) {
        if constexpr (mlc_is_leaf_v<T>) {
            // A C++ Int is always inline, so it has no tail.
            const Schema* s = resolve_recur(schema);
            if (deferring && !s->fixed_width && s->type != MORLOC_INT) {
                later.push_back(Frame{&thunk<T>, schema, dest, &v, 0, false});
            } else {
                mlc_leaf_write(dest, *this, s, v);
            }
        } else if (deferring && !resolve_recur(schema)->fixed_width) {
            later.push_back(Frame{&thunk<T>, schema, dest, &v, 0, false});
        } else if (flat(schema)) {
            MlcNode<T>::write_step(*this, schema, dest, v, 0);
        } else if (in_step && base != nullptr) {
            later.push_back(Frame{&thunk<T>, schema, dest, &v, 0, false});
            deferring = true;
        } else {
            stack.push_back(Frame{&thunk<T>, schema, dest, &v, 0, false});
        }
    }

    void resume(size_t idx) {
        Frame f = cur;
        f.idx = idx;
        f.env_pushed = true;
        stack.push_back(f);
    }

    // Take an aligned slot of `inner`'s width from the cursor.
    void* alloc(const Schema* inner) {
        align(inner->alignment);
        void* slot = *cursor;
        *cursor = static_cast<char*>(slot) + inner->width;
        return slot;
    }

    // A variant slot for an arm with fields: the tag, determined padding,
    // and a pointer to the payload written at the cursor.
    template<typename T>
    void variant_payload(void* dest, const Schema* arm, uint8_t tag, const T& payload) {
        *((uint8_t*)dest) = tag;
        memset((char*)dest + 1, 0, MORLOC_VARIANT_PAYLOAD_OFFSET - 1);
        const Schema* a = resolve_recur(arm);
        void* slot = alloc(a);
        *((relptr_t*)((char*)dest + MORLOC_VARIANT_PAYLOAD_OFFSET)) = rel(slot);
        child(a, slot, payload);
    }

    void run() {
        later.clear();
        MLC_WALK_RUN({
            in_step = true;
            deferring = false;
            f.step(*this, s, f.dest, f.obj, f.idx);
            in_step = false;
            deferring = false;
            if (!later.empty()) {
                stack.insert(stack.end(), later.rbegin(), later.rend());
                later.clear();
            }
        })
    }
};

struct MlcReadWalk {
    using Step = void (*)(MlcReadWalk&, const Schema*, const void*, void*, size_t);
    struct Frame {
        Step step = nullptr;
        const Schema* schema = nullptr;
        const void* data = nullptr;
        void* out = nullptr;
        size_t idx = 0;
        bool env_pushed = false;
    };
    std::vector<Frame> stack;
    Frame cur;
    std::vector<std::shared_ptr<void>> keep;
    morloc_space_t space;
    MlcFlatSet flats;

    MlcReadWalk(const Schema* root, morloc_space_t sp)
        : space(sp), flats(root) {}

    bool flat(const Schema* schema) const {
        return flats.flat(schema);
    }

    // Run `step` on (data, out) once every frame above it is done: pushed
    // before the children it waits for.
    void after(Step step, const Schema* schema, const void* data, void* out) {
        stack.push_back(Frame{step, schema, data, out, 0, false});
    }

    template<typename T>
    static void thunk(MlcReadWalk& w, const Schema* s, const void* data, void* out, size_t idx) {
        MlcNode<T>::read_step(w, s, data, static_cast<T*>(out), idx);
    }

    // Read a child into a destination that already exists: a leaf now, a
    // compound node by call or by frame.
    template<typename T>
    void child(const Schema* schema, const void* data, T* out) {
        if constexpr (mlc_is_leaf_v<T>) {
            *out = mlc_leaf_read<T>(resolve_recur(schema), data, space);
        } else if (flat(schema)) {
            MlcNode<T>::read_step(*this, schema, data, out, 0);
        } else {
            stack.push_back(Frame{&thunk<T>, schema, data, out, 0, false});
        }
    }

    void resume(size_t idx) {
        Frame f = cur;
        f.idx = idx;
        f.env_pushed = true;
        stack.push_back(f);
    }

    // The payload of a variant slot whose tag selected arm `arm`.
    template<typename T>
    void variant_payload(const Schema* arm, const void* data, T* out) {
        relptr_t rel = *(const relptr_t*)((const char*)data + MORLOC_VARIANT_PAYLOAD_OFFSET);
        child(arm, resolve_region_cpp(rel, arm->width, space), out);
    }

    void run() {
        MLC_WALK_RUN({
            f.step(*this, s, f.data, f.out, f.idx);
        })
    }
};

#undef MLC_WALK_RUN

// ---- Variant slots (payload-bearing `data`) --------------------------------
//
// A variant is a tag byte, seven bytes of padding, and a relative pointer to
// the arm's fields -- Optional's slot shape with a tag in front. The walks
// above carry the payload; these cover the nullary arm and the tag.

inline void write_variant_nullary(void* dest, uint8_t tag) {
    *((uint8_t*)dest) = tag;
    memset((char*)dest + 1, 0, MORLOC_VARIANT_PAYLOAD_OFFSET - 1);
    *((relptr_t*)((char*)dest + MORLOC_VARIANT_PAYLOAD_OFFSET)) = RELNULL;
}

inline uint8_t read_variant_tag(const void* data) {
    return *((const uint8_t*)data);
}

// ------------------------------------------------------------
// Public entry points
// ------------------------------------------------------------

template<typename T>
size_t get_shm_size(const Schema* schema, const T& data, MlcConverted* converted) {
    MlcSizeWalk w(schema, converted);
    w.child(schema, data, false);
    return static_cast<size_t>(w.run());
}

// Whether every byte of `data` that lands in an alphabet of `schema` is one
// of its symbols, read in place (INTR-11); false may also mean the walk
// could not tell.
template<typename T>
bool mlc_alphabets_fit(const Schema* schema, const T& data) {
    MlcAlphaSet alphas(schema);
    MlcSizeWalk w(schema, nullptr);
    w.narrowing = &alphas;
    w.child(schema, data, false);
    w.run();
    return w.fits;
}

// Write `data` into the slot at `dest`, appending variable-length parts at
// the cursor.
template<typename T>
void* to_voidstar(void* dest, void** cursor, const Schema* schema, const T& data, MlcConverted* converted) {
    MlcWriteWalk w(schema, cursor, converted);
    w.child(schema, dest, data);
    w.run();
    return dest;
}

// Allocate a block for `data` in shared memory and write it there.
template<typename T>
void* to_voidstar(const Schema* schema, const T& data){
    MlcConverted converted;
    size_t total_size = get_shm_size(schema, data, &converted);
    void* dest = shmalloc_cpp(total_size);
    void* cursor = (void*)((char*)dest + schema->width);
    try {
        return to_voidstar(dest, &cursor, schema, data, &converted);
    } catch (...) {
        shfree_cpp(dest);
        throw;
    }
}

template<typename T>
T from_voidstar(const Schema* schema, const void* data, T* = nullptr, morloc_space_t space = morloc_shm_space()) {
    if(data == NULL){
        mlc_runtime_defect("from_voidstar was handed no value");
    }
    T out{};
    MlcReadWalk w(schema, space);
    w.child(schema, data, &out);
    w.run();
    return out;
}

// Read the list piece `data` of `schema` onto the end of `acc`: elements
// whose wire layout is T's are copied straight from the piece; any others
// are read into `scratch` and moved over.
template<typename T>
void mlc_append_from_voidstar(const Schema* schema, const void* data, morloc_space_t space, T& acc, T& scratch) {
    using ElemT = typename T::value_type;
    const Array* array = (const Array*)data;
    if (array->size == 0) return;
    if constexpr (std::is_arithmetic_v<ElemT> && !std::is_same_v<ElemT, bool>) {
        const Schema* elem = resolve_recur(schema->parameters[0]);
        if (vector_is_bulk_copyable<ElemT>(elem)) {
            const char* start = (const char*)resolve_array_cpp(array->data, array->size, elem->width, space);
            if (reinterpret_cast<uintptr_t>(start) % alignof(ElemT) == 0) {
                const ElemT* first = (const ElemT*)start;
                acc.insert(acc.end(), first, first + array->size);
            } else {
                size_t at = acc.size();
                acc.resize(at + array->size);
                std::memcpy(acc.data() + at, start, array->size * sizeof(ElemT));
            }
            return;
        }
    }
    scratch.clear();
    MlcReadWalk w(schema, space);
    w.child(schema, data, &scratch);
    w.run();
    acc.insert(acc.end(), std::make_move_iterator(scratch.begin()), std::make_move_iterator(scratch.end()));
}

// Read the value an uncompressed inline (MESG+VOIDSTAR) packet carries,
// where it lies in the packet; every relptr is checked against the payload.
template<typename T>
T mlc_read_inline_packet(const uint8_t* packet, const Schema* schema) {
    const morloc_packet_header_t* header = (const morloc_packet_header_t*)packet;
    const uint8_t* payload = packet + sizeof(morloc_packet_header_t) + header->offset;
    if ((size_t)header->length < schema->width) {
        throw std::runtime_error("an inline payload is smaller than the value it carries");
    }
    return from_voidstar(schema, (const void*)payload, (T*)nullptr,
                         morloc_payload_space(payload, (size_t)header->length));
}

// ------------------------------------------------------------
// Standard-library nodes
// ------------------------------------------------------------

// Fixed-width element schema: the array's data region is n * width bytes.
inline bool mlc_elem_is_handle(const Schema* elem) {
    return elem->type == MORLOC_IFILE
        || elem->type == MORLOC_OSTREAM
        || elem->type == MORLOC_ISTREAM;
}

template<typename Tuple, size_t... Is>
void mlc_tuple_size(MlcSizeWalk& w, const Schema* schema, const Tuple& data, std::index_sequence<Is...>) {
    w.total += static_cast<int64_t>(schema->width);
    (w.child(schema->parameters[Is], std::get<Is>(data), true), ...);
}

template<typename Tuple, size_t... Is>
void mlc_tuple_write(MlcWriteWalk& w, const Schema* schema, void* dest, const Tuple& data, std::index_sequence<Is...>) {
    (w.child(schema->parameters[Is], (char*)dest + schema->offsets[Is], std::get<Is>(data)), ...);
}

template<typename Tuple, size_t... Is>
void mlc_tuple_read(MlcReadWalk& w, const Schema* schema, const void* data, Tuple* out, std::index_sequence<Is...>) {
    (w.child(schema->parameters[Is], (const char*)data + schema->offsets[Is], &std::get<Is>(*out)), ...);
}

// A type with no node reached the walk. Generated code can name a marshaller
// it never calls (a record whose Packable field crosses field-wise, as a
// tuple), so this is a runtime failure rather than a compile-time one.
[[noreturn]] inline void mlc_no_marshaller(const Schema* schema) {
    std::ostringstream oss;
    oss << "no marshaller for a value of this C++ type (schema type "
        << (schema ? (int)schema->type : -1) << ")";
    throw std::runtime_error(oss.str());
}

// Move the elements read into a vector into a non-vector container.
template<typename T>
void mlc_container_fill(MlcReadWalk&, const Schema*, const void* data, void* out, size_t) {
    using ElemT = typename T::value_type;
    auto& elems = *static_cast<std::vector<ElemT>*>(const_cast<void*>(data));
    T result;
    constexpr bool reverse = is_std_stack<T>::value || is_std_forward_list<T>::value;
    if constexpr (reverse) {
        for (size_t i = elems.size(); i > 0; --i) {
            if constexpr (is_std_stack<T>::value) result.push(std::move(elems[i-1]));
            else result.push_front(std::move(elems[i-1]));
        }
    } else {
        for (size_t i = 0; i < elems.size(); ++i) {
            if constexpr (is_std_queue<T>::value) result.push(std::move(elems[i]));
            else result.push_back(std::move(elems[i]));
        }
    }
    *static_cast<T*>(out) = std::move(result);
}

// The value behind a pointer or an optional whose morloc type is not
// optional (REC-8).
template<typename P>
const auto& mlc_not_optional(const P& p) {
    if (!p) throw std::runtime_error("an empty C++ pointer or optional holds no value of a morloc type that is not optional");
    return *p;
}

template<typename T> struct is_std_unique_ptr : std::false_type {};
template<typename T, typename D> struct is_std_unique_ptr<std::unique_ptr<T, D>> : std::true_type {};

template<typename T>
struct MlcNode {
    static_assert(!mlc_is_leaf_v<T>, "a leaf has no node");
    static_assert(!std::is_pointer_v<T> && !is_std_unique_ptr<T>::value,
        "CPP-6: a recursive field is a std::shared_ptr<const T>, not a raw or unique pointer");
    static_assert(!is_std_shared_ptr<T>::value || mlc::is_const_shared_ptr<T>::value,
        "CPP-6: a recursive field is a std::shared_ptr<const T>");

    static void size_step(MlcSizeWalk& w, const Schema* schema, const T& data, size_t idx) {
        if constexpr (is_std_vector<T>::value) {
            using ElemT = typename T::value_type;
            const Schema* elem = resolve_recur(schema->parameters[0]);
            if (w.narrowing != nullptr) {
                if constexpr (std::is_same_v<ElemT, uint8_t>) {
                    if (idx == 0) w.fits = w.fits && mlc_alphabet_run_fits(elem, reinterpret_cast<const uint8_t*>(data.data()), data.size());
                } else if constexpr (mlc_is_leaf_v<ElemT>) {
                    if (idx == 0 && w.narrowing->has(elem)) w.fits = false;
                } else if (w.flat(elem)) {
                    for (size_t i = 0; i < data.size() && w.fits; ++i) w.child(elem, data[i], false);
                } else if (idx < data.size() && w.fits) {
                    if (idx + 1 < data.size()) w.resume(idx + 1);
                    w.child(elem, data[idx], false);
                }
                return;
            }
            if (idx == 0) {
                // The header, worst-case cursor alignment for the data
                // region, and the fixed part of every element. An empty
                // array has no data region.
                w.total += static_cast<int64_t>(schema->width);
                if (data.size() == 0) return;
                w.total += static_cast<int64_t>(elem->data_alignment - 1);
                if (elem->fixed_width) {
                    w.total += static_cast<int64_t>(data.size() * elem->width);
                    return;
                }
                if (mlc_elem_is_handle(elem)) {
                    // Batched suballoc-size lookup amortises the registry
                    // lock across N handles.
                    if constexpr (std::is_same_v<ElemT, int64_t>) {
                        char* err = NULL;
                        int64_t paths_total = mlc_handles_path_lens(
                            data.data(), data.size(), nullptr, &err);
                        if (paths_total < 0) {
                            if (err == NULL) mlc_runtime_defect("mlc_handles_path_lens failed without a reason");
                            std::string msg(err);
                            free(err);
                            throw std::runtime_error(msg);
                        }
                        w.total += static_cast<int64_t>(data.size() * elem->width
                                                        + static_cast<size_t>(paths_total));
                        return;
                    }
                }
                if constexpr (mlc_is_leaf_v<ElemT>) {
                    for (size_t i = 0; i < data.size(); ++i) {
                        w.total += static_cast<int64_t>(mlc_leaf_size(elem, data[i]));
                    }
                    return;
                }
            }
            if constexpr (!mlc_is_leaf_v<ElemT>) {
                if (w.flat(elem)) {
                    for (size_t i = 0; i < data.size(); ++i) w.child(elem, data[i], false);
                } else if (idx < data.size()) {
                    if (idx + 1 < data.size()) w.resume(idx + 1);
                    w.child(elem, data[idx], false);
                }
            }
        } else if constexpr (is_non_vector_container_v<T>) {
            // GEN-14: the container is walked as the vector of its elements,
            // the one copy the write walk also writes from.
            const auto& v = mlc_converted<decltype(to_vector(data))>(w, schema, &data, &mlc_field_tag<T, 0>, [&] { return to_vector(data); });
            w.child(schema, v, false);
        } else if constexpr (is_std_tuple<T>::value) {
            mlc_tuple_size(w, schema, data, std::make_index_sequence<std::tuple_size_v<T>>{});
        } else if constexpr (is_std_pair<T>::value) {
            mlc_tuple_size(w, schema, data, std::index_sequence<0, 1>{});
        } else if constexpr (is_std_optional<T>::value || is_std_shared_ptr<T>::value) {
            if (schema->type != MORLOC_OPTIONAL) {
                w.child(schema, mlc_not_optional(data), false);
                return;
            }
            // The slot is a relptr. Present: the slot, worst-case padding
            // for the inner T, and T's full size.
            if (!data) {
                w.total += static_cast<int64_t>(schema->width);
            } else {
                const Schema* inner = resolve_recur(schema->parameters[0]);
                size_t align = inner->alignment;
                w.total += static_cast<int64_t>(schema->width + (align - 1));
                w.child(inner, *data, false);
            }
        } else {
            mlc_no_marshaller(schema);
        }
    }

    static void write_step(MlcWriteWalk& w, const Schema* schema, void* dest, const T& data, size_t idx) {
        if constexpr (is_std_vector<T>::value) {
            using ElemT = typename T::value_type;
            Array* result = static_cast<Array*>(dest);
            const Schema* elem = resolve_recur(schema->parameters[0]);
            size_t width = elem->width;
            if (idx == 0) {
                result->size = data.size();
                if (data.size() == 0) {
                    result->data = w.empty_rel();
                    return;
                }
                // The data region: aligned (64 for primitive numerics), one
                // fixed slot per element; tails follow at the cursor.
                w.align(elem->data_alignment);
                char* start = static_cast<char*>(*w.cursor);
                result->data = w.rel(start);
                *w.cursor = start + data.size() * width;
                if (mlc_elem_is_handle(elem)) {
                    // Batched stream-handle write: one registry lock for all N handles.
                    if constexpr (std::is_same_v<ElemT, int64_t>) {
                        char* err = NULL;
                        if (mlc_write_handles_voidstar(
                                data.data(), data.size(), start, width, w.cursor, &err) != 0) {
                            if (err == NULL) mlc_runtime_defect("mlc_write_handles_voidstar failed without a reason");
                            std::string msg(err);
                            free(err);
                            throw std::runtime_error(msg);
                        }
                        return;
                    }
                }
                if constexpr (mlc_is_leaf_v<ElemT>) {
                    mlc_write_leaves(w, elem, start, data, 0, data.size());
                    // A container standing for a Str (a newtype's native form) is checked as text too.
                    mlc_check_str(schema, reinterpret_cast<const uint8_t*>(start), data.size());
                    return;
                }
            }
            if constexpr (!mlc_is_leaf_v<ElemT>) {
                char* start = w.at(result->data);
                if (w.flat(elem)) {
                    for (size_t i = 0; i < data.size(); ++i) w.child(elem, start + width * i, data[i]);
                } else {
                    if (idx + 1 < data.size()) w.resume(idx + 1);
                    w.child(elem, start + width * idx, data[idx]);
                }
            }
        } else if constexpr (is_non_vector_container_v<T>) {
            const auto& v = mlc_converted<decltype(to_vector(data))>(w, schema, &data, &mlc_field_tag<T, 0>, [&] { return to_vector(data); });
            w.child(schema, dest, v);
        } else if constexpr (is_std_tuple<T>::value) {
            mlc_tuple_write(w, schema, dest, data, std::make_index_sequence<std::tuple_size_v<T>>{});
        } else if constexpr (is_std_pair<T>::value) {
            mlc_tuple_write(w, schema, dest, data, std::index_sequence<0, 1>{});
        } else if constexpr (is_std_optional<T>::value || is_std_shared_ptr<T>::value) {
            if (schema->type != MORLOC_OPTIONAL) {
                w.child(schema, dest, mlc_not_optional(data));
                return;
            }
            // Absent -> RELNULL. Present -> an aligned slot for the inner T at
            // the cursor, its relptr in this slot, then T's body.
            if (!data) {
                *((relptr_t*)dest) = RELNULL;
            } else {
                const Schema* inner = resolve_recur(schema->parameters[0]);
                void* slot = w.alloc(inner);
                *(relptr_t*)dest = w.rel(slot);
                w.child(inner, slot, *data);
            }
        } else {
            mlc_no_marshaller(schema);
        }
    }

    static void read_step(MlcReadWalk& w, const Schema* schema, const void* data, T* out, size_t idx) {
        if constexpr (is_std_vector<T>::value) {
            using ElemT = typename T::value_type;
            const Array* array = (const Array*)data;
            const Schema* elem = resolve_recur(schema->parameters[0]);
            if (idx == 0) {
                if (array->size == 0) {
                    out->clear();
                    return;
                }
                const char* start = (const char*)resolve_array_cpp(array->data, array->size, elem->width, w.space);
                if constexpr (std::is_arithmetic_v<ElemT> && !std::is_same_v<ElemT, bool>) {
                    // bool is excluded because a wire byte outside {0,1}
                    // must be normalised.
                    if (vector_is_bulk_copyable<ElemT>(elem)) {
                        if (reinterpret_cast<uintptr_t>(start) % alignof(ElemT) == 0) {
                            const ElemT* first = (const ElemT*)start;
                            out->assign(first, first + array->size);
                        } else {
                            out->resize(array->size);
                            std::memcpy(out->data(), start, array->size * sizeof(ElemT));
                        }
                        return;
                    }
                }
                out->resize(array->size);
                if constexpr (mlc_is_leaf_v<ElemT>) {
                    if (mlc_read_leaf_run<ElemT>(elem, start, array->size, *out, w.space)) return;
                    for (size_t i = 0; i < array->size; i++) {
                        (*out)[i] = mlc_leaf_read<ElemT>(elem, start + i * elem->width, w.space);
                    }
                    return;
                }
            }
            if constexpr (!mlc_is_leaf_v<ElemT>) {
                const char* start = (const char*)resolve_array_cpp(array->data, array->size, elem->width, w.space);
                if (w.flat(elem)) {
                    for (size_t i = 0; i < array->size; ++i) w.child(elem, start + i * elem->width, &(*out)[i]);
                } else {
                    if (idx + 1 < array->size) w.resume(idx + 1);
                    w.child(elem, start + idx * elem->width, &(*out)[idx]);
                }
            }
        } else if constexpr (is_non_vector_container_v<T>) {
            // Read into a kept vector, then move its elements into the
            // container once they are all in.
            using ElemT = typename T::value_type;
            auto v = mlc::make_arm<std::vector<ElemT>>();
            w.keep.push_back(v);
            w.after(&mlc_container_fill<T>, schema, v.get(), out);
            w.child(schema, data, v.get());
        } else if constexpr (is_std_tuple<T>::value) {
            mlc_tuple_read(w, schema, data, out, std::make_index_sequence<std::tuple_size_v<T>>{});
        } else if constexpr (is_std_pair<T>::value) {
            mlc_tuple_read(w, schema, data, out, std::index_sequence<0, 1>{});
        } else if constexpr (is_std_optional<T>::value) {
            if (schema->type != MORLOC_OPTIONAL) {
                out->emplace();
                w.child(schema, data, &**out);
                return;
            }
            relptr_t relptr = *(const relptr_t*)data;
            if (relptr == RELNULL) {
                out->reset();
            } else {
                out->emplace();
                w.child(schema->parameters[0], resolve_region_cpp(relptr, resolve_recur(schema->parameters[0])->width, w.space), &**out);
            }
        } else if constexpr (is_std_shared_ptr<T>::value) {
            // An optional held by pointer is one relptr on the wire (RELNULL
            // == absent); any other shared value is written as it is (REC-8).
            using PointeeT = std::remove_const_t<typename T::element_type>;
            if (schema->type != MORLOC_OPTIONAL) {
                auto p = mlc::make_arm<PointeeT>();
                w.child(schema, data, p.get());
                *out = std::move(p);
                return;
            }
            relptr_t relptr = *(const relptr_t*)data;
            if (relptr == RELNULL) {
                out->reset();
            } else {
                auto p = mlc::make_arm<PointeeT>();
                w.child(schema->parameters[0], resolve_region_cpp(relptr, resolve_recur(schema->parameters[0])->width, w.space), p.get());
                *out = std::move(p);
            }
        } else {
            mlc_no_marshaller(schema);
        }
    }
};

#pragma GCC diagnostic pop

#endif
