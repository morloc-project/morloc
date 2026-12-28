# Dimensions

Nat-indexed types (vectors, tensors), dimension arithmetic, runtime checks. Prefix: DIM.

### DIM-1 A Nat parameter is a compile-time number
Intent: proposed
Code: conforms 2026-10-21

A `(n :: Nat)` parameter is part of the type and is erased before anything
runs. `n@Int` declares an `Int` argument and binds the Int `n` (KIND-1) to
its value.

### DIM-2 Dimensions are checked statically
Intent: proposed
Code: conforms 2026-10-21

`+`, `-`, `*` and `/` (integer division) on Nats are evaluated when their
operands are ground. Two dimensions that reduce to different numbers in one
slot are a type error. A check on an inferred variable waits until it is
solved; one on a rigid variable (POLY-7) is decided by DIM-7.

### DIM-3 A dimension the compiler cannot see is checked at run time
Intent: ruled 2026-10-30
Tests: spec-dim-3-1, spec-dim-3-2, spec-dim-3-3, spec-dim-3-4, spec-dim-3-5, spec-dim-3-6, spec-dim-3-7, spec-dim-3-8, spec-dim-3-9, spec-dim-3-10
Code: deviates (issues/kinds-dimensions.md)

Where a value whose length the compiler cannot see flows into a slot whose
Nat is concrete or shared with another slot, its length is checked against
the slot at run time, at one of two levels:

- **Data**: a value from outside the program (a command's input, a file
  it reads, a label value given on the command line). A mismatch is bad
  data, reported as an error in the input. These checks always run.
- **Code**: a value one part of the program hands another (a sourced
  function's result, a value passed between pools or between calls). A
  mismatch is a defect in the program. These checks are off by default and
  run in a debug build (`morloc make --debug`).

A check the compiler cannot place is a type error at the term that needs
it (DIM-7).

A length inside a `data` value is checked for the constructor the value
holds.

A command's input may give a Nat variable no value: its lengths are all under
empty lists, absent optionals or constructors the input does not hold, or no
argument holds it. The input is then
in the signature's domain when some natural values of such variables meet
every relation on them together, and refused otherwise. So `f :: k@Int ->
[Vector n Int] -> Vector (k - n) Int` accepts an empty list at `k = 0` and
refuses it at `k = -1`, and the body may assume the domain (POLY-7). Values
are solved for exactly where the relations are linear in the missing
variables, and by search for one variable of an equation of `+` and `*`. A
command whose lists, optionals and constructors can leave relations of another form open
(`n * m - k` with `n` and `m` missing) is refused when it is built. Ruled
2026-12-26.

### DIM-4 Omitted Nat arguments are gradual
Intent: proposed
Code: conforms 2026-10-21

A type constructor may be given fewer Nat arguments than it declares. The
ones given fill the leading Nat positions, and the rest are unknown
dimensions. A concrete dimension flows into an unknown one. Type-kinded arguments are
never omitted.

### DIM-5 An omitted length never flows into a stated one
Intent: ruled 2026-12-28
Tests: spec-dim-5-1, spec-dim-5-2, spec-dim-5-3, spec-dim-5-4, spec-dim-5-5, spec-dim-5-6, spec-dim-5-7, spec-dim-5-8, spec-dim-5-9, spec-dim-5-10, spec-dim-5-11, spec-dim-5-12, spec-dim-5-13
Code: conforms 2026-12-28

DIM-4 lets `Vector 3 a` flow into `Vector a`. `Vector a` does not flow into
`Vector 3 a`, nor into `Vector n a` where `n` is the caller's (POLY-7): an
omitted length is one known only at run time, and DIM-10 rules on those. It is
a type error at the term.

Each use of a value of type `Vector a` gives a length of its own, equal to
no other, so with `dot :: Vector n a -> Vector n a -> a`, `dot v v` at `v ::
Vector a` is refused; a signature that names the length accepts it. A call may
take an omitted length for a variable of its signature that nothing else
fixes, and a result that would name that length omits it: `reverse ::
Vector n a -> Vector n a` takes a `Vector a` to a `Vector a`.

Why: a run-time check here would be of the code level (DIM-3), off by default.

### DIM-6 An open Nat equation is accepted when it has a solution
Intent: ruled 2026-10-09
Tests: spec-dim-6-1, spec-dim-6-2, spec-dim-6-3, spec-dim-6-4, spec-dim-6-5, spec-dim-6-6
Code: deviates (issues/kinds-dimensions.md)

A Nat equation still open when inference ends, such as `n + m = 4` with
`n` and `m` otherwise free, is accepted when it has a solution in the
naturals: dimensions are erased before anything runs (KIND-2), so the free
variables need no value (POLY-6). An equation with no solution, or one the
compiler cannot decide, is a type error at the term that produced it.
A variable a run-time value gives is not free: DIM-10.

### DIM-7 One procedure decides Nat equations
Intent: ruled 2026-10-30
Tests: spec-dim-7-1, spec-dim-7-2, spec-dim-7-3, spec-dim-7-4, spec-dim-7-5, spec-dim-7-6, spec-dim-7-7, spec-dim-7-8
Code: deviates (issues/kinds-dimensions.md)

Every Nat equation and every non-negativity condition (KIND-4) is decided
by one procedure, over the integer arithmetic of KIND-3, with every Nat
variable a natural and every Int variable an integer, decided as the
difference of two naturals. A condition holds when, for every value of its rigid variables
(POLY-7) that satisfies the assumptions (a signature's domain, KIND-4), some
value of its inferred variables satisfies it (DIM-6); with no inferred
variables this is validity, with no rigid ones satisfiability. A division
adds the conditions that its dividend is not negative and its divisor is
positive (KIND-4), each decided beside the condition it is in; every other
proof takes the quotient as a natural. The procedure answers
holds, refuted (with a value of the rigid variables, inside the
assumptions, that has no solution), or unknown. An inferred variable that an equation defines over the others, as
written (`v = e`) or by its normal form, is eliminated first; the conditions left are split into groups that share no
variable, each decided on its own. A group is decided exactly when it has
no variables; when it has no assumptions and is one condition over rigid
variables without division (a linear inequality by its coefficients, an
equation by polynomial identity with `*`, up to a bound on its degree and
variable count); and when it is one linear equation or inequality over
inferred variables without division. A condition also holds when it is an
assumption, when it exceeds a small multiple of one assumption, or the sum of
two, by a polynomial with non-negative coefficients, or when it is proven
by cases on small values of a variable and the rest shifted past them. A
group over a single variable is decided exactly: linear conditions by the
interval they allow, polynomial ones by the values up to the bound past
which no condition changes sign. Any other group holds when a
small set of candidate witnesses proves it, and is refuted by a bounded
search for a counterexample inside the assumptions. Unknown is not an
error: the condition is checked at run time at the term that produced it
(DIM-3), and the compiler warns, naming the condition and the term. A
condition with a variable that has no value at run time (one that only an
equation defines, such as `m` in `Vector (m * m)`) cannot be checked then,
and an Unknown one is a type error at that term.

### DIM-8 A Nat is a length only through Vector or a Table's rows
Intent: proposed
Tests: spec-dim-8-1
Code: conforms 2026-11-25

The first parameter of `Vector n a` is the length of its list, and the
`n` of `Table n r` is its row count. A Nat parameter of any other type is
a length only where its representation passes it to one of these (`Matrix
m n a`, whose wire form holds `Vector (m * n) a`); otherwise it is a
phantom (NEWT-3), and no run-time check reads it. Every DIM-3 check of a
length follows this rule. A header label (DIM-9) also gives a run-time
value to the Nat it names.

### DIM-9 A label in a newtype's representation names a header
Intent: ruled 2026-10-31
Tests: spec-dim-9-1, spec-dim-9-2, spec-dim-9-3, spec-dim-9-4, spec-dim-9-5, spec-dim-9-6, spec-dim-9-7, spec-dim-9-8
Code: conforms 2026-10-31

In `newtype N vs = T`, a label `v@I` on an integer type `I`, at a position
of `T` reached through tuple fields alone, says that the integer there is
the value of the Nat parameter `v`. `newtype Matrix (m :: Nat) (n :: Nat)
a = ((m@Int, n@Int), Vector (m * n) a)` ties its header to its dimensions:
the DIM-3 checks read `m` and `n` from the header, check each against the
type and against every other slot that shares it, require each to be
non-negative (KIND-4), and check the data's length against `m * n`. The
label adds nothing else: `T` with its labels removed is the
representation (NEWT-9). A label anywhere else inside a type is an error:
one under a list, optional or record, one naming no `(v :: Nat)` parameter, one on
a type other than `Int`, `I8` to `I64`, `UInt` and `U8` to `U64`, two
naming the same parameter, and one inside a signature's argument rather
than on the whole argument (POLY-3).

### DIM-10 A length, name or label known only at run time stands for every value
Intent: ruled 2026-12-25
Tests: spec-dim-10-1, spec-dim-10-2, spec-dim-10-3, spec-dim-10-4, spec-dim-10-5, spec-dim-10-6, spec-dim-10-7, spec-dim-10-8, spec-dim-10-9, spec-dim-10-10, spec-dim-10-11, spec-dim-10-12, spec-dim-10-13, spec-dim-10-14, spec-dim-10-15, spec-dim-10-16, spec-dim-10-17, spec-dim-10-18, spec-dim-10-19, spec-dim-10-20, spec-dim-10-21, spec-dim-10-22, spec-dim-10-23, spec-dim-10-24, spec-dim-10-25, spec-dim-10-26, spec-dim-10-27, spec-dim-10-28, spec-dim-10-29, spec-dim-10-30, spec-dim-10-31, spec-dim-10-32, spec-dim-10-33, spec-dim-10-34, spec-dim-10-35, spec-dim-10-36, spec-dim-10-37, spec-dim-10-38, spec-dim-10-39, spec-dim-10-40, spec-dim-10-41, spec-dim-10-42, spec-dim-10-43, spec-dim-10-44, spec-dim-10-45, spec-dim-10-46, spec-dim-10-47, spec-dim-10-48, spec-dim-10-49, spec-dim-10-50, spec-dim-10-51, spec-dim-10-52, spec-dim-10-53, spec-dim-10-54, spec-dim-10-55, spec-dim-10-56, spec-dim-10-57, spec-dim-10-58, spec-dim-10-59, spec-dim-10-60, spec-dim-10-61, spec-dim-10-62, spec-dim-10-63, spec-dim-10-64, spec-dim-10-65, spec-dim-10-66, spec-dim-10-67, spec-dim-10-68, spec-dim-10-69, spec-dim-10-70, spec-dim-10-71, spec-dim-10-72, spec-dim-10-73, spec-dim-10-74, spec-dim-10-75, spec-dim-10-76, spec-dim-10-77, spec-dim-10-78, spec-dim-10-79, spec-dim-10-80, spec-dim-10-81, spec-dim-10-82, spec-dim-10-83, spec-dim-10-84, spec-dim-10-85, spec-dim-10-86, spec-dim-10-87, spec-dim-10-88, spec-dim-10-89, spec-dim-10-90, spec-dim-10-91, spec-dim-10-92, spec-dim-10-93, spec-dim-10-94, spec-dim-10-95, spec-dim-10-96, spec-dim-10-97, spec-dim-10-98, spec-dim-10-99, spec-dim-10-100, spec-dim-10-101, spec-dim-10-102, spec-dim-10-103, spec-dim-10-104, spec-dim-10-105, spec-dim-10-106, spec-dim-10-107, spec-dim-10-108, spec-dim-10-109, spec-dim-10-110, spec-dim-10-111, spec-dim-10-112, spec-dim-10-113, spec-dim-10-114, spec-dim-10-115, spec-dim-10-116, spec-dim-10-117, spec-dim-10-118, spec-dim-10-119, spec-dim-10-120
Code: deviates (issues/kinds-dimensions.md)

A label's value is an Int, a Str or a [Str], and every rule here holds for
each. At a call it is known before run time when its argument is a literal,
a name bound to one, or the enclosing signature's own label. Any other label
argument, and the length of any Vector a run-time value gives (a command's
input, a sourced function's result), is observed: no equation solves it, and
every condition over it must hold for each value it may take, given the
command's own domain, which its input is checked against (DIM-3). A
condition that does not is a type error at its term, unless a check is
placed for it (DIM-3, TAB-7). A signature that labels the value and states
the relation moves the check to the command's input:
`h :: w@Int -> Vector (m + w - 1) Int -> Int` may call `roll w`, and its
input is checked for `m >= 0`.

A variable bound by a parameter, a `let` or a `<-` has one value in each
evaluation of its scope. Label arguments that are the same variable, or a
`let` name for it, give the same value. Two observed values are equal only
when they come from the same variable: `asCol a v` and `asCol b v` have
different schemas, and two calls `f x` give two values.

Polarity decides who chooses each unlabelled length of a signature. The
signature's arguments are inward and its result outward; inside a function
type, its arguments take the opposite of the position it stands in and its
result keeps it; every other type (a list, tuple, record, optional,
effect or application) keeps it. A length with an inward occurrence is the
caller's: it is rigid in the body (POLY-7) and solved at each call. A length
with only outward occurrences is the function's: the body chooses it, and
at a call it is observed, as above. So `run :: Int -> (V n -> Int, Int)`
returns a function the caller may apply to any `V n`, and a body returning
one that takes only `V 3` is refused; `apply :: (V n -> Int) -> Int` may
call its argument on a `V 3`, and a caller must pass a function that takes
every `V n`; and in `mk :: Int -> (V n, V n -> Int)` the caller chooses `n`.

A function chooses its lengths again at each application, so one type
names them only within one application. A function that chooses a length
is applied to all its arguments wherever it is named: `map mk xs`, with
`mk :: Int -> V n`, would give every element one length, and is refused.
A function whose type or constraints use a label is likewise given that
label's argument wherever it is named, except at the root of a signed
definition, whose own labels it takes: `h = roll` is accepted, `map roll ws`
is refused.
A lambda's type cannot hold a length a call in its body chooses
(`\k -> mk k`), nor the value of a variable bound in the lambda
(`\s -> asCol s v`), since each application of the lambda may give another; a
signed definition or exported command is exempt in its own parameters and
at the root of its body (`open :: Table n r -> Table m r; open = sliceRows
0 3`), as each of its calls applies that root once and observes afresh. An
unsigned local definition chooses the lengths of its result at each
application too, though it has one type (POLY-5), so its lambda is exempt
where an application gives it all its parameters. There each parameter takes
the value of its argument.
A length a call chooses may not reach the variables around the lambda
whose body makes the call, nor the input of a command: in `bar v = dot (mk
1) v`, `v`'s length would have to equal one known only once `mk` runs.
A recursive call is an application like any other: it reads its label
arguments, and observes afresh the lengths it chooses.
A where-binding with no parameters and a data type is one value in each
evaluation of the definition that owns it, so the lengths its calls choose
are chosen once for all its uses: `common k = filt (flags t) t where t =
sim k` is accepted, while `filt (flags (sim k)) (sim k)` makes two calls
and is refused.
Each run of a suspension (EFF-3) chooses its lengths again, however the
suspension is bound: after `let s = mk i`, `a <- s` and `b <- s` give two
lengths. A label's value is not chosen, so it is the same at each run. A
parameter `s :: <IO> (V n)` promises one `n` for every run, so a suspension
that chooses its length may not be passed for it. Uses are not joined in
exclusive branches, or of a binding holding a recursive call.

### DIM-11 A slice has the length its bounds give
Intent: ruled 2026-12-28
Tests: spec-dim-11-1, spec-dim-11-2, spec-dim-11-3, spec-dim-11-4, spec-dim-11-5, spec-dim-11-6, spec-dim-11-7, spec-dim-11-8, spec-dim-11-9, spec-dim-11-10, spec-dim-11-11, spec-dim-11-12
Code: conforms 2026-12-28

The length of a slice of a `Vector n a` is computed (COLL-3) where `n` is a
number and each bound is absent, a literal, or a name bound to one. A slice
with no start or stop and a step of 1 or -1 keeps `n`. Any other slice omits
its length (DIM-4, DIM-5). A slice of any other container omits every
leading Nat argument.

### DIM-12 A length a type omits is one length, shared by its fields
Intent: ruled 2026-12-28
Tests: spec-dim-12-1, spec-dim-12-2, spec-dim-12-3, spec-dim-12-4, spec-dim-12-5, spec-dim-12-6, spec-dim-12-7, spec-dim-12-8, spec-dim-12-9, spec-dim-12-10, spec-dim-12-11, spec-dim-12-12, spec-dim-12-13, spec-dim-12-14, spec-dim-12-15, spec-dim-12-16, spec-dim-12-17, spec-dim-12-18, spec-dim-12-19, spec-dim-12-20, spec-dim-12-21, spec-dim-12-22, spec-dim-12-23, spec-dim-12-24, spec-dim-12-25, spec-dim-12-26, spec-dim-12-27, spec-dim-12-28, spec-dim-12-29, spec-dim-12-30, spec-dim-12-31
Code: deviates (issues/kinds-dimensions.md)

Each value of a record, newtype or `data` type that omits a Nat argument
(DIM-4) has one value for it, which nothing states. With `record Reads (n ::
Nat) where bases :: Vector n Int; quals :: Vector n Int`, the two fields of
any `Reads` are equally long, and two values of `[Reads]` may differ. The
lengths are checked where the value is built, so a `Reads` may be given for a
`Reads n`:

- A literal, constructor or wrap is checked as one that states the length
  would be. Its parts must have lengths known to agree, so two values of type
  `Vector Int` do not build a `Reads` (DIM-5).
- A setter keeps the length of its receiver.
- Each such value in a command's input is checked when the command is called
  (DIM-3), alone. A command whose input holds one inside itself, with
  lengths to check, is refused when it is built.

Reading two fields of a `Reads` gives two omitted lengths (DIM-5); a function
of a `Reads n` relates them. A transparent alias has no value of its own, so
each length it omits is separate.

Why: a type that relates its fields would otherwise hold values its own
declaration excludes, and every use would have to check them again.
