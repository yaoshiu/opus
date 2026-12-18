# Opus-Sys Language Design (v0)

> A zero-GC, C-ABI flat-memory systems language powered by `$vau` + compile-time partial evaluation (`peval`), affine ownership with second-class borrows, parameterized-module generics + traits, and zero-cost algebraic effects.

---

## 1. Core Philosophy: Two Type Universes

Opus-Sys cleanly separates **compile-time metaprogramming** from **runtime native execution**:

### 1.1 Runtime Sized Types (enter generated C11 / machine code)
Every runtime type has a statically known `(size, align)`:
- **Scalars**: `void` (0B), `never` (0B, diverging), `bool` (1B), `i8`/`u8`, `i16`/`u16`, `i32`/`u32`, `i64`/`u64`, `isize`/`usize`, `f32`, `f64`
- **Pointers & Slices**: `(* T)` (8B raw pointer, low-level/FFI), `([] T)` (16B fat slice `{ ptr, len }`), `Str` (UTF-8 `([] u8)`)
- **Aggregates**:
  - `($struct (field Type) ...)` — C-ABI flat inline layout; nested structs are embedded inline with **zero pointer chasing**
  - `($enum (Tag Type ...) ...)` — tagged union (`size = tag + max(variants)`)
  - `(array T N)` — fixed-length inline array (`N * sizeof(T)`)
- **Function Pointers**: `(fn (T1 T2 ...) R)` and `(fn (T1 T2 ...) R (eff E1 E2 ...))`
- **Dynamic Trait Objects**: `(Box (dyn Trait))` / `(ref (dyn Trait))` — 16B fat pointer `{ data_ptr, vtable_ptr }`

### 1.2 Comptime-Only Types (live strictly in `peval`, zero runtime representation)
- `Type` — first-class type descriptors (with cached `origin` identity)
- `Sym`, `AST` — unevaluated syntax / code-as-data
- `Env` — lexical & `$module` environments (completely erased at compile time)
- `Operative` (`$vau`) — compile-time macros / operatives
- `ComptimeInt`, `ComptimeFloat`, `ComptimeStr` — arbitrary-precision compile-time constants (narrowed safely into concrete runtime types via bidirectional `check`)

### 1.3 Phase Isolation Rule
No Comptime-Only value may escape into runtime memory, runtime structs, or runtime function return values. Violations are compile-time errors.

---

## 2. Pure Prefix Lisp Syntax (`.op` & `.opi`)

Zero infix operators (`:` / `->`), zero `<T>` angle brackets, 100% pure prefix S-expressions + `.opi` indentation syntax.

### 2.1 Standalone Type Signatures (`$:`) & Definitions (`$def!`)
- `$:` is a built-in compile-time operative of type `(op (Sym Type) ())`:
  - Registers the expected type of `sym` in the current compile-time type environment.
  - Emits no runtime value or C code.
  - Duplicate conflicting `$:` in the same scope or dangling `$:` without `$def!` (unless `extern`) is a compile-time error.

```lisp
;; .opi indentation syntax
$def! Point
  $struct
    x f64
    y f64

$: add (fn (i64 i64) i64)
$def! (add x y)
  + x y

$: distance (fn ((ref Point) (ref Point)) f64)
$def! (distance a b)
  $let ((dx (- (. a x) (. b x)))
        (dy (- (. a y) (. b y))))
    sqrt (+ (* dx dx) (* dy dy))
```

---

## 3. Bidirectional Local Type Checking (`infer` / `check`)

No global Hindley-Milner constraint graphs; function signatures act as error firewalls so every type error is pinpointed to the exact line.

- **`infer(env, expr) -> Type`** (bottom-up):
  - Variables: look up in `env`.
  - Calls `(f a b)`: `infer(f)` → `(fn (T1 T2) R)`, then `check(a, T1)`, `check(b, T2)`, return `R`.
  - Field access `(. p x)`: `infer(p)` → look up field `x` in struct layout.
  - `$let` without `$:`: `infer(rhs)` and bind local variable.
  - Unannotated literals: `ComptimeInt` / `ComptimeFloat` (default to `i64` / `f64` when forced to runtime without narrowing).
- **`check(env, expr, expected) -> ()`** (top-down):
  - Integer/float narrowing: `check(42, u8)` validates range `0..255`; `check(300, u8)` fails at compile time.
  - Function definitions & lambdas: unpack `(fn (T1 T2) R)` into a child `body_env` binding parameters `x -> T1`, `y -> T2`, then `check(body_env, body, R)`. (Outer `env` already holds `f -> (fn (T1 T2) R)`, giving recursion & mutual recursion for free.)
  - `$if`: `check(cond, bool)`, `check(then, expected)`, `check(else, expected)`.
  - Unit/enum constructors like `(None)` receive their concrete type from `expected`.
  - Subsumption fallback: `actual = infer(expr)` and assert `actual == expected`.

---

## 4. Memory Management: Affine Ownership + Second-Class Borrows

Zero GC, 100% static memory safety, **zero `'a` lifetime annotations or Polonius solver**.

1. **Affine Ownership (Move + Auto-Drop)**:
   - Every non-`Copy` value has a single owner. Passing by value moves it (marking the source `moved`; subsequent use is a compile-time `use-after-move` error).
   - Scope exit automatically emits `drop` for all still-`owned` non-`Copy` bindings.
   - Branch join (`$if`): clone ownership state per branch; if one branch moves `x` and the other doesn't, insert `(drop x)` at the end of the non-moving branch and mark `x` `moved` after the `$if`.
   - Loops (`$loop`): forbid moving variables owned outside the loop.
2. **Second-Class Borrows (`ref T` / `mut T`)**:
   - Borrows may ONLY appear as function parameters—never stored in structs, never returned from functions.
   - At each call site, enforce **Aliasing XOR Mutability**: multiple `(ref x)` allowed, or at most one exclusive `(mut x)` with no overlapping `ref`/`mut` of the same root variable.
   - Borrows end automatically when the callee returns → no lifetime inference needed.
3. **Scoped Element Access & Iteration**:
   - Accessing elements by reference uses CPS callbacks flattened by `$vau` (`$with-ref`), inlined to zero-overhead pointer access.
   - Parallel iteration (`zip`) uses value-type cursors + `with-next (ref container) (mut cursor) ($lambda (elem) ...)`.

---

## 5. Generics, Parameterized Modules, Traits & Dynamic Dispatch

1. **Generics via Parameterized Modules (ML Functors)**:
   - A generic container is simply a compile-time function taking `Type` (or another `$module`) and returning a `$module`:
     ```lisp
     $def! (MakeVec T)
       $module
         $pub
           $def! Vec ($struct (ptr (* T)) (len usize) (cap usize))
           $: new   (fn () Vec)
           $: push! (fn ((mut Vec) T) void)
           $: len   (fn ((ref Vec)) usize)
     ```
   - Instantiated at compile time (`$def! iv (MakeVec i64)`), completely erased by `peval` into monomorphic C11 code.
2. **Traits (`$trait` & `$impl`)**:
   - `($trait Display ($: display (fn ((ref Self)) void)))` registers a trait descriptor with method signatures and an `impls: Dict<Type, Impl>` table.
   - `($impl Display Point ($def! (display self) ...))` substitutes `Self -> Point`, verifies every method signature & completeness, rejects duplicate `(Trait, Type)` impls, and registers the implementation on `Display`.
   - Inside parameterized modules (e.g. `(MakeVec T)`), `$impl` automatically registers an implementation for each instantiated type.
3. **Static Dispatch**:
   - Calling `(Display/display (ref p))` with known `p : Point` resolves `Display.impls[Point]['display]` in `peval` → **zero-overhead direct C call**.
4. **Dynamic Dispatch (`(Box (dyn Display))` / `(ref (dyn Display))`)**:
   - Coercing `(Box Point)` to `(Box (dyn Display))` verifies `Point` implements `Display` and `Display` is **object-safe** (`Self` only in receiver position), generates & caches a static `const` vtable (methods + `drop`), and packs a 16B `{ data, vtable }` fat pointer.

---

## 6. Zero-Cost Algebraic Effects

Restricted to **two zero-cost tiers** (no multi-shot `call/cc`, which preserves affine unique ownership & `drop` soundness):

1. **Aborting Effects (`never` return, e.g. `Err`) → `Result` + Auto-Drop**:
   - `($effect Err ($: fail (fn (i32) never)))`
   - Functions declaring `(eff Err)` lower their C return type to `Result<R, E>`.
   - `($perform! Err/fail code)` drops all live local owned bindings and returns `Err(code)`.
   - `($handle body ((Err/fail code) ...))` lowers to `if (res.is_err)` / `goto` dispatch.
2. **Tail-Resumable Effects (e.g. `Alloc`, `Log`, DI) → Evidence Passing**:
   - `($effect Log ($: info (fn ((ref Str)) void)))`
   - Lowered to an implicit handler context parameter (function pointer + state pointer); statically visible `$handle` blocks are inlined by `peval` to **zero-overhead direct calls**.
   - Memory allocation (`Alloc`) is itself a tail-resumable effect (defaulting to system `malloc`/`free`, swappable to an Arena via `$handle`).
3. **Local Effect Context Checking**:
   - Every scope tracks `eff-ctx`. Calling a function with `(eff E)` is ONLY allowed if `E ∈ eff-ctx` (either the enclosing function declares `(eff E)` or an enclosing `$handle` handles `E`). Missing handlers fail immediately at the call site.
   - Nested `$handle` for the same effect shadows the outer handler inside its body; the handler clause itself runs in the outer context (enabling decorator/wrapping chains).

---

## 7. Prototype Roadmap (`sys/`)

- **Milestone 1 (Core Compiler)**: Parser (reuse `.op`/`.opi`), two-universe `peval`, `$:` + `$def!`, scalar types + flat `$struct`/`$enum`, bidirectional `infer`/`check`, pure zero-GC C11 codegen.
- **Milestone 2 (Ownership & Borrows)**: Affine move tracking, auto-`drop`, `ref`/`mut` exclusivity check, `$if`/`$loop` state join, CPS `$with-ref`.
- **Milestone 3 (Modules, Traits & `dyn`)**: Parameterized `$module` monomorphization, `$trait`/`$impl` static dispatch, object-safe `(Box (dyn Trait))` fat pointers.
- **Milestone 4 (Zero-Cost Effects)**: Local `eff-ctx` checking, aborting effects → `Result` + auto-`drop`, tail-resumable effects → Evidence Passing (including `Alloc` Arena).
