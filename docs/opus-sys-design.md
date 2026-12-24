# Opus-Sys Language Design (v1)

> A zero-GC, C-ABI flat-memory systems language powered by comptime `$vau` + partial evaluation (`peval`), affine ownership with `Independent`-guarded second-class borrows, unified `$sig` (traits + zero-cost algebraic effects), first-class `Module` static environments, and single-identity `$forall` generics with Blanket `$impl!`.

---

## 1. Core Philosophy: Two Type Universes

Opus-Sys cleanly separates **compile-time metaprogramming** from **runtime native execution**, with `Type : Type` as the compile-time fixed point:

### 1.1 Runtime Sized Types (enter generated C11 / machine code)
Every runtime type has a statically known `(size, align)`:
- **Scalars**: `void` (0B), `never` (0B, diverging), `bool` (1B), `i8`/`u8`, `i16`/`u16`, `i32`/`u32`, `i64`/`u64`, `isize`/`usize`, `f32`, `f64`, `str` (C string literal / slice)
- **Pointers & Owned Heap**: `(* T)` (8B raw pointer, low-level/FFI), `(Box T)` (8B uniquely owned heap pointer with auto-`drop`)
- **Second-Class Borrows**: `(Ref T)` (8B shared borrow), `(Mut T)` (8B exclusive mutable borrow) — do **not** implement `Independent`
- **Aggregates**:
  - `($struct ($: field Type) ...)` — C-ABI flat inline layout; nested structs are embedded inline with **zero pointer chasing**
  - `($enum (Tag Type ...) ...)` — tagged union (`size = tag + max(variants)`)
  - `(array T N)` — fixed-length inline array (`N * sizeof(T)`)
- **Function Pointers**: `(fn (T1 T2 ...) R)` and `(fn (T1 T2 ...) R (eff E1 E2 ...))`
- **Dynamic Trait Objects**: `(Box (dyn Sig))` — 16B fat pointer `{ data_ptr, vtable_ptr }`

### 1.2 Comptime-Only Types (live strictly in `peval`, zero runtime representation)
- `Type` — first-class type descriptors (`Type : Type`, recording structural `origin` metadata for injective type inference)
- `Sig` — first-class abstract signature values (`$sig`), unifying traits and algebraic effects
- `Module` — first-class static environment values (`$module`), completely erased at compile time
- `Sym`, `AST`, `Env`, `(Expr T)` — unevaluated syntax, compile-time lexical environments, and typed unevaluated expressions (`(Expr T)` guarantees an unevaluated AST evaluates to `T` in the caller's `Env`)
- **Composable Comptime Syntax Types** — `(Tuple P1 P2 ...)`, `(Pair P1 P2)`, `(List P)`, `(Union P1 P2 ...)`, and trailing `(Variadic P)`: nestable comptime-only structural syntax types for `(vau ...)` parameters (e.g. `cond-i64 : (vau ((Variadic (Tuple (Expr bool) (Expr i64)))) i64)`, `make-enum : (vau ((Variadic (Union Sym (Pair Sym (List (Expr Type)))))) AST)`). User-defined runtime type generators (`$def! (Pair A B) ...`) take precedence when shadowed.
- `vau` — first-class operative type `(vau (P1 P2 ...) R)` (matching `$vau`), where every parameter `Pi` **must** be an unevaluated syntax type (`Sym`, `AST`, `Env`, `(Expr T)`, `Tuple`, `Pair`, `List`, `Union`, or trailing `Variadic`). Value-returning `$vau` bodies are statically type-checked **at definition time** via `eval : (Expr T) Env -> T` and syntax list/tuple primitives (`null?`, `pair?`, `car`, `cdr`, `cadr`, `caddr`). Applicative type constructors (`Box`, `Ref`, `Mut`, `fn`, `vau`, `Expr`) are compile-time `fn`s that evaluate their `Type` arguments.
- `ComptimeInt`, `ComptimeFloat`, `ComptimeStr` — compile-time literals narrowed safely into concrete runtime types via bidirectional `check`

### 1.3 Phase Isolation Rule
No Comptime-Only value (`Type`, `Sig`, `Module`, `vau`, `Expr`, `Sym`, etc.) may escape into runtime memory, runtime structs, or runtime function return values. Violations fail at compile time with `PhaseError`.

---

## 2. Pure Prefix Syntax & Orthogonal `$def!` Binding (`.op` & `.opi`)

Zero infix operators (`:` / `->`), zero `<T>` angle brackets, 100% pure prefix S-expressions + `.opi` indentation syntax.

### 2.1 Orthogonal `$def!` + Standalone Signatures (`$:`)
- **Every named entity** (`$struct`, `$enum`, `$sig`, `$module`, `$vau`, runtime functions, globals, and type/sig aliases) is bound via `$def!`.
- `$:` is a built-in compile-time operative of type `(vau (Sym (Expr Type)) void)`:
  - Registers the expected type of `sym` in the current compile-time type environment.
  - Emits no runtime value or C code.
  - Duplicate conflicting `$:` in the same scope or dangling `$:` without `$def!` is a compile-time error.

### 2.2 Environment-Evaluated Constructors & Comptime `$vau`
`$struct`, `$sig`, and `$module` all open a fresh compile-time environment where `$:` / `$def!` declarations are evaluated, and **comptime `$vau` operatives** can expand and splice declarations (`$begin`) seamlessly in any of them:

```lisp
;; .opi indentation syntax
$def! def-xy
  $vau (T) _
    $begin
      $: x T
      $: y T

$def! Point
  $struct
    def-xy f64

$: add (fn (i64 i64) i64)
$def! (add x y)
  + x y

$: distance (fn ((Ref Point) (Ref Point)) f64)
$def! (distance a b)
  $let ((dx (- (. a x) (. b x)))
        (dy (- (. a y) (. b y))))
    sqrt (+ (* dx dx) (* dy dy))
```

---

## 3. Bidirectional Local Type Checking (`infer` / `check`)

No global Hindley-Milner constraint graphs; function signatures act as error firewalls so every type error is pinpointed to the exact site.

- **`infer(env, expr) -> Type`** (bottom-up):
  - Variables: look up in `env`.
  - Calls `(f a b)`: `infer(f)` → `(fn (T1 T2) R)`, then `check(a, T1)`, `check(b, T2)`, return `R`.
  - Field access `(. p x)`: `infer(p)` (auto-deref through `Ref`/`Mut`/`Box`) → look up field `x` in struct layout.
  - `$let` without `$:`: `infer(rhs)` and bind local variable.
  - Unannotated literals: `ComptimeInt` / `ComptimeFloat` (default to `i64` / `f64` when forced to runtime without narrowing).
- **`check(env, expr, expected) -> ()`** (top-down):
  - Integer/float narrowing: `check(42, u8)` validates range `0..255`; `check(300, u8)` fails at compile time.
  - Function definitions & lambdas: unpack `(fn (T1 T2) R)` into a child `body_env` binding parameters `x -> T1`, `y -> T2`, then `check(body_env, body, R)`. (Outer `env` already holds `f -> (fn (T1 T2) R)`, giving recursion & mutual recursion for free.)
  - `$if`: `check(cond, bool)`, `check(then, expected)`, `check(else, expected)`.
  - Unit/enum constructors like `(None)` receive their concrete type from `expected`.
  - Subsumption fallback: `actual = infer(expr)` and assert `actual == expected`.

---

## 4. Memory Management: Affine Ownership, `Independent` & Disambiguated Borrows

Zero GC, 100% static memory safety, **zero `'a` lifetime annotations or Polonius solver**.

1. **Affine Ownership (Move + Auto-Drop)**:
   - Every non-`Copy` value (`Box`, owning `$struct`/`$enum`) has a single owner. Passing by value moves it (marking the source `moved`; subsequent use is a compile-time `use-after-move` error).
   - Scope exit automatically emits `drop` for all still-`owned` non-`Copy` bindings.
   - Branch join (`$if`): clone ownership state per branch; if one branch moves `x` and the other doesn't, insert `(drop x)` at the end of the non-moving branch and mark `x` `moved` after the `$if`.
   - Loops (`$loop`): forbid moving variables owned outside the loop.
2. **Disambiguated Second-Class Borrows & `Independent`**:
   - Borrow **types** are capitalized `(Ref T)` / `(Mut T)`; borrow **operators** are lowercase `(ref x)` / `(mut x)`.
   - The built-in marker trait `Independent` is implemented by all owned/value types and **not** implemented by `(Ref T)` or `(Mut T)`.
   - Struct fields, enum payloads, `Box`/`array` elements, `$def!` value bindings, and function return types require `Independent` — structurally forbidding dangling borrows without lifetime parameters.
   - At each call site, enforce **Aliasing XOR Mutability**: multiple `(ref x)` allowed, or at most one exclusive `(mut x)` with no overlapping `ref`/`mut` of the same root variable.
3. **Scoped Element Access**:
   - Accessing container elements by reference uses CPS callbacks flattened by `$with-ref` / `$with-mut`, lowered to zero-overhead direct pointer access.

---

## 5. Generics (`$forall` & First-Class `Module`), Unified `$sig`, and `dyn`

### 5.1 Single-Identity `$forall` Quantified Scope, `{f T...}` & Blanket `$impl!`
- `($forall ((T Display) ...) decls...)` opens a **quantified declaration scope** with implicit type parameters. Outside the block, every exported binding carries a Comptime-Only **`(forall ...)`** type (e.g. `Stack : (forall (T) Type)`, `push! : (forall (T) (fn ((Mut {Stack T}) T) void))`):
  - **Three-way application symmetry**:
    - **`fn`** `(fn (A B) R)` → explicit application **`(f a b)`**
    - **`vau`** `(vau (S1 S2) R)` → comptime operative **`(op s1 s2)`**
    - **`forall`** `(forall ((T Sig) ...) R)` → implicit parameter inferred at `(f a b)`, or explicitly instantiated via **`{f T1 T2}`** (reader sugar for `($inst f T1 T2)`, supporting `_` wildcards like `({pair-fst _ f64} (ref pr))` and 0-arg calls like `({stack-cap i64})`)
  ```lisp
  $forall (T)
    $: Stack Type
    $def! Stack
      $struct
        $: data (array T 8)
        $: len  usize

    $: stack-push! (fn ((Mut Stack) T) void)
    $def! (stack-push! s x) ...

  ;; Outside $forall: Stack has global type (forall (T) Type) -> {Stack i64}
  ;; Blanket / conditional $impl!
  $forall ((T Display))
    $impl! Pretty T
      $def! (pretty self)
        Display/show self
  ```
- **Injective 1-Step Structural Inference**: Both explicit type functions (`$def! (Pair A B) ($struct ...)`) and `$forall`-scoped types (`{Stack T}`) record their `(ctor args...)` origin (`type-origins`). At a call site, Opus-Sys structurally matches `(Ref (Pair i64 Point))` or `(Mut {Stack i64})`, infers type arguments (respecting any explicit `{f T _}` bindings), verifies `$sig` bounds (recursively resolving Blanket `$impl!`s), and monomorphizes on demand.

### 5.2 First-Class `Module` Static Environments (ML Functors)
- A parameterized module is a compile-time function returning a `$module` value:
  ```lisp
  $def! (MakeStack T)
    $module
      $pub
        $def! Stack ($struct ($: data (array T 8)) ($: len usize))
        $: new   (fn () Stack)
        $: push! (fn ((Mut Stack) T) void)
        $: len   (fn ((Ref Stack)) usize)

  $def! is (MakeStack i64)
  ```
- **Chained Path Sugar**: `a/b/c` desugars directly to `((a b) c)` (e.g. `(is/push! (mut s) 42)`).
- **Selective Import**: `($import is (Stack new push!))` binds selected public exports into the current scope.

### 5.3 Unified `$sig` + `$impl!` & Dynamic Dispatch
- **`$sig`** defines a first-class abstract signature value bound with `$def!`:
  ```lisp
  $def! Display
    $sig
      $: show (fn ((Ref Self)) void)
  ```
- **`$impl!`** registers an implementation of a `$sig` for a concrete type (or a Blanket impl inside `$forall`):
  ```lisp
  $impl! Display Point
    $def! (show self) ...
  ```
- **Static Dispatch**: Calling `(Display/show (ref p))` with known `p : Point` resolves directly in `peval` → **zero-overhead direct C call**.
- **Dynamic Dispatch (`(Box (dyn Display))`)**: Coercing `(Box Point)` to `(Box (dyn Display))` verifies `Point` implements `Display` and `Display` is **object-safe** (`Self` only in receiver position), generates & caches a static `const` vtable (methods + `drop`), and packs a 16B `{ data, vtable }` fat pointer.

### 5.4 Zero-GC Closures (`$lambda` / `$move-lambda`) & `Fn` / `FnMut` / `FnOnce`
- Every runtime closure lowers to a unique anonymous `$struct` holding its captured environment plus auto-generated `$impl!`s for the built-in parameterized `$sig`s `(Fn (A...) R)`, `(FnMut (A...) R)`, and `(FnOnce (A...) R)` (with direct `(f args...)` call sugar):
  - **`$lambda`** (borrowing / minimal capture): captures free variables as `(Ref T)` or `(Mut T)`. Because `Independent` is structural over structs, a borrowing closure automatically **loses `Independent`** — it can be called locally or passed to `$forall ((F (Fn ...)))` / `(FnMut ...)` with zero heap allocation, and is statically rejected by `Box` / `return` / `$struct` / globals (zero `'a` lifetimes!).
  - **`$move-lambda`** (owned capture): moves/copies free variables by value into the closure struct. It **satisfies `Independent`** and can escape into `(Box (dyn (Fn (A...) R)))` (16B fat pointer + vtable + recursive RAII `drop` freeing captured `Box`es).

---

## 6. Zero-Cost Two-Tier Algebraic Effects

`$sig` also serves as the **algebraic effect** interface (a `$sig` that does not mention `Self` can be used as an effect and lazily materializes its effect descriptor). Restricted to **two zero-cost tiers** (no multi-shot `call/cc`, preserving affine ownership & `drop` soundness):

1. **Tier 1 — Aborting Effects (`never` return, e.g. `Err`) → `Result` + Scope-Aware RAII `drop`**:
   - `$def! Err ($sig ($: fail (fn (i32) never)))`
   - Functions with `Err` lower their C return type to `Result<R, E>`.
   - Calling `(Err/fail code)` directly (no `$perform!` needed!) drops all live local owned bindings in scope and returns `Err(code)`.
   - `$handle` lowers to branch/tag dispatch with zero heap allocation.
2. **Tier 2 — Tail-Resumable Effects (e.g. `Log`, `Alloc`, DI) → Zero-Function-Pointer Static Handler Monomorphization** (with dynamic Evidence Passing fallback):
   - `$def! Log ($sig ($: info (fn (i64) void)))`
   - Statically known `$handle` / `$default-handle` chains are monomorphized on demand into specialized direct C11 calls (`os_fn_foo__e_h1_h2`, `os_h_Log_info_8__s_h2`), eliminating `os_ev_*` structs, `void *_ctx`, and indirect function-pointer calls completely (with automatic Evidence Passing fallback if dynamic evidence is ever needed).
3. **Ergonomic Effect Syntax & Global Defaults**:
   - **`$eff (E1 E2 ...)` Scope Sugar** (pure `$vau` in [`sys/prelude.op`](../sys/prelude.op)): wraps every `$:` inside the scope into `(eff (E1 E2 ...) (fn ...))` (works at top-level and inside `$module`/`$pub`).
   - **Direct Invocation**: `(Log/info "...")`, `(Alloc/alloc sz)`, `(Err/fail 404)` — unified with `Mod/fn` and `Trait/method` calls.
   - **Multi-Effect `$handle`**: a single `$handle` accepts clauses from multiple Tier 1 / Tier 2 effects and automatically groups them (tail-resumable outer, aborting inner).
   - **Global Ambient Default Handlers (`$default-handle`)**: any Tier 2 effect can register a global `static const` default evidence (e.g. `Alloc` defaults to `Sys/malloc`/`realloc`/`free` in [`sys/std/alloc.opi`](../sys/std/alloc.opi)), making it usable anywhere without `$handle` while remaining zero-cost overridable via `$handle`. Non-default effects fail immediately at the call site with `EffectError` when unhandled.

---

## 7. Prototype Status (`sys/`)

Compiler driver: [`sys/opus-sys.op`](../sys/opus-sys.op) (`opus-sys 0.1.0`), span-tracking parser & diagnostic engine ([`sys/diag.op`](../sys/diag.op), [`sys/parser.op`](../sys/parser.op)), layered front-end ([`sys/types.op`](../sys/types.op), [`sys/state.op`](../sys/state.op), [`sys/own.op`](../sys/own.op), [`sys/ct.op`](../sys/ct.op), [`sys/teval.op`](../sys/teval.op), [`sys/clos.op`](../sys/clos.op), [`sys/peval.op`](../sys/peval.op), [`sys/generics.op`](../sys/generics.op), [`sys/effects.op`](../sys/effects.op), [`sys/expr.op`](../sys/expr.op), [`sys/check.op`](../sys/check.op)), and C11 codegen [`sys/codegen.op`](../sys/codegen.op). All demos compile with `cc -O2 -std=c11 -Wall -Wextra -Wno-unused-parameter` with **0 warnings** and **zero GC** (`libc.so.6` only):

| Milestone | Scope | Verification Demo |
|---|---|---|
| **M1 — Core Compiler** | Two-universe `peval`, `$:` + `$def!`, scalars, flat `$struct`/`$enum`, bidirectional `infer`/`check`, zero-GC C11 codegen | [`sys/examples/m1_demo.opi`](../sys/examples/m1_demo.opi) |
| **M2 — Ownership & Borrows** | Affine move tracking, auto-`drop`, `(Ref T)`/`(Mut T)` vs `(ref x)`/`(mut x)`, `Independent` checks, `$if`/`$loop` join, `$with-ref` | [`sys/examples/m2_demo.opi`](../sys/examples/m2_demo.opi) |
| **M3 — Modules, `$sig` & `dyn`** | First-class `Module` static env + `a/b/c` sugar + `$import`, `$sig`/`$impl!` static dispatch, 16B `(Box (dyn Sig))` fat pointers | [`sys/examples/m3_demo.opi`](../sys/examples/m3_demo.opi) |
| **M4 — Zero-Cost Effects** | Local `eff-ctx`, unified `$sig` effects, Tier 1 aborting `Result` + RAII `drop`, Tier 2 tail-resumable Evidence Passing + nested forwarding | [`sys/examples/m4_demo.opi`](../sys/examples/m4_demo.opi) |
| **M5 — Comptime `$vau`** | First-class comptime `$vau` operatives, `$begin` splicing inside `$struct`/`$sig`/`$module`/expressions, `PhaseError` isolation | [`sys/examples/m5_vau_demo.opi`](../sys/examples/m5_vau_demo.opi) |
| **M6 — `$forall` Generics** | Single-identity `$forall` scope, `{f T...}` (`$inst`), `$forall`-scoped types, injective inference, recursive Blanket/conditional `$impl!` | [`sys/examples/m6_generic_demo.opi`](../sys/examples/m6_generic_demo.opi) |
| **M7 — Zero-GC Closures** | `$lambda` (borrowing / non-`Independent`), `$move-lambda` (`Independent`), `Fn`/`FnMut`/`FnOnce` parameterized `$sig`, static `$forall` & `(Box (dyn (Fn ...)))` | [`sys/examples/m7_closure_demo.opi`](../sys/examples/m7_closure_demo.opi) |
| **M8 — Online Mixed-Stage `peval` & `$vau` Prelude** | `Static`/`Dynamic` online partial evaluation (`sys/peval.op`), CTFE in types (`(array i64 (fib 6))`), mixed-stage specialization `(power x 4)`, static `$if` dead-branch pruning, zero-quote mixed-stage `$vau`, auto-loaded [`sys/prelude.op`](../sys/prelude.op) (`$and`/`$or`/`$cond`/`$when`/`$unless`/`$let*`/`$while`/`$for-range`/`$->`/`$module`/`$pub`/`$import`) | [`sys/examples/m8_peval_demo.opi`](../sys/examples/m8_peval_demo.opi) |
| **M9 — Bitwise, `cast`, `$extern "C"` & File-as-Expression `$load`** | Hardware bitwise ops (`bit-and`/`bit-or`/`bit-xor`/`shl`/`shr`/`bit-not`), explicit `(cast e T)`, pure-`$vau` `$extern "C"` ABI scope producing a first-class `Module` + `-l`/`--link` flag, file-as-expression `$load` & cached multi-file `$import` | [`sys/examples/m9_ffi_demo.opi`](../sys/examples/m9_ffi_demo.opi), [`sys/examples/m9_math_mod.opi`](../sys/examples/m9_math_mod.opi) |
| **M10 — Slices, `$unsafe`, `Alloc` Effect, `Vec` & `String`** | Non-`Independent` 16B `(Slice T)`/`(MutSlice T)` (bounds-checked `slice-get`/`slice-set!`/`subslice`/`str-as-bytes`), `(Ptr T)`/`(MutPtr T)` & `$unsafe` scope (`ptr-read`/`ptr-write!`/`ptr-add`/`memcpy!`/`slice-from-raw`), ambient `$default-handle` `Alloc` effect ([`sys/std/alloc.opi`](../sys/std/alloc.opi)), `$eff` scope & multi-effect `$handle`, owned [`sys/std/string.opi`](../sys/std/string.opi) & generic `MakeVec` | [`sys/examples/m10_systems_demo.opi`](../sys/examples/m10_systems_demo.opi) |
| **M11 — Custom RAII `Drop` & Mutability Safety** | Built-in `Drop` `$sig` (`$impl! Drop T` → Move-only + deterministic LIFO `os_drop_*` on scope exit & `Err` abort, automatic RAII `String`), default-immutable `$let` / `(mut x init)` / `$let-mut` (`MutabilityError`), and `$unsafe`-gated `$def-mut!` globals (`SafetyError`) | [`sys/examples/m11_drop_demo.opi`](../sys/examples/m11_drop_demo.opi) |
| **M12 — Recursive & Mutually Recursive Types** | Scope pre-bound `('rec Name cname)` placeholders for self-recursive (`Self`/name) & mutually recursive `$struct`/`$enum`, infinite-size by-value cycle rejection, `box-ref`/`box-mut` + zero-copy `$match` borrowing non-`Copy` payloads, C11 forward typedefs & deep recursive RAII `os_drop_*` | [`sys/examples/m12_recursive_ast_demo.opi`](../sys/examples/m12_recursive_ast_demo.opi) |
| **M13 — Module-Scoped `$forall`, Blanket `Drop`, Generic `Vec` & `Option`** | `$forall` inside `$module`/`$pub` exporting first-class `gen-type-ref`/`gen-fn-ref` across `$load`/`$import` (`Mod/fn`, `{Mod/Type T}`) while enforcing `$pub` visibility, automatic Blanket `$impl! Drop` + `$unsafe` `drop-in-place!`, expected-enum variant disambiguation for coexisting `{Option i64}`/`{Option f64}`, stdlib [`sys/std/vec.opi`](../sys/std/vec.opi) & [`sys/std/option.opi`](../sys/std/option.opi) | [`sys/examples/m13_std_generics_demo.opi`](../sys/examples/m13_std_generics_demo.opi) |
| **M14 — Stage-1 Comptime Dependent Types & Honest Typed `$vau`** | `(Expr T)` & `(vau (P...) R)` enforcing unevaluated syntax params (`Sym`/`AST`/`Env`/`(Expr T)`) and pre-expansion static checking (catches dead-branch type errors!), value-parameterized `$forall (T (N usize) (B bool))` const generics with injective inference (`arr-concat` -> `(array T (+ M N))`, dimension-checked `Matrix(M,K) * Matrix(K,N)`), and type-level `($if B T1 T2)` dependent return types with `peval` dead-branch pruning | [`sys/examples/m14_dependent_stage1_demo.opi`](../sys/examples/m14_dependent_stage1_demo.opi) |
| **M15 — Modular Refactor, Vau-Calculus Hygiene & Numeric Ergonomics** | Split `sys/check.op` into [`sys/generics.op`](../sys/generics.op), [`sys/effects.op`](../sys/effects.op), [`sys/expr.op`](../sys/expr.op), and [`sys/check.op`](../sys/check.op); definition-site static type checking of value-returning `$vau` via `eval : (Expr T) Env -> T`; zero-`gensym` private `$vau` `$let` hoisting + cross-module first-class `fn-ref` lexical hygiene; numeric literal suffixes (`0usize`, `255_u8`, `3.5f32`) & automatic `$let`/`$loop` use-site numeric inference | [`sys/examples/m15_hygiene_and_ergonomics_demo.opi`](../sys/examples/m15_hygiene_and_ergonomics_demo.opi) |
| **M16 — Composable Comptime Syntax Types & Variadic `$vau` Checking** | Nestable comptime syntax type constructors `(Tuple ...)`, `(Pair ...)`, `(List ...)`, `(Union ...)`, and trailing `(Variadic ...)` for `(vau ...)`; recursive pre-expansion structural validation across expressions, `$struct`, and `$def!`; definition-site static type checking of zero-quote variadic `$vau` operatives (`all-true`, `cond-i64`) with `$loop` + `null?`/`pair?`/`car`/`cdr`/`cadr`/`caddr`/`eval`; `$loop` in `ct-eval` & `peval` deferred-form purity guard | [`sys/examples/m16_syntax_types_demo.opi`](../sys/examples/m16_syntax_types_demo.opi) |
| **M17 — First-Class Built-in Operatives (`prim-vau`) & Environment-Driven `$struct`/`$sig`** | Bound all 22 core operatives (`$struct`, `$enum`, `$sig`, `$:`, `$let`, `$begin`, `$if`, `$loop`, `$match`, `$def!`, `$vau`, `$lambda`, `$forall`, `$impl!`, `$handle`, `$unsafe`, etc.) as first-class `prim-vau` values in `ct-env` resolved via `prim-op-name`; enables aliasing (`$def! Record $struct`, `$def! bind $let`, module-exported `Ops/Rec`), zero-quote hygienic AST embedding (`(list $let ...)` immune to local `$let` shadowing), direct `ct-eval` invocation (`(eval (cons $enum variants) env) -> Type`), and ordered environment-driven `$:` inside `$struct`/`$sig` | [`sys/examples/m17_first_class_ops_demo.opi`](../sys/examples/m17_first_class_ops_demo.opi) |
| **M18 — Zero-Function-Pointer Static Tier-2 Effect Monomorphization** | On-demand static handler specialization (`ensure-spec-fn!`, `ensure-spec-handler!`) in [`sys/codegen.op`](../sys/codegen.op) compiling `$handle`, nested forwarding handlers, recursive effectful functions, and `$default-handle` (`Alloc`) into direct static C11 calls with **zero** `os_ev_*` structs, **zero** `void *_ctx`, and **zero** indirect function pointers (while retaining automatic dynamic Evidence Passing fallback) | [`sys/examples/m18_effect_mono_demo.opi`](../sys/examples/m18_effect_mono_demo.opi) |
| **M19 — Precise Source Spans & Rust/Clang-Style Diagnostics** | Self-contained O(n) line-preserving `.op`/`.opi`/`{...}` span parser ([`sys/parser.op`](../sys/parser.op)) + non-invasive AST-to-span side-table & formatter ([`sys/diag.op`](../sys/diag.op)); zero-overhead diagnostic `error!` with exact `file:line:col`, source line, atom-refined caret underline `^^^^^`, enclosing function/operative note, `peval`-preserving `$vau` expansion trace, multi-file `$load` spans, and zero internal compiler backtraces | — |
| **M20 — Systems Standard Library (`sys/std/`)** | Added core primitives (`deref`, `ptr-as-ref`/`ptr-as-mut`, `slice-as-ptr`, `sys-argc`/`sys-argv-at`), Python-style multi-line `(...)`/`{...}` in `.opi`, mixed-stage `$vau` expansion inside deferred blocks (`$unsafe`/`$handle`), and C11 rvalue struct borrow compound literals; built [`sys/std/cmp.opi`](../sys/std/cmp.opi) (`Eq`/`Ord`/`Hash` + FNV-1a/SplitMix64 + `min`/`max`/`clamp`), enriched [`sys/std/string.opi`](../sys/std/string.opi) & [`sys/std/vec.opi`](../sys/std/vec.opi), generic RAII [`sys/std/hashmap.opi`](../sys/std/hashmap.opi) (`HashMap(K, V)` with 70% rehash, tombstones, `take!`, blanket `Drop`, ASan/LSan 0-leak verified), zero-copy O(n log n) [`sys/std/sort.opi`](../sys/std/sort.opi) (`sort!`/`binary-search`), [`sys/std/io.opi`](../sys/std/io.opi) (`IoErr` + POSIX console I/O), [`sys/std/fs.opi`](../sys/std/fs.opi) (RAII `File`, `read-to-string`, `write-str!`/`append-str!`/`remove!`), and [`sys/std/env.opi`](../sys/std/env.opi) (`args-count`/`arg-at`/`cwd`/`exit!`/`exec!`) | [`sys/examples/m20_stdlib_demo.opi`](../sys/examples/m20_stdlib_demo.opi) |
| **M21 — Real-World App: `ojq` (`jq` Clone) & RFC-8259 JSON Library** | Built reusable [`sys/std/json.opi`](../sys/std/json.opi) (recursive `$enum Json` containing `{Vec/Vec Json}` & `{Map/HashMap Str/String Json}`, UTF-8 `\uXXXX` escapes, scientific numbers, `ParseErr` abort effect, canonical sorted-key pretty-printer) and [`sys/apps/ojq.opi`](../sys/apps/ojq.opi) (77 KB `libc.so.6`-only CLI supporting `.key`, `.["k"]`, `.[0]`/`.[-1]`, `.[]`, `|`, `length`, `keys`, `type`, `not`, `-c`/`-r`/`-s`, file & stdin, 0 function pointers, ASan/LSan 0-leak verified even on mid-parse syntax errors); fixed nested distinct Tier-1 abort target stack (`find-abort-target`), loop-local RAII drops on `recur`, empty `($begin)` in `$loop` tail, and East-const on `(Slice str)`/`(Ptr str)` | [`sys/apps/ojq.opi`](../sys/apps/ojq.opi) |
| **M22 — Self-Hosting Phase 1: AST, SourceMap Diagnostics & `.op`/`.opi` Span Parser** | Built zero-GC self-hosted front-end foundation in Opus-Sys: [`sys/selfhost/ast.opi`](../sys/selfhost/ast.opi) (recursive `$enum SExpr` with per-node `Copy` `Span`), [`sys/selfhost/diag.opi`](../sys/selfhost/diag.opi) (O(n) line-indexed `SourceMap` + Rust/Clang-style caret renderer), [`sys/selfhost/parser.opi`](../sys/selfhost/parser.opi) (raw-byte O(n) `.op`/`.opi`/`{...}`/`'x`/`#x` span parser with Python-style multi-line continuation & `SyntaxErr` effect), and [`sys/selfhost/opus_sys_sh.opi`](../sys/selfhost/opus_sys_sh.opi) (73 KB `libc.so.6`-only binary, 0 function pointers, parses all 52 files / 628.8 KB in `sys/` including itself in **32.5 ms / 18.9 MB/s** with **0 bytes leaked** under ASan/LSan) | [`sys/selfhost/opus_sys_sh.opi`](../sys/selfhost/opus_sys_sh.opi) |
| **M23 — Self-Hosting Phase 2: End-to-End Zero-GC Type/RAII Checker & C11 Codegen** | Completed the end-to-end zero-GC self-hosted Opus-Sys compiler in [`sys/selfhost/`](../sys/selfhost/): [`types.opi`](../sys/selfhost/types.opi) (recursive `$enum Ty`, `TypeRegistry`, East-const C11 mapping & drop registration), [`ir.opi`](../sys/selfhost/ir.opi) (strongly-typed flat `ExprIR`/`ProgramIR`), [`check.opi`](../sys/selfhost/check.opi) (3-pass checker for recursive `$struct`/`$enum`, `$extern "C"`, bidirectional numeric coercion, affine move/use-after-move `OwnershipError`, `MutabilityError`, `$unsafe` `SafetyError`, exhaustive `$match`, LIFO RAII drops including loop-local `recur` drops, and `CheckErr` diagnostics), [`codegen.opi`](../sys/selfhost/codegen.opi) (warning-free ISO C11 backend for GCC 13 & Clang 18 with deterministic `os_drop_*`), and upgraded [`opus_sys_sh.opi`](../sys/selfhost/opus_sys_sh.opi) (`parse`/`check`/`build --emit-c --keep-c --cc --asan -l -o`); 865 KB `libc.so.6`-only binary (0 function pointers), **20.8× faster** than host `opus-sys` (**2.69 ms vs 56.07 ms** end-to-end C11 emit), with **0 bytes leaked** under ASan/LSan in both compiler (positive & error paths) and compiled 16 KB outputs (verified across 3,500 heap `Box` recursive AST drops) | [`sys/selfhost/opus_sys_sh.opi`](../sys/selfhost/opus_sys_sh.opi) |
| **M24 — Self-Hosting Phase 3: Full Bootstrap (`Stage 0 → 1 → 2` Fixed-Point) & Zero-Dependency C11 Seed** | Upgraded [`sys/selfhost/`](../sys/selfhost/) to compile **all 17 files / 9,249 lines** of itself + `sys/std/` (`$module`/`$pub`/`$load`/`$import` + `$extern "C"` sub-modules, `$forall`/`$inst` on-demand monomorphization & structural type inference, `$sig`/`$impl!` traits & custom/blanket `Drop`, fixed arrays, Tier-1 aborting `Result` effects with scope-aware RAII drops, Tier-2 zero-fnptr monomorphized effects + `$default-handle`, DFS post-order topological type emission, and reachable-only function/handler pruning); achieved **byte-for-byte identical SHA-256 fixed point** (`99bb3d16...`) across `Stage 1 == Stage 2 == Stage 3 (GCC 13 & Clang 18)` producing a 91,278-line portable ISO C11 seed with **0 GCC 13 warnings**, **0 Clang 18 warnings**, **0 function pointers**, **`libc.so.6`-only** 1.3 MB native binary, self-compiling all 17 files into C11 in **189.6 ms** (Clang-built, **>500× faster** than host GC `opus-sys`), and **0 bytes leaked** under ASan/LSan across 713,112 allocs + 130,635 reallocs (positive, `--stats` Tier-2 `$handle Alloc`, and negative error paths) | [`sys/selfhost/opus_sys_sh.opi`](../sys/selfhost/opus_sys_sh.opi) |
| **M25 — Rust-CGU-Style Split-C Incremental Parallel Compilation (`.opus-cache`) & Portable Seed** | Added [`emit-c-units`](../sys/selfhost/codegen.opi) (module-partitioned & FNV-1a hash-bucket sharded CGUs + canonical-order `_opus_common.h` + per-function `next-tmp`/`tmp-id` reset for cross-edit stability) and incremental parallel `cc -c` driver in [`opus_sys_sh.opi`](../sys/selfhost/opus_sys_sh.opi) (`v0.4.0`: 128-bit content-hashed `.opus-cache/*.o`, `-j <N>` parallel POSIX batch builder, `--cache-dir`, `--no-cache`, plus `--single-c`/`--emit-c` single-file amalgamation toggle) and committed portable [`seed/opus-sys-seed.c`](../seed/opus-sys-seed.c); full 17-file self-build (47 CGU units, 0 GCC 13 & 0 Clang 18 warnings): Clang 18 **45.09 s → 9.10 s** cold `-j 4` (**4.95×**), **0.66 s** on 1-fn `diag.opi` edit (`46/47` cached, **68.4×**), **2.05 s** on 1-fn `check.opi` edit (`44/47` cached, **22.0×**), **0.38 s** warm (**118.7×**); GCC 13 **37.13 s → 13.61 s** (**2.73×**); Split-C & Single-C compilers emit byte-identical `--emit-c` fixed point (`76dbcbd3...`) with **0 bytes leaked** under ASan/LSan (767,880 allocs + 151,819 reallocs) | [`seed/opus-sys-seed.c`](../seed/opus-sys-seed.c) |
| **M26 — Zero-GC Cross-Platform Multithreading, C11 Atomics, Futex & `std/sync`** | Added C11 `<stdatomic.h>` `(Atomic T)` (7 safe interior-mutability ops: `atomic-new`, `atomic-load`, `atomic-store!`, `atomic-fetch-add!`, `atomic-fetch-sub!`, `atomic-swap!`, `atomic-cas!`), OS futex (`futex-wait!`/`futex-wake-one!`/`futex-wake-all!`), cross-platform Thread/Futex PAL (Linux `SYS_futex` + `pthread`, Win32 `WaitOnAddress` + `CreateThread`, POSIX `pthread` fallback), and statically checked `(thread-spawn fn arg)` → `(JoinHandle R)` / `(thread-join! h)` enforcing `Independent` (`ThreadSafetyError`) on cross-thread args/returns, affine single-join (`OwnershipError`), RAII auto-joining destructors, and Tier-2 handler inheritance across threads; built pure Opus-Sys [`sys/std/thread.opi`](../sys/std/thread.opi) & [`sys/std/sync.opi`](../sys/std/sync.opi) (`{Arc T}`, 4-byte 3-state futex `{Mutex T}` + RAII `{MutexGuard T}`, unbounded MPMC `{Channel T}` with O(1) ring buffer & Blanket `Drop`); upgraded [`opus_sys_sh.opi`](../sys/selfhost/opus_sys_sh.opi) (`v0.5.0`) to replace `_build.sh` with a native Opus-Sys OS-thread work-stealing pool (`thread-spawn` + `{Sync/Channel}` + `{Sync/Arc (Atomic i32)}`), auto-`-pthread`, and atomic `--stats`, cutting cold 53-unit Clang self-build from **9.10 s → 7.42 s** (**6.08×** faster than Single-C); verified **4.00×** linear 4-core speedup (`200 ms → 50 ms`), **0 warnings** on GCC 13 & Clang 18, **0 bytes leaked** under ASan/LSan, and byte-identical `--emit-c` fixed point (`85b88be9...`) in [`seed/opus-sys-seed.c`](../seed/opus-sys-seed.c) | [`sys/examples/m26_concurrency_demo.opi`](../sys/examples/m26_concurrency_demo.opi) |
| **M27 — Pure `var:Type` `$forall` + `$where` Trait Bounds & `Send`/`Sync` Auto-Traits** | Separated `$forall` parameter declarations (`T` or `(T Type)`) from scoped `$where ((Trait Target) ...)` trait constraints in [`check.opi`](../sys/selfhost/check.opi) (eliminating `Type` vs `$sig` slot ambiguity and statically enforcing `Send`/`Sync`/`Eq`/`Ord`/`Hash` bounds at generic instantiation); added O(V+E) co-inductive `Send`/`Sync` auto-trait derivation in [`types.opi`](../sys/selfhost/types.opi) (primitives & `Atomic` are `Send+Sync`, borrows & raw pointers `Ptr`/`MutPtr` are `!Send+!Sync`, structs/enums auto-derive structurally), `$unsafe`-gated positive `$impl! Send`/`Sync` + safe negative `$impl! !Send`/`!Sync`, and fixed-point conditional marker impl evaluation across generic containers; updated [`sys/std/`](../sys/std/) (`cmp`, `sort`, `hashmap`, `vec`, `string`, `sync`) so `Arc<T>` requires `T: Send+Sync`, `Mutex<T>` & `Channel<T>` require `T: Send` to provide `Send+Sync`, and `MutexGuard<T>` is `!Send`; upgraded `thread-spawn` to enforce `Independent + Send` on args/returns; verified all 7 negative safety tests (raw ptr, `MutexGuard`, `Arc<!Sync Cell>`, `$where (Send)`, `$where (Ord)`, safe `$impl! Send`, legacy `$forall`) + positive `Arc<Mutex<Cell<i64>>>` & `Arc<Mutex<HashMap<String, i64>>>` with **0 GCC 13 & 0 Clang 18 warnings**, **0 bytes leaked** under ASan/LSan, and byte-identical `v0.6.0` fixed point (`41394ed3...`) in [`seed/opus-sys-seed.c`](../seed/opus-sys-seed.c) | [`sys/examples/m27_send_sync_demo.opi`](../sys/examples/m27_send_sync_demo.opi) |
