# GLP Guards Quick Reference

**Last Updated**: 2026-10-12

---

## WxW (Writer-to-Writer Matching Fails)

GLP term matching fails on writer-to-writer to ensure no readers are abandoned (GLP-Spec glp.tex, Definition "Term Matching", its table, defined for two terms that jointly satisfy SO):
- If writers X and Y were to match, their readers X? and Y? would have no writer to provide values
- Runtime must FAIL on writer-to-writer term matching --- not a suspension, a definitive failure
- Except at a repeated head writer, licensed by a groundness-implying guard (Remark "Guards and SRSW"): a head with a repeated variable does not satisfy SO, so the table does not apply there; the clause reduces by the writer mgu (Definitions "Writer MGU" and "GLP Goal/Clause Reduction"), a goal writer met there assigned what the mgu assigns it, a goal reader suspending, a clash failing (GLP, 2026-10-12)

---

## Overview

Guards are pure tests with **three-valued semantics** (success/suspend/fail) that appear before the `|` separator in GLP clauses. Guards are **patient**—they suspend on unbound variables rather than fail.

**Syntax**: `Head :- Guard1, Guard2, ... | Body.`

**Semantics**:
- **Success**: Guard condition definitively true → continue to next guard or body
- **Suspend**: Unbound readers present, success possible under a readers substitution → the goal's readers among them go to the suspension set Si
- **Fail**: Guard condition definitively false → try next clause

**Key Property**: Guards never have side effects and execute during HEAD/GUARDS phase (before commit).

**A goal suspends on its own readers** (GLP-Spec glp.tex: "if a GLP goal A cannot be reduced now, but there is a readers substitution σ such that Aσ can be reduced, such readers are identified, the goal A suspends on these readers").  No readers substitution binds a variable the clause alone holds --- a fresh one of the head, in a structure the head gives a goal writer, or the clause's own output, a head reader matched against the goal's writer --- so a guard member left undecided with no reader of the goal to wait on fails the clause (GLP #3 Cowork, 2026-10-02 15:31 UTC, A).  Every guard but `=?\=` succeeds only where each reader it waits on is bound, and fails on a reader the clause alone holds, a reader of the goal beside it or not; `=?\=` waits on the goal's readers and fails where it has none.  `hq(f(X), Y, yes) :- X? =?= w(Y?) | true` fails `hq(W, b, R)`, and `hw(f(X), Y, yes) :- X? =?\= Y? | true` fails `hw(W, b, R)`: until 2026-10-02 each held the goal for ever.

**A guard over an unknown variable** --- one whose writer occurrence in the head lies under a goal reader the head suspends on, its value not yet given --- is decided by the same decision, the variable standing for any term: it fails the clause where no term makes it succeed, and is otherwise passed by, the clause waiting on the goal reader (GLP #3 Cowork, 2026-10-02 15:31 UTC, B).  With `pu(f(X), Y, yes) :- X? =?= Y? | true.` and `pu(_, _, no) :- otherwise | true.`, `pu(P?, g(W), R)` gives `R = no`, `g(W)` holding a writer; until 2026-10-02 it waited on `P?`.

**A guard's argument may be a term of any depth** --- `Z? =?= g(f(c))`, `X? + Y? * 2 > 3`, `X? =?= [a, b]` --- built as a body goal's argument is, by `put_structure` and the `set_*` and `unify_*` instructions that fill it, a structure nested in it pushing the one it is nested in, into a structure held for the guard call alone, nothing bound on the heap (`runner.dart`, `execPutStructure`, `_completeGuardStructure`).  Until 2026-10-02 a nested structure overwrote the one it was nested in and `set_*` acted in the body alone, so the guard was decided on a term never completed: `t6(Z, Y?) :- Z? =?= g(f(c)) | Y = ok.` failed `t6(g(f(c)), Y)` (GLP #3 Cowork, 2026-10-02 17:12 UTC, S1).

**Either side of an infix guard may be a structure or a constant**: `w(X?) =?= Y?` parses as `Y? =?= w(X?)` does, `f(X?) + 1 > 2` as `2 < f(X?) + 1` does, and `b @< X?` is `@<` of `b` and `X?`.  A name followed by a comparison or an arithmetic operator is the left operand, parsed as an expression as the right one is (`parser.dart`, `_continuesAsInfixGuard`); followed by anything else it is a predicate, and `foo(a) = X` the unification goal it was.  Until 2026-10-02 the name was taken for a predicate and the operator after it was a syntax error (GLP #3 Cowork, 2026-10-02 17:12 UTC, S2).

---

## No Guard Negation

A guard is a conjunction of guard predicates (GLP-Spec glp.tex, Definition "Guarded Clause"), and GLP has no guard negation: it left the language on 2026-10-01 (GLP-Spec 98913b4), and the parser refuses `~G` as a syntax error.  A clause for the cases the clauses before it do not take is guarded by `otherwise` (see the `lookup` example under `X =?= Y`); that no readers substitution makes two terms ground and equal is tested by `X =?\= Y`.

---

## Implementation Status Legend

- ✅ **Implemented** - Working in current runtime
- ⏳ **Specified** - Documented but not yet implemented
- 📝 **Requires Parser** - Needs parser extension for infix syntax

---

## Currently Implemented Guards

### ✅ `known(X)`
**Test if X is bound to a constant or compound term**

**Semantics**:
- Success: X bound to constant (number/string) or compound term (may contain unbound subterms)
- Suspend: X is an unbound reader of the goal
- Fail: X is unbound writer, or a reader the clause alone holds (see Overview)

**Logical Definition**: `known(X)` ≡ `constant(X) ∨ compound(X)`

**Example**:
```prolog
% Safe read from variable
echo(Input, Output) :- known(Input) | Output = Input?.
```

**Difference from ground**: `known(f(Y))` succeeds even if Y is unbound, because the structure f(Y) itself is a compound term. `ground(f(Y))` would suspend waiting for Y to be bound.

---

### ✅ `constant(X?)`
**Test for atomic constant (number or string)**

**Semantics**:
- Success: X? bound to a number (integer or real) or string atom
- Suspend: X? is unbound reader
- Fail: X? bound to compound term

**Example**:
```prolog
% Safe copying of constants
copy(X, Y, Z) :- constant(X?) | Y = X?, Z = X?.
```

**Note**: Constants are ground by definition. See "Ground Guards - SRSW Relaxation" below for details on multiple occurrences.

---

### ✅ `compound(X?)`
**Test for compound term (structure with functor and arguments)**

**Semantics**:
- Success: X? bound to compound term f(T₁, ..., Tₙ) where n > 0
- Suspend: X? is unbound reader
- Fail: X? bound to constant (number or string)

**Example**:
```prolog
% Process only compound terms
copy(X, Y, Z) :- compound(X?) |
    X? =.. [F|Args],
    copy_list(Args?, Args1, Args2),
    Y =.. [F?|Args1?],
    Z =.. [F?|Args2?].
```

**Relationship to known**: The semantics of `known(X)` can be understood as `constant(X) ∨ compound(X)` — a variable is bound to a value if it's bound to either a constant or a compound term.

**Lists are compound**: In GLP, the list cons `[X|Xs]` is syntactic sugar for the compound term `'.'(X, Xs)`, so lists are compound terms and `compound([a,b,c])` succeeds.

---

### ✅ `ground(X?)`
**Test if X? contains no unbound variables**

**Semantics**:
- Success: X? is ground (no unbound variables anywhere)
- Suspend: X? contains unbound readers of the goal (waiting for values)
- Fail: X? contains unbound writers, or a mutual reference, which "holds the writer of a stream tail, so it is neither ground nor a constant type" (TGLP typed-glp.tex), or a reader the clause alone holds (see Overview)

The argument may be a term built in the guard, `ground(h(X?))`, decided as a variable is.  Until 2026-10-02 the ground instruction passed a mutual reference as ground, where `=?=` fails on one, and a term argument succeeded whatever it held.

**Why the argument must be a reader**: Guards use three-valued semantics where unbound variables cause suspension (waiting for a value). If the argument were a writer, an unbound variable would cause immediate failure rather than suspension, defeating the purpose of patient synchronization.

**Example**:
```prolog
% Enable multiple occurrences with ground guard
replicate(X, [X?, X?, X?]) :- ground(X?) | true.
```

**Key Property**: See "Ground Guards - SRSW Relaxation" below for details on how ground guards enable multiple occurrences.

**Circular Term Behavior**: When `X?` is bound to a circular term (e.g., `f(f(f(...)))`), `ground(X?)` succeeds if the term contains no unbound variables on any branch. The cycle itself does not make a term non-ground.

---

### ✅ `otherwise`
**Succeeds if all previous clauses failed (not suspended)**

**Semantics**:
- Success: All previous clauses for this procedure definitively failed
- Fail: At least one previous clause suspended (may still succeed)

**Example**:
```prolog
% Metainterpreter catch-all
run(Goal) :- clause(Goal?, Body) | run(Body?).
run(Goal) :- otherwise | send_to_user(no_clauses(Goal?)).
```

**Usage**: Common in metainterpreters and default case handling.

---

### ✅ `no_readers(X?)`
**Test if X contains no readers (only ground terms or writers)**

**Semantics**:
- Success: X? is bound to a term containing no readers (ground terms and/or writers only)
- Suspend: X? contains readers of the goal (waiting for them to be instantiated)
- Fail: X? contains a reader the clause alone holds, which no readers substitution binds (see Overview)

**Key Property**: This guard fails only on a reader the clause alone holds: any other term with readers will eventually either have those readers bound (at which point the guard is re-evaluated) or remain suspended indefinitely.  Until 2026-10-02 it read a variable fresh to the clause as its writer and succeeded: `hn(f(X), yes) :- no_readers(X?) | true` gave `hn(W, R)` `R = yes`.

The argument may be a term built in the guard, `no_readers(f(X?))`, decided as a variable is: `p(X, Y?) :- no_readers(f(X?)) | Y = a.` suspends `p(Z?, Y)` and gives `Y = a` when `Z` is bound.  Until 2026-10-02 the runtime evaluated `no_readers/1` on a variable alone, and a term argument failed the clause with a warning.

**Use Case**: Ensuring a term is safe for external output (e.g., to a UI). Terms sent to external systems should not contain readers, as the external system cannot wait for them to be instantiated.

**Example**:
```prolog
% UI agent validates output before sending to Dart
ui_output(Term, DartOut) :- no_readers(Term?) |
    send_to_dart(Term?, DartOut).
```

**Difference from ground**:
- `ground(X?)` succeeds only if X contains no variables at all (neither readers nor writers)
- `no_readers(X?)` succeeds if X contains no readers but may contain writers

For example:
- `no_readers(f(Y))` where Y is a writer: **succeeds** (writers are OK)
- `no_readers(f(Y?))` where Y? is an unbound reader: **suspends**
- `ground(f(Y))` where Y is a writer: **fails** (writers are unbound variables)

**SRSW Relaxation**: No. Success of `no_readers(X?)` does not imply groundness (X may contain writers), so multiple occurrences are not permitted.

---

## Guard Arguments: Why Readers?

Guards that test variable values (`ground`, `known`, `integer`, `real`, `number`, `string`) take **reader** arguments. This follows from GLP's three-valued guard semantics:

| Argument Type | If Unbound | Behavior |
|---------------|------------|----------|
| Reader (`X?`) | Suspend | Wait for paired writer to provide value |
| Writer (`X`) | Fail | No paired reader to wait for |

Using a reader enables patient synchronization: the clause waits until data arrives before testing it. Using a writer would cause immediate failure on unbound variables, defeating the purpose of concurrent synchronization.

**Example**:
```prolog
% ✅ CORRECT - reader suspends until value available
process(X, Y?) :- ground(X?) | Y = computed(X?).

% ❌ WRONG - writer fails immediately if unbound
process(X, Y?) :- ground(X) | Y = computed(X?).  % Would fail, not suspend
```

---

## Ground Guards - SRSW Relaxation

Per the formal definition, variables occur as reader/writer pairs with exactly one of each. The exception: when a guard guarantees groundness, both the writer and the reader may occur more than once, because a ground term contains no unbound writer.

### The Rule

GLP-Spec glp.tex, Remark "Guards and SRSW" (`831f315`, restored 2026-10-12 with Udi's approval; TGLP glp.tex states the same): "if the success of a guard implies that X? is bound to a ground term, then both X and X? may occur multiple times in the clause."  The analyzer licenses a repeated writer only where such a guard grounds it at its reader and the writer occurs in the head; elsewhere it refuses: `Writer variable "X" occurs 2 times ... without a groundness-implying guard`.  The withdrawn reading of 2026-10-02 (`bbff21d`, a writer once whatever the guard) is undone.

### Why This Works

Ground terms contain no unbound writers, so several readers of a ground value share nothing that could be bound twice.  The writer is the one place the value is produced, and a second occurrence would be a second producer.

### Guard Arguments Count as Reader Occurrences

Guards take reader arguments. These reader occurrences count toward satisfying the SRSW syntactic restriction that each writer has a paired reader. A clause such as:

```glp
check(X) :- known(X?) | true.
```

is valid because X appears as writer in the head and X? appears as reader in the guard, satisfying SRSW with one writer and one reader.

This is distinct from the multiple-occurrence relaxation below. Guard reader counting ensures guards participate in SRSW validation. The relaxation below determines which guards permit the writer and the reader of a variable to appear multiple times.

### Guards That Imply Groundness

The catalogue (GLP-Spec appendix-guards.tex, "Guard predicates", `ef658d5`): "The 'Ground' column indicates whether success of the guard implies that the argument is ground; such guards permit multiple occurrences of both the writer and the reader in the clause" (Remark "Guards and SRSW").  Until `ef658d5` it said "of the reader in the clause body".

| Guard | Implies Ground | Allows Multiple Occurrences of X and X? |
|-------|----------------|-------------------------|
| ✅ `ground(X?)` | Yes | ✅ Yes |
| ✅ `constant(X?)` | Yes | ✅ Yes |
| ✅ `integer(X?)` | Yes | ✅ Yes |
| ✅ `real(X?)` | Yes | ✅ Yes |
| ✅ `number(X?)` | Yes | ✅ Yes |
| ✅ `string(X?)` | Yes | ✅ Yes |
| ✅ `term_text(X?)` | Yes | ✅ Yes |
| ✅ `module(X?)` | Yes | ✅ Yes |
| ✅ `X? < Y?` | Yes (both operands, when succeeds) | ✅ Yes |
| ✅ `X? =< Y?` | Yes (both operands, when succeeds) | ✅ Yes |
| ✅ `X? > Y?` | Yes (both operands, when succeeds) | ✅ Yes |
| ✅ `X? >= Y?` | Yes (both operands, when succeeds) | ✅ Yes |
| ✅ `X? =:= Y?` | Yes (both operands, when succeeds) | ✅ Yes |
| ✅ `X? =\= Y?` | Yes (both operands, when succeeds) | ✅ Yes |
| ✅ `X? =?= Y?` | Yes (both operands, when succeeds) | ✅ Yes |
| ✅ `X? =?\= Y?` | **NO** | ❌ No |
| ✅ `compound(X?)` | **NO** | ❌ No |
| ✅ `known(X?)` | **NO** | ❌ No |
| ✅ `no_readers(X?)` | **NO** | ❌ No |
| ✅ `otherwise` | No | ❌ No |

**Note**: Arithmetic comparison guards suspend if operands are unbound and only succeed if both operands are bound to numbers. Therefore, when they succeed, both operands are guaranteed to be ground.  The catalogue says so --- "Success implies both arguments are ground" --- and its arithmetic comparisons table has a Ground column, "yes" in every row (GLP-Spec appendix-guards.tex, "Arithmetic comparison guards", `ef658d5`).

**Critical Difference**: `known(X)` tests if X is bound to either a constant or compound term (i.e., `constant(X) ∨ compound(X)`), but does not require groundness. A compound term like `f(Y)` is known but not ground if Y is unbound. Similarly, `compound(X)` succeeds on `f(Y)` even when Y is unbound.

### Correct Patterns

```prolog
% ✅ Broadcasting with ground guard
broadcast(Msg, Out1, Out2, Out3) :- ground(Msg?) |
    send(Msg?, Out1),    % Msg? appears 3 times - OK!
    send(Msg?, Out2),
    send(Msg?, Out3).

% ✅ Multiple computations with ground value
compute_twice(X, Y1?, Y2?) :- ground(X?) |
    Y1 := X? + 1,   % X? appears twice - OK!
    Y2 := X? * 2.

% ✅ Integer guard implies groundness
distribute(N, R1?, R2?) :- integer(N?) |
    R1 := N? * 2,
    R2 := N? + 5.

% ✅ Arithmetic comparison guard implies groundness
partition(X, Pivot, Small, Large) :- X? < Pivot? |
    Small = [X? | RestSmall?],           % X? appears twice - OK!
    partition_rest(RestSmall?, Pivot?, Large).
```

### Incorrect Patterns

```prolog
% ❌ WRONG - no ground guard, SRSW violation
bad_broadcast(X, Y1, Y2) :-
    send(X?, Y1),    % SRSW VIOLATION!
    send(X?, Y2).    % X? appears twice without ground guard

% ❌ WRONG - known(X?) does NOT imply ground
bad_example(X, Y1, Y2) :- known(X?) |
    send(X?, Y1),    % SRSW VIOLATION!
    send(X?, Y2).    % X? could be f(Z) where Z is unbound
```

### Compiler Requirements

The SRSW analyzer must:
1. Track guards in HEAD/GUARDS phase
2. Recognize guards that imply groundness:
   - Type guards: `ground/1`, `integer/1`, `real/1`, `number/1`, `string/1`, `constant/1`
   - Arithmetic comparisons: `<`, `=<`, `>`, `>=`, `=:=`, `=\=` (Ground "yes" in every row of their table, GLP-Spec `ef658d5`)
3. For variables with ground-guaranteeing guards:
   - Mark variable as "ground-certified" for this clause
   - Allow multiple occurrences of both its writer and its reader in the clause: "such guards permit multiple occurrences of both the writer and the reader in the clause" (GLP-Spec appendix-guards.tex, `ef658d5`)
4. For variables without such guards:
   - Enforce strict single-occurrence constraint

### Use Cases

This feature enables essential concurrent patterns:
- **Broadcasting**: One value to multiple consumers
- **Replication**: Copying ground data structures
- **Multi-computation**: Using same input for multiple calculations
- **Fan-out**: Distributing work to multiple goals

**Key Insight**: Without this relaxation, GLP would be severely limited for concurrent programming. The ground guard is what makes safe, concurrent data distribution possible.

---

## Type Guards

### ✅ `string(X?)`
**Test for string constant (non-numeric, non-nil)**

**Semantics**:
- Success: X? bound to a string constant (e.g., `hello`, `foo`)
- Suspend: X? is unbound reader
- Fail: X? bound to number, compound term, or empty list

**Note**: The empty list `[]` is represented as `nil` internally and is NOT a string. `string([])` fails.

**SRSW Relaxation**: Yes. Strings are ground by definition, so `string(X?)` implies groundness and permits multiple occurrences.

**Example**:
```prolog
% Process string messages
handle(X, Y) :- string(X?) | process_message(X?, Y).
```

---

### ✅ `term_text(X?)`
**Test for the text of one ground term**

**Semantics** (GLP-Spec appendix-guards, the guard table):
- Success: the reader reads the string X? as one ground term
- Suspend: X? is unbound reader
- Fail: X? is bound to any other string, as `f(` or `f(X)`, or to no string

**SRSW Relaxation**: Yes. Its success implies that X? is ground.

**Example**:
```prolog
read_text(S, T?) :- term_text(S?) | string_to_term(S?, T).
read_text(_, none) :- otherwise | true.
```

---

### ✅ `number(X?)`
**Test for numeric type**

**Semantics**:
- Success: X? bound to number (int or double)
- Suspend: X? is unbound reader
- Fail: X? bound to non-number

**Example**:
```prolog
safe_compute(X, Y?) :- number(X?) | Y := X? * 2.
```

---

### ✅ `integer(X?)`
**Test for integer type**

**Semantics**:
- Success: X? bound to integer
- Suspend: X? is unbound reader
- Fail: X? bound to non-integer (including floats)

**Example**:
```prolog
safe_divide(X, Y, Z?) :- integer(X?), integer(Y?), Y? =\= 0 |
                        Z := X? / Y?.
```

---

### ✅ `list(X?)`
**Test for list (empty or cons cell)**

**Semantics**:
- Success: X? bound to `[]` (empty list) or `[H|T]` (cons cell)
- Suspend: X? is unbound reader
- Fail: X? bound to non-list (number, string, or non-list compound term)

**Note**: This tests that the top-level term is a list constructor. It does not check whether the list is proper (i.e., terminated by `[]`). `list([a|b])` succeeds even though the tail `b` is not a list.

**SRSW Relaxation**: No. A list may contain unbound subterms, so `list(X?)` does not imply groundness.

**Example**:
```prolog
% Process only list inputs
handle(X, Y) :- list(X?) | process_list(X?, Y).
handle(X, Y) :- otherwise | process_other(X?, Y).
```

---

### ✅ `module(X?)`
**Test if X is a module term**

**Semantics**:
- Success: X? bound to a `ModuleTerm` (compiled module binary)
- Suspend: X? is unbound reader
- Fail: X? bound to any other value

**SRSW Relaxation**: Yes. Module terms are ground (opaque compiled values with no unbound variables), so `module(X?)` implies groundness and permits multiple occurrences.

**Use Case**: Guards in module-based code that need to verify a term is a module before dispatching goals to it via `_activate/2`.

---

### ✅ `unknown(X?)`
**Test if X is unbound (inverse of `known`)**

**Semantics**:
- Success: X? is an unbound variable (reader or writer)
- Fail: X? is bound to any value (constant, compound, list)

**Logical Definition**: The guard succeeds when dereferencing X leads to an unbound variable, reader or writer, and fails otherwise.

**Note**: Unlike most guards, `unknown(X?)` does NOT suspend — it either succeeds (unbound) or fails (bound). An unbound reader succeeds immediately rather than suspending, because the purpose is to test for unboundness.

**SRSW Relaxation**: No.

**Example**:
```prolog
% Default value for unbound variables
provide_default(X, X?, _) :- known(X?) | true.
provide_default(X, _, Default?) :- unknown(X?) | true.
```

---

## Equality Guard

### ✅ `X =?= Y`
**Ground equality test**

Tests whether two terms are ground and equal.

**Semantics** (three-valued; GLP-Spec appendix-guards.tex, bbff21d): "`=?=` succeeds if both arguments are ground and equal."  It suspends and fails by the guard semantics (glp.tex, Guards): "A guard suspends if it does not succeed but some instance of it under a readers substitution would succeed. A guard fails if no such instance exists."  The runtime decides whether some readers substitution makes the two ground and equal by unifying them with readers alone assigned (`runner.dart`, `_decideGroundEquality`): none does where they clash in a constant, a functor or an arity, where an unbound writer stands in either, which no readers substitution grounds, or where a reader would have to stand for two different terms or for a term containing itself, whatever readers stand elsewhere.

| X and Y | Result |
|---|---|
| both ground and equal | succeed |
| not both ground, and some readers substitution makes them ground and equal | suspend on the unbound readers of the goal; fail on a reader the clause alone holds (see Overview) |
| no readers substitution makes them ground and equal | fail |

So `f(a, X?) =?= f(b, Z?)`, `f(X?) =?= g(Y?)`, `[a | T?] =?= []` and `f(W) =?= f(c)` fail, and `f(a, X?) =?= f(a, b)` suspends.

**Usage**: Pattern matching where equality must be tested explicitly.

```prolog
% Lookup in association list
lookup(Key, [(K, Value)|_], Value?) :- Key =?= K? | true.
lookup(Key, [_|Rest], Value?) :- otherwise | lookup(Key?, Rest?, Value).
```

The guard `Key =?= K?` succeeds when `Key` and `K` are both ground and equal. If `K` is unbound (reader), it suspends. If `Key` is unbound writer, it fails.

**Why not multiple head writers**: GLP maintains the SO invariant via SRSW syntactic restriction (one writer per variable). Instead of implicit equality via multiple head occurrences, use `=?=` for explicit, visible equality testing.

### ✅ `X =?\= Y`
**The negation of `=?=`**

`procedure =?\=(_?, _?).` Ground: no.  It succeeds where readers stand unbound --- `f(a, Z?) =?\= f(b, W?)` --- so its success grounds nothing, and it licenses no repeated reader (Remark "Guards and SRSW").

**Semantics** (GLP-Spec appendix-guards.tex, bbff21d): "`=?\=` succeeds if no readers substitution makes them ground and equal."  It suspends and fails by the guard semantics, as `=?=` does (above): it fails where both are ground and equal, and where they are not but some readers substitution makes them so, it suspends on the unbound readers of the goal, and fails where it meets none (see Overview).  So `f(a, Z?) =?\= f(b, W?)`, `f(X?) =?\= g(Y?)`, `[a | T?] =?\= []` and `f(W) =?\= f(c)` succeed, and `f(X?) =?\= f(Y?)` suspends.

---

## What Can Appear in Guard Position

### Guard Classification

The partial evaluator validates all guards at compile time. Guards fall into exactly two categories:

1. **Builtin guards** — Implemented in the Dart runtime with NO GLP clauses. These include type guards (`integer/1`, `real/1`, `number/1`, `ground/1`, etc.), comparison guards (`</2`, `>/2`, etc.), and equality guards (`=?=/2`, `=?\=/2`). Builtin guards are kept as-is by the partial evaluator.

2. **Single-unit-clause procedures** — User-defined procedures with exactly one clause, no guards, and no body. These are unfolded at compile time by the partial evaluator.

### Validation Rule

**Any procedure called in guard position that is NOT a builtin guard MUST be a single-unit-clause procedure.** If a user-defined procedure has multiple clauses, or has guards or body goals, calling it in guard position is a compile-time error.

### Error Example

```prolog
%% COMPILE ERROR: multi/1 has multiple clauses
procedure multi(_).
multi(a).
multi(b).

procedure test(_).
test(X?) :- multi(X?) | process(X?).  %% ERROR!
```

The partial evaluator reports:
```
Cannot call "multi/1" in guard position.
  Only builtin guards and single-unit-clause procedures can appear in guards.
  The procedure "multi" has multiple clauses or non-unit clauses.
```

---

## Single-Unit-Clause Procedures in Guards

### ✅ Regular procedures can be called in guard position

A **single-unit-clause procedure** is a regular procedure that happens to be defined by exactly one clause with no guards and no body. These procedures have **no special status** — they are ordinary procedures with procedure declarations.

When such a procedure is called in guard position, the partial evaluator unfolds it at compile time.

**Example from root self.glp:**
```prolog
procedure new_channel(Channel, Channel).
new_channel(ch(Xs?, Ys), ch(Ys?, Xs)).
```

This can be called in either position:

```prolog
%% Guard position - PE unfolds at compile time
play :- new_channel(AliceCh, BobCh) | alice(AliceCh?), bob(BobCh?).

%% Body position - executes at runtime  
setup(Ch1?, Ch2?) :- new_channel(Ch1, Ch2).
```

**Pure pattern guards** (for type testing) use anonymous variables:

```prolog
procedure channel(Term?).
channel(ch(_, _)).

%% Usage:
process(X, Y) :- channel(X?) | handle_channel(X?, Y).
```

When `channel(X?)` is unfolded, it becomes pattern matching against `ch(_, _)`.

**Semantics** (three-valued, like all guards):
- **Success**: Arguments unify with the clause head pattern
- **Suspend**: Arguments contain unbound readers
- **Fail**: Arguments don't match pattern, a goal writer where the pattern has `_` among them: `_` is a head writer, and a goal writer against a head writer fails (GLP-Spec appendix-term-matching.tex, row "Writer X1", column "Writer X2").  So `channel(X?)` holds for `ch(A?, B?)` and `ch(a, b)` and fails `ch(A?, B)`; in typed GLP the type is the channel's warrant (GLP #3 Cowork, 2026-10-02 17:12 UTC, 1(b)).  Until 2026-10-02 the runtime took a goal writer at `_` and `ch(A?, B)` passed.

**Requirements:**
1. **Procedure declaration** — required for type checking
2. **SRSW compliance** — the clause must satisfy SRSW
3. **Single unit clause** — for guard-position calls (PE validates this)

**Why anonymous variables for pattern guards**: Use `_` for positions that don't need to produce bindings. Named variables like `channel(ch(In?, Out)).` would violate SRSW (reader with no paired writer).

**See also**: `docs/typed-glp-manual.md` Section 8 for single-unit-clause procedure details.

---

## Comparison Guards

### ✅ `X < Y`, `X =< Y`, `X > Y`, `X >= Y`
**Arithmetic comparison**

**Note**: Prolog uses `=<` (not `<=`) for "less than or equal"

**Operands**: arithmetic expressions of type `Exp` (the root `self.glp`; GLP-Spec appendix-guards.tex, 026515d; TGLP appendix-root-self.tex, 6858789) --- numbers, `+`, `-`, `*`, `/`, `//`, `mod` and `pow`, and the sixteen functions `abs`, `sqrt`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan`, `exp`, `ln`, `log`, `integer`, `real`, `round`, `floor` and `ceil`, each as its body kernel computes it, `log` being `'_log10'`.  Until 2026-10-02 a function had no value in a guard, and `sqrt(X?) > 1` never succeeded (GLP #3 Cowork, 2026-10-02 20:58 UTC).

**Semantics**:
- Success: Both X and Y bound to numbers AND condition holds
- Suspend: Either X or Y is unbound reader, and some instance of the comparison succeeds
- Fail: Both bound to numbers AND condition false; or an operand has no value under any readers substitution --- a zero divisor of `/`, `//` or `mod`, an operand of `//` or `mod` that is no integer, an argument outside a function's domain (`sqrt(-1)`, `ln(0)`, `asin(2)`, a NaN or infinite real under `integer`, `round`, `floor` or `ceil`), a bound term that is no number, an unbound writer --- whatever readers stand elsewhere in it: `X? / 0 > 1` and `X? > 1 / 0` fail with `X?` unbound, "A guard fails if no such instance exists" (GLP-Spec glp.tex, Guards).  Until 2026-10-02 they waited on `X?` (GLP #3 Cowork, 2026-10-02 17:12 UTC, S3).  `//` and `mod` take integers only, as `'_idiv'` and `'_mod'` do (GLP-Spec appendix-guards.tex, 026515d): `X? mod 0.5 =:= 1` fails with `X = 5`, and `X? // 2.5 > 1` fails whatever `X?` becomes.  Until 2026-10-02 the first threw IntegerDivisionByZeroException, 0.5 truncating to 0, and `//` divided reals (GLP #3 Cowork, 2026-10-02 20:58 UTC).

**Example**:
```prolog
factorial(N, F?) :- integer(N?), N? > 0 |
                   N1 := N? - 1,
                   factorial(N1?, F1),
                   F := N? * F1?.
factorial(N, 1) :- integer(N?), N? =< 0 | true.
```

---

### ✅ `X =:= Y`
**Arithmetic equality**

**Semantics**:
- Success: Both bound and numerically equal
- Suspend: Either operand is unbound reader, and some instance of the comparison succeeds
- Fail: Both bound and not numerically equal; or an operand has no value under any readers substitution, as for `<` above

**Note on `=\=`**: Arithmetic inequality is its own guard, `X =\= Y`, beside `=:=` in the catalogue (GLP-Spec appendix-guards.tex): success where both operands evaluate to numbers that differ.

---

### ✅ `X @< Y`
**Lexicographic less-than on ground constants**

**Semantics**:
- Success: Both X and Y bound to ground constants AND X's name lexicographically precedes Y's name
- Suspend: Either operand is an unbound reader
- Fail: Both bound and not (X precedes Y), or either operand is bound to a non-constant (type error)

**Procedure signature**: `procedure @<(Constant?, Constant?).`

**Use case**: Symmetry-breaking on participant identity, e.g. choosing a canonical channel when two agents attempt to establish a friendship concurrently.

**Example**:
```prolog
befriend_commit(Id, Other, ...) :- Id? @< Other? | ...   % smaller-named side
befriend_commit(Id, Other, ...) :- otherwise | ...        % larger-named side
```

**Implementation in tables**:
- `root_scope.dart`'s `builtinProcedures` set includes `@</2` (the redefinition protection's `predefinedProcedureNames` went with weeding round three).
- `analyzer.dart`'s `comparisonOps` (groundness inference) includes `@<`.
- `runner.dart`'s guard switch implements the lex comparison via the local `evalConst` helper.
- `lexer.dart` tokenizes `@<` as `TokenType.AT_LESS` (distinct from `@` followed by `<`).
- `parser.dart`'s infix-comparison check includes `AT_LESS`.
- `self.glp` declares `procedure @<(Constant?, Constant?).`.

---

## Guards vs Body Kernels (Critical Distinction)

| Aspect | Guards | Body kernels |
|--------|--------|--------------|
| **Semantics** | Three-valued (success/suspend/fail) | Two-valued (success/abort) |
| **Unbound input** | Suspend (patient) | Abort (impatient) |
| **Phase** | HEAD/GUARDS (before commit) | BODY (after commit) |
| **Who calls them** | Any clause | The clauses of the system predicates, in a module that declares `-mode(system)` |
| **Side effects** | Never | May have |
| **Examples** | `known(X?)`, `ground(X?)`, `number(X?)` | `'_add'/3`, `'_tuple_to_list'/2`, `'_now'/1` |

An application calls a system predicate, as `:=/2`, `..=/2` or `now/1`.  Its clauses call the kernels, and their guards wait until the kernel's inputs are known (GLP paper, appendix-guards.tex, "Body kernel predicates"; `glp-predicate-taxonomy.md`).

---

## Safe Programming Pattern

**`:=` waits for its operands.  A guard chooses the clause, and catches an operand that has no value:**

```prolog
% `:=` suspends until X is known; a term that is no number has no clause
double(X, Y?) :- Y := X? * 2.

% The guards keep a zero divisor from the kernel, which aborts on it
safe_divide(X, Y, Z?) :-
  number(X?), number(Y?), Y? =\= 0 |
  Z := X? / Y?.
```

---

## Common Usage Patterns

### Pattern 1: Type Checking Before Arithmetic
```prolog
process(X, Result?) :-
  integer(X?), X? > 0 |
  Result := X? * X?.
```

### Pattern 2: Conditional Clause Selection
```prolog
compute(N, Result?) :-
  integer(N?), N? > 10 |
  Result := N? * 2.
compute(N, Result?) :-
  integer(N?), N? =< 10 |
  Result := N? + 10.
```

### Pattern 3: Default Case with Otherwise
```prolog
handle(X, done) :- integer(X?) | process_int(X?).
handle(X, done) :- ground(X?) | process_ground(X?).
handle(_, error) :- otherwise | true.
```

### Pattern 4: Safe Multiple Readers
```prolog
broadcast(Msg, [Msg?, Msg?, Msg?]) :- ground(Msg?) | true.
```

---

## Implementation Checklist

**For Adding New Guards** (a language change: the guard enters GLP-Spec's guard catalogue, with Udi's approval, before any code; its declaration goes in the root `programs/self.glp`):

1. **Runtime** (`runner.dart`, `_evaluateGuard`):
   - [ ] Implement guard predicate with three-valued return
   - [ ] Handle unbound readers (return suspend)
   - [ ] Handle bound values (return success/fail)

2. **Codegen** (`codegen.dart`):
   - [x] Already handles generic guards via `Guard` opcode
   - [ ] Optional: Add special case for optimized bytecode

3. **Runner** (`runner.dart`):
   - [x] Generic guard execution infrastructure exists
   - [ ] Add handler for specific guard opcode if optimized

4. **Parser** (for infix guards only):
   - [ ] Add tokens to `token.dart`
   - [ ] Update lexer in `lexer.dart`
   - [ ] Handle infix syntax in `_parseGoalOrGuard()`
   - [ ] Transform infix to prefix: `X < Y` → `<(X, Y)`

---

## Testing Guards

**Test all three outcomes**:

```prolog
% Test success
test_known_success :-
  X = 42,
  known(X) |  % Should succeed
  send_to_user(known_42_succeeded).

% Test suspension (requires runtime trace)
test_known_suspend :-
  known(X) |  % Should suspend on unbound X
  send_to_user(should_not_reach_here).

% Test failure (writer case)
test_known_fail :-
  % Would need internal writer representation to test fail case
  true.
```

---

## References

- **glp-bytecode-v216-complete.md** - Complete guard instruction specifications
- **parser-spec.md** - Parser implementation for guard expressions
- **main_GLP_to_Dart (1).tex** - Formal specification

---

### ✅ `is_mutual_ref(X?)`
**Test if X is a mutual reference term**

**Semantics**:
- Success: X? bound to a `MutualRefTerm` (an internal runtime term that enables SRSW-safe multiple reads)
- Suspend: X? is unbound reader
- Fail: X? bound to any other value

**SRSW Relaxation**: No.

---

## Time Guards

### ✅ `wait(Duration)`
**Suspend for a specified duration in milliseconds**

**Semantics**:
- Duration ≤ 0: succeed immediately
- Duration > 0: suspend the goal, start a timer, and resume when the timer fires
- Duration is non-number: fail
- Duration is unbound reader: suspend (handled by caller)

**Mechanism**: On the first call, `wait` allocates a reader/writer pair, starts a timer, and adds the reader to the suspension set. When the timer fires, it binds the writer, which reactivates the goal via the ROQ. On resume, the guard checks if the timer has fired and succeeds.

**Example**:
```prolog
% Wait 100ms before proceeding
delayed_action(Result?) :- wait(100) | Result = done.
```

---

### ✅ `wait_until(Timestamp)`
**Suspend until absolute time has passed**

**Semantics**:
- Success: current time (milliseconds since epoch) ≥ Timestamp
- Suspend: current time < Timestamp — starts a timer for the remaining duration, suspends until the timer fires, then succeeds
- Timestamp is non-number: fail
- Timestamp is unbound reader: suspend (handled by caller)

**Mechanism**: Like `wait`, uses a reader/writer pair and a Dart timer. Computes `remaining = timestamp - now`, starts a timer for that duration, and suspends the goal on the reader. When the timer fires, the writer is bound, reactivating the goal via the ROQ. On resume, the guard re-checks `now >= timestamp` and succeeds.

**Example**:
```prolog
% Suspend until a given timestamp, then proceed
after_deadline(T, Result?) :- wait_until(T?) | Result = done.
```

---

## Frequently Asked Questions

**Q: When should I use guards vs system predicates?**

A: Use guards for **pure tests** that check properties without side effects. Use system predicates for **operations** that compute results or perform I/O.

**Q: Why do guards suspend instead of fail?**

A: Guards are **patient** (suspend on unbound variables) to enable concurrent programming. An unbound variable may become bound later through message passing, at which point the suspended goal can resume.

**Q: Can I use arithmetic in guards?**

A: Yes. Comparison guards (`X? < Y?`, `X? > Y?`, `X? =< Y?`, `X? >= Y?`, `X? =:= Y?`, `X? =\= Y?`) are implemented. They suspend on unbound readers and succeed or fail based on the numeric comparison. Type guards `number(X?)` and `integer(X?)` test for numeric types.

**Q: What's the difference between `known` and `ground`?**

A: `known(f(X))` succeeds if the structure f(X) is bound (even if X inside is unbound). `ground(f(X))` only succeeds if X is also bound (no unbound variables anywhere).

**Q: Why does `otherwise` check for failure, not suspension?**

A: If a previous clause suspended, it may still succeed when its readers are bound. `otherwise` only succeeds when all previous attempts **definitively failed**, not when they're waiting for data.

---

**End of Quick Reference**
