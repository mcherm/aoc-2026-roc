# Design: Solving the Equation System with Gauss–Jordan Elimination

## Problem

We are given a large set of linear equations, each in one of three forms:

1. `a = v`
2. `a = b + v`
3. `a - b = c - d`

where `a`, `b`, `c`, `d` are variables and `v` is a constant. We want the value
of one particular **target** variable.

What we know about the input:

- The target's value **is** uniquely determined.
- Some equations are red herrings: true, but not needed for the target.
- Some variables are probably **not** uniquely determined, but their equations
  may still be needed to pin down the target.
- Values are (x, y) pairs of integers (at least wherever they are determined).

## Approach summary

- Split the problem into **two independent scalar systems**, one for x and one
  for y. Every coefficient is a plain scalar (±1), so the x and y components
  never interact.
- Solve each system with **incremental Gauss–Jordan elimination** over **exact
  rationals**, using a **sparse** (map-based) representation.
- Read off the target at the end. It should be a constant with denominator 1.

We deliberately do **not** use the integer guarantee in the solver. Integer
linear algebra (Diophantine systems, Hermite/Smith normal form) is much harder.
Rational elimination gives the exact integer answer for any determined value
anyway. The integer guarantee is used only as a sanity check.

## Data representation

### Numbers

Use an exact rational type:

```
Rational : { num : I64 (or I128), den : I64 (or I128) }
```

Invariants: `den > 0` and `gcd(|num|, den) == 1`. Normalize after every
operation. Required operations: `add`, `sub`, `mul`, `div`, `neg`, `isZero`,
`fromInt`.

Do not use floats, because `isZero` must be exact. Roc's `Dec` is fixed-point and can
lose precision on division, so avoid it too.

### Linear expressions

```
Expr : {
    terms : Dict Var Rational,   # variable -> coefficient; never holds a zero coefficient
    const : Rational,
}
```

An `Expr` means `const + Σ terms[v] · v`.

Helper operations:

- `scale(expr, k)` multiplies every coefficient and the constant by `k`.
- `addExpr(e1, e2)` adds the two exprs termwise and **drops zero coefficients**.
- `substitute(expr, var, replacement)`: if `var` is in `expr.terms` with
  coefficient `c`, remove it and return `addExpr(expr', scale(replacement, c))`.
  Otherwise return `expr` unchanged.

### Equations (normalized)

Every input equation is normalized to `Σ cᵢ·xᵢ = b`, which can be stored as an
`Expr` meaning "this expression equals zero". With that convention, the
equation `Σ cᵢ·xᵢ = b` is stored as terms `{cᵢ}` and const `-b`.

| Input form          | terms                                  | const |
|---------------------|----------------------------------------|-------|
| `a = v`             | `{a: 1}`                               | `-v`  |
| `a = b + v`         | `{a: 1, b: -1}`                        | `-v`  |
| `a - b = c - d`     | `{a: 1, b: -1, c: -1, d: 1}`           | `0`   |

**Combine repeated variables.** If the same variable appears more than once in
one equation (e.g. `a == c`), add its coefficients together and drop any that
become zero. Build `terms` by accumulating into the dict, never by inserting
directly.

For the x system, `v` is the x component of the constant. For the y system,
it is the y component.

## Solver state

```
Solved : Dict Var Expr
```

`solved[p] = e` means pivot variable `p` equals expression `e`.

**Invariant:** no expression in `Solved` contains any variable that is itself a
key of `Solved`. Pivots are expressed only in terms of free (non-pivot)
variables.

## Algorithm

The solver is a fold over the equations, with `Solved` (initially empty) as the
accumulator. For each normalized equation `e` (an `Expr` that equals 0):

1. **Substitute known pivots.** For each variable `v` in `e.terms` that is a
   key of `solved`, set `e = substitute(e, v, solved[v])`. Because of the
   invariant, a single pass over `e`'s original variables is enough. Afterwards,
   `e` mentions only free variables.

2. **Check for a degenerate equation.** If `e.terms` is empty:
   - If `e.const == 0`, the equation is redundant (often a red herring). Skip it.
   - Otherwise the system is **inconsistent**. Report an error, because this means
     a parsing or normalization bug.

3. **Pick a pivot.** Choose a variable `p` in `e.terms` with coefficient
   `cₚ`. Any choice is correct. Preferring a coefficient of ±1 avoids creating
   fractions.

4. **Solve for the pivot.** From `cₚ·p + rest = 0`:

   ```
   pExpr = scale(e without p, -1 / cₚ)
   ```

5. **Restore the invariant (the "Jordan" step).** For every entry
   `(q, qExpr)` in `solved`, set `solved[q] = substitute(qExpr, p, pExpr)`.
   Only entries that mention `p` change.

6. **Record the pivot.** Set `solved[p] = pExpr`.

## Reading the answer

After all equations are processed, look up `target`:

| Situation                                          | Meaning                                              |
|----------------------------------------------------|------------------------------------------------------|
| `target` in `solved`, its `terms` empty            | Determined: the answer is `const`                    |
| `target` in `solved`, its `terms` non-empty        | Not determined (depends on free variables)           |
| `target` not in `solved`                           | Not determined (`target` is itself free)             |

Given what we know about the input, we expect the first case. Then check that
`const.den == 1` and return `const.num`.

If the target comes out undetermined, the integer guarantee will almost
certainly not rescue it. With ±1 coefficients and no bounds, integrality does
not reduce infinitely many solutions to one. Treat it as a bug or a missing equation.

## Running it for (x, y)

There are two equivalent options:

- **Run the solver twice** (recommended for simplicity). Build the x system and
  the y system from the same parsed equations, solve each one, and combine the
  two target values into a pair.
- **Run it once with pair-valued constants.** Make `const` a pair
  `(Rational, Rational)` and keep `terms` scalar. Pivot choices and coefficient
  arithmetic are identical for both components, so a single pass solves both.

## Behavior on the known input properties

- **Red herrings:** if true, they reduce to `0 = 0` (skipped) or determine
  variables we don't care about. If a red herring were actually *false*, step 2
  would report an inconsistency. That would need a different approach (not
  expected here).
- **Undetermined variables:** these stay free or keep free terms in their
  expressions. That is fine, because only the target needs to be a pure constant.

## Complexity and performance notes

- Worst case O(n³) in the number of variables. In practice it is much less, because
  each equation has at most 4 terms and the map-based representation skips
  zeros.
- Step 5 scans all of `solved`. If that becomes a bottleneck, keep a reverse
  index `Dict Var (Set Var)` from each free variable to the pivots whose
  expressions mention it, so only those entries are visited.
- Fill-in can be reduced by choosing a pivot that appears in few existing
  expressions, but this is optional.

## Testing ideas

1. Tiny hand-made systems:
   - `a = 3`, `b = a + 2` → `b = 5`.
   - `a = 1`, `b = 4`, `c = 2`, `a - b = c - d` → `d = 5`.
   - An underdetermined system where the target is still determined:
     `a = b + 1`, `c = 7`, target `c`.
   - An undetermined target: `a = b + 1`, target `a`.
   - A redundant equation (`a = 1`, `a = 1`) and an inconsistent one (`a = 1`,
     `a = 2`).
   - Repeated variables within one equation: `a - b = a - c` (should give
     `{b: -1, c: 1}`, i.e. `b = c`).
2. On the real input, check that the result has denominator 1 for both x and y.
