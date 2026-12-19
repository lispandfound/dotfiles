---
name: test-cull
description: Audit changed or specified tests and cull implementation-coupled value tests, replacing or consolidating them into contract, boundary and property-based tests. Use when the user runs /test-cull on new or existing tests.
argument-hint: "[path…] [--apply]"
disable-model-invocation: true
---

# Cull implementation-coupled tests

A test earns its place by catching a broken contract, not by pinning today's
implementation. Audit the target tests, classify each one, then cull, rewrite or
consolidate so the suite gets smaller and survives refactors without losing
boundary or error coverage.

Arguments: `$ARGUMENTS`. Paths narrow the target set. `--apply` means edit
without waiting for approval; without it, stop after the audit table.

## 1. Find the target set

With no paths given, take changed and untracked test files:

```sh
git diff --name-only HEAD --diff-filter=AMR     # staged + unstaged vs HEAD
git ls-files --others --exclude-standard        # untracked
```

Keep the ones that match:

| language | test files |
| --- | --- |
| Python | `test_*.py`, `*_test.py`, `tests/**`, `conftest.py` |
| Rust | `tests/**/*.rs`; changed `src/**/*.rs` containing `#[cfg(test)]` (audit only the test module) |
| JS/TS | `*.test.{js,jsx,ts,tsx}`, `*.spec.*`, `__tests__/**` |

If nothing matches, say so and ask for a path rather than auditing the whole suite.

## 2. Find the public interface

Read the module under test for what callers can see. Python: `__all__`, names
without a leading `_`, documented CLI entry points. Rust: `pub` items reachable
from the crate root (not `pub(crate)`). JS/TS: `export`s and the package
`exports` map. Everywhere: CLI flags and exit codes, file and wire formats,
documented schemas and pre/postconditions. Anything else is internal.

## 3. Classify every test

**The litmus test:** would it fail if someone inlined, split or renamed a private
helper; changed an internal data structure, intermediate representation or
algorithm with the public contract unchanged; or changed call order or call
counts on internal collaborators? If yes, it is implementation-coupled.

Cull or rewrite:

- **Echo/tautology:** the assertion recomputes the implementation's formula or
  mirrors its control flow step by step.
- **Private-symbol:** imports `_private` functions, tests unexported internals,
  or asserts internal attributes instead of public outputs or state transitions.
- **Over-mocked:** `assert_called_with` / `toHaveBeenCalledWith` on internal
  modules. Use real collaborators; fake only true external I/O (network,
  filesystem, clock, DB).
- **Redundant permutations:** many parametrised cases from one equivalence class
  with no distinct boundary or error semantics.
- **Brittle snapshots:** snapshots of internal objects or unstable formatting
  that is not a wire or file contract.

Keep and strengthen:

- **Public contracts:** input schemas, return types, status/error types,
  serialisation round-trips, documented pre/postconditions.
- **Boundaries:** empty/zero/null inputs, domain limits, malformed input,
  failure modes across module boundaries.
- **Properties**, when a cluster of examples is really checking a law:
  round-trip/inverse (`decode(encode(x)) == x`, writer/reader pairs), invariants
  (conservation, monotonicity, bounds, structural validity, sortedness),
  idempotence (`f(f(x)) == f(x)`), metamorphic relations, differential checks
  against a simpler reference model. Use `hypothesis` (Python), `proptest`
  (Rust), or the project's existing PBT library.

PBT hygiene: a property must not restate the implementation, and must not
discard most inputs through `assume`/`filter`. Build valid inputs directly in
the strategy.

Classes: **KEEP**, **CONSOLIDATE → PBT**, **REWRITE → CONTRACT**, **DELETE**.

## 4. Report, then edit

Print the audit table first:

| test | classification | rationale | action |
| --- | --- | --- | --- |
| `test_parse_calls_tokenise` | DELETE | asserts call to private `_tokenise` | covered by `test_parse_rejects_unclosed` |
| `test_scale_2`, `_3`, `_10` | CONSOLIDATE → PBT | one class, same law | `scale(a)·scale(b) == scale(a·b)` property |

Without `--apply`, stop and wait for approval. With it, edit directly.

## 5. Examples

Python: three hand-picked values become a round-trip over directly built inputs.

```python
# before (cull): echoes the format string, one equivalence class
def test_encode():
    assert encode(Point(1, 2)) == f"{1},{2}"

# after (keep)
@given(st.builds(Point, st.integers(), st.integers()))
def test_point_round_trips(p):
    assert decode(encode(p)) == p
```

Rust: same-class permutations become an invariant plus a differential check.

```rust
// before (cull): redundant permutations of one equivalence class
#[test] fn sort_three() { assert_eq!(sort(&[3, 1, 2]), vec![1, 2, 3]); }
#[test] fn sort_two()   { assert_eq!(sort(&[2, 1]), vec![1, 2]); }

// after (keep)
proptest! {
    #[test] fn sorted_is_sorted_permutation(mut v in prop::collection::vec(any::<i32>(), 0..64)) {
        let out = sort(&v);
        prop_assert!(out.windows(2).all(|w| w[0] <= w[1]));
        v.sort(); prop_assert_eq!(out, v);
    }
}
```

## Guard rails

- Never delete the only test of a boundary or error contract without replacing it.
- When a property replaces examples that came from real bugs (named after an
  issue, a commit message, or a regression comment), keep one named example per bug.
- If the PBT library is not a dependency, add it the project's way (`uv add --dev`,
  `cargo add --dev`, the repo's flake or lockfile). Ask first unless `--apply`
  was given. If adding it is refused or awkward, fall back to a small
  table-driven contract test.
- Optional, when cheap tooling is already present: confirm redundancy before
  deleting with mutation testing (`cargo-mutants`, `mutmut`, Stryker) or per-test
  coverage. A test that kills no mutant the others miss is redundant.

## 6. Verify and report

Run the suite. Everything must pass. Report:

- test count and test LOC, before → after (net should go down);
- which boundary and error contracts are covered, and by which test now;
- any dependency added and any test left alone because you were unsure.
