---
name: ast-refactor
description: Use ast-grep for any mechanical code change across more than one or two sites - renames, signature changes, unwrapping or wrapping calls, changing an index or argument order, migrating a type. Use instead of sed/regex/python string replacement, which silently break operator precedence, match inside strings and comments, and cannot tell a call from a field access.
---

# Mechanical refactors go through ast-grep

`ast-grep` (binary: `ast-grep`, alias `sg`) matches and rewrites by **syntax tree**,
not by text. Reach for it whenever a change repeats across more than a couple of
sites.

```sh
ast-grep --lang rust --pattern 'f64::from($X)' --rewrite '($X)' path/     # preview
ast-grep --lang rust --pattern 'f64::from($X)' --rewrite '($X)' -U path/  # apply
```

`$X` captures one node; `$$$ARGS` captures a run of them. Without `-U` it prints a
diff and changes nothing, which is how every rewrite should start.

## Why not regex

A regex sweep over a real codebase gets these wrong, every time, silently:

| what breaks | example |
| --- | --- |
| **operator precedence** | removing a wrapper leaves its contents unbracketed |
| strings and comments | a rename lands inside a doc comment or a message |
| field vs method vs call | `self.state` and `state(...)` are not the same `state` |
| partial identifiers | `f32` matches inside `U_F32`, `f32_sum_relative` |
| multi-line expressions | a pattern anchored to one line misses the wrapped ones |

## The precedence trap — ast-grep does NOT save you from this by itself

**Unwrapping is the dangerous direction.** These are equivalent bugs:

```sh
# WRONG, both of them:
sed 's/f64::from(\(.*\))/\1/'
ast-grep --lang rust --pattern 'f64::from($X)' --rewrite '$X'
```

Both turn `f64::from(sum / count).sqrt()` into `sum / count.sqrt()` — the method
rebinds to `count`, and `f64::from(a - b)` used as a divisor loses its grouping and
starts subtracting from the quotient. It compiles. Tests that only cover the easy
shapes pass.

**Two fixes, both verified:**

```sh
# 1. Rewrite to a parenthesised form and let the formatter/clippy strip the
#    redundant ones afterwards. Simplest, and correct everywhere.
ast-grep --lang rust --pattern 'f64::from($X)' --rewrite '($X)' -U src/
cargo clippy --fix --allow-dirty          # removes `(value)` -> `value`

# 2. Or constrain the match to arguments that cannot need grouping.
cat > /tmp/rule.yml <<'YAML'
id: unwrap-from-identifier
language: rust
rule:
  pattern: f64::from($X)
  has: { field: arguments, has: { kind: identifier, pattern: $X } }
fix: '$X'
YAML
ast-grep scan --inline-rules "$(cat /tmp/rule.yml)" -U src/
```

Option 1 is usually right. Option 2 when you want to handle the simple and the
compound cases differently.

The same trap applies to any unwrap: `Some($X)` → `$X`, `Box::new($X)` → `$X`,
`(*$X)` → `$X`, `$X.into()` → `$X`.

## Recipes

```sh
# Rename a method, not a field of the same name
ast-grep --lang rust --pattern '$R.as_slice()' --rewrite '$R.flat()' -U src/

# Reverse two index arguments (a transposition)
ast-grep --lang rust --pattern '$G[($A, $B)]' --rewrite '$G[[$B, $A]]' -U src/

# Add an argument to every call of one function
ast-grep --lang rust --pattern 'solve($$$ARGS)' --rewrite 'solve($$$ARGS, spacing)' -U src/

# Change a call to take a reference
ast-grep --lang rust --pattern 'generate($A, $B, timing)' --rewrite 'generate($A, $B, &timing)' -U src/

# Find without rewriting, to size a change first
ast-grep --lang rust --pattern 'assert_eq!($A.to_bits(), $B.to_bits())' src/
```

`--lang` also takes `python`, `typescript`, `tsx`, `go`, `c`, `cpp`, `java` and more;
`ast-grep --help` lists them.

## How to run a refactor

1. **Size it first.** Run the pattern with no `--rewrite` and count the hits. If the
   count surprises you, the pattern is wrong.
2. **Preview.** Add `--rewrite` without `-U` and read the diff. Read the *compound*
   cases specifically — nested calls, method chains, anything used as an operand.
3. **Apply** with `-U`, then `cargo fmt` / formatter.
4. **Let the compiler and linter finish it.** `cargo clippy --fix` removes the
   redundant parentheses and rebindings a safe rewrite leaves behind.
5. **Check what a compile cannot.** A refactor that type-checks can still be wrong:
   a transposition on a square grid, a reordering that still adds up. Run the test
   that would notice, and prefer a non-square / asymmetric fixture.

## It does not see inside macros

**Tree-sitter parses a macro body as tokens, not as code**, so a pattern will not
match inside `vec![]`, `matches!()`, `assert_eq!()`, `println!()` or any other macro
invocation. `ast-grep` reports the changes it made and says nothing about what it
skipped, so a partial rewrite looks exactly like a complete one.

Measured on a real refactor: 44 of 52 references rewritten, the 8 inside `vec![]`
silently untouched.

Mitigations, in order of preference:

1. **Let the compiler finish it.** In a typed language a half-done rewrite usually
   fails to build, which is the cheapest possible check. Run the build before
   believing the diff.
2. **Count first.** `ast-grep --pattern '<p>' path/ | grep -c` against
   `rg -c '<the same thing>'`. A gap is the macro bodies.
3. **Sweep the remainder** with a text tool, having narrowed it to a handful.

This is the one case where reaching for a regex *after* ast-grep is right — the
structural pass handles the code, and what is left is genuinely a token soup.

## When ast-grep is not the tool

- **One or two sites** — just edit them.
- **The change is not uniform** — if each site needs a different decision, a pattern
  that fits them all is a pattern that is wrong somewhere. Edit them.
- **Prose**: comments, docs, commit messages. Those are text and text tools are fine.
- **The language is not supported** — check `ast-grep --help` first.
