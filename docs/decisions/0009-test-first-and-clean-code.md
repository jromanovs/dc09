# 0009. Test-first development and clean code

- Status: accepted
- Date: 2026-12-11

## Context

The program judges other programs. A defect in it gives a false verdict,
and a false verdict is worse than none. Rules that only live in review are
applied unevenly.

## Options

- Tests after the code, style by review.
- Tests before the code, and every rule that a tool can hold held by a
  tool in `make all`.

## Decision

Test-driven development in seven steps, the code rules of "Clean Code"
(2008) and one source for each fact (DRY), as written in CONTRIBUTING.md.
Every rule a tool can hold is a step of `make all`; CONTRIBUTING.md holds
the list.

## Consequences

- Each requirement identifier leads to its tests by `grep`.
- Complexity has no tool for Haskell under GHC 9.10; it stays with the
  function-length rule and review.
