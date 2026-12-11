# Contributing

How code enters this repository. The reasons are in
[decision 0009](docs/decisions/0009-test-first-and-clean-code.md).

## Test first

Every change of behaviour follows seven steps, in this order, none
skipped:

1. **Red**: a failing test that describes the behaviour, named with the
   requirement identifier (`FRM-03 refuses a length that disagrees`). It is
   run and seen to fail with the expected message. A test that passes at
   once is not a test: the expectation is wrong or the behaviour exists.
2. **Develop**: the least code that makes this test pass; nothing for later.
3. **Green**: every test of the project passes, not only the new one.
4. **Lint**: every check of `make all` passes; no check is switched off in
   the code or in its settings.
5. **Document**: comments that say why, and the documents the change
   touches: SPECIFICATION.md, nfr.md, TERMS.md, a decision record.
6. **Clean up**: no dead code, no debugging output, no temporary files.
7. **Refactor**: names and structure; after each change, step 3 again.

Steps 1 to 3 and 7 are the cycle of the three laws of test-driven
development in "Clean Code" (2008), chapter 9; steps 4 to 6 extend it. An
expectation in an existing test is changed only together with the
requirement it comes from.

Two test suites:

- **Unit**: the pure library. No network, no clock, no random source:
  time and random bytes are arguments. Fast, independent of each other and
  of their order, repeatable, and passing or failing without reading their
  output ("Clean Code", chapter 9, "F.I.R.S.T.").
- **Integration**: the program on sockets of the local machine: `check`
  against `listen`, `probe`, the search for keys in all output. Run in CI
  and by `make all`.

## One source for each fact (DRY)

"Every piece of knowledge must have a single, unambiguous, authoritative
representation within a system" ("The Pragmatic Programmer", 1999).

- The layout of a frame is written once. The encoder and the decoder share
  the field definitions; the round-trip property (FRM-02) proves they agree.
- The answer a receiver must give is written once, in the receiver
  function. `listen` sends it and `check` expects it; there is no second
  table of expected answers (decision 0007).
- Exit codes, refusal names and token names are each one type.
- Defaults of the program are set once, in SPECIFICATION.md and in one
  module of code.
- A block of code that carries the same fact twice becomes a function;
  `jscpd` holds the limit of nfr.md.

## Code rules

From "Clean Code", chapters 2 to 4, 7, 8, 12 and 17, applied to Haskell:

- **Names** are words of the protocol (TERMS.md): `sequence`, `account`,
  `pad`, not `seqNo`, `acc`, `buf`. No type or role in a name. Where a word
  is also a Prelude name, such as `sequence`, the module hides the Prelude
  name.
- **Functions are small and do one thing**, at one level of abstraction. A
  function longer than a screen is split.
- **Pure by default**: input and output only in the three modules of
  decision 0003; a function that sends is in `IO` and its name says so.
- **Errors are values**: `Either Refusal Frame`, not exceptions. "Clean
  Code" prefers exceptions to error codes because codes are easy to
  ignore; in Haskell the type forces the caller to handle the `Left`, which
  gives the same guarantee.
- **No partial functions**: `head`, `tail`, `fromJust`, `read`, `!!`,
  `error` and `undefined` are banned in `src/` and `app/` by `.hlint.yaml`.
- **Boundaries**: each external library (network, cipher, keychain) is
  used from one module that exposes only what the program needs.
- **Comments say why**, never what. Before writing a comment, look for a
  better name.
- **Simple design**, the four rules quoted in chapter 12, in their order:
  passes all tests, no duplication, says what it means, fewest elements.
- **Leave the code cleaner than you found it**, within the change at hand.

## Checks

This is the one list of the checks; other documents refer to it. `make
all` runs, in this order:

1. text: trailing whitespace, final newline, mail addresses, characters
   outside the keyboard, forbidden words, Markdown by `prettier`, table
   width (`scripts/check-text`);
2. formatting: `fourmolu`, `cabal-gild`;
3. `hlint`, with the module and function restrictions of nfr.md;
4. the build with `-Werror`;
5. `weeder`; `stan`, but for the inspections `.stan.toml` switches off,
   each with its reason;
6. the unit and integration tests with coverage of the library modules
   (`hpc sum` adds the counts of both suites, `hpc-codecov` turns them into
   `lcov.info`), and `diff-cover`;
7. `doctest`;
8. `jscpd`;
9. `cabal-audit`, through `scripts/audit`: an advisory fails the check
   unless `audit-exceptions.txt` accepts it with its reason, and an
   accepted advisory that is no longer reported fails it too, so that its
   line is removed.

Before every record the hook `.githooks/pre-commit` runs the text check on
the staged files and `make format-check lint build test`.

CI runs `make all` on Linux, and the build and the tests on macOS and
Windows (decision 0008). A check is trusted only after it was seen to fail
once on a deliberate fault.

Complexity has no tool for Haskell under GHC 9.10; it is held by the
function-length rule above, by `hlint` and by review.

## Records

Conventional commits, one change per record: `test(frame): ...`,
`feat(frame): ...`, `refactor(frame): ...`, `docs(spec): ...`. The
requirement identifier is in the message when there is one.
