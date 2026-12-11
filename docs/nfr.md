# Non-functional requirements

Each line gives a number and the check that holds it. A number is a rule of
this project; once the program runs, measured values are added beside the
rules with the date and the data they were measured on. The sections follow
the quality characteristics of ISO/IEC 25010.

## Functional suitability

- Every requirement of SPECIFICATION.md has at least one test whose
  description starts with its identifier. Check: a test that reads the
  identifiers from SPECIFICATION.md and the test descriptions, and fails
  on an identifier without a test.
- `dc09 check` against `dc09 listen` on the same machine passes every
  judged case (CHK-01 to CHK-08). Check: an integration test in CI.

## Reliability

- The decoder gives a value or a refusal for 10,000 arbitrary inputs of up
  to 65,536 bytes per test run, and for every valid frame with one byte
  changed (FRM-05). Check: QuickCheck properties in the test suite.
- `dc09 listen` answers a valid `NULL` after each of the cases CHK-09 to
  CHK-16. Check: the integration test above.

## Performance efficiency

- `dc09 check` waits at most the timeout per case, 5 seconds unless set,
  and finishes all cases within the number of cases times the timeout.
  Check: the integration test measures the run and fails above that limit.
- `dc09 probe` finishes within its timeout, 10 seconds unless set.
  Check: a test against a port that never answers.

## Security

- A key never appears in the arguments of the process, in standard output,
  in standard error or in a JSON report (CLI-08, ENC-05, RCV-07). Check: a
  test runs every command with a known test key and searches all output
  for it in hexadecimal and in text form.
- No dependency with a published advisory. Check: `cabal-audit` in CI.
- The pad of every encrypted frame comes from a cryptographic random
  source (ENC-02). Check: review of the one module that calls it.

## Compatibility

- The checksum matches the CRC-16/ARC check value, and AES-CBC matches the
  vectors of NIST SP 800-38A appendix F.2 (CRC-01, ENC-01). Check: unit
  tests.

## Portability

- The program builds and its tests pass on Linux x86_64, macOS arm64 and
  Windows x86_64. Check: the CI matrix.
- The program is one executable file that needs no runtime besides the
  operating system: no Java, no Python, no shared Haskell libraries.
  Check: the release job runs the built file on a clean runner of each
  system.

## Maintainability

- Zero compiler warnings with `-Werror` in CI, zero `hlint` hints, zero
  `weeder` findings, formatting by `fourmolu` and `cabal-gild`. Check:
  `make all` and CI.
- Duplicated code at most 3 % of lines, blocks of 50 tokens and more.
  Check: `jscpd --min-tokens 50 --threshold 3`.
- Changed lines covered by tests: at least 85 %. Check: `diff-cover` on
  the HPC report.
- Only the modules for the network, the keychain and the command line
  import input and output libraries. Check: module restrictions in
  `.hlint.yaml`.

## Usability

- Every command and option has help text, and every refusal names the
  field or the argument and the expected form (FRM-01, CLI-09). Check:
  tests of the messages.
