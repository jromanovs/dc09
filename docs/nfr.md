# Non-functional requirements

Each line gives a number and the check that holds it. Defaults of the
program (timeouts, window, attempts) are set in SPECIFICATION.md and
referred to here. Measured values are added beside the rules with the date
and the data they were measured on. The sections follow the quality
characteristics of ISO/IEC 25010:2011.

## Functional suitability

- Every requirement of SPECIFICATION.md has at least one test. Check: a
  test reads the identifiers from SPECIFICATION.md and the descriptions of
  the tests, and fails on an identifier without a test.
- `dc09 check` against `dc09 listen` on the same machine passes every
  judged case (CHK-01 to CHK-12). Check: an integration test in CI.

## Reliability

- The decoder holds FRM-05: inputs of up to 65,536 bytes, 10,000 changed
  frames, at most 1 second per case. Check: QuickCheck properties.
- `dc09 listen` acknowledges a valid `NULL` after each of the cases CHK-13
  to CHK-20. Check: the integration test above.

## Performance efficiency

- `dc09 check` waits for each answer at most its timeout (CLI-04); a run
  takes at most the number of awaited answers times the timeout, plus one
  second for CHK-19. Check: the integration test measures the run against
  this bound.
- `dc09 probe` finishes within its timeout (CLI-05). Check: a test against
  a port that never answers.

## Security

- A key never appears in the arguments of the program or of a process it
  starts, in standard output, in standard error or in a JSON report
  (CLI-08, ENC-04, RCV-07). Check: a test runs every command with a known
  test key, records the arguments of the `security` command it calls and
  searches them and all output for the key in hexadecimal and in text form.
- No dependency with a published advisory, except those
  `audit-exceptions.txt` accepts, each with its reason. Check:
  `scripts/audit`, which runs `cabal-audit` in CI.
- The pad comes from a cryptographic random source (ENC-02). Check: the
  random source may be imported, and `getCurrentTime` called, only by the
  command-line module, restrictions in `.hlint.yaml`; and the test of
  ENC-02 that two frames differ.

## Compatibility

- The checksum and the cipher match public vectors (CRC-01, ENC-01).
  Check: unit tests.
- Frames built by `dc09` are read by an independent open-source DC-09
  implementation, and its frames by `dc09` (decision 0004). Check: an
  interoperability test in CI, `scripts/interop` with
  artis101/sia-dc09-dev-receiver (decision 0011).

## Portability

- The program builds and its tests pass on Linux x86_64, macOS arm64 and
  Windows x86_64. Check: the CI matrix (decision 0008).
- The program is one executable file that needs no runtime: no Java, no
  Python, no shared Haskell libraries. It links only to system libraries:
  on macOS those under `/usr/lib` and `/System/Library`; on Linux those of
  the packages `libc6`, `libgmp10` and `libffi8`, with glibc 2.35 or later;
  on Windows the DLLs of `System32` and the API sets (`api-ms-win-*`)
  that Windows 10 and later resolve. Check: `scripts/check-libraries` in
  the release job, with `otool -L`, `ldd` and `dpkg -S`, or `objdump -p`.

## Maintainability

- Zero compiler warnings with `-Werror` in CI, zero `hlint` hints, zero
  `weeder` findings, formatting by `fourmolu` and `cabal-gild`. Check:
  `make all`, whose steps CONTRIBUTING.md lists.
- At most 3 % of the lines are duplicated in blocks of 50 tokens or more.
  Check: `jscpd --min-tokens 50 --threshold 3`.
- At least 85 % of the changed lines are covered by tests. Check:
  `diff-cover` on the HPC report.
- Input and output stay in the six modules of the shell: the three of
  decision 0003 and the three of decision 0010. Check:
  `.hlint.yaml` restricts the network, process, environment and random
  modules to them, allows `getCurrentTime` only in the command-line
  module, and bans the input and output functions of the Prelude
  (`putStrLn`, `print`, `readFile`, `getLine`) and `unsafePerformIO`
  elsewhere.

## Usability

- Every command and option has help text, and every refusal names the
  field or the argument, its position and the reason (FRM-01, CLI-09).
  Check: tests of the messages.
