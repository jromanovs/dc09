# 0008. CI on Linux, macOS and Windows

- Status: accepted
- Date: 2026-12-11

## Context

GHC builds executables for the system it runs on. The libraries with code
specific to a system, `network` and `crypton`, test on Linux, macOS and
Windows in their own CI. Formatting, `hlint`, `weeder`, `stan`, `jscpd`
and `cabal-audit` read the source and give the same result on any system.
The Windows runner image of GitHub lists no GNU `make`.

## Options

- `make all` on all three systems: needs `make` installed on Windows in
  every run, and repeats system-independent checks three times.
- `make all` on Linux; on macOS and Windows the build with `-Werror` and
  the tests, which are what can differ between systems.

## Decision

GitHub Actions. `ubuntu-latest` runs `make all`. `macos-latest` and
`windows-latest` run `cabal build all --ghc-options=-Werror` and
`cabal test all`. A release builds one executable on each of the three,
compares the libraries it links to with the list in the repository
(nfr.md, Portability), and attaches the executables to the release with
their SHA-256 sums.

## Consequences

- A change that breaks one system fails its pull request.
- The commands of the macOS and Windows jobs are the build and test steps
  of the Makefile; a change of those steps changes both places in the same
  pull request.
