# 0002. Haskell with GHC and cabal

- Status: accepted
- Date: 2026-12-11

## Context

The rules of the protocol are functions: from a frame, a clock reading
and settings to an answer. A language whose compiler checks that a
function has no side effects holds this structure without review. The
program runs on Linux, macOS and Windows and is installed by copying one
file to a monitoring server. It needs AES-CBC, TCP and UDP sockets, a
parser and a command-line parser.

## Options

- Scala 3 on the JVM: the libraries exist (`cats-parse`, `fs2`,
  `cats-effect`, `decline`) and AES is in the JDK, but every machine that
  runs the program needs a Java runtime.
- Scala Native: no Java runtime, but its standard library has no
  `javax.crypto`, so AES would need bindings to a C library or an own
  implementation of the cipher.
- Scala with GraalVM native image: keeps the JDK cipher; adds a second
  compiler and its limits on reflection to the build.
- Haskell with GHC: a native executable; AES-CBC in `crypton`; sockets in
  `network`; both tested by their authors on Linux, macOS and Windows.
  Purity is checked by the compiler: a function without `IO` in its type
  cannot perform input or output.

## Decision

Haskell, GHC 9.10.3, cabal 3.16, dependencies pinned in
`cabal.project.freeze`.

## Consequences

- One executable per system, built on that system in CI (decision 0008).
- The separation of pure code and input or output (decision 0003) is
  checked by types, not only by review.
- Fewer people read Haskell than Scala or Rust; the documents and the
  names of the protocol carry the meaning for them.
