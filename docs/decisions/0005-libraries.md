# 0005. Libraries

- Status: accepted
- Date: 2026-12-11

## Context

The standard library of GHC has no sockets, no AES, no command-line
parser and no JSON. Each added library is code to trust and to update.

## Options

- Parser: `attoparsec`, faster, with errors that name less of the input;
  or `megaparsec`, with labels for each field.
- Keychain: the Hackage package `keyring`, whose version 0.1.0.5 requires
  `base` below 4.10 and does not build with GHC 9.10; or the macOS
  `security` command called as a process.
- Random bytes: a separate package; or the random source of `crypton`,
  already needed for AES.

## Decision

One library per job, versions from the Hackage index of 2026-12-11:

- `network` 3.2.9.0: TCP and UDP sockets.
- `crypton` 1.1.5: AES-CBC and the cryptographic random source.
- `megaparsec` 9.8.2: the frame parser; labels give refusals that name the
  field and the position (FRM-01).
- `bytestring`, `text`, `time`, `containers`: from the GHC distribution.
- `optparse-applicative` 0.19.0.0: commands, help text and completion
  scripts (CLI-09).
- `aeson` 2.3.1.0: JSON output (CLI-06).
- `prettyprinter` with its terminal backend: text output, already a
  dependency of `optparse-applicative`.
- `typed-process`: calls of the macOS `security` command (decision 0006).
- `hspec` 2.11.17 and `QuickCheck` 2.18.0.0: tests and properties.

Windows-1252 has no decoder in these libraries; its 27 characters between
`0x80` and `0x9F` that differ from Latin-1 are a table in one module.

## Consequences

- `megaparsec` is chosen over `attoparsec` for its error messages, at some
  cost in speed; the length field limits a frame to 4,095 counted
  characters, so the cost is small.
- `cabal-audit` checks these libraries against published advisories in CI.
- On Windows the sockets of `network` block, and a thread inside a socket
  call takes an exception only when the call returns, so `timeout` and
  `killThread` cannot end the wait. `DC09.Network` therefore makes each
  socket call in a thread of its own and waits for its result in an
  `MVar`, on every system.
