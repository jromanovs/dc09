# 0003. A pure core and a thin shell of input and output

- Status: accepted
- Date: 2026-12-11

## Context

The protocol's rules depend on the clock (the timestamp window) and on
random bytes (the pad). Code that reads the clock and the random source
itself gives a different result on every run, and code that opens
sockets needs a network in its tests.

## Options

- Read the clock, the random source and the socket where they are needed.
- Pass the clock reading and the random bytes in as arguments, and keep
  the socket in one module: the receiver and the transmitter become
  functions from settings, state and input to state and actions.

## Decision

The library is pure, except three modules: `DC09.Network` (sockets),
`DC09.Keychain` (the `security` command and the environment) and
`DC09.CLI` (arguments, the terminal, the clock and the random source). The
clock reading and the random bytes are taken in `DC09.CLI` and passed in
as arguments. The receiver is a function from settings, the clock
reading and the bytes of a frame to the answer (SPECIFICATION.md, section
6). The transmitter is a function from settings, the state of the message
in flight and an event to the next action (section 7). The pad is built
from random bytes given as an argument.

## Consequences

- Every rule of the standard is tested with fixed inputs, without network
  or waiting.
- `listen` and `check` call the same receiver function, so the verdicts of
  `check` cannot drift from the answers of `listen` (decision 0007).
- `.hlint.yaml` restricts the input and output libraries to the three
  modules (nfr.md, Maintainability).
