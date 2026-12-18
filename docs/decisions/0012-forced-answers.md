# 0012. Forced answers on top of the receiver function

- Status: accepted
- Date: 2026-12-18

## Context

The test service answered every frame as a correct receiver, so a visitor
could not see how a PE repeats a message or handles NAK and DUH; the
receiver simulator of section C.1.1 of the standard is meant to show that.
Other open-source tools have such modes: a receiver that answers ACK, NAK,
DUH or nothing on request, or one that corrupts its answer. `check`
computes the answers it expects from the receiver function (decision
0007), and many visitors share one receiver in `serve` (decision 0010).

## Options

- Change the receiver function so that its settings choose the answer.
- A mode for the whole service, switched by a request.
- A pure function after the receiver function that replaces its answer,
  with the mode kept per test and per run of `listen`.

## Decision

`force` (RCV-14) replaces the answer of the rules after `receive`: no
answer, NAK, DUH, or the answer with a wrong checksum or length field, for
every frame or the first N. A frame the rules do not answer is never given
a forced answer, so two receivers still cannot answer each other without
end. `listen` takes the mode as options (CLI-03); in `serve` each test
keeps its own mode and count in transactional memory, set from its page
under the rules of SRV-08 (SRV-12).

## Consequences

- `check` and the receiver function are unchanged.
- A visitor changes only the answers of their own test; a forced answer
  is marked on the page and never counted as accepted.
- A forced NAK to every frame makes a PE repeat at once; the count limits
  it, and the results kept per test (SRV-05) bound what it costs.
