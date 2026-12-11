# 0007. One receiver function for `listen` and `check`

- Status: accepted
- Date: 2026-12-11

## Context

`check` must know which answer a receiver owes for each case. A second,
hand-written table of expected answers would repeat the rules of the
receiver and could disagree with them.

## Options

- A table of cases with their expected answers, written by hand.
- The expected answer computed by the receiver function for each frame
  sent.

## Decision

`check` asks the library's receiver function (decision 0003) for the
answer it expects for each frame it sends, and compares the fields
listed in SPECIFICATION.md, section 10. Cases the standard does not settle
get the verdict "reported": what happened is printed, nothing is judged.

## Consequences

- A rule is changed in one place; `listen` and `check` follow it.
- An error in the receiver function would make `check` expect the wrong
  answer. `check` against `listen` would still pass, so the receiver
  function is tested on its own against the requirements RCV-01 to RCV-11.
