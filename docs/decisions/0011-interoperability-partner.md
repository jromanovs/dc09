# 0011. artis101/sia-dc09-dev-receiver as the interoperability partner

- Status: accepted
- Date: 2026-12-18

## Context

Decision 0004 asks for an exchange of frames with an independent
open-source DC-09 implementation, chosen in its own record; nfr.md asks for
both directions: frames of dc09 read by it, and its frames read by dc09.
The code of seven open-source projects was read on 2026-12-18 (report,
section 1.2). The partner runs only in CI: a program from an unknown author
is not run on a developer's machine.

## Options

- pysiaalarm 3.2.2 (Python, PyPI), the receiver of the Home Assistant
  integration: a receiver only, so one direction; it writes `None` in its
  answers when a frame has no receiver number.
- dc09_spt (Python): a transmitter only; it accepts a plain ACK for an
  encrypted frame and does not compare the account.
- fioletoven/dc09 (Rust): its receiver acknowledges any token and its
  transmitter counts any NAK as success.
- artis101/sia-dc09-dev-receiver (Rust): a receiver and a transmitter; its
  transmitter compares the answer with the frame it sent; 87 tests and CI on
  three systems.

## Decision

artis101/sia-dc09-dev-receiver, built in CI from its source at commit
2108fd0ed0c4b1547bd8d04d038e16873d002272, the commit that was read, with
`cargo build --locked`. `scripts/interop` sends it plain and encrypted
events from `dc09 send` over TCP and UDP while its receiver answers by the
rules (`--reply AUTO`), and has its transmitter send them to `dc09 listen`;
each side must read the event and acknowledge it, and an event encrypted
with another key must be acknowledged by neither.

## Consequences

- Both directions of nfr.md are checked in every run of CI on Linux.
- The partner is a compatibility check, not a reference of the standard:
  where it departs from the standard (report, section 1.2) the test uses
  frames both read the same way.
- A new commit of the partner is taken only by changing this record and
  the commit in `.github/workflows/ci.yml`.
