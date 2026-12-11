# 0004. No text of the standard in the repository

- Status: accepted
- Date: 2026-12-11

## Context

SIA DC-09 is sold by the Security Industry Association, and its text,
tables and examples are protected by copyright. The protocol itself, the
format of a frame and the rules of answers, can be implemented by anyone.
Tests need known-good values.

## Options

- Copy the example frames of the standard into the tests.
- Take known-good values from public sources, and prove the rest by
  properties of the program itself.

## Decision

The repository refers to sections of the standard by number and states
requirements in its own words. Known-good values come from public
sources: the CRC-16/ARC check value of the CRC catalogue and the AES
vectors of NIST SP 800-38A, appendices F.1 and F.2. Frames in tests are
built by the tests; agreement of encoder and decoder is proved by the
round-trip property (FRM-02).

## Consequences

- The repository can be public.
- An error shared by the encoder and the decoder, such as a wrong order
  of fields or a wrong scope of the length, would pass the round-trip
  property. An interoperability test in CI exchanges frames with an
  independent open-source DC-09 implementation, chosen in its own record
  when the CI is set up.
