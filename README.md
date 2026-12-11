# dc09

A command-line tool and a Haskell library for SIA DC-09, the protocol alarm
panels use to report events to monitoring centres over TCP and UDP.

## Why

A panel sends an event and waits for an answer. A receiver that answers the
wrong way, or not at all, does not show an error: the panel retries, gives up
or keeps a wrong clock, and the alarm arrives late or never. Receivers differ
exactly where the protocol sets error rules: a damaged checksum, an unknown
token, a stale timestamp, a wrong key. Open-source projects simulate panels
or receivers; none judges a receiver's answers against these rules.

## What it does

- `dc09 decode` explains a captured frame field by field and decrypts it
  with a key.
- `dc09 send` acts as a panel: builds an event or a supervision message,
  sends it and explains the answer.
- `dc09 listen` acts as a receiver and prints every frame and its answer.
- `dc09 check` runs a list of cases against a receiver and gives a verdict
  per case with the section of the standard it follows.
- `dc09 probe` sends one supervision message and exits with a code a
  monitoring system can read.

The library holds the protocol as pure functions: frame, checksum, cipher,
timestamp, and the decisions of a receiver and of a transmitter. The tool is
a thin layer of input and output around it.

## For whom

- An integrator connecting a new panel to a receiver.
- A developer of a receiver who wants its error rules checked in CI.
- An operator of a monitoring centre who wants each receiver input probed.

## Out of scope

- Serial formats and dial-up reporting.
- Storing events, forwarding them to automation software, a graphical
  interface.
- Certification: a `check` report is engineering evidence, not a
  certificate.
- The text of the standard. The standard is sold by the Security Industry
  Association; this repository refers to its sections by number and holds no
  text, tables or examples from it.

## Documents

- [Specification](docs/SPECIFICATION.md): functional requirements with
  identifiers.
- [Non-functional requirements](docs/nfr.md): numbers and their checks.
- [Terms](docs/TERMS.md): one word for one thing.
- [Decisions](docs/decisions/): why the language, the libraries and the
  structure are what they are.
- [Contributing](CONTRIBUTING.md): test-first development and the code rules.
