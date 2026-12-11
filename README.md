# dc09

A command-line tool and a Haskell library for SIA DC-09, the protocol alarm
panels use to report events to monitoring centres over TCP and UDP.

## Why

A panel sends an event and waits for an answer. A receiver that answers the
wrong way, or not at all, does not show an error: the panel retries, gives
up or keeps a wrong clock, and the alarm arrives late or never. Receivers
differ exactly where the protocol sets error rules: a damaged checksum, an
unknown token, a stale timestamp, a wrong key. The open-source DC-09
projects found by a search of GitHub code in December 2026 simulate panels
or receivers; none of them judges a receiver's answers against these rules.

## What it does

- `dc09 decode` explains a captured frame field by field and decrypts it
  with a key.
- `dc09 send` acts as a transmitter: builds an event or a supervision
  message, sends it and explains the answer.
- `dc09 listen` acts as a receiver and prints every frame and its answer.
- `dc09 check` runs a list of cases against a receiver and gives a verdict
  per case with the sections of the standard it follows.
- `dc09 probe` sends one supervision message and exits with a code a
  monitoring system can read.
- `dc09 key set` stores a key in the macOS keychain.

The library holds the protocol as pure functions: frame, checksum, cipher,
timestamp, and the decisions of a receiver and of a transmitter. Sockets,
the keychain, the clock, the random source and the terminal are reached
from three modules only (decision 0003).

## For whom

- An integrator connecting a new panel to a receiver.
- A developer of a receiver who wants its error rules checked in CI.
- An operator of a monitoring centre who wants each receiver input probed.

## Out of scope

- Serial formats and dial-up reporting.
- Remote commands (annex I of the standard) and key exchange.
- Storing events, forwarding them to automation software, a graphical
  interface.
- Certification: a `check` report is engineering evidence, not a
  certificate.
- The text of the standard. The standard is sold by the Security Industry
  Association; this repository refers to its sections by number and holds
  no text, tables or examples from it.

## Build and checks

GHC 9.10.3 and cabal 3.16.1.0:

```sh
cabal build all
cabal run dc09 -- --help
make all          # every check of CONTRIBUTING.md
make help         # the targets
```

The versions of the check tools are those in `.github/workflows/ci.yml`.
In a new clone, enable the checks before each record once:

```sh
git config core.hooksPath .githooks
```

## Documents

- [Specification](docs/SPECIFICATION.md): functional requirements with
  identifiers.
- [Non-functional requirements](docs/nfr.md): numbers and their checks.
- [Terms](docs/TERMS.md): one word for one thing.
- [Decisions](docs/decisions/): why the language, the libraries and the
  structure are what they are.
- [Contributing](CONTRIBUTING.md): test-first development, the code rules
  and the list of checks.
