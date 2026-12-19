# dc09

A command-line tool and a Haskell library for SIA DC-09, the protocol by
which premises equipment (PE) reports events to monitoring centres over TCP
and UDP.

## Why

A PE sends an event and waits for an answer. A receiver that answers the
wrong way, or not at all, does not show an error: the PE retries, gives
up or keeps a wrong clock, and the alarm arrives late or never. Receivers
differ exactly where the protocol sets error rules: a damaged checksum, an
unknown token, a stale timestamp, a wrong key. The open-source DC-09
projects found by a search of GitHub code in December 2026 simulate PE or
receivers; none of them judges a receiver's answers against these rules.

## What it does

- `dc09 decode` explains a captured frame field by field, decrypts it
  with a key and shows its pad.
- `dc09 send` acts as a transmitter: builds an event or a supervision
  message, sends it and explains the answer.
- `dc09 listen` acts as a receiver and prints every frame and its answer;
  it can force its answers to show how a transmitter repeats a frame.
- `dc09 check` runs a list of cases against a receiver and gives a verdict
  per case with the sections of the standard it follows.
- `dc09 probe` sends one supervision message and exits with a code a
  monitoring system can read.
- `dc09 serve` is a receiver with a web page for testing premises
  equipment (PE) in the field: many visitors at once, each with an account
  of their own and answers they may force.
- `dc09 key set` stores a key in the macOS keychain.

The library holds the protocol as pure functions: frame, checksum, cipher,
timestamp, and the decisions of a receiver and of a transmitter. Sockets,
the keychain, the clock, the random source and the terminal are reached
from `DC09.CLI`, `DC09.Network` and `DC09.Keychain` (decision 0003), and
for the test service from `DC09.Session`, `DC09.Service` and `DC09.Web`
(decision 0010).

## Download

Executables for Linux x86_64 (glibc 2.35 or later, with the packages
`libgmp10` and `libffi8`), macOS arm64 and Windows 10 or later, x86_64, are on the
[releases page](../../releases) of this repository, each with a SHA-256
checksum and a build provenance attestation:
`gh attestation verify FILE --repo OWNER/dc09`.

They are not signed with a developer certificate, so the system asks
before the first run. On macOS allow this one file in System Settings,
Privacy & Security, Open Anyway, or remove its download mark:
`xattr -d com.apple.quarantine dc09`. On Windows, SmartScreen offers
"More info", then "Run anyway". Outside macOS a key comes only from the
variable `DC09_KEY_<NAME>`.

## Use

```sh
dc09 key set panel             # security prompts for the key
dc09 listen 5000 --account-key 1234=panel --allow-plain 1234
dc09 send 127.0.0.1:5000 --account 1234 --key panel
dc09 listen 5000 --answer nak --answer-count 1   # NAK to the first frame
dc09 check 127.0.0.1:5000 --account 1234 --key panel --protocol udp
dc09 probe 127.0.0.1:5000 --account 1234 --timeout 5
dc09 decode --file frame.txt --key panel --events names.txt
dc09 decode --hex 0A3334...
```

- A key is never given on the command line: `--key NAME` names it. On
  macOS it is read from the keychain (service `dc09`), then from the
  environment variable `DC09_KEY_<NAME>`; elsewhere from the variable. A
  key is 32, 48 or 64 hexadecimal digits, or `text:` followed by 16, 24 or
  32 characters.
- `check` needs one key for each length it is to check; the cases that need
  a missing length are reported as "not run".
- `--events` names a file of event codes and names, one a line:
  `FA Fire alarm`.
- Every command prints text, or one JSON object a line with
  `--format json`. Text is coloured on a terminal; `--color never` or the
  variable `NO_COLOR` turns colour off, `--color always` keeps it in a
  pipe.
- `listen --answer silence|nak|duh|wrong-checksum|wrong-length` answers
  every frame the rules answer that way instead, `--answer-count N` only
  the first N; an answer, a wrong checksum and a frame that does not
  decrypt still get none.
- A script can read what `listen` hears: the first JSON line names the
  port, then each line holds `protocol`, `peer`, `received` and `answer`.

  ```sh
  dc09 listen 5000 --allow-plain 1234 --format json |
    jq -c --unbuffered 'select(.received.token) |
      {peer, account: .received.account, data: .received.data, answer: .answer.token}'
  ```

  A line is printed after its answer is sent, and a line that cannot be
  written ends `listen`: an acknowledged frame can be missing from the
  output. dc09 stores no events; a script that passes them on keeps them
  itself.

- `check` ends with the counts of the verdicts, each failed case with its
  reason, and the cases reported (not judged) and not run; in JSON
  the same lists, `failedCases`, `reportedCases` and `notRunCases`.
- `dc09 --bash-completion-script dc09` prints a completion script; also
  `--zsh-completion-script` and `--fish-completion-script`.

Exit codes:

- `0`: success; for `check`, every judged case passed;
- `1`: an internal fault of the program;
- `2`: wrong arguments, or a port that cannot be opened;
- `3`: a refused frame, a `NAK` or `DUH` answer to `send` or `probe`, or
  a failed case (`decode` exits with `0` for any frame it reads);
- `4`: no answer or no connection within the timeout;
- `5`: a key is needed and none is found.

### Test service

```sh
dc09 serve 5000                  # the page on http://127.0.0.1:8080
dc09 serve 5000 --web-host 0.0.0.0 --test-minutes 30 --tests-per-address 3
```

A visitor starts a test on the page with the PE's own account, or with a
free account the service chooses, and a key if the PE encrypts. The PE
then sends to the DC-09 port, and each frame of that account appears on
the page with the answer it got; frames of other accounts get no answer
(SPECIFICATION.md, section 12). Every limit has a default and an option:
`dc09 serve --help` lists them. The cookie that binds a test to its
browser is `Secure`: on a server the page is reached through HTTPS. Behind
an HTTPS proxy, `--behind-proxy` counts each visitor by the address the
proxy reports, not by the proxy's own.

On a server the `Dockerfile` and `config/deploy.yml` run the service with
Kamal 2: the page behind kamal-proxy with HTTPS, the DC-09 port published
by the container. `kamal setup` deploys it the first time. Two containers
cannot both publish port 15000, and Kamal starts the new one before it
stops the old one, so a later deployment is `kamal app stop` and then
`kamal deploy`; the service is unreachable meanwhile.

## For whom

- An integrator connecting new premises equipment to a receiver.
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
