# Changelog

## v0.1.1

- `decode`, `listen` and the test service read modifiers that stand before
  the event code without a slash, as in annex B.7 of the standard
  (`Nid3OG2`): they were kept with the code as one block of text (#62).
- Stan finds no observation: six had come with the code of v0.1.0 for forced
  answers and the limit of starts (#68).

## v0.1.0

The first release: a library and seven commands for SIA DC-09 (2021).

- `decode` explains a frame field by field, decrypts it with a key and
  shows its pad.
- `send` and `probe` act as a transmitter; `listen` acts as a receiver and
  can force its answers (`--answer`, `--answer-count`) to show how a
  transmitter repeats a frame and handles NAK and DUH.
- `check` tests a receiver in 20 cases, 12 of them judged against the
  sections of the standard.
- `serve` is the receiver simulator of section C.1.1 as a web service; each
  test can force its answers on the page.
- `key` keeps keys in the macOS keychain; elsewhere they come from
  `DC09_KEY_<NAME>`.
- Executables for Linux x86_64 (glibc 2.35 or later), macOS arm64 and
  Windows 10 or later (x86_64), with SHA-256 checksums and a build provenance
  attestation; they are not signed by a developer certificate.
- CI on Linux, macOS and Windows, and an exchange of frames with
  artis101/sia-dc09-dev-receiver in both directions.
