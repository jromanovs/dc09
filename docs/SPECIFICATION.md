# dc09 - Specification

Section numbers in parentheses, such as (7.2.6), refer to SIA DC-09-2021.
Requirements are written in the words of this project; the standard's own
text is not reproduced. A test carries the identifier of the requirement it
checks in its description, so `grep FRM-03` finds both.

## 1. Subject

An alarm panel or communicator, the **transmitter**, reports events to a
**receiver** in a monitoring centre. Each report is one **frame**; the
receiver answers each frame with an acknowledgement, a refusal or nothing.
The tool plays either side, explains frames, and judges a receiver's answers.

## 2. Frame

- **FRM-01** The decoder turns a frame into a value with every field: line
  feed, checksum, length, token, sequence, receiver number if present,
  prefix, account, data block, extended data blocks in their order,
  timestamp if present, carriage return (7.2). A frame it cannot read gives
  a refusal that names the first field found wrong and its position.
  Check: a frame with a letter in the sequence is refused with "sequence"
  and the position of the letter.
- **FRM-02** The encoder builds the bytes of a frame from a value. Every
  value the encoder accepts decodes back to the same value. Check: a
  QuickCheck property over generated frames, plain and encrypted.
- **FRM-03** The length field is the character `0` and three hexadecimal
  digits; it counts the characters from the opening quote of the token to
  the last character before the carriage return (7.2.3, 7.2.4). A frame
  whose length field disagrees with its content is refused with "length".
- **FRM-04** Field ranges (7.2.6, 7.2.7, 9.4, 10.2): sequence of four
  digits, `0000` only in supervision messages and in a negative
  acknowledgement; receiver number `R` and one to six hexadecimal digits;
  prefix `L` and one to six hexadecimal digits; account `#` and three to
  sixteen hexadecimal digits. A value outside these is refused with the
  name of the field.
- **FRM-05** Any sequence of up to 65,536 bytes given to the decoder gives
  a value or a refusal. The decoder raises no exception and does not stop
  the program on any input. Check: a QuickCheck property over arbitrary
  bytes, and over valid frames with one byte changed.
- **FRM-06** An extended data block is `[`, an identifier from `A` to `Z`,
  the data and `]` (8.1). Blocks are kept in order, unknown identifiers
  included. Data may hold Windows-1252 characters except `[`, `]` and `|`
  (8.2, 8.5); a forbidden character is a refusal.
- **FRM-07** The tokens read are `SIA-DCS`, `ADM-CID`, `NULL`, `XNM`,
  `ACK`, `NAK`, `DUH`, `RSP`, each also with the encryption mark `*` where
  the standard allows it (6.2, 7.2.5). Any other token is decoded as an
  unknown token, not refused, so that a receiver can answer it (11.2.3).

## 3. Checksum

- **CRC-01** The checksum is CRC-16 as defined in DC-07: reflected
  polynomial `0xA001`, initial value zero, known as CRC-16/ARC. It covers
  the same characters as the length (7.2.3) and is written as four
  hexadecimal digits. Check: the checksum of the ASCII text `123456789` is
  `BB3D`, the check value of the CRC-16/ARC catalogue entry.
- **CRC-02** Of an encrypted frame the checksum covers the encrypted,
  hexadecimal form (7.2.3).

## 4. Encryption

- **ENC-01** Encryption is AES in CBC mode with an initialisation vector of
  zeros and a key of 16, 24 or 32 bytes (6.1, 6.5, 6.6). The encrypted
  region starts after the first `[` and ends before the carriage return;
  it is written as two hexadecimal characters per byte (6.3, 6.7). Check:
  the CBC example vectors of NIST SP 800-38A, appendix F.2.
- **ENC-02** The pad stands between `[` and the first `|`. It brings the
  encrypted region to a multiple of 16 bytes, is 16 bytes long when the
  region is already a multiple, contains no `|`, `[` or `]`, and differs
  from one frame to the next (6.4). Check: a property that every pad the
  encoder makes meets these conditions.
- **ENC-03** A frame that does not decrypt (wrong key, length not a
  multiple of 16, no `|` after the pad, characters that are not
  hexadecimal) gives the refusal "decryption" and none of the decrypted
  bytes.
- **ENC-04** An encrypted frame without a timestamp is refused with
  "timestamp missing" (7.2.9, 9.4.2, 9.4.4).
- **ENC-05** A key is given as 32, 48 or 64 hexadecimal digits. A key of
  16, 24 or 32 characters given with the prefix `text:` is used as those
  bytes, for panels configured with a text key; the standard discourages
  such keys (6.5.4). Any other form is refused, and the message names the
  accepted forms without repeating the value.

## 5. Timestamp

- **TIM-01** A timestamp is `_HH:MM:SS,MM-DD-YYYY` in UTC (7.2.9). A date
  or time that does not exist is refused with "timestamp".
- **TIM-02** An encrypted frame is on time when its timestamp is no more
  than 20 seconds ahead of the receiver's clock and no more than 40
  seconds behind it (7.2.9). Both limits are settings.

## 6. Receiver

The receiver is one pure function: settings (keys by account, time
window), the clock reading and the bytes of a frame give the answer or no
answer. `listen` and the verdicts of `check` use the same function.

- **RCV-01** A frame that is read and on time is acknowledged: `ACK` with
  the sequence, receiver number, prefix and account of the frame; for an
  encrypted frame `*ACK` with a pad and the receiver's timestamp (10.1).
- **RCV-02** A frame with a wrong checksum gets no answer (11.2.2).
- **RCV-03** A frame that does not decrypt gets no answer (11.2.4).
- **RCV-04** An encrypted frame that is not on time gets `NAK` with
  sequence `0000`, `R0`, `L0`, `#0`, an empty data block and the
  receiver's time; a `NAK` is never encrypted (10.2, 11.2.1).
- **RCV-05** A frame with an unknown token or an element the receiver
  does not support gets `DUH` with the frame's sequence, receiver number,
  prefix and account; a `DUH` is never encrypted (10.3, 11.2.3).
- **RCV-06** A supervision message, `NULL` or `XNM`, plain or encrypted,
  is acknowledged as in RCV-01 (9.4).
- **RCV-07** An answer never contains a key, plain or encrypted, in any
  data block.
- **RCV-08** A frame with a right checksum that the decoder refuses for
  another reason (FRM-03, FRM-04, FRM-06, ENC-04, TIM-01) gets `DUH` when
  its sequence and account can be read, and no answer otherwise. The
  standard does not settle this case; the rule follows 11.2.3.
- **RCV-09** A plain event for an account that has a key gets `DUH`,
  unless a setting allows plain events for that account. The standard does
  not settle this case.

## 7. Transmitter

The transmitter is one pure function: settings, the state of the message
in flight, and an event (a reply, a timeout, a new message) give the next
action: send, resend, report success or report failure.

- **TX-01** The sequence runs from `0001` to `9999` and then to `0001`
  again, never `0000`; it grows with each new message and stays the same
  on a resend (7.2.6).
- **TX-02** Without an answer within the timeout, 20 seconds unless set
  between 5 and 60, the frame is sent again, up to 3 attempts in all
  (11.1.1).
- **TX-03** On `NAK` the transmitter takes the time from it, builds the
  frame again with that time and a new pad, and sends it at once with the
  same sequence, up to 3 attempts (7.2.9, 11.1.2).
- **TX-04** On `DUH` the message is reported as failed, with the frame
  that was refused (11.1.3).
- **TX-05** Over UDP the frame is sent from the port that waits for the
  answer (4.1.1); over TCP the connection is opened, the frame sent and the
  answer read (5.3).

## 8. Data of events

- **PAY-01** `SIA-DCS` data is split into the account and the event
  blocks; each block gives its event code and its zone or user number when
  present. A block that does not follow this form is kept as text.
- **PAY-02** `ADM-CID` data gives the qualifier (new, restore, repeat),
  the three-digit event code, the two-digit group and the three-digit zone
  or user.
- **PAY-03** The program has no table of event names. A user may give a
  file that maps event codes to names; `decode` and `listen` then show the
  names.

## 9. Command line

- **CLI-01** `dc09 decode` reads one frame from an argument, a file or
  standard input, as raw bytes or as hexadecimal text, and shows every
  field, the checksum computed and the one received, and the data of the
  event. With a key it decrypts the frame first.
- **CLI-02** `dc09 send HOST:PORT` builds an event or a supervision
  message from options, sends it over TCP or UDP as a transmitter (TX-01
  to TX-05) and shows each frame sent, each answer and its meaning.
- **CLI-03** `dc09 listen PORT` waits on TCP and UDP as a receiver (RCV-01
  to RCV-07) and prints each frame received and the answer given.
- **CLI-04** `dc09 check HOST:PORT` runs the cases of section 10 and
  prints, per case: the frame sent, the answer expected, the answer
  received, the verdict and the section of the standard.
- **CLI-05** `dc09 probe HOST:PORT` sends one supervision message and
  prints one line: the result and the time to the answer in milliseconds.
- **CLI-06** Every command prints text, or JSON with `--format json`.
- **CLI-07** Exit codes:
  - `0`: success; for `check`, every judged case passed;
  - `1`: an internal fault of the program;
  - `2`: wrong arguments;
  - `3`: the receiver answered wrongly; for `check`, a judged case failed;
  - `4`: no answer within the timeout, or no connection;
  - `5`: a key is needed and none is found.
- **CLI-08** A key is never given on the command line. It is read from the
  macOS keychain, entry `dc09` and the key's name, set with a hidden
  prompt by `dc09 key set NAME`; elsewhere from the environment variable
  `DC09_KEY_<NAME>`. A missing key gives a message that names both places.
- **CLI-09** Every command and option has help text (`--help`); completion
  scripts are printed for bash, zsh and fish.

## 10. Cases of `check`

Each case sends frames to the receiver and compares the answer with the
one the receiver function of section 6 gives for the same frame. After
every case a valid `NULL` is sent: no acknowledgement means the case left
the receiver unable to answer, and the case fails.

Judged by the standard:

- **CHK-01** Plain `SIA-DCS` event: `ACK` with the same sequence and
  account (RCV-01).
- **CHK-02** Plain `ADM-CID` event: as CHK-01.
- **CHK-03** `NULL`: as CHK-01 (RCV-06).
- **CHK-04** Encrypted event with each key length given: `*ACK` that
  decrypts with the key and carries a timestamp (RCV-01).
- **CHK-05** Wrong checksum: no answer within the timeout (RCV-02).
- **CHK-06** Unknown token: `DUH` (RCV-05).
- **CHK-07** Encrypted event 60 seconds ahead, then 60 seconds behind:
  `NAK` in the form of RCV-04, with a time within 2 seconds of the tool's
  clock.
- **CHK-08** Encrypted event with another key: no answer (RCV-03).

Not settled by the standard; reported with what happened, not judged:

- **CHK-09** A byte above 127 in the data block.
- **CHK-10** A frame ended by carriage return and line feed.
- **CHK-11** A length field that disagrees with the content.
- **CHK-12** An encrypted frame without a timestamp.
- **CHK-13** The same encrypted frame sent again after it was acknowledged.
- **CHK-14** A plain event for an account that has a key.
- **CHK-15** Over TCP: two frames in one segment, and one frame split over
  two segments.
- **CHK-16** Over UDP: a datagram longer than the length field allows.

## 11. Probe

- **PRB-01** `probe` sends `NULL`, or `*NULL` when a key is given, and
  exits with `0` on an acknowledgement with the right account within the
  timeout, otherwise with the code of CLI-07. The line printed starts with
  `OK` or `FAIL`, so a monitoring system can match it.
- **PRB-02** `probe` sends no event that a monitoring centre would show to
  an operator.
