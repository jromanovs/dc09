# dc09 - Specification

Numbers in parentheses, such as (5.5.1.5), are sections of SIA DC-09-2021;
a letter names an annex, such as (C.2.3.5). Requirements are written in the
words of this project; the standard's own text is not reproduced. A test
carries the identifier of the requirement it checks in its description, so
`grep FRM-03` finds both.

## 1. Subject

The premises equipment (PE), the **transmitter**, reports to a
**receiver** in a monitoring centre. Each report is one **frame**; the
receiver answers each frame with an acknowledgement, a negative
acknowledgement, an unable acknowledgement, or no answer. The tool plays
either side, explains frames, and judges a receiver's answers.

## 2. Frame

- **FRM-01** The decoder turns a frame into a value with every field: line
  feed, checksum, length, token, sequence, receiver number if present,
  prefix, account, data block, extended data blocks in their order,
  timestamp if present, carriage return (5.5.1). A frame it cannot read
  gives a refusal that names the first field found wrong and its position.
  Check: a frame with a letter in the sequence is refused with "sequence"
  and the position of the letter.
- **FRM-02** The encoder builds the bytes of a frame from a value. Every
  value the encoder accepts decodes back to the same value. Check: a
  QuickCheck property over generated frames, plain and encrypted.
- **FRM-03** The length field is the character `0` and three hexadecimal
  digits; it counts the characters from the opening quote of the token to
  the last character before the carriage return (5.5.1.2, 5.5.1.3). A
  frame whose length field disagrees with its content is refused with
  "length".
- **FRM-04** Field ranges (5.5.1.5, 5.5.1.6, 5.5.2.1, 5.5.3.2):
  - sequence: four digits; `0000` in supervision messages, in the answers
    to them and in a negative acknowledgement;
  - receiver number: `R` and one to six hexadecimal digits, left out when
    not used; `R0` only in a negative acknowledgement;
  - prefix: `L` and one to six hexadecimal digits, `L0` when not used;
  - account: `#` and three to sixteen hexadecimal digits; in a negative
    acknowledgement the account field is `A0`, as 5.5.3.2 writes it, and
    `#0` there is refused.

  A value outside these is refused with the name of the field.

- **FRM-05** Any input of up to 65,536 bytes gives a value or a refusal.
  The decoder raises no exception, does not stop the program, and
  finishes in time proportional to the length of the input. Check:
  QuickCheck properties over generated inputs of up to 65,536 bytes and
  over 10,000 valid frames with one byte changed, each case limited to 1
  second.
- **FRM-06** An extended data block is `[`, an upper-case letter from `A`
  to `Z`, the data and `]` (5.5.1.8). Blocks are kept in order, unknown
  letters included. Data may hold Windows-1252 characters (annex E) except
  `[`, `]` and `|`. A forbidden character, a byte Windows-1252 leaves
  unassigned (`0x81`, `0x8D`, `0x8F`, `0x90`, `0x9D`) or a control
  character below `0x20` is refused.
- **FRM-07** The tokens read are `SIA-DCS`, `ADM-CID`, `NULL`, `XNM`,
  `ACK`, `NAK`, `DUH`, `RSP`, each also with the encryption mark `*` where
  the standard allows it (5.4.2, 5.5.1.4). Any other token is decoded as an
  unknown token, not refused, so that a receiver can answer it (5.6.2.3).
- **FRM-08** Hexadecimal digits are read in either case in every field
  and in the encrypted region (5.4.7, revision notes of 2021); the encoder
  writes upper case.
- **FRM-09** The data block of a plain frame does not start with `|`
  (5.4.4.3, 5.5.1.7); one that does is refused.
- **FRM-10** A wrong checksum is not a refusal: the decoded value carries
  the checksum received and the one computed, so that `decode` shows both
  and the receiver applies RCV-02.

## 3. Checksum

- **CRC-01** The checksum is CRC-16 as defined in DC-07: reflected
  polynomial `0xA001`, initial value zero, known as CRC-16/ARC. It covers
  the same characters as the length (5.5.1.2) and is written as four
  hexadecimal digits. Check: the checksum of the ASCII text `123456789` is
  `BB3D`, the check value of the CRC-16/ARC catalogue entry.
- **CRC-02** For an encrypted frame, the checksum covers the encrypted,
  hexadecimal form (5.5.1.2).

## 4. Encryption

- **ENC-01** Encryption is AES in CBC mode with an initialisation vector
  of zeros and a key of 16, 24 or 32 bytes (5.4.1, 5.4.5, 5.4.6). The
  encrypted region starts after the first `[` and ends before the carriage
  return (5.4.3); it is written as two hexadecimal characters per byte
  (5.4.7). Check: the CBC function, given the initialisation vector of NIST
  SP 800-38A appendix F.2, reproduces the cipher text of F.2.1, F.2.3 and
  F.2.5; with a vector of zeros, its first block equals the cipher text of
  the ECB examples F.1.1, F.1.3 and F.1.5.
- **ENC-02** The pad stands after the first `[` and ends with `|`. It
  brings the encrypted region to a multiple of 16 bytes, is 16 bytes long
  when the region is already a multiple, contains no `|`, `[` or `]`, and
  comes from a cryptographic random source (5.4.4). The standard requires
  the `|` in every encrypted message (5.4.4.3) but shows the encrypted
  supervision message and acknowledgement without it (5.5.2.1, 5.5.3.1):
  the encoder always writes the `|`, the decoder accepts both forms.
  Check: a property that every pad meets these conditions, and a test that
  two frames built from the same value differ.
- **ENC-03** A frame that does not decrypt gives the refusal "decryption"
  with the reason, and none of the decrypted bytes (5.6.2.4). A wrong key
  gives text that may by chance contain a `|`, so every fault found inside
  the decrypted region counts as "decryption": a length not a multiple of
  16, characters that are not hexadecimal, no `|` or `]` after the pad, a
  data block, an extended data block or a timestamp that cannot be read,
  and a missing timestamp (5.5.1.9). When the decrypted data starts with
  `#` and the account of the header, that key opened the frame: the reason
  then says so and names the field found wrong after decryption, still
  without decrypted bytes.
- **ENC-04** A key is given as 32, 48 or 64 hexadecimal digits. A key of
  16, 24 or 32 characters given with the prefix `text:` is used as those
  bytes, for transmitters configured with a text key; the standard
  discourages such keys (5.4.5.3). Any other form is refused, and the
  message names the accepted forms without repeating the value.

## 5. Timestamp

- **TIM-01** A timestamp is `_HH:MM:SS,MM-DD-YYYY` in UTC (5.5.1.9). A date
  or time that does not exist is refused with "timestamp".
- **TIM-02** An encrypted frame is on time when its timestamp is at most
  20 seconds ahead of the receiver's clock and at most 40 seconds behind
  it (5.5.1.9). Both limits are fields of the receiver's settings in the
  library with these defaults; no command-line option changes them. The
  timestamp of a plain frame is read and not compared with the clock.

## 6. Receiver

The receiver is one pure function. Its inputs are the settings (a key for
the port, keys by account that replace it (5.4.5.1), the window of TIM-02,
the accounts allowed plain events), the clock reading, random bytes for the
pad of an encrypted answer, and the bytes of a frame. Its output is the
answer, or no answer, with the decoded frame or the refusal for printing.
`listen` and the verdicts of `check` use the same function.

- **RCV-01** A frame that is read and on time is acknowledged: `ACK` with
  the sequence, receiver number, prefix and account of the frame; for an
  encrypted frame `*ACK` with a pad and the receiver's timestamp (5.5.3.1).
- **RCV-02** A frame with a wrong checksum gets no answer (5.6.2.2).
- **RCV-03** A frame that does not decrypt (ENC-03), and an encrypted
  frame for an account without a key when the port has no key, get no
  answer (5.6.2.4).
- **RCV-04** An encrypted frame that is not on time gets `NAK` with
  sequence `0000`, `R0`, `L0`, `A0`, an empty data block and the
  receiver's time; a `NAK` is never encrypted (5.5.3.2, 5.6.2.1).
- **RCV-05** A frame with an unknown token or an element the receiver
  does not support gets `DUH` with the frame's sequence, receiver number,
  prefix and account; a `DUH` is never encrypted (5.5.3.3, 5.6.2.3). A
  frame that is itself an answer, `ACK`, `NAK`, `DUH` or `RSP`, gets no
  answer, also when it is refused (RCV-08): one forged datagram with the
  source address of another receiver would otherwise start answers
  without end.
- **RCV-06** A supervision message, `NULL` or `XNM`, plain or encrypted,
  is acknowledged as in RCV-01, with sequence `0000` (5.5.2.1).
- **RCV-07** An answer never contains a key, plain or encrypted, in any
  data block.
- **RCV-08** A plain frame with a right checksum that the decoder refuses
  for another reason (FRM-03, FRM-04, FRM-06, FRM-09, TIM-01) gets `DUH`
  when its sequence and account can be read, and no answer otherwise. The
  `DUH` repeats the address as it was read, also when it is out of range:
  an account of 2 digits, a receiver number on an event, a prefix of 7
  digits. The standard does not settle this case; the rule follows
  5.6.2.3.
- **RCV-09** A plain event for an account that has a key gets `DUH`,
  unless the settings allow plain events for that account. The standard
  does not settle this case.
- **RCV-10** Extended data blocks with any letter are read and do not
  change the answer (5.5.1.8). The receiver sends no `RSP` and no key
  exchange block.
- **RCV-11** Over TCP, frames are read from the stream: bytes before a
  line feed are skipped, and so is a line feed not followed by a length
  header (four hexadecimal digits, `0` and three more), such as noise or
  the one a frame ended by carriage return and line feed leaves (CHK-14).
  A frame ends at the carriage return where its length field puts it; the
  reader waits for that byte, so the frames do not depend on how the
  stream is cut into reads. When the byte there is something else, the
  frame ends at the first carriage return and is refused for its length.
  The connection stays open for further frames and is closed after 60
  seconds without data (option `--idle-time`). Over UDP each datagram is
  one frame (5.3); a line feed after its carriage return is dropped.
- **RCV-12** At most 1,000 TCP connections are open at once, and at most
  20 from one address (options `--max-connections` and
  `--max-connections-per-address`). A connection over either limit is
  closed as soon as it is accepted; the connections already open are
  answered as before.
- **RCV-13** A TCP connection is closed 600 seconds after it was opened,
  whatever it sends (option `--connection-lifetime`), so that a sender of
  a byte now and then cannot hold it without end.
- **RCV-14** An answer may be forced on purpose, to watch how a
  transmitter repeats a frame and handles NAK and DUH: no answer, `NAK`
  with the receiver's time, `DUH` with the address of the frame, or the
  answer of the rules with a wrong checksum or a wrong length field of the
  same size. It is forced for every frame or for the first N. Only a frame
  the rules answer takes a forced answer: an answer, a frame with a wrong
  checksum and a frame that does not decrypt still get none (RCV-02,
  RCV-03, RCV-05). The receiver function itself is not changed, so
  `check` expects the answers of the rules (decision 0012).

## 7. Transmitter

The transmitter is one pure function. Its inputs are the settings (the
timeout and the number of attempts of TX-02), the state of the message in
flight, an input (a new message, an answer, a timeout), the clock reading
and random bytes for the pad. Its output is the new state and the actions:
send a frame, report success, report failure.

- **TX-01** The sequence of events is kept per account; it runs from
  `0001` to `9999` and then to `0001` again, grows with each new event and
  stays the same on every further attempt (5.5.1.5). Supervision messages
  carry `0000` (5.5.2.1).
- **TX-02** Without an answer within the timeout, the frame is sent again.
  An encrypted frame is built again with the time of the new attempt and
  a new pad, with the same sequence, so that its timestamp stays within
  the receiver's window (TIM-02). A frame that cannot be sent, or a
  connection the receiver closes without an answer, waits out the timeout
  before the next attempt, as silence does. The timeout is 20 seconds
  unless set between 5 and 60; the number of attempts is 3 unless set
  (5.6.1.1). One counter holds all attempts of a message, whatever caused
  them.
- **TX-03** On `NAK` the transmitter takes the time from it, builds the
  frame again with that time and a new pad, and sends it at once with the
  same sequence; this is a further attempt under TX-02 (5.5.1.9, 5.6.1.2).
  A message that got a `NAK` and no acknowledgement after it fails as
  negative, not as unanswered (CLI-07).
- **TX-04** On `DUH` the message is reported as failed, with the frame
  that was refused (5.6.1.3).
- **TX-05** An answer other than `NAK` counts only when its checksum is
  right and its sequence, receiver number, prefix and account match the
  frame sent (5.5.1.5); an encrypted frame is acknowledged only by an
  encrypted answer (5.5.3.1); others are ignored. A `DUH` is never
  encrypted (RCV-05) and counts by its address. An `RSP` to a supervision message counts as an
  acknowledgement (annex I).
- **TX-06** Over UDP the frame is sent from the port that waits for the
  answer (4.1.1); over TCP the connection is opened, the frame sent and the
  answer read (5.3). A receiver may close the connection after each
  answer: `check` sends each frame, or the frames a case sends together, on
  a new connection, and a frame it cannot send is a difference, not an
  answer awaited.

## 8. Data of events

- **PAY-01** `SIA-DCS` data is split into the account and the event
  blocks; each block gives its event code and its zone or user number when
  present. Modifiers, two lower-case letters and a value of digits, `:`,
  `-` or `.` (`id7`, `ri2`, `ti10:20:30`), are blocks of their own, with a
  `/` after them or without one before the event code, as in annex B.7.
  A block that does not follow this form is kept as text.
- **PAY-02** `ADM-CID` data gives the qualifier (new, restore, repeat),
  the three-digit event code, the two-digit group and the three-digit zone
  or user.
- **PAY-03** The program has no table of event names. A user may give a
  file that maps event codes to names; `decode` and `listen` then show the
  names.

## 9. Command line

- **CLI-01** `dc09 decode` reads one frame from an argument, a file or
  standard input, as raw bytes or as hexadecimal text, and shows every
  field, the checksum received and the one computed, and the data of the
  event. With a key it decrypts the frame first and shows its pad as
  text and as hexadecimal digits (section C.1.1). A line feed after the
  carriage return, as a text file ends, is dropped, from raw bytes and from
  hexadecimal text alike. A frame given as an
  argument, and data given to `send`, are text in Windows-1252; a
  character it does not have is a wrong argument. A frame given both as
  an argument and with `--file` is a wrong argument.
- **CLI-02** `dc09 send HOST:PORT` builds an event or a supervision
  message from options (protocol, token, account, prefix, receiver number,
  data, key, timeout, attempts), sends it as a transmitter (TX-01 to
  TX-06) and shows each frame sent, each answer and its meaning. Each run
  is a new transmitter: its event has the sequence `0001` unless
  `--sequence N` gives another, so that a run can go on where an earlier
  one ended (TX-01). A receiver number of 0, which only a `NAK` carries
  (FRM-04), is a wrong argument of `send`, `check` and `probe`.
- **CLI-03** `dc09 listen PORT` waits on TCP and UDP as a receiver (RCV-01
  to RCV-11), on every IPv4 address and, when the system allows, every
  IPv6 address, and prints each frame received and the answer given. A key
  of one account is named with `--account-key ACCOUNT=NAME`: the account
  of 3 to 16 hexadecimal digits, the name as `--key` takes it; anything
  else is a wrong argument. Each answer is sent before its line is
  printed; when the output cannot be written, `listen` says so on standard
  error and ends. An error of one connection or datagram, or of accepting
  a connection, does not end it. `--answer silence|nak|duh|wrong-checksum|wrong-length`
  forces the answer of RCV-14, `--answer-count N` for the first N frames
  only.
- **CLI-04** `dc09 check HOST:PORT` runs the cases of section 10 over the
  protocol chosen, for an account the user names, with the keys the user
  names. Before the first frame it prints the receiver and the account.
  Events it sends are test reports: `RP` in `SIA-DCS`, `602` in `ADM-CID`.
  It waits 5 seconds for each answer unless set. Per case it prints the
  frames sent, the answer expected, the answer received, the verdict and
  the sections of the standard; in a case the standard does not settle,
  the answer looked for is labelled as the answer of `dc09` itself. A
  judged case in which no frame could be built fails. After
  the last case it prints the counts of the verdicts, each failed case with
  its reason, and the cases reported and not run with what they mean; its
  JSON object holds the same lists (`failedCases` with reasons,
  `reportedCases`, `notRunCases`) beside the counts.
- **CLI-05** `dc09 probe HOST:PORT` sends one supervision message, makes
  one attempt, waits 10 seconds unless set, and prints one line: `OK` or
  `FAIL`, the answer, and the time to it in milliseconds. The time to
  open a TCP connection counts against the timeout of `probe`; for `send`
  and `check` the timeout starts when a frame is sent.
- **CLI-06** Every command prints text, or JSON with `--format json`: one
  JSON object a line. With `--color auto`, the default, text has terminal
  colours when standard output is a terminal and `NO_COLOR` is unset or
  empty; `--color always` and `--color never` decide without asking. In
  colour, a passed case and an acknowledged result are green, a failed
  one red, a reported case yellow and a case not run dim; a count of
  zero has no colour. JSON has no colour. In text, a control character (code below 0x20, or 0x7F to 0x9F)
  is written as `\xHH`, so the data of a frame cannot move the cursor or
  start a line of its own; JSON escapes such characters itself. In JSON
  `listen` prints `{"listening": PORT}` first, then one object a frame:
  `protocol`, `peer`, `received` (the fields of the frame with its `pad`
  and `event`, or the refusal: `field`, `position`, `reason`) and `answer`
  (the fields of the answer, or null).
- **CLI-07** Exit codes:
  - `0`: success; for `check`, every judged case passed and the receiver
    answered after every case; for `decode`, a frame read with a right
    checksum, whatever its token, `NAK` and `DUH` included;
  - `1`: an internal fault of the program, or output `listen` cannot
    write;
  - `2`: wrong arguments, a port outside 1 to 65535 among them, or a port
    that cannot be opened;
  - `3`: a refused frame, a negative or unable acknowledgement (also a
    `NAK` to an earlier attempt followed by silence), a failed case, or a
    case after which the receiver stopped answering;
  - `4`: no answer or no connection, when nothing of code `3` happened;
  - `5`: a key is needed and none is found.
- **CLI-08** A key is never given on the command line. `dc09 key set NAME`
  stores it in the macOS keychain; the `security` command prompts for it,
  so the key is never an argument of a process. On macOS a key is read
  from the keychain, then from the environment variable `DC09_KEY_<NAME>`;
  on Linux and Windows from the environment variable. A missing key gives
  a message that names both places.
- **CLI-09** Every command and option has help text (`--help`); completion
  scripts are printed for bash, zsh and fish.

## 10. Cases of `check`

Each case sends frames and compares the answer with the answer the
receiver function (section 6) gives for the same frame, over TCP for the
frame the stream gives (RCV-11): the token, the
sequence, the receiver number, the prefix and the account; for an
encrypted answer also that it decrypts with the key and has a timestamp.
The pad and the time are not compared. No answer means: over UDP, no
datagram within the timeout; over TCP, no bytes within the timeout, or the
connection closed without bytes. Before each frame sent over UDP, a
datagram that came after its timeout is dropped, so that it is not read as
the answer to that frame. Each frame is built, and its answer expected,
at the moment it is sent, with the receiver's time as `check` knows it:
when a key is given, `check` sends the first frame of CHK-11 once before
the cases and takes the receiver's time from the `NAK`, so that CHK-10 is
judged by the receiver's clock too. After every case a valid `NULL` is
sent, over TCP on a new connection; if it is not acknowledged, the case
fails, judged or not. Cases that need a key of a length the user did not
give are "not run", with the lengths missing.

Judged by the standard:

- **CHK-01** Plain `SIA-DCS` test event: acknowledged (5.5.3.1, C.2.3.9).
- **CHK-02** Plain `ADM-CID` test event: acknowledged.
- **CHK-03** `NULL`, and `XNM` with an extended data block: acknowledged
  with sequence `0000` (5.5.2.1, C.2.3.14).
- **CHK-04** Test event with extended data blocks `M` and `V`:
  acknowledged (5.5.1.8, C.2.3.10, C.2.3.11).
- **CHK-05** Account of 16 hexadecimal digits with no receiver number and
  a prefix of six digits, then an account of three digits: each
  acknowledged (5.5.1.6, C.2.3.8).
- **CHK-06** Checksum and address, the account among it, in lower-case
  hexadecimal: acknowledged (5.4.7). An account of digits only has no
  letters to lower; the title of the case then says that only the
  checksum is in lower case.
- **CHK-07** Events with sequences `9999` and `0001`: each answer repeats
  its sequence (5.5.1.5, C.2.3.7).
- **CHK-08** Wrong checksum: no answer (5.6.2.2, C.2.3.5).
- **CHK-09** Token `ABC-XYZ`, which no protocol uses: `DUH` (5.5.3.3,
  5.6.2.3, C.2.3.6, C.2.3.15).
- **CHK-10** For each key length given, encrypted test event, `*NULL` and
  `*XNM`: `*ACK` (5.4, 5.5.2.1, 5.5.3.1, C.2.3.3, C.2.3.4).
- **CHK-11** Timestamp window: `check` first sends a frame 10 minutes
  behind and takes the receiver's time from the `NAK`. Relative to that
  time, frames 15 seconds ahead and 35 seconds behind get `*ACK`, frames
  25 seconds ahead and 45 seconds behind get `NAK` in the form of RCV-04.
  A `NAK` without the receiver's time, or with data, is a difference. The
  difference between the two clocks is printed, in text and in JSON
  (`clockDifferenceMs`, positive when the receiver is ahead), not judged
  (5.5.1.9, 5.5.3.2, 5.6.2.1, C.2.3.13).
- **CHK-12** Encrypted event with another key of the same length: no
  answer (5.6.2.4).

Not settled by the standard; "reported" with what happened, not judged:

- **CHK-13** A byte above 127 in the data block.
- **CHK-14** A frame ended by carriage return and line feed.
- **CHK-15** A length field that disagrees with the content.
- **CHK-16** An encrypted frame without a timestamp.
- **CHK-17** An encrypted frame sent again, unchanged, after it was
  acknowledged and within the window.
- **CHK-18** A plain event for an account that has a key.
- **CHK-19** Over TCP: two frames in one write, and one frame in two
  writes one second apart. Only the writes are controlled: TCP may join
  or split segments on the way.
- **CHK-20** Over UDP: a valid frame followed by 100 bytes in the same
  datagram, and a datagram of 8,192 bytes.

## 11. Probe

- **PRB-01** `probe` sends `NULL`, or `*NULL` when a key is given. It exits
  with `0` on an acknowledgement, or an `RSP`, that carries the right
  account, and otherwise with the code of CLI-07.
- **PRB-02** `probe` sends no event that a monitoring centre would show to
  an operator.

## 12. Test service

`dc09 serve PORT` is the receiver simulator of section C.1.1 of the
standard, run on a server: premises equipment (PE) in the field sends to
it, and the installer sees on one web page what arrived and how it was
answered. TCP connections to the DC-09 port follow RCV-11 to RCV-13.

- **SRV-01** One DC-09 port, over TCP and UDP, and one web page serve every
  visitor: `serve PORT`, the page on `--web-port` (8080) at `--web-host`
  (127.0.0.1).
- **SRV-02** A test reserves an account for one visitor: the PE's own
  account of 3 to 16 hexadecimal digits, or a free account of four decimal
  digits that the service chooses, so that a PE limited to Contact ID
  accounts can take it. While the test runs no other visitor gets the
  account. An account the service chose is not chosen again for 24 hours
  after its test (`--quarantine-hours`).
- **SRV-03** A test lasts 30 minutes (`--test-minutes`) or until its
  visitor ends it; then its account, its key and its results are deleted,
  within a minute after the time ends. Nothing is written to disk.
- **SRV-04** A frame for an account without a running test gets no answer
  and is not kept.
- **SRV-05** A frame for a reserved account is answered by the receiver of
  section 6 with the key of its test; plain events of the account are
  acknowledged too, as encryption is the visitor's choice. Each result
  reaches the page with a verdict in words and the frame as `listen`
  reports it in JSON, the pad of an encrypted frame included (section
  C.1.1); a test keeps its last 200 results (`--results`).
- **SRV-06** When the visitor asks for encryption, the service makes the
  key from the random source of the program: 128, 192 or 256 bits. The key
  is shown on the visitor's page only.
- **SRV-07** At most 1,000 tests run at once (`--tests`), and 3 from one
  address (`--tests-per-address`). One address starts at most 10 tests
  within an hour (`--starts-per-address`), so that it cannot take the free
  accounts into quarantine one after another.
- **SRV-08** A test is bound to its browser by the cookie `__Host-dc09`, 128
  random bits, with `Secure`, `HttpOnly` and `SameSite=Strict`. A request
  that starts or ends a test must carry the page's own `Origin`; another is
  refused with 403. A browser that holds a running test and starts again
  gets that test back, not a second one.
- **SRV-09** Every answer carries a `Content-Security-Policy` that begins
  with `default-src 'none'` and allows scripts and styles of the page's own
  address only, and `Cache-Control: no-store`. The page has no inline
  script, and its script shows the data of frames as text only.
- **SRV-10** Times reach the page in UTC; the page shows them by the clock
  of the visitor's computer.
- **SRV-11** With `--behind-proxy` a visitor's tests are counted under
  SRV-07 by the last address of `X-Forwarded-For`, which the proxy in front
  of the page writes; without it, by the address of the connection. The
  option is for a page whose port the proxy alone reaches.
- **SRV-12** The visitor sets on the page how the test answers (RCV-14),
  for every frame or the next N; the request must carry the cookie of the
  test and the page's own `Origin` (SRV-08), and the forced answer acts on
  this test only. Each result of a forced answer is marked as forced and
  not accepted, and says what the PE should do.
