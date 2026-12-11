# Terms

One word for one thing, in code, tests and documents. The standard's
abbreviation is given where it differs.

- **Transmitter**: the alarm panel or communicator that sends events
  (premises equipment, PE). In code: `Transmitter`.
- **Receiver**: the program in the monitoring centre that receives frames
  and answers them (central station receiver, CSR). In code: `Receiver`.
- **Frame**: one message on the wire, from the line feed to the carriage
  return. In code: `Frame`.
- **Token**: the quoted word after the length that names the message kind,
  such as `SIA-DCS` or `ACK`. Marked with `*` when the frame is encrypted.
- **Sequence**: the four-digit number of a message; the answer repeats it.
- **Account**: the hexadecimal number of the site, after `#`.
- **Prefix**: the hexadecimal number after `L`; `L0` when not used.
- **Receiver number**: the optional hexadecimal number after `R`.
- **Data block**: the first bracketed part, with the account and the event.
- **Extended data block**: a further bracketed part that starts with a
  letter, such as `[M...]` for a hardware address.
- **Pad**: the random bytes at the start of an encrypted data block, ended
  by `|`.
- **Timestamp**: the UTC time when the frame was queued, `_HH:MM:SS,MM-DD-YYYY`.
- **Window**: how far a timestamp may be from the receiver's clock: 20
  seconds ahead, 40 seconds behind.
- **Supervision message**: `NULL` or `XNM`, sent to show the link works.
- **Acknowledgement**: `ACK`, the frame was accepted.
- **Negative acknowledgement**: `NAK`, the timestamp was out of the window;
  carries the receiver's time.
- **Refusal**: two meanings kept apart. On the wire: `DUH`, the receiver
  read the frame and cannot process it. In the library: `Refusal`, the
  value the decoder gives instead of a frame, with the field and position.
- **Answer**: what the receiver sends back for a frame, or no answer.
- **Case**: one test of `check`: frames sent, answer expected, answer
  received.
- **Verdict**: the result of a case: passed, failed, or reported (not
  judged, because the standard does not settle it).
- **Probe**: one supervision message sent by `dc09 probe` for a monitoring
  system.
