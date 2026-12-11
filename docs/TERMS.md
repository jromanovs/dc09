# Terms

One word for one thing, in code, tests and documents. The standard's
abbreviation is given where it differs.

- **Transmitter**: the alarm panel or communicator that sends frames
  (premises equipment, PE). In code: `Transmitter`.
- **Receiver**: the program in the monitoring centre that receives frames
  and answers them (central station receiver, CSR). In code: `Receiver`.
- **Frame**: one message on the wire, from the line feed to the carriage
  return. In code: `Frame`.
- **Message**: what a frame carries: an event, a supervision message or an
  answer.
- **Event**: an alarm or status report from a site, such as a fire alarm
  or a test report. Not used for anything else.
- **Test report**: an event that says the transmitter works, shown to no
  operator as an alarm; `dc09 check` sends only these.
- **Token**: the quoted word after the length that names the kind of
  message, such as `SIA-DCS` or `ACK`. Marked with `*` when the frame is
  encrypted.
- **Sequence**: the four-digit number of a message. An answer repeats it,
  except a negative acknowledgement.
- **Account**: the hexadecimal number of the site, after `#`.
- **Prefix**: the hexadecimal number after `L`; `L0` when not used.
- **Receiver number**: the optional hexadecimal number after `R`.
- **Data block**: the first bracketed part, with the account and the event.
- **Extended data block**: a further bracketed part that starts with a
  letter, such as `[M...]` for the MAC address or `[N...]` for another
  network address.
- **Pad**: the random bytes at the start of an encrypted data block, ended
  by `|`.
- **Timestamp**: the UTC time when the frame was queued,
  `_HH:MM:SS,MM-DD-YYYY`.
- **Window**: how far the timestamp of an encrypted frame may be from the
  receiver's clock; a setting, 20 seconds ahead and 40 seconds behind
  unless set (TIM-02).
- **Supervision message**: `NULL` or `XNM`, sent to show the link works.
- **Answer**: what the receiver sends back for a frame. A receiver may
  also give no answer.
- **Acknowledgement**: `ACK`, the frame was accepted.
- **Negative acknowledgement**: `NAK`, the timestamp was out of the window;
  carries the receiver's time.
- **Unable acknowledgement**: `DUH`, the receiver read the frame and cannot
  process it.
- **Refusal**: the value the decoder gives instead of a frame, with the
  field and the position. Used only for the library, never for an answer.
- **Input**: what the transmitter function reacts to: a new message, an
  answer or a timeout.
- **Attempt**: one sending of a frame; the first sending is the first
  attempt.
- **Case**: one test of `check`: frames sent, answer expected, answer
  received.
- **Verdict**: the result of a case: passed, failed, reported (the
  standard does not settle it, so nothing is judged), or not run (a key
  of the length needed was not given).
- **Probe**: one supervision message sent by `dc09 probe` for a monitoring
  system.
