# 0010. A test service with one web page

- Status: accepted
- Date: 2026-12-16

## Context

A PE in the field, often on a mobile network, cannot reach the laptop of
its installer, so `listen` on that laptop cannot test it. Section C.1.1 of
the standard describes a receiver simulator for testing a PE. Many
installers may test at once, and none may see or disturb another's test.

## Options

- `listen` on a server, its output read over ssh: only the owner of the
  server sees it.
- A port for each visitor: every port of the range is open, and a scan of
  them shows which tests run.
- One port for all, and the account of a frame as the test it belongs to,
  reserved for one visitor at a time, with a web page for each visitor.

## Decision

One DC-09 port and one page (`dc09 serve`, SPECIFICATION.md, section 12).
An account is reserved for one visitor in one transaction of software
transactional memory (stm); frames of other accounts get no answer. The
page is served by warp through wai, with http-types for its codes and
headers; it is one HTML file, one style sheet and one script, so that a
policy can forbid inline script. The receiver, the decoder and the JSON
of frames are those of `listen`.

## Consequences

- Four libraries more: stm, warp, wai and http-types, and what warp needs.
- The pure core does not change; the service is one more shell around it.
  The shell grows by three modules with input and output: `DC09.Session`
  keeps the tests, `DC09.Service` answers their frames and `DC09.Web`
  serves the page.
- An account and a key are a test's only binding to its visitor: a plain
  frame with a guessed account can reach a test. The page shows the
  sender's address of every frame.
- The page needs HTTPS on a server, because the cookie is `Secure`.
