# 0001. Decisions are recorded here

- Status: accepted
- Date: 2026-12-11

## Context

The reasons for the language, the libraries, the structure and the checks
are needed by whoever changes them later, and are lost in commit messages.

## Options

- Commit messages and pull requests only: the result is lost among them.
- A section of the README: one file grows without limit and keeps no
  history of what replaced what.
- One file per decision in the MADR form (<https://adr.github.io/madr/>).

## Decision

Every decision that is costly to undo is a file
`docs/decisions/NNNN-name.md`: context, options, decision, consequences,
status. An accepted record is not edited, except its status line: a new
decision is a new record with the line "Replaces NNNN", and the old one
gets the status `superseded`.

## Consequences

A change of a dependency, of the structure or of the checks brings its
record in the same pull request.
