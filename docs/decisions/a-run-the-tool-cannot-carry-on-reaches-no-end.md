# A run the tool cannot carry on reaches no end

Status: Accepted, 2026-12-15. Narrows
[run-time-failure-is-not-an-outcome](run-time-failure-is-not-an-outcome.md).

## Requirement

What a simulation owes at its end -- every `final` procedure (LRM 9.2.3), the coverage database (LRM
19.9), the callback a foreign tool registered for the end -- is owed when the simulation ends as the
language defines it, at an explicit or implicit call of `$finish` (LRM 9.2.3). A design's run-time
error that Lyra reports as `$fatal` ends it so (LRM 20.10). A legal design that Lyra cannot carry on
does not: an operation the standard gives a meaning Lyra does not yet carry out, a bound of Lyra's
own such as a constraint solver's memory, or a time slot that never settles, which the standard
carries on for ever, calling it a deadlock and a hang rather than an error (LRM 9.2.2.1, 12.7.6). A
`final` procedure run there reads a state the standard would have taken further, and a coverage
database written there records a run that never finished.

## Choice

- **A limit of the tool met running the design ends the run as Lyra's own inconsistency does**: it
  is reported where it was met, no `final` procedure runs, nothing owed at the end is done, and the
  run exits failing. One met inside a `final` procedure, or while the end's work is done, stops what
  is left of it. One met answering a request of foreign code is that request's error (LRM 38.2), and
  the run goes on.
- **A design's run-time error still ends as `$fatal`**, through the one tail every ending the
  language defines walks.
- **The raise says which of the two it is**, since only the code that refuses knows whether the
  standard makes the request an error or gives it a meaning Lyra does not carry out; nothing that
  catches it can tell from the message.

## Alternatives turned down

- **Every ending walks the tail, a limit of the tool included**, as the record this narrows read. It
  fails the requirement: the run reached no end LRM 9.2.3 names, so the tail runs design code at a
  point the standard never reaches. The premise was that a limit and a design's error lead to the
  same place, which holds for who acts on each and not for whether the simulation ended.
- **Telling the two apart where the error is caught**, by the operation that raised it or by its
  text. It fails because the catching frame sees neither the request nor the clause that rules on
  it; the decision would be made where the information is not.

## Consequences across layers

- [`scheduling.md`](../architecture/scheduling.md), under How a run ends, states which endings run
  the tail.
- The project's error policy (`CLAUDE.md`) names how a limit of the tool is raised.
