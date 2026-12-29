# Messages

The rules for any text Lyra prints for a user to read: a diagnostic at compile time, a report while
a design runs, a refusal of the command line. A message is one more line of the stream the front end
writes, in the same form, so a reader takes in every line the same way without knowing which part of
the tool wrote it. The front end's form is clang's, and rustc, Swift and Go write theirs the same
way.

## The line

A line opens with where it is about, when it is about a place, and then one of three words:

```
t.sv:4:5: error: 'randsequence' is not yet supported
t.sv:3:3: error: the size given to a dynamic array's new[] is negative
note: in 'Test' at time 0ns
```

- `error:`, `warning:` or `note:`. A failure of Lyra's own, compiling or running a design, opens
  with `internal error:` after the first word. Nothing else is printed before the message: no tool
  name, no bracketed label, no `fatal:` for a report of Lyra's own. `fatal error:` opens only the
  front end's lines, the one saying the error limit was reached among them.
- A warning of the design at compile time ends with the option that sets its level, `[-W<name>]`, as
  clang's do, so its reader can turn it off or make it an error without looking the name up.
- A report made while a design runs is placed at the statement that failed, and one raised inside
  the tool's own text -- the library classes of LRM 15, the coverage library -- at the design's call
  that reached it. A report the run makes for no operation of the design says so where it is made,
  and is placed where the running process is written. Which scope and what time are context, so they
  are a note of their own: the scope a report the design's code makes is written in (LRM 20.10), and
  the scope of the running process for a failure the tool raises.
- A time of the run is written as a count with its unit beside it, `301000ps`, so its reader needs
  no knowledge of the design's precision and can give it back to the run as it stands, to
  `+lyra+dump+window` among others. The unit is the one the precision is stated in, for every time
  once the design is built, so two times compare by their digits, as C++ writes a duration.
- The line a design's own severity task prints (`$info`, `$warning`, `$error`, `$fatal`, and an
  assertion's default report) uses the severity that task names (LRM 20.10), since the line is the
  design's. A severity task in the tool's own text makes a report of the tool's, which opens with
  one of the three words.

## The text

- **Lowercase first letter and no final period.** The text continues the `file:line:col: error:`
  that the printer puts in front of it, so it is not the start of a sentence. A first word that is
  an acronym keeps its capitals (`DPI-C`, `PATH`).
- **One sentence.** A second part follows a semicolon. No colon inside the text: the line already
  holds two.
- **It says what is wrong, and only that.** What the user can do about it is a note, written as an
  instruction: `note: name one with '--cxx'`.
- **The user's own names in single quotes**: an identifier, a keyword, an option, a file path. Text
  a system call or another program returned goes in parentheses.
- **The user's words.** Words of the language, as the standard uses them, and words of Lyra's
  command line. Never a word for how Lyra works inside -- lowering, a closure, the front end.
- **No clause number of the standard.** The rule is said in words; the number belongs in the comment
  beside the code that implements it.
- **Something Lyra does not carry out yet says so in one form**:
  `'randsequence' is not yet supported`. It names the construct, and never tells the reader that
  correct code is wrong. The sentence is written whole where it is raised, a test says each one, and
  nothing else -- a mistake of the design, a failure of the compiler's own -- says it.

## How a report is built

- **A report's kind is its code's, and one table states it.** Each code is one row of that table,
  naming the kind of line it makes -- an error in the design, something not yet supported, a failure
  of the command line or the machine, a failure of the compiler's own, a warning -- and nothing else
  states a code's kind, so a site never chooses the opening word itself. A code's spelling begins
  with its kind, so the site that raises it reads which kind of line it makes, and the table's row
  agrees with that spelling. A warning's row also gives the name its level is set by, and no other
  row has one.
- **What a compile-time warning is told as is its reader's to say.** The code gives the default, and
  whatever sets the level of a warning the front end finds sets that of Lyra's too
  ([project_model.md](architecture/project_model.md)): hidden, a warning, or an error that fails the
  build and counts as one. So nothing decides from a code alone whether a build may go on or how
  many warnings it gave; both are read off what each report was told as.
- **Building a report cannot fail.** Its text is a format checked when Lyra is built and its kind is
  the table's, so code that is reporting one failure never fails again while doing it, and every
  code has its row, since a code without one would be a lookup failing in front of the user.
- **A failure that ends the work and a report that lets it go on are one report, made two ways.**
  Work that cannot continue answers its report as the failed arm of what it returns, and a report
  made while the work continues, a warning, is a value handed to whoever collects them. Both are
  built by the same construction from the same code and text.
- **A report the compiler makes is told once, however many times the work finds it.** One text is
  lowered once for each of several parameter values and finds the same thing each time, so the one
  place the compiler's stages report to passes over a report equal to one it already holds, an error
  as much as a warning, as rustc's diagnostic context does. What found a report still records it,
  since a result kept and used again tells what it told when it was made.
- **A report made while a design runs is told every time the run makes it.** The standard asks for
  one each time an operation meets its condition -- a read of an associative array with no such
  entry, a write past a bounded queue's end, a `unique` violation -- and each time a severity task
  is called, so a loop reaching one read makes as many reports as it reads. A run whose command line
  says `+lyra+warning+repeat+limit=<count>` writes each warning of the tool's at most that many
  times; a note under the last one written says it is not shown again, and a note as the run ends
  says how many were not shown at how many places. A warning is one by its first line -- its place,
  its word and its text -- and its context note is not part of that, since the time differs every
  time. The limit reaches nothing else: an error, a warning about no place, a design's own severity
  task and a line saying what the run did are written every time, and what the run does and how it
  ends are what they are without it.
- **A warning about how the tool carries out a statement, and not about what one execution met, is
  told once for its place.** The standard asks for no such report, and the second would tell the
  reader nothing the first did not: that a `randomize` cannot give its solutions equal chances holds
  of the call however often it runs.
- **A report carries no classification nothing reads.** A field beside the code and its kind is
  added together with what reads it, since one nobody reads is an answer nothing keeps true.

## What the build checks

A message's text is written where it is reported, as a literal format, and that literal is checked
when Lyra is built: a first letter that is not lowercase (unless the first word is an acronym), a
final period, a colon followed by a space, a second sentence, a line break, a backtick or a double
quote, a contraction, a clause number, a word for Lyra's insides, and every spelling of a gap but
the one above. Text formatted into it -- a name, a path, a system's own words -- is not checked,
which is why the literal says where it goes.

The body of an internal error is outside these rules. It is written for whoever fixes Lyra, and a
note after it tells the user to report it.
