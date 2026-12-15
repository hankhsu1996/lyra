# A piece of source is named by its lowering

Status: Accepted, 2026-12-15. Replaces the first choice and the second consequence of
[a-place-in-the-source-is-the-front-ends](a-place-in-the-source-is-the-front-ends.md); its other
choices stand.

## Requirement

A unit whose meaning did not change is not compiled again
([`north_star.md`](../architecture/north_star.md)), so what a later build finds a kept result by has
to hold every fact that result depends on and nothing else. Every form past the front end says where
in the source each of its constructs came from, and the front end's own value for that is an offset
into the text, which every edit above it moves: held in a construct, it makes the construct's
meaning change when a comment is added three lines up. The front end alone can still say where a
piece lies and how the text came to be there, so a message is shown through it, as before.

## Choice

- **A construct names its piece of source by an id its lowering gives it**: the declaration that
  owns the piece, known by where the front end says it is declared, and the piece's number within
  that owner. A lowering numbers one span once however many times it meets it, so one text lowered
  with different structure around it is numbered alike, and an edit outside an owner renumbers
  nothing inside it. This is the shape of rustc's `HirId`, an owner and a number local to it.
- **The front end's value is held once, in the lowering's table of where each piece lies.** The
  table is compared where two lowerings could be one body, and read only to show a message or to
  state where a design's own report was called (LRM 20.10).
- **A message stands at an id until it is shown, and holds the table that reads it.** It becomes a
  span only at the renderer, so a message kept from one build can be shown in another against that
  build's table.

## Alternatives turned down

- **The front end's value in each construct** (the replaced record). It fails the requirement: the
  premise is that a place is written into nothing kept across runs, and a kept result's key is
  exactly such a thing.
- **An offset from the owner's start**, as rustc hashes a span relative to its parent. It fails the
  requirement inside an owner: a comment added within a module moves every later offset of that
  module. The premise is that the owner is small, which a module is not.
- **Turning the id into a span when a message is raised.** It fails a kept message: the span is the
  raising build's, and a later build would have to turn it back into an id to keep it.

## Consequences across layers

- HIR, MIR and LIR hold ids and no span ([`hir.md`](../architecture/hir.md) invariant 12,
  [`mir.md`](../architecture/mir.md), [`lir.md`](../architecture/lir.md)).
- Work outside every lowering that reports a place -- reading the project file, checking the
  design's tops -- numbers what it reports in a table of its own.
- How a sink keeps a message and counts two as one is
  [`compiler_overview.md`](../architecture/compiler_overview.md)'s.
