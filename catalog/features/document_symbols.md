---
id: feature.document_symbols
title: Document symbols (outline)
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/providers_test.go
  - internal/server/handler_test.go
  - internal/server/utf16_output_test.go
  - internal/providers/fp_audit_v034_test.go
  - internal/providers/symbol_ranges_test.go
history:
  - date: 2026-01-10
    ref: "442fa69 (v0.1.0)"
    note: Initial document symbols for procedures (with parameter children)
      and public variables.
  - date: 2026-02-02
    ref: "d56cbfe (v0.2.0), vs-code-ssl-formatter#12"
    note: Hierarchical symbols added — region comment markers become
      Namespace containers holding the procedures and publics declared
      inside them; fixes the empty-outline report.
  - date: 2026-07-02
    ref: "issue #44"
    note: selectionRange now covers exactly the procedure name identifier,
      located from the declaration line's tokens.
  - date: 2026-08-28
    ref: "issue #184 (expression AST consumers)"
    note: >-
      Declared names now come from statement-based declaration resolution
      (parser.CollectDeclarations). A declaration written as a bare
      `:DECLARE` / `:PARAMETERS` with its names on the following lines
      previously produced no names at all, so every name it declared was
      invisible to this behavior. No change on the production corpus's
      default-on output; the names it recovers were simply missing before.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Parameter children now come from that declaration resolution too
      (the procedure's own parameter list still missed a bare
      `:PARAMETERS` with names on later lines), each ranged over its own
      name (A1). Nested regions nest, with each procedure listed once
      under its innermost region (A8); region selectionRanges cover the
      name. Stale "selectionRange starts at column 0" text removed.
  - date: 2026-10-13
    ref: "issue #307"
    note: >-
      Symbol ranges count UTF-16 code units (A9): they carried rune
      columns, one unit early per emoji before the name on its line.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      A procedure whose name is on the line after `:PROCEDURE` is found
      (A10). It had no symbol, hover or folding range, and go to
      definition on a call of it answered null.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A symbol's range takes in the statement that ends it (A11). A
      procedure's stopped at column 0 of its `:ENDPROC` line and a region's
      at column 0 of its closing marker, so the ending statement lay outside
      the symbol it ends, and a caret on it was in no symbol. Folding ranges
      count lines and did not change.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A dotted procedure name is written whole (`:PROCEDURE A.B`, which
      the SSL runner compiles): the outline selected `:PR`, the length of
      the name from the line's start, and the syntax tree named the
      procedure `A`. Raised by an independent checker.
issues: ["#44"]
---

## Behavior

Serves `textDocument/documentSymbol` with a hierarchical symbol tree:

- Every `:PROCEDURE` MUST appear as a symbol of kind Function (12), with its
  `:PARAMETERS` names as child symbols of kind Variable (13), each ranged
  over its own name — whether the names follow the keyword or sit on the
  following lines. Procedures with no parameters still appear, with no
  children.
- Every `:PUBLIC` declaration MUST produce one Variable (13) symbol per
  declared name (`:PUBLIC a, b;` yields two symbols).
- `/* region Name;` ... `/* endregion;` comment markers MUST produce a
  Namespace (3) symbol containing the procedure and public-variable symbols
  declared inside the region; a symbol after the `endregion` marker is a
  sibling, not a child. An unclosed region extends to end of file. Regions
  nest: a region inside another is that region's child, and every symbol
  appears exactly once, under its innermost containing region.
- Each symbol MUST carry a full `range` (declaration through its end) and
  a `selectionRange`. A procedure's range runs through the `;` of its
  `:ENDPROC`, or through the keyword while the `;` is not typed; a
  region's through the `;` of its `/* endregion;` marker. A procedure
  with no `:ENDPROC` yet, and a region not closed, run to the end of the
  text. The `selectionRange` covers only the
  symbol name — never surrounding keywords, whitespace, or punctuation
  (a region's name inside its marker comment; the `region` keyword for an
  unnamed region).
- Symbols of the same kind MUST follow file order, never alphabetical
  order. At each level, procedures and public variables are listed before
  the region containers.
- Local `:DECLARE` variables and `:CLASS` blocks MUST NOT be emitted as
  symbols — the outline stays signal-dense.
- An empty or symbol-free document returns an empty result, not an error.
- `range` and `selectionRange` count characters in UTF-16 code units,
  the encoding the server advertises, so a character outside the Basic
  Multilingual Plane earlier on the line cannot shift them (issue #307).

## Acceptance

- A1: Given a document with `:PROCEDURE MyProc;` and `:PARAMETERS sA, nB;` (or a bare `:PARAMETERS` with `sA,` and `nB;` on the following lines), when document symbols are requested, then a Function symbol is returned for the procedure with exactly the children `sA` and `nB`, kind Variable, each selectionRange covering that name.
- A2: Given `:PUBLIC gVar1, gVar2;`, when symbols are requested, then two separate Variable symbols are returned, one per declared name.
- A3: Given procedures wrapped in `/* region Helpers;` ... `/* endregion;`, when symbols are requested, then a Namespace symbol `Helpers` contains those procedures as children, and a procedure outside the markers is a top-level sibling, not a child.
- A4: Given a procedure declaration, when symbols are requested, then `selectionRange` covers exactly the procedure name — not the `:PROCEDURE` keyword, whitespace, or the trailing semicolon.
- A5: Given two procedures in reverse-alphabetical file order, when symbols are requested, then the results follow file order, not alphabetical order.
- A6: Given a procedure containing only `:DECLARE` locals, when symbols are requested, then those locals do NOT appear as symbols at any level.
- A7: Given an empty document, when symbols are requested, then the result is empty and the server does not error.
- A8: Given `/* region Outer;` containing `/* region Inner;` that contains a procedure, when symbols are requested, then Inner is a child of Outer, the procedure appears exactly once (under Inner), and each region's selectionRange covers exactly its name.
- A9: Given `:PUBLIC sTarget;` preceded on its line by a comment holding an emoji (one character, two UTF-16 code units), when symbols are requested, then the symbol's `selectionRange` starts and ends at the name's UTF-16 offsets (issue #307).
- A10: Given `:PROCEDURE` with `Split;` on the next line, when symbols are requested, then the procedure `Split` is returned with its parameters and its `selectionRange` on the name; given `:PROCEDURE` followed by a line that is a statement (`nA := 1;`), then no symbol is made of it.
- A11: Given procedures on lines of their own, several on one line, indented, with the name on the line after `:PROCEDURE`, in a class file and inside a `/* region` pair, with LF or CR LF line ends and with `😀` earlier on the ending line, when symbols are requested, then each procedure's `range` ends just after the `;` of its own `:ENDPROC` and the region's just after its `/* endregion;`; an `:ENDPROC` with no `;` yet ends the range after the keyword; a procedure with no `:ENDPROC` yet and a region not closed end at the end of the text; and the folding ranges of the same text are the lines they were.

## Rationale

An outline restricted to procedures, publics, and regions matches how SSL
scripts are actually navigated: procedures are the unit of work, publics are
the file's surface, and regions are the author's own grouping (d56cbfe,
extension issue #12 — the original outline shipped flat and users asked for
their region structure back). Locals are excluded deliberately; a 2,000-line
script with hundreds of `:DECLARE`s would drown the ten procedures the user
actually jumps between. File order (not alphabetical) is what breadcrumbs
and Ctrl+Shift+O expect. Name-only selection ranges are the LSP contract for
rename/highlight anchoring (issue #44).

## Known gaps

- Region containers are appended after ungrouped symbols instead of being
  interleaved at their file position, so the top level is grouped-by-kind
  rather than strictly position-sorted. Editors that re-sort by range hide
  this; entry keeps per-kind file order normative (A5) and leaves top-level
  interleaving unspecified.
