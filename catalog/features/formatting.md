---
id: feature.formatting
title: Document and range formatting
kind: feature
status: active
authority: tool
schema_ref: null
config:
  - ssl.format.indentStyle
  - ssl.format.indentSize
  - ssl.format.maxLineLength
  - ssl.format.operatorSpacing
  - ssl.format.commaSpacing
  - ssl.format.semicolonEnforcement
  - ssl.format.blankLinesBetweenProcs
  - ssl.format.blankLineBetweenBlocks
  - ssl.format.trimTrailingWhitespace
  - ssl.format.maxConsecutiveBlankLines
  - ssl.format.builtinFunctionCase
  - ssl.format.sql.enabled
  - ssl.format.sql.style
  - ssl.format.sql.keywordCase
  - ssl.format.sql.identifierCase
  - ssl.format.sql.indentSize
  - ssl.format.sql.maxLineLength
  - ssl.format.sql.detectSQLStrings
tests:
  - internal/providers/stranded_closer_test.go
  - internal/providers/formatting_test.go
  - internal/providers/formatting_qa036_test.go
  - internal/providers/formatting_range_pasted_test.go
  - internal/providers/formatting_sql_variable_test.go
  - internal/providers/sql_detection_shape_test.go
  - internal/providers/sql_formatter_test.go
  - internal/server/server_test.go
  - internal/server/handler_test.go
  - cmd/starlims-lsp/format_test.go
  - internal/server/utf16_output_test.go
  - internal/providers/formatting_range_depth_test.go
history:
  - date: 2026-01-10
    ref: "442fa69 (v0.1.0)"
    note: Initial token-based formatter with full-document and range
      formatting and embedded SQL formatting (four SQL styles).
  - date: 2026-02-02
    ref: "ee0abfd (v0.2.0)"
    note: SQL string detection added — standalone SQL-looking strings are
      formatted too when ssl.format.sql.detectSQLStrings is on.
  - date: 2026-04-30
    ref: "49fc459 (PR #4, v0.5.0)"
    note: Post-format passes (trailing-whitespace trim, blank-line cap,
      sibling-block blank lines, built-in casing) layered on the token
      formatter as configurable options.
  - date: 2026-07-23
    ref: "issue #102"
    note: >-
      LF-only output documented (schema files.line_endings); scope
      boundary recorded in DECISIONS.md D11; SQL layout authority
      delegated to sql-canonical-compact-reference.md via
      fmt.sql_in_strings.
  - date: 2026-07-22
    ref: "issue #87"
    note: >-
      Unterminated final string literals make the document unformattable:
      both requests return no edits instead of appending a stray
      semicolon on every pass.
  - date: 2026-07-22
    ref: "issues #84/#104"
    note: >-
      SQL-mode data sources (plain SQL, or builder directives followed by
      SQL) are excluded from formatting: the SSL formatter injected
      semicolons into SQL and re-cased bind variables. Formatting them
      with the SQL engine is deferred until the SQL lexer understands
      Oracle-style :bind variables.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      The CLI's SQL-mode passthrough is gated to data sources (.ds/.ds.txt
      paths, or the new --format --ds flag), matching D15: the classifier
      defaults marker-free content to SQL, so an ordinary script with no
      colon keyword and no `:=` used to pass through unformatted (A11).
      ssl.format.sql.identifierCase added to config.
  - date: 2026-10-13
    ref: "issue #307"
    note: >-
      The full-document edit ends at the last line's length in UTF-16
      code units (A12). It used the byte length, an overshoot
      clients clamped to the line end.
  - date: 2026-10-13
    ref: "issues #255/#258"
    note: >-
      Range formatting lexes the whole document and widens the range so
      no multi-line string, comment, code block or region body is cut by
      a boundary (A11): formatting one line from inside a multi-line
      comment appended a ';' that ended the comment early. The pass
      subset range formatting applies is now stated.
  - date: 2026-10-13
    ref: "issue #311"
    note: >-
      A6 is now guaranteed by construction: a document is formatted until
      its output formats to itself (at most three passes; five since bracket
      alignment, which can settle one nesting level per pass), and when no
      fixed point is reached the formatter declines, leaving the text
      unchanged. Fuzzing had found malformed shapes the formatter kept
      rewriting; well-formed input is unaffected (corpus output
      byte-identical).
  - date: 2026-10-13
    ref: "issue #325"
    note: >-
      Range formatting widens the range to whole statements, so one line
      of a multi-line statement no longer gains a ';', loses its
      continuation indent, or has a leading `:Member` re-lexed as a
      keyword; the interior lines of a multi-line string, comment, region
      body or code block keep their text when the base indent is
      re-applied; the width budgets are narrowed by the base indent so
      reflowed SQL packs as in a full format; and a range whose
      formatting never converges is declined like a document (A14). On
      the production corpus, range-formatting each line of formatted
      output changed 5,032 lines in a 577-file sample before, and none
      across all 4,620 scripts after.
  - date: 2026-11-25
    ref: "issue #375"
    note: >-
      A range on a line whose bracket is never closed is answered for
      that statement only. The bracket used to count as open past the
      statement's ';', so the range widened to the end of the file and
      the answer pushed every later line in under the bracket
      (fmt.indent_style).
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Range formatting starts from the range's block depth in the
      document (A16). Lines that close a block opened above the range,
      and the lines after it, were pushed in to the first line's
      indentation. Of 36,960 random ranges of formatted corpus code,
      4,084 changed before and 2 after.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      `ssl.format.sql.detectSQLStrings` is off by default (A17). A message
      that starts with a SQL verb cannot be told from a query by its
      shape, and one taken for a query came back as text the user reads,
      changed: `InfoMes("Select Sample, Test, Result from the grid and
      click Export to send them to the customer by e-mail today")` was
      split over five lines with `AND`, `TO` and `BY` upper-cased and
      `e-mail` written `e - mail`. A string a SQL function takes is
      formatted as before; a query held in a variable is formatted when
      the setting is turned on.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      Two mends. A comment's line breaks are layout: in a file with CR LF
      line endings a comment over several lines kept its CR, so the output
      had both kinds (A10 now says where a CR may stay: inside a string
      literal or a region body, which hold a value). And a selection that
      ends at the start of a line ends with the line before it (A18):
      selecting whole lines sends that, and the line after them was
      formatted too.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Four changes. Formatting no longer cuts a call chain in two where
      the member on the continued line is named like a keyword (A19):
      `nPick := oRandom` / `:Next(10);` came back as two statements. With
      detection on, a string must read as a statement throughout, and not
      only start like one (A20). By default a query held in a variable
      that is used for nothing but a SQL function is formatted (A21; A17
      said every string in a variable is left alone, and now excepts
      this one). And Format Selection indents code pasted into a block
      flush left (A16): the first line kept its place whatever it was, so
      a pasted body stayed at the margin. A first line that is indented
      as its block asks for, or more, is laid out exactly as before, and
      so is a line in a block whose other statements are flush left too.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      With operator spacing off, a code block keeps the spacing around
      its operators as written, as a statement does (A22). It took the
      spaces out, and `{|x| x .AND. a}` became `{|x| x.AND.a}`, which SSL
      reads as one name.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A document that formats to itself gets no edit from the server. It
      got a whole-document edit of the same text, which the client
      applied as a change and sent back, to be checked again: 151 ms and
      382 KB for nothing at 16,000 lines. Found by the speed checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A comment that moves to the end of its line is laid out as the space it
      was where it stood: `a - /*c;-b` became `a--b` (a decrement, 4 became 3
      in the SSL runner), and `-b /*c;.OR.` glued the operator. Of 1,122 places
      a comment was put in 34 statements, 31 changed what the runner did; 1
      does now, `a //*c; -b`, where the runner reads `//` as a line comment
      the server does not know. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A number written with an exponent (`1e-6`, `9E+1`, `.5e-1`) keeps its
      sign glued, in a statement, in a code block and where a line is wrapped:
      `1e - 6` is no number to the SSL runner. A `:LABEL` name keeps its spaces
      and tabs as written: Branch() matches the label text exactly, and the
      runner failed `Branch("LABEL  SKIP")` once the label had one space.
      Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Formatting put a `;` after a prefix `--`/`++` whose operand is on the
      next line (`nTotal + --`), and code that ran (12) failed ("Expected
      expression, found ;"). A prefix one now takes no `;`. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Formatting indented a `:ENDREGION` written at the start of its line, and
      the SSL runner's GetRegion returns that indentation as the region's last
      text, so a comparison that was true became false. The line before the
      closer is now the body's, kept as written, also when a range holds only
      that line. A label's text kept its spaces but not its line breaks or the
      space before its `;`: `:LABEL` then `SKIP;` was indented out of matching
      its Branch(), and `:LABEL SKIP ;`, which does not compile, was made to
      run. Both stay as written. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A comment between a :LABEL name and its `;` (`:LABEL  L1/*c;;`) was moved
      to the line end, which left `:LABEL  L1 ;`, a label that does not compile.
      A comment inside a :LABEL statement now stays where it stands, and the
      SSL runner gives the same result after formatting. Raised by an
      independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A comment before the `;` of a :REGION or :ENDREGION moved after it, and
      became the region's text: GetRegion returned it. It stays where it is. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A keyword's operand starting the next line with .T., .F. or NIL
      (`:RETURN ⏎ .F.;`) got a `;` after the keyword, since the lexer gives
      those values as keywords: `:RETURN` returned nothing (the SSL runner:
      True before, '' after) and `:IF` no longer compiled. They are values
      now. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      `nil` in a label's text (`:LABEL retry nil;`) was uppercased as the
      value NIL, and the Branch() to it no longer compiled (the SSL runner:
      "Bad label content"). Every word of a label's text is kept as written
      now. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A mashed label's text (`:LABELRETRY  LOOP;`) had its spaces closed up,
      and the Branch() to it no longer compiled (the SSL runner: "Bad label
      content"); it is kept as written now, as a spaced label's is. Raised by
      an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      Formatting an SSL data source keeps the case of a lowercase
      `:parameters` that in capitals the builder would take and refuse:
      RunDS gave 2 before and "No default value" after. Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A region opened and closed on one line keeps the line whole, an
      empty one included: the text between is its body, which GetRegion
      returns (the SSL runner: "[]" before, "[\t]" once split). No space
      is written between a body and its :ENDREGION. Raised by an
      independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A :BEGININLINECODE body was formatted as code: indented, given `;`,
      its closer indented, which changed what GetInlineCode returns and
      what ExecUdf of it runs (the SSL runner: "abc", then ""). The body
      is written as a :REGION body is now. Raised by an independent
      checker; the request from the third pass.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Pass 41: an inline-code body ends at the first `:ENDINLINECODE` with
      its `;`, as the compiler ends it. A `/* ... */` line or a `:REGION`
      in the body read past the closer and indented the code after it, a
      body on the header's line got a line break, and a body line
      `:ENDINLINECODE` was given a `;` that stopped the script compiling.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Pass 42: Format Selection on the first line of a `:LABEL` whose text
      goes on to the next line wrote `:LABEL A;`; the range now takes in
      the label's whole text, as Format Document keeps it.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A comment in an SSL data source's :PARAMETERS list (`Min(10,
      /* rows per page; 25),` with a parameter on the next line) was
      moved out of its bracket to the end of the line, after the
      list's comma; its `;` then cut the list, and RunDS failed with
      "No default value for one or more parameters" where it had
      given [10, "A"] (the SSL runner). A comment in the list the
      builder reads now stays where it stands, in Format Document
      and Format Selection.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-fifth pass (C12): a comment kept where it stands in a
      data source's :PARAMETERS list lost the space before it on one
      pass and got it back from comma spacing on the next, so the
      format never settled and the whole document was left
      unformatted (`--format --check` said it was formatted). Such a
      comment is set off by one space from the code before it now.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-seventh pass (C14): an empty inline-code body whose name
      stands on the line after :BEGININLINECODE
      (`:BEGININLINECODE\nCalc;:ENDINLINECODE;`) was given a line
      break, which GetInlineCode returned ("" before, "\n" after);
      it stays empty.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-eighth pass (C15): a range under a :REGION or
      :BEGININLINECODE head indented past its level gave the
      closer's line the head's indentation, which GetRegion returned
      ("[abc]", then "[abc\n\t]"); the closer's line is the body's
      and kept. A label's text that goes on to the next line lost
      the space before the line break to trailing-space trimming (3,
      then "Bad label content"). `:REGION R1 /* c */ ;`, whose `;`
      the comment takes, got a second `;` and its text indented as
      code (5, then "Variable [abc] is undefined!"); the text is
      left as written.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-ninth pass (C16): a dotted name in a code block on one
      line (`{|n.val| n.val * 2}`) was split at its dot, and the
      runner then failed ("Unexpected character '.'", 42 before). `o
      :Label`, a member the runner reads (21), was written `o
      :LABEL`, a label to the compiler. An inline-code head whose
      `;` a comment took (`:BEGININLINECODE I1 /* c */;`) was given
      a second `;` and its text indented as code; it stays as
      written.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fiftieth pass (C17): `o :Region` and `o :Procedure`, members
      the SSL runner reads (21), were read as a region or a
      procedure, and the statement was cut in two ("Expected ),
      found ;"); after a value on its line they are members in any
      case, as `o :Label` is. An inline-code head with a comment
      before the name had its text indented and given `;`; it stays
      as written.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fifty-second pass (C19): A19 is read by the lexer, from what
      follows the word, and the formatter's own rereading is gone:
      `x := o` then `:Default;`, `:Return;` or `:Default (21);`
      stays one statement, as the SSL runner runs it.
  - date: 2026-12-24
    ref: "issue #411"
    note: >-
      A `*/` left after a comment's `;` was spaced to `* /`, put on a line
      of its own, and the statement after it indented as its rest, which
      hid what was wrong and what to remove. The two stay as written.
  - date: 2026-12-24
    ref: "follow-up to v0.38.0"
    note: >-
      Format Selection put a `;` within a `:LABEL` whose line ends in a
      number or a string and whose text goes on to the next line
      (`:LABEL A 1`, then `B;`): it took the label to end there, by a rule
      of its own. It goes by the rule of Format Document now (A24).
issues: ["#325"]
---

## Behavior

This entry is the feature-level contract for `textDocument/formatting` and
`textDocument/rangeFormatting`. Individual formatting decisions (blank-line
rules, operator/comma spacing, casing, indentation specifics, SQL layout
rules) are each specified separately as `fmt.*` entries — this entry does
not restate them.

- The server MUST serve both full-document and range formatting.
- Full-document formatting returns exactly one edit replacing the whole
  document, or none when the document formats to itself; it MUST NOT
  return piecemeal edits.
- Range formatting expands the request to whole lines, reformats only those
  lines, and MUST leave text outside the requested lines untouched,
  re-applying the surrounding base indentation so the block stays anchored
  in context. The range is first widened so that no multi-line token — a
  string, comment, code block or `:REGION` body — crosses either boundary
  (issue #258): a line from inside such a token, lexed on its own, reads as
  code, and formatting it rewrites literal text. It is also widened to
  whole statements (issue #325): a range never starts on a line that
  continues the statement before it, or ends on a line the next line
  continues. Formatted alone, such a line reads as a statement of its own
  — it gains a ';', loses its continuation indent, and a leading
  `:Member` lexes as a keyword. A line continues the code before it
  exactly when the token formatter would neither find nor insert a ';'
  there, or when it sits inside a delimiter its statement has open, or
  leads with a binary operator or member-access ':'; a line led by any
  other colon keyword than `:TO`/`:STEP` starts a statement. A `;` ends
  its statement whether or not the statement's brackets balance, so a
  bracket that is never closed widens a range no further than that `;`
  (issue #375). The interior lines of a
  multi-line token the formatter passes through unchanged keep their
  text: they neither set nor take the base indentation. The range's lines
  are laid out from the block depth they have in the document, so an
  `:ENDIF;` in the range, or a statement after it, steps back out of a
  block that opened above the range. A first line that is indented as the
  body of its block, or more, keeps its place: what it is indented beyond
  its depth is the base indentation. A first line indented less than the
  body of its block is code that was pasted or typed there without its
  indentation, and is laid out as that body, one level in from the line
  that opens the block (a line that closes or divides a block goes level
  with the line it pairs with). The document may show that the block is
  not written that way, and then the line is not pushed in past its
  neighbours: where the nearest other statement of the block, above the
  range or else below it, is itself indented less than the body, the line
  goes level with that statement; and where the block has no other
  statement and its opening line is not indented in from the block around
  it, the line keeps its place. A first line outside any block keeps its
  place. The later lines are laid out from where the first line is put
  (A16). Because the range
  is formatted dedented, its width budgets (`ssl.format.maxLineLength`
  and the SQL engine's) are narrowed by the base indentation, so it packs
  lines as a full format does. Like a document (A6), a range is formatted
  until its output formats to itself, and is declined — no edit — when it
  does not converge. A range runs the token
  formatter (spacing, casing of keywords, semicolons, indentation, SQL
  hand-off, trailing-whitespace trim) and the line-wrap pass only; the
  whole-document post-passes — built-in function casing outside code-block
  bodies (fmt.builtin_function_case), sibling-block blank lines
  (fmt.blank_line_between_blocks) and the blank-line cap
  (fmt.max_consecutive_blank_lines) — are not applied to a range.
- Formatting is driven by the server's `ssl.format.*` settings (applied via
  initializationOptions or didChangeConfiguration); the LSP request's
  `options` field (tabSize/insertSpaces) is not consulted.
- The formatter is token-based: comment content and non-SQL string content
  are preserved byte-for-byte; only whitespace, layout, and configured
  canonicalizations change.
- A statement is never cut in two, and two are never joined: formatting
  adds a `;` only where a statement had lost its own. A member named like
  a keyword on a continued line (`oRandom` / `:Next(10)`) is read as the
  member it is where the code after it shows it, and stays in its
  statement (A19; fmt.semicolon_enforcement says how it is told from a
  keyword).
- Embedded SQL hand-off: string literals that are the SQL argument of known
  SQL functions, the one value of a variable that is used for nothing but
  such an argument within the current file (A21; single-file scope is
  intentional so LSP and CLI `--format` remain deterministic and procedures
  making ordinary cross-file calls or `:INCLUDE`s keep SQL reflows; use
  `ssl.format.sql.enabled: false` if raw SQL text is shared via dynamic
  scope) — and, when `ssl.format.sql.detectSQLStrings` is
  on, any standalone string that reads as a SQL statement (A20) — are
  delegated to the
  SQL formatter under the `ssl.format.sql.*` options. Strings not
  recognized as SQL MUST pass through unchanged. With `detectSQLStrings`
  off, which is the default, standalone strings are never touched but
  SQL-function arguments are still formatted. Detection is a guess from
  the shape of the text, and a message can have the shape of a query, so
  it is asked for and never assumed. `ssl.format.sql.enabled: false` disables the hand-off
  entirely.
- Output uses LF line endings; CRLF input is normalized (the style-guide
  schema mandates `files.line_endings: lf`). On Windows-authored files this
  makes the first format a whole-file diff — intended, per the schema. The
  line breaks inside a comment are layout and are normalized with the
  rest. Those inside a string literal or a `:REGION` body are part of a
  value the script works with and stay as written (D11), in a code block
  too. A `:BEGININLINECODE` body is written as a `:REGION` body is, every
  byte as it stands: the text from after the `;` that ends
  `:BEGININLINECODE` up to `:ENDINLINECODE`, the indentation before
  `:ENDINLINECODE` included, is what GetInlineCode returns (the SSL
  runner: "abc" from ExecUdf of a body `s`, which formatting made `s;`
  and "" before). The body ends where the compiler ends it, at the first
  `:ENDINLINECODE` that only white space parts from its `;`: a comment,
  a quote or a `:REGION` in the body does not run past it, and a line
  `:ENDINLINECODE` without `;` is body text. A string the SQL formatter lays out again gets LF, in its SQL
  comments too; a quoted literal inside the SQL keeps its bytes.
- A comment in the list an SSL data source's builder reads after
  `:PARAMETERS`, with code after it on its line, stays where it stands,
  as one in a `:LABEL` does (one at its line's end is laid out as any): the
  builder reads the list as text up to the first `;`, and a comment moved
  out of a bracket to the end of its line, after the list's comma, put its
  `;` there and cut the list (the SSL runner: RunDS gave `[10, "A"]`, then
  "No default value for one or more parameters"). Format Selection reads
  the list from the whole document.
- A UTF-8 byte-order mark at the start of the text is an encoding marker:
  the rest is formatted as it is without the mark, and the mark is written
  back before it (feature.cli_contract A20).
- A range that ends at the start of a line ends with the line before it,
  as a selection of whole lines does (A18).
- Formatting is idempotent: formatting already-formatted output again under
  the same options produces identical text. Deviations are bugs to be
  recorded as `## Known gaps` on the relevant `fmt.*` entry.
- A formatting failure MUST NOT corrupt the document; when the formatter
  cannot proceed it leaves the text unchanged. A document ending in an
  unterminated string literal is one such case: the string has swallowed
  the rest of the file, so both formatting requests return no edits
  (issue #87 — enforcement used to append a semicolon per pass). The
  lexer's own unterminated flag decides this, so a nested bracket string
  such as `[[a]` — which ends in `]` without being closed — is caught too
  (issue #258).
- Data-source documents whose content is in SQL mode — plain SQL, or a
  builder-directive / inline-defaults `:PARAMETERS` header followed by SQL
  (the classifier shared with feature.diagnostics_pipeline A10/A13) — get
  no edits from either formatting request: the SSL formatter would inject
  statement semicolons into SQL and re-case `:bind` variables. The CLI
  applies the same content classifier only to data sources — `.ds`/`.ds.txt`
  paths, or any input under `--format --ds` — because the classifier
  defaults marker-free content to SQL (D15); every other input is
  formatted as SSL. SSL-mode data sources format normally.
- Edit ranges count characters in UTF-16 code units, the encoding the
  server advertises: the full-document edit ends at the last line's
  UTF-16 length, and a range edit ends at the UTF-16 length of its last
  line (issue #307).


In an SSL data source a lowercase `:parameters` keeps its case where, in
capitals, it would be the one the data source builder takes and the list
would fail (a helper's before the data source's own, or one with no
inline defaults; diag.keyword_uppercase): the builder reads the first in
capitals. The server and `--format` know a data source by its path
(`.ds`, `.ds.txt`) or `--ds`.

## Acceptance

- A1: Given an unformatted SSL document, when `textDocument/formatting` is requested, then exactly one TextEdit spanning the full document is returned.
- A2: Given a document where only lines N..M are requested, when range formatting runs, then the returned edit covers only those lines, widened only to whole statements and as A13 requires, and the block's base indentation is preserved so text outside the edit is unaffected (issue #325).
- A3: Given a document containing comments and non-SQL string literals, when formatted, then the comment text and string contents are byte-identical to the input — and every comment survives: a line carrying several consecutive end-of-line comments keeps all of them in order (issue #215; the pending-EOL-comment slot merged by clobbering, deleting all but the last).
- A4: Given `SQLExecute("select ... from ...")` or an overflowing standalone SQL string with detection on, when formatted, then the string is reformatted by the SQL formatter per `ssl.format.sql.*`; and given a plain-English string, it MUST NOT be treated as SQL.
- A5: Given `ssl.format.sql.enabled: false`, when a document with SQL strings is formatted, then no string literal content changes.
- A6: Given the output of a previous format run under the same options, when formatted again, then the result is byte-identical.
- A7: Given `ssl.format.sql.detectSQLStrings: false`, when formatted, then standalone SQL-looking strings pass through unchanged (but for the one A21 follows to a SQL function) while the SQL argument of a known SQL function is still formatted.
- A8: Given different `ssl.format.*` option values (e.g. indentStyle tab vs space), when the same document is formatted under each, then the outputs differ accordingly — the configured options are honored.
- A9: Given a data-source document whose content is SQL-mode (plain SQL or directives-then-SQL), when document or range formatting is requested, then no edits are returned; given an SSL-mode data source, formatting proceeds normally.
- A10: Given a document with CRLF line endings, when formatted, then every line break outside a string literal and a `:REGION` body is LF, those inside a comment included, and a second format is byte-identical; a string literal no SQL formatting applies to is byte-identical to the input, its CR LF included, also inside a code block; and a string the SQL formatter lays out again has LF throughout, in a `--` comment and a `/* */` comment too, but for a quoted SQL literal, which keeps its CR LF.
- A11: Given CLI `--format` input that is not a data source (no `.ds`/`.ds.txt` path, no `--ds`) whose content has no colon keyword and no `:=`, when formatted, then it is formatted as SSL; given SQL-mode content from a data-source path or under `--ds`, then it passes through unchanged.
- A12: Given a document whose last line holds an emoji (one character, two UTF-16 code units), when `textDocument/formatting` is requested, then the full-document edit ends at that line's UTF-16 length (issue #307).
- A13: Given a range whose first or last line lies inside a multi-line comment or string literal, when range formatting runs, then the edit is widened to cover the whole token and the token's text is byte-identical in the result — no `;` or spacing change is ever written inside it (issue #258), and re-applying the base indentation never indents its interior lines (issue #325).
- A14: Given the output of a full format of code that validates without errors, when any one of its lines is range-formatted under the same options, then the result is unchanged — and a range whose formatting does not converge is declined with no edit (issue #325).
- A15: Given a statement that leaves a bracket open before its `;`, when a range on its lines is formatted, then the edit ends with that statement and does not reach the statements after it; a line after the `;` is range-formatted as a statement of its own; and a full format keeps the indentation of the statements after it (issue #375).
- A16: Given formatted code and a range that starts inside a block and ends after it (`nB := 1;` / `:ENDIF;` / `nC := 2;`), when the range is formatted, then it is unchanged — no line is pushed in to the first line's indentation; given statements pasted flush left into an indented block (the body `nB:=1;` at the margin between an `:IF bA;` and its `:ENDIF;` that are one level in) and a range on them, then they are indented as the block's body, one level in from the line that opens the block, and in a formatted document the result is what a full format gives; given a first line indented as its block's body or more, then it is laid out exactly as before this criterion changed; and given a block whose nearest other statement is flush left too, or a block with no other statement under an opening line that is not indented either, then the first line stays where it is and the closers after it step out from there.
- A17: Given default settings and a string that no SQL function takes (assigned to a variable that is used for anything else than a SQL function's SQL argument, or passed to another function such as `InfoMes`), when formatted, then the string is byte-identical whatever its words, a query included; given `ssl.format.sql.detectSQLStrings: true`, when the same document is formatted, then an overflowing query in such a string is reformatted.
- A18: Given a range that ends at character 0 of a line after its first (lines 2 and 3 selected as `2:0` to `4:0`), when range formatting runs, then the edit ends on the line before that one and the line the range ends on is unchanged; given the same range ending one character into that line, then the line is formatted.
- A19: Given a call chain continued on the next line with a member named like a keyword (`nPick := oRandom` / `:Next(10);`, `sText := oErr` / `:Error:Message;`, `oOpt` / `:Default := 5;`), when the document or a range on it is formatted, then it is still one statement: no `;` is added before the member, the member keeps its casing and no space is put before its `(`, and the lines after it keep their indentation; and given a statement that lost its `;` before a keyword line (`nA := 1` / `:ENDIF;`, `nA := nB` / `:RETURN nA;`), then the `;` is still added (fmt.semicolon_enforcement).
- A20: Given `ssl.format.sql.detectSQLStrings: true` and a string that no SQL function takes, when formatted, then an everyday message that starts with a SQL verb ("Select one from the list", "Update the sample status and save the record before closing the window", "Delete from the list every sample that has been reported"), written on one line or over several, is byte-identical; and a query (`SELECT … FROM`, `INSERT INTO`, `UPDATE … SET`, `DELETE FROM`, and the other statements fmt.sql_in_strings names) in the same place is laid out exactly as it is when a SQL function takes it.
- A21: Given default settings and a variable that is declared with `:DECLARE` in its procedure, assigned once there by `name := "literal";`, and used nowhere else than as the whole SQL argument of a SQL function (`sSQL := "select …";` then `SQLExecute(sSQL)`), when the document, or a range on the assignment, is formatted, then the string is formatted as that function's argument is; and given the same variable assigned twice or added to, joined to more text, passed to another function or to a method, returned, tested, a parameter, `:PUBLIC`, not declared in the procedure, or named in another string, code block or procedure that does not declare it, then the string is byte-identical.
- A22: Given `ssl.format.operatorSpacing: false`, when a document with a code block (`f := {|x| x .AND. a .OR. .NOT. x};`, `{|x| x+a}`) is formatted, then the spacing around each operator in the block is as written, as it is in a statement, and the block still reads the same names.
- A23: Given a comment whose `*/` stands after its `;` (`/* text; */`, on one line or several, or a banner's closer with more stars), which does not parse, when the document or a range is formatted, then the comment and the closer are written as they stand, as one comment, and the code after them is laid out as after any comment, not as a continuation of the closer.
- A24: Given a `:LABEL` (also written in one word, `:LABELRETRY`) whose text goes on to the next line, whatever its first line ends in (a name, `nil`, a number, a string, a comment), when the document or any one of its lines is formatted, then the label's text is as written, with its line breaks and no `;` put into it.

## Rationale

A single full-document edit and a strictly line-scoped range edit are the
two shapes editors handle predictably; anything else risks partial applies.
Token-based reconstruction (442fa69) is what lets the formatter guarantee
comment/string preservation (A3) while still rewriting layout, and makes
the SQL hand-off a contained delegation rather than regex surgery — the
detection gate (ee0abfd) exists because user strings legitimately contain
words like "select" and must never be rewritten (A4's negative half).
Idempotence (A6) is the contract that lets format-on-save run
unconditionally. Server-side `ssl.format.*` settings take precedence over
the client's generic tabSize because SSL's tab-based style guide indentation
is a project decision, not an editor preference. Keeping per-decision
behavior in `fmt.*` entries keeps this contract stable while individual
style decisions evolve.
