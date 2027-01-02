---
id: feature.diagnostics_pipeline
title: Diagnostics pipeline (codes, overrides, suppression, panic recovery)
kind: feature
status: active
authority: tool
schema_ref: null
config:
  - ssl.diagnostics.rules
  - ssl.diagnostics.endpointPatterns
tests:
  - internal/providers/providers_test.go
  - internal/providers/sql_mode_test.go
  - internal/providers/sql_checks_test.go
  - internal/providers/region_body_test.go
  - internal/server/server_test.go
  - internal/server/utf16_output_test.go
  - cmd/starlims-lsp/validate_test.go
  - internal/server/server_state_test.go
  - internal/server/settings_values_test.go
  - internal/server/unknown_procedure_test.go
  - internal/server/folder_settings_test.go
history:
  - date: 2026-04-30
    ref: "LSP PR #3 (d744511, v0.4.0)"
    note: Every diagnostic must carry a stable Code slug, populated at all
      emit sites and sent over the wire; enables quick fixes, suppression,
      and overrides.
  - date: 2026-04-30
    ref: "LSP PR #4 (49fc459, v0.5.0)"
    note: Per-rule severity overrides (ssl.diagnostics.rules) and
      @ssl-disable suppression comments added; applied inside
      collectDiagnostics so every consumer honors them uniformly.
  - date: 2026-05-01
    ref: "5814391 (v0.7.1)"
    note: Panic recovery wrapped around collectDiagnostics; a check panic
      surfaces as a single internal_error diagnostic instead of killing the
      server.
  - date: 2026-05-13
    ref: "60c10bd (v0.7.7)"
    note: Endpoint-file classification added (ssl.diagnostics.endpointPatterns
      URI substrings, or a leading-docblock `Endpoint:` marker) so
      Request/Response ambients stop false-flagging in endpoint scripts.
  - date: 2026-07-22
    ref: "#77"
    note: >-
      SQL-mode data-source classification added: a .ds/.ds.txt document
      whose content is a plain SQL statement produces no diagnostics at
      all — SSL checks were false-flagging SQL syntax (dot-qualified
      column names hitting dot_property_access, bare AND/OR, missing
      semicolons).
  - date: 2026-07-22
    ref: "issue #104"
    note: >-
      Hybrid sql_data_source shape (builder directives / :PARAMETERS
      header followed by raw SQL) recognized: the header keeps SSL and
      data-source diagnostics, the SQL body is suppressed. Previously the
      leading directive line classified the whole file as SSL and every
      SSL check fired on the SQL body.
  - date: 2026-08-07
    ref: "issue #141"
    note: >-
      The --validate CLI bypassed SQL-mode data-source classification: it
      fed tokens straight to collection, so every SSL check fired on the
      SQL body of .ds files (dot_property_access on table.column, etc.)
      even though the editor path suppressed them. --validate now routes
      through the same text-path classification, and a --ds flag marks
      stdin content as a data source (stdin has no URI to classify by).
  - date: 2026-08-07
    ref: "issues #147/#148, ssl-style-guide#48"
    note: >-
      Canonical optional header comment handled (schema
      data_source_modules structure: header_comment precedes directives
      and SQL): a data-source document that is only terminated SQL
      comments and whitespace is SQL mode (banner-only stubs errored with
      "SSL comments must end with a semicolon"), and hybrid header
      detection now sees through leading terminated SQL comments (a
      banner before :DSN previously reverted the whole file to SSL
      parsing, silently skipping header checks). A header followed by no
      body at all keeps header-only diagnostics. Also removed
      datasource_default_required from the data-source check set
      (defaultless :PARAMETERS is valid; spec fix in ssl-style-guide#48).
  - date: 2026-08-08
    ref: "issue #154, ssl-style-guide#50/#51"
    note: >-
      SQL-mode classification made robust to column/table names that
      collide with SQL builtin-function names (`set FORMAT = …` fell back
      to SSL parsing, where the SSL comment rule mangled string literals
      like 'all;msoffice->pdf'), per the schema's sql_data_source comment
      semantics (semicolons in SQL comments and quoted literals are
      content). Bare `;` statement separators in a SQL-mode body now warn
      with datasource_sql_semicolon — the one semicolon case the schema
      leaves undefined.
  - date: 2026-08-08
    ref: "ssl-style-guide#51/#53"
    note: >-
      datasource_undeclared_placeholder added to the SQL-body check set:
      the schema's new body_parameters section makes @name a first-class
      token in SQL data-source bodies, so a placeholder with no matching
      :PARAMETERS declaration warns (it is not substituted and fails at
      execute time), with structural exclusions for @@ system functions
      and DECLARE-scripted bodies.
  - date: 2026-08-08
    ref: "issue #153"
    note: >-
      SQL-vs-SSL classification inverted for data-source files: a .ds file
      is SQL by default and SSL only when its body (header split off)
      carries a strong SSL marker — a non-directive colon keyword, a `:=`
      assignment, or a leading unterminated `/*` comment. The former
      structural-SQL detector rejected valid queries it could not tell from
      English prose (a SELECT list with implicit column aliases), leaking
      SSL diagnostics like bare_logical_operator onto legitimate SQL `and`.
      A22 pins both directions.
  - date: 2026-08-12
    ref: "issue #164"
    note: >-
      :REGION bodies made opaque at the lexer: the body between
      `:REGION <name>;` and a line-leading `:ENDREGION` is one raw
      TokenRegionBody token, so no SSL check ever tokenizes it. Stock
      scripts storing HTML/JS/XML/SQL templates in regions were failing
      validation (27% of corpus failures: dot_property_access on HTML
      attributes, equals_vs_strict_equals on JS, etc.). The formatter
      passes bodies through verbatim; unclosed_block still fires on a
      region with no :ENDREGION.
  - date: 2026-08-27
    ref: "issue #208"
    note: >-
      Production-corpus finding: data-source banner comments closing
      `*/;` left the `;` unmasked, aborting SplitDataSourceHeader — the
      inline `:=` defaults then read as a strong SSL marker and 71 SQL
      data sources ran the full SSL pipeline (dot_property_access on
      column refs, bare_logical_operator on SQL and/or). The `;` after a
      terminated leading block comment now masks as comment furniture
      (criterion A24). The corpus owner confirmed `*/;` is valid and
      purely stylistic — SSL never sees the `*/`.
  - date: 2026-08-27
    ref: "issue #208 discussion"
    note: >-
      Info tier made opt-in (ssl.diagnostics.infoDiagnostics, default
      off, criterion A27): info diagnostics repositioned as advisory
      detail for assistant/LLM consumers — the corpus owner's direction
      is that assistants configured with the info tier can write better
      code, while the default human surface stays errors/warnings/hints.
      Explicit ssl.diagnostics.rules entries bypass the gate.
  - date: 2026-08-28
    ref: "issue #184 (expression AST consumers)"
    note: >-
      collectDiagnostics now builds the expression AST's call-site index
      (parser.CollectCalls) once per document and passes it to every
      call-shaped rule, so expression parsing is paid for at most once
      rather than per rule. Measured over the 6,228-file production
      corpus, the index costs ~165ms against ~675ms of lexing and
      replaces ~85ms of per-rule token scanning; end-to-end --validate
      throughput was unchanged within run-to-run noise.
  - date: 2026-08-29
    ref: "downstream request (ssl-style-guide MCP)"
    note: >-
      --validate gained a --hungarian flag, alongside the existing --info,
      so a CLI caller can enable the opt-in Hungarian checks. The MCP
      binaries that serve LLM consumers had no way to reach
      hungarian_type_mismatch, which is gated behind an editor setting the
      CLI did not expose. The flags are also now covered by an acceptance
      criterion (A28); --info had none.
  - date: 2026-10-13
    ref: "issue #258"
    note: >-
      Audit fixes. Panic recovery keeps the diagnostics collected before
      the panicking check (A7; the recovery used to return only the
      internal_error), and now also covers the data-source SQL-mode path,
      lexing, and parsing; internal_error gained a code constant and its
      own catalog entry. Rule overrides: keys match case-insensitively,
      "hint" is a recognized value, and an unrecognized value no longer
      exempts the rule from the info gate (A2, A3).
  - date: 2026-10-13
    ref: "issue #307"
    note: >-
      Published ranges count UTF-16 code units (A32). They carried the
      lexer's rune columns, so each character outside the Basic
      Multilingual Plane (an emoji) earlier on the line put a range one
      unit too far left. The SQL lexer behind the data-source checks
      counted bytes, which also skewed ranges after accented text.
  - date: 2026-10-13
    ref: "issue #304"
    note: >-
      A mid-line `:ENDREGION;` (with its semicolon) now closes a region
      body at the colon. Only a line-leading closer counted, so a JSON
      template ending `}:ENDREGION;` in shipped product code ran to end
      of file and reported unclosed_block. A mid-line `:ENDREGION`
      without its `;` is still body text.
  - date: 2026-10-13
    ref: "issue #258"
    note: >-
      The 100-diagnostic cap now applies after sorting by severity, then
      position (A33). It used to cut the checks' rule-ordered output, so
      an error reported by a late check could be dropped behind 110
      warnings that came before it. Endpoint patterns also match the
      file path, now that every URI is canonicalized to its escaped form.
  - date: 2026-10-13
    ref: "issue #329"
    note: >-
      Text corrected: the data-source check set requires inline
      :PARAMETERS defaults again (datasource_default_required, reinstated
      in #263/#269); the entry still said `:PARAMETERS p1;` was valid and
      the rule removed. A13 no longer calls inline defaults optional.
  - date: 2026-10-14
    ref: "style-guide research review"
    note: >-
      Suppression comments may give a reason after `--`, `—` or `:`, which
      matching ignores (D3 amended). The documented form lost its closing
      `*/`: SSL comments end at `;`, so `; */` left code after the comment.
  - date: 2026-11-27
    ref: "issue #379"
    note: >-
      A finding on a `?name?` placeholder inside a string is ranged by
      characters (A34). The placeholder's byte offset in the string was
      added to the string's character column, so each non-ASCII character
      earlier in the string moved the range of
      `complex_sql_placeholder`, `udobject_array_in_clause` and
      `invalid_sql_param` one column to the right for each extra byte.
      The end of a `?name?` finding in a SQL data-source body is counted
      in characters too.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Diagnostics that depend on other files are brought up to date when the
      workspace changes (A35): a document opened before indexing finished
      kept its first result until the next edit. One mistyped setting no
      longer discards all the others without a word (A36). Closing a
      document clears its diagnostics (A37), as the LSP specification asks
      of single-file diagnostics.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A `/* ... */` comment among a SQL data source's header statements is
      transparent, as a `--` comment already was (A38): it hid
      `:PARAMETERS`, and the file then reported a stray `;` and every
      `@name` as undeclared. The rules that judge an expression now judge
      the body of a code block too (A39): a block is one token to the
      lexer, so a mistake written in one was reported by no rule. An
      independent check of the mend found more of both, mended with it: a
      comment before a header statement on its line, two comments on a
      line, and a comment in the list of a second statement on a line
      still hid the parameters; after a comment holding a character
      longer than one byte, every position on the line was late, and the
      keyword fix wrote over the wrong text; and the rules for SQL
      strings, literal types, `Me` and `Base`, delimiters and unreadable
      tokens were not among those run on a block.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A byte-order mark the client keeps in an open document takes the
      one place the client counts for it (A40). The server gave it none,
      as for a file read from disk: every answer on the first line was one
      place to the left, and an edit there wrote over the character
      before its target. With a comment under the mark a data source's
      header was not found. Found by an independent checker; the same in
      v0.35.0. A second checker, on the mend: the outline, a jump to the
      script, the call graph and a problem that covers the file still
      named the place before the mark, and nothing answered there.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      The rules that need the file around a code block report inside it
      (A41): `doproc_in_class`, `unqualified_field_assignment` and
      `unqualified_field_read`, `branch_target_label`,
      `invalid_native_member` on a variable, `global_assignment`, and the
      opt-in `undeclared_variable`, `invalid_sql_param` and
      `hungarian_type_mismatch`. They were named here as not run. The SSL
      runner built from the compiler's source gives the same answer in a
      block as in a statement for a bare field written and read, an
      invalid member of an array, an assigned global and an undefined
      name; a `Branch` inside an expression it does not model, and
      `branch_target_label` says of the label only what is so of the
      file. A member asked of a literal in a block gets `unknown_keyword`
      with its `unexpected_token`, as a statement does.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Four shapes of a SQL data source's header were read as SSL, or read
      wrongly, and are read as the data source builder reads them. The SQL
      may start on the line the header ends on (A42); a parameter list
      with no `;` ends where its line does (A43) and is reported once, by
      the new `missing_semicolon`; a `/* ... */` comment in the list is
      taken out whatever it holds, a `;` and a line break included (A44,
      where A38 had it end the list unless it closed before the next
      `;`); and a `--` comment after SQL on its line is a comment (A45,
      where A26 left every mid-line `--` to SSL's decrement). Each was
      tried on the SSL runner's data source builder, which is built from
      the compiler's source and is not STARLIMS itself: it takes comments
      out first, reads the first `:PARAMETERS` statement through its `;`
      wherever that stands, fails on a list with no `;`, and sends the
      rest as the SQL. Of two `:PARAMETERS` statements it reads the
      first; the second is now reported
      (`datasource_repeated_parameters`) and declares nothing.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Three more of the byte-order mark, and the line end of CR alone.
      Every mark of the run at the start of a document is an encoding
      marker (A46): a second one was an unknown token, Format Document
      put two blank lines after the marks, a SQL data source that starts
      so was read as SSL, and an edit at the start of the file landed
      between the marks. In a closed file with a mark on disk, a client
      known to keep marks gets the first line's places one further right
      (A47); references A25 and rename A32 stay as they are for a client
      that sends none. A line that ends with CR alone is a line (A48):
      the server counted LF only, so every answer in such a document was
      on line 0 and a change the client sent was written at the wrong
      place. With it, a marked data source that opens with an SSL comment
      with no end is read as SSL again: the place held for the mark hid
      the comment from the check for it. Found by independent checkers.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A setting that takes one of a few words ignores any other word and
      names it (A36). `indentStyle: "spaces"` indented with tabs and
      `builtinFunctionCase: "pascalCase"` switched the casing off, without
      a word, while the command line refused the same value; a rule set to
      `"eror"` was dropped in silence.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      The open documents are checked again after an edit to another one
      (A49), as after a save. Definition and hover read the buffer of an
      open file, the problems of the files that call it read the same
      buffer but only when something else made them check again: a
      procedure typed into a script and not saved left the call to it
      reported as missing, and one deleted left it unreported.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A rule given a word that is no severity keeps the severity it had
      (A36), as the format settings do: `"ERROR"` then `"eror"` put the
      rule back to its default, which A36 already said it must not.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A count outside the range CONFIGURATION.md gives its setting is
      ignored and named, as a negative one was (A36): `indentSize: 0` in
      space mode flattened every block, and `indentSize: 1000` or
      `maxLineLength: 500` were taken. `--indent-size` and
      `--max-line-length` refuse the same values (cli_contract A18).
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The counts with no upper bound, `maxBlockDepth`,
      `maxProcedureCodeLines`, `maxScriptCodeLines`, `maxScriptProcedures`,
      `maxScriptBytes` and `format.maxConsecutiveBlankLines`, are refused
      and named when negative (A36); `-1` turned the check off without a
      word. Found by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A change has the other open documents worked out again only when it
      moves what they read from the file (its procedures, variables,
      :INCLUDE targets, class and parent), and a save of unchanged text
      publishes the findings sent last when the document's inputs did not
      move. Measured by an independent checker: 63 ms a keystroke with
      three large files open, and 391 ms for each save at 20,000 lines.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A document opened with text that is not on disk (an unsaved buffer an
      editor restores) has the other open documents' problems follow that
      text from the open on, as after a change (A49). Raised by an
      independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Suppression comments in a SQL data source's header did not reach the
      header's findings: the split blanks the header's comments. They are now
      read from the header as written. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A suppression directive anywhere in a comment (`/* note: x@ssl-disable
      *;`), or in a :BEGININLINECODE body, silenced the file, hiding a line the
      SSL runner fails. A directive now opens its comment, as D3 gives it, and
      an inline-code body holds none. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      Rules that read expressions reported inside the name of a :LABEL,
      :REGION or :BEGININLINECODE (bare_logical_operator, me_outside_class,
      base_standalone); the SSL runner runs each. Their findings there are
      dropped; the rules about those names keep theirs. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      An open script calling itself through `ExecFunction("Cat.Script.Proc")`
      read its own summary again for each call: 2,400 calls took 6 s a
      keystroke. It is read once a version (0.15 s). Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      With hundreds of documents open, checking them again after a
      change held every request for about a second a keystroke. The
      check now takes the server one document at a time, so a request
      waits for one document at most. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A closed file whose lines end in CR alone is read with LF there,
      as an open one is: rename edited the wrong line of one. Raised by
      an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A :PARAMETERS with defaults written after a SQL data source's body,
      the header holding the builder's, no longer makes it SSL: the SSL
      runner's SQL builder sends it with the SQL.
      Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A region closes where the compiler closes it: at the first
      :ENDREGION that whitespace and then ';' follow, wherever it
      stands; one without its ';' is body text, at the start of a line
      too. A :PROCEDURE or :ENDPROC ends a :TRY or :BEGINCASE left open
      for the clause-order and :EXITCASE rules. Raised by an independent
      checker; confirmed in the SSL runner.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A builder directive after a SQL data source's SQL, which the
      builder takes out from anywhere, no longer reads the file as SSL;
      a region closes at `:ENDREGION` and any white space before its
      `;`, a no-break space, VT, NEL and EM SPACE among them (the SSL
      runner). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      An SSL data source whose :PARAMETERS holds a `--` note, or a `/*
      note;` comment above a `*/` further down, was read as SQL and its
      mistakes went unreported: a line starting with a keyword now ends a
      header statement with no `;`, and a `/* note;` is read the SSL way
      when that leaves SSL below it and no bare `*/` (the SSL runner:
      RunDS returns [1, 2]). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A colon word before :PARAMETERS that is neither a builder directive
      nor an SSL keyword (`:TABLENAMES t;`, misspelt) is a header
      statement, which the builder drops (the SSL runner's RunDS returns
      [[1]]): the file stays SQL, and only the word is reported, where the
      SQL's `@nA` was reported too. After :PARAMETERS such a word is SQL
      text. A name with a dot in it that a file declares is one name to
      every rule. Raised by an independent checker.
  - date: 2026-12-24
    ref: "issue #401"
    note: >-
      Settings for each workspace folder: a client that announces
      `workspace.configuration` is asked for section `ssl` for each
      folder. One set of settings held for the whole session, so with two
      folders open the files of one were checked by the rules of the
      other.
  - date: 2027-01-01
    ref: "issue #421"
    note: >-
      A31 reversed for one headerless shape: a banner closed with `;`
      above a SQL statement made the file SSL, and the SQL drew five
      findings that said nothing of the cause. It is SQL now, with one
      finding on the banner (datasource_sql_unclosed_comment).
  - date: 2027-01-01
    ref: "maintainer's question after v0.40.0"
    note: >-
      A31: the SQL under such a banner is checked as well, as it will be
      read once the banner is closed, and each such comment is reported.
issues: []
---

## Behavior

This entry covers the cross-cutting diagnostics machinery, not individual
rules (those are `diag.*` entries).

- Diagnostics are computed and published on document open, change, and
  save, and re-published for every open document when the configuration
  changes. Closing a document publishes an empty set for it, so an editor
  does not keep showing the findings of a closed file. There is no debounce; validation runs synchronously on each
  event. At most 100 diagnostics are published per document (fixed
  MaxNumberOfProblems cap). Before the cap applies, the diagnostics are
  ordered by severity (errors, then warnings, info, and hints) and by
  position within a severity, so the cap drops the least severe findings
  and never an error while a warning is kept (issue #258).
- Some diagnostics depend on other files: what the `:INCLUDE` targets
  declare, and which dispatch targets are class files. When the workspace
  index is complete, and when it or another document changes on disk, the
  server resolves these again for each open document and re-publishes the
  documents for which the result differs, and no others. A burst of changes
  is handled once, a moment after it starts.
- Settings are read one by one. A value of the wrong type, a negative
  indent size or blank-line count, or a word that is not one of the values
  of a setting that takes one of a fixed set, is ignored as if it had not
  been sent: the setting keeps the value it had, and the settings beside it
  still apply. In `ssl.diagnostics.rules` this holds per entry. Each
  ignored value is named on stderr, the editor's output channel for the
  server, with the values the setting takes. The settings with a fixed set
  are `ssl.format.indentStyle`, `ssl.format.builtinFunctionCase`,
  `ssl.format.sql.style`, `ssl.format.sql.keywordCase`,
  `ssl.format.sql.identifierCase`, each matched as written, and the
  severity of an `ssl.diagnostics.rules` entry, matched without regard to
  case.
- **Settings for each folder.** A client that announces the
  `workspace.configuration` capability is asked, by
  `workspace/configuration`, for section `ssl` with a `scopeUri`: once for
  each workspace folder, and once for each open document that lies in none.
  The answer holds for the documents of that scope, in everything the
  server does by its settings: diagnostics, formatting, inlay hints,
  semantic tokens, and whether a file is an endpoint. Where folders lie in
  one another, the innermost counts.
  - An answer is laid over the settings of `initializationOptions` and
    `workspace/didChangeConfiguration`: a setting it does not hold keeps
    their value, and `null` leaves all of them.
  - The server asks when the session starts, after each
    `workspace/didChangeConfiguration` (which need not carry settings
    then), when a folder is added or removed, and when a document outside
    every folder is opened. An open document whose settings are others
    than the ones it was checked with is checked again when the answer
    comes; until then it goes by the settings the server had.
  - An error for an answer changes nothing, and neither does an answer to
    a question the server has asked again since.
  - `ssl.intellisense.signatureHelp.autoTrigger` is told to the client once,
    in the answer to `initialize`, and is not asked for by folder.
  - A client without the capability is never asked.
- Every emitted diagnostic MUST carry a stable, machine-readable `Code`
  slug (canonical list in `internal/providers/diagnostic_codes.go`) and
  `Source: "ssl-lsp"`, propagated to the LSP wire.
- Published ranges count characters in UTF-16 code units, the encoding the
  server advertises (`positionEncoding: "utf-16"`). Checks compute rune
  columns; the server converts each range against the document's text when
  it publishes, so a character outside the Basic Multilingual Plane (two
  UTF-16 units) earlier on the line cannot shift a range (issue #307). The
  `--validate` CLI reports 1-based rune columns. A range inside a string
  token is located by characters as well: non-ASCII text earlier in the
  string never moves it (issue #379).
- Severity overrides: `ssl.diagnostics.rules` maps a Code slug to one of
  `off` (drop the diagnostic), `hint`, `info`, `warn`/`warning`, or
  `error` (remap severity). Keys and values are matched
  case-insensitively, like suppression slugs. Diagnostics whose Code is
  not in the map pass through unchanged; an entry with an unrecognized
  value is ignored as if absent — never a silent drop, and never an
  exemption from the info gate (issue #258). Sent to the server, such an
  entry leaves the rule at the severity the last value taken gave it
  (A36).
- Suppression comments in source are honored (grammar pinned in
  DECISIONS.md D3):
  - `/* @ssl-disable <slug>[, <slug>...] [-- reason];` — file scope: drops every
    matching diagnostic in the document.
  - `/* @ssl-disable-next-line <slug>[, <slug>...] [-- reason];` — line scope: drops
    matching diagnostics on the line immediately following the comment
    (the comment's last line, for multi-line comments). When that line is
    a `/*@private;` or `/*@protected;` annotation directly above a
    `:PROCEDURE`, the two count as one line and the `:PROCEDURE` line is
    covered too (feature.code_actions A16): the annotation has to stand
    directly before its procedure, so the comment cannot go between them.
  - Slug `*` matches any Code in either form. Slugs are matched
    case-insensitively against the canonical lowercase snake_case form.
  - The directive opens its comment: one after other words
    (`/* see @ssl-disable x;`) is prose, and a comment in an inline-code
    body is text the script reads, so neither suppresses anything.
- In a SQL data source, the suppression comments of the header reach every
  finding of the document, the header's own included.
- Suppression is applied before overrides; both run inside diagnostic
  collection so every consumer (publishDiagnostics, `--validate`, tooling)
  sees identical results.
- Diagnostics without a Code (defensive) bypass suppression and overrides
  so the user still sees them.
- Endpoint classification: a document is treated as an SSL endpoint script
  (Request/Response become pre-injected ambients for the rules that care)
  when its URI, or the file path the URI names (so a pattern with a space
  matches the `%20`-escaped URI), contains one of the
  `ssl.diagnostics.endpointPatterns` substrings (case-insensitive) or a
  leading-docblock `Endpoint:` marker
  appears in the first ~30 lines. The default-empty pattern list means zero
  false positives out of the box; a marker deeper in the file MUST NOT
  activate endpoint mode.
- The info severity tier is opt-in: info diagnostics are advisory detail —
  style observations and idiom notes aimed at assistant/LLM consumers and
  teams that want the full picture — and are dropped by default
  (`ssl.diagnostics.infoDiagnostics: false`) so the everyday surface stays
  errors/warnings/hints. A rule explicitly configured in
  `ssl.diagnostics.rules` bypasses the gate: an explicit per-rule severity
  choice always wins, in both directions. The `--validate` CLI mirrors
  this with an `--info` flag. Hint severity is NOT gated — hints render
  subdued in editors already and carry actionable one-keystroke fixes.
- SQL-mode data-source classification: a document classified as a data
  source by URI (`.ds` / `.ds.txt`) is SQL by default and produces NO SSL
  diagnostics — every SSL check would false-flag SQL syntax (`table.column`
  qualified names, bare `AND`/`OR`, statements without `;`). A `.ds` file
  classifies as SSL only when its body — the document with any leading
  builder-directive / `:PARAMETERS` header split off — carries a strong SSL
  marker: a non-directive colon keyword (`:DECLARE`, `:IF`, `:RETURN`, …;
  `:PARAMETERS` and the builder directives are excluded), a `:=`
  assignment, or an unterminated `/* … ` SSL comment leading the document
  with no SQL statement below it. Where a SQL statement follows such a
  comment and its `;`, the document is SQL and the comment is reported as
  not closed (`datasource_sql_unclosed_comment`).
  SQL never uses `:KEYWORD` syntax or a bare `:=`, so any such marker is
  decisive evidence of SSL; conversely, a SQL query that fails strict
  statement validation (for example a SELECT list with implicit column
  aliases, `col alias`) still classifies as SQL because it carries no
  marker (issue #153). A data-source document whose body carries a marker
  keeps the full data-source diagnostic set, and a non-data-source
  document is never SQL-classified regardless of content. The
  classification applies identically in every consumer: the editor path
  and the `--validate` CLI (issue #141). For `--validate --stdin`, where
  no URI exists, the `--ds` flag declares the content a data source.
- Data-source header comments (issue #148): the schema's canonical
  structure is `header_comment (optional)` → builder directives
  (optional) → `:PARAMETERS` (optional) → SQL. Accordingly: a data-source
  document containing only *terminated* SQL comments (`/* ... */`, `--`)
  and whitespace is SQL mode — no diagnostics (banner-only stubs are
  valid); and hybrid header detection ignores leading terminated SQL
  comments before the first directive, masking them out of the header
  text so header diagnostics keep their positions and the comment itself
  produces none. A banner closing `*/;` — the production idiom whose `;`
  doubles as the SSL comment terminator — masks including the `;` (plus
  any same-line spacing before it), so the residue cannot abort header
  detection (issue #208). An unterminated `/* text;` SSL comment never
  counts as a SQL comment — such content keeps its SSL diagnostics, unless
  a SQL statement follows it (A31). A
  recognized header followed by an empty body (directives-only stub)
  keeps header-only diagnostics.
- Comments among the header statements: a data source's comments are
  taken out before its directives and parameters are read, so a comment
  may stand anywhere in the header. Between two header statements, a run
  of `--` lines and `/* ... */` blocks (on one line or several, more
  than one on a line, and a block written the SSL way, closed by `;`) is
  masked out of the header when a further header statement follows it,
  on a line of its own or on the line the run's last comment closes on;
  a comment run followed by the SQL stays with the body. In a header
  statement and after it, a `/* ... */` comment that closes on its line
  ends nothing, whatever `;` it holds; neither does a `--` comment to
  the end of its line, nor a `/* ... */` comment that runs over lines,
  whatever it holds (A44). A `/*` with no `*/` after it anywhere in the
  file is a comment written the SSL way and ends at its `;`. A second
  header statement may follow the first on its line. A `;` inside a
  quoted default does not end the statement.
- Where the header ends: at the `;` of its last statement and the
  comments after it on that line. What follows on the same line is the
  SQL (A42): the header ends in front of it, and the SQL-body checks read
  the rest of the line at its own columns. A statement with no `;` ends
  where its line does when the line ends in a value (a name, a number, a
  string, a closing bracket) and the next text, after blank lines and
  comments, starts with a word, a number or a string (A43): two values
  with nothing between them are not one list, so the SQL below is not
  read as more parameters. The statement is then reported once, by
  `missing_semicolon`, and the SQL is checked as SQL. A list that goes on
  after a comma, before one, after an operator or inside an open bracket
  is one list.
- Of two `:PARAMETERS` statements the first declares the parameters. A
  later one stays in the header, is reported by
  `datasource_repeated_parameters`, and declares nothing for hover,
  references and rename.
- A `--` comment in the body: one at the start of its line is commentary
  and never a marker (A26). One after other text on its line is a comment
  too (A45), unless it reads as SSL's decrement: after a value and
  followed by a `;`, a closing bracket, a comma, an operator other than
  `:=` or the end of the line (`n--;`, `n-- + 1`); or after an operator,
  a comma, a `;` or an opening bracket, with a name directly behind it
  and after the name what may follow a value (`Max(a, --n)`).
- Positions after a masked comment: a comment on a line of its own, and
  the part of one that begins on an earlier line, becomes white space
  of the same width: the line keeps its count of bytes and its count
  of characters, shared out among spaces of one, two and three bytes
  (space, no-break space, em space), so what follows it on the line
  stays where it was, whatever the comment holds. A `/* ... */` comment that
  shares its line with a statement stays a comment: its `*/` is read as
  the `;` an SSL comment ends at, and it is a `comment` token
  (feature.lexical_tokens). So a finding, a token and an edit after a
  comment stand on the text they name, whatever the comment holds.
- A byte-order mark in an open document: most editors take the mark out
  of the text they send, and a file read from disk is read without it
  (`feature.cli_contract` A20). A client that sends U+FEFF as the first
  character of a document counts it as the first character of the first
  line. The server holds white space in its place, so the mark is no part
  of the code and every position, in every feature, is the one the
  client counts: the positions of the same text without the mark, one
  place to the right on the first line. The place before the mark is no
  place in the code. The server never names it: where the same text
  without the mark has the very start of the file (the target of a jump
  to a script, the start of the first procedure in the outline, a
  problem that covers the file), the marked one has the place after the
  mark, so no jump puts the caret where typing would push the mark into
  the file. No edit the server returns starts before the mark or removes
  it. Asked at the place before the mark, where such a client puts the
  caret at the start of the file, the server answers as for the place
  after it. A range of lines that starts with the first is formatted
  with that line's own indentation as its base, as without the mark. The
  client's changes are applied to the text as the client holds it, and a
  client that takes the mark away has a document without one.
- More marks than one: a client that keeps the mark it read and writes
  one of its own makes a file that starts with two. Every mark of the run
  at the start, directly after the first or after white space, is an
  encoding marker and white space to the lexer (A46). The marks stay
  where they are: no edit starts before the last of them, a place among
  them is read as the place after them, and Format Document and Format
  Selection lay out what follows them. A mark anywhere else is an
  `unknown_token`, named by its code point.
- A mark in a closed file: a position in a file read from disk is
  counted without its mark, which is the count of a client that takes
  the mark out when it opens the file (references A25, rename A32). A
  client that has sent any document with its mark keeps marks, and will
  count the mark of that file too: for it, every place on the first line
  of a closed file that has a mark on disk is one further right (A47),
  in definition, references, rename's edits and the call graph. Nothing
  is read from disk for a client that has sent no mark.
- Line ends: a line ends with LF, with CR LF, or with CR alone, as the
  LSP has it. The lexer and the rules count LF. A document that has a CR
  with no LF after it is held with LF in its place: the same offsets,
  and in every feature the lines the client counts (A48), and so is a
  closed file the server reads from disk. The client's
  changes are applied to its own text, counting all three line ends.
  Edits change what they name and leave the line ends; Format Document
  writes the whole text with LF line endings, also when nothing else
  changes, and leaves a CR inside a string or a `:REGION` body, which is
  part of a value (feature.formatting A10). `--validate` and `--format`
  read a file of such lines the same way (feature.cli_contract A21).
  Not covered: a `--` comment in a SQL data source of CR lines ends at
  the line end here, and the data source builder reads it on to the
  next LF. Format Selection answers nothing in a document that has a
  CR alone inside a string, a `:REGION` body or a code block: its edit
  would write LF into the value.
- Code-block bodies: the lexer keeps `{|params| body}` as one token, and
  the rules read tokens and statement trees. The body of every block,
  and of the blocks inside it, is therefore read again as the one value
  it is, and the rules that can judge an expression by itself are run on
  it: the same code, message and severity as in a statement, at the
  finding's place in the block. Those are the rules for operators and
  operands, literals and their types, calls and their arguments, member
  and index access, SQL strings, `Me` and `Base`, delimiters, strings
  with no end and tokens the lexer cannot read, and the structure of a
  block inside the block. A body that is not one expression is
  `unexpected_token`'s, worded for the `}` that ends it. A body that is
  an assignment (`{|n| nSum := nSum + n}`) is read as that assignment.
  The parameter list is not judged. Not run on a body: rules about
  statements, declarations and structure, which have nothing to judge
  there; `nested_iif`, which leaves a block alone by its own
  description; `one_assignment_per_statement` and
  `increment_as_statement`, because a block holds one expression and has
  no statement to move an assignment to. A word after a colon that is no
  keyword (`"abc":Nope()`) is `unknown_keyword`'s as well, as in a
  statement. A block whose braces never balance is not a block with a
  body: it holds the rest of the file, and `unclosed_delimiter` reports
  its `{`.
- Code-block bodies and the file around them: some rules judge an
  expression by more than the expression — a variable's type or
  declaration (`invalid_native_member` on a variable,
  `global_assignment`, and the opt-in `undeclared_variable`,
  `invalid_sql_param` and `hungarian_type_mismatch`), the class's fields
  and methods (`doproc_in_class`, `unqualified_field_assignment`,
  `unqualified_field_read`), and the procedure's labels
  (`branch_target_label`). They report in a block what they report in a
  statement. For them a body is read as one more statement of the
  procedure that holds the block, which is what it is to the runtime: a
  block reads and writes the procedure's variables, and in a class
  method a bare name in it misses the field as it does in a statement.
  A parameter of a block is the block's own, in it and in the blocks
  inside it: it stands before a field, a global or a variable of the
  same name, and no rule reports it. A name first assigned in a block
  is not a variable of the procedure afterwards; the rules do not model
  that, and count it as assigned.
- The data-source check set requires inline `:PARAMETERS` defaults:
  `datasource_default_required` reports a data-source parameter written
  without one (`:PARAMETERS p1;`), because the builder fails at run time
  without it (ssl-style-guide#82, reversing #48). The rule was removed in
  issue #147 and reinstated in #263/#269.
- Region bodies are opaque payload (issue #164): the text between a
  `:REGION <name>;` header and its `:ENDREGION` closer is
  stored for `GetRegion()` retrieval, not executed, so the lexer captures
  it as a single raw token and NO diagnostic ever fires on body content —
  regions legitimately hold HTML, JavaScript, XML, and SQL templates. As
  the compiler reads it (the SSL runner), the first `:ENDREGION` that
  whitespace, line ends included, and then `;` follow closes the region,
  wherever it stands: at the start of a line (optionally indented), after
  the body's last text (`}:ENDREGION;`, issue #304) or on the header's
  line; the cut is at its colon, so the text before it, indentation and
  the spaces of `:REGION R; :ENDREGION;` included, is payload. A
  `:ENDREGION` with no `;` after it, at the start of a line too, is body
  text (the runner: "first\n:ENDREGION\nmore"), and so is one a comment
  parts from its `;`. A region with no closer consumes to EOF as
  raw text and still reports `unclosed_block` on the `:REGION`. The
  formatter emits bodies verbatim (no reindent, no semicolon enforcement).
- A panic in any diagnostic check MUST NOT crash the server: it is
  recovered, the stack trace is logged to stderr, and a single
  error-severity diagnostic with Code `internal_error` (diag.internal_error)
  and Source `ssl-lsp` is emitted at the top of the file, alongside every
  diagnostic the checks before the panicking one collected (issue #258).
  The rest of the pipeline — data-source SQL-mode classification and its
  SQL-body checks, lexing, and parsing — is covered the same way, as are
  the server's document parse and every LSP request.

## Acceptance

- A1: Given any SSL document producing diagnostics, when diagnostics are collected, then every diagnostic has a non-empty Code and Source `ssl-lsp`.
- A2: Given `ssl.diagnostics.rules: {"<slug>": "off"}`, when a document that would emit that slug is checked, then no diagnostic with that Code is produced; given `"info"` or `"hint"`, the diagnostic is produced with Information or Hint severity; and keys and values match case-insensitively (`"Unknown_Token": "OFF"` configures `unknown_token`), like suppression slugs.
- A3: Given an override map with an unrecognized value (e.g. `"bogus"`), when diagnostics are collected, then the entry is ignored as if absent — the diagnostic passes through unchanged (an unknown value never drops anything) and an info-tier rule is not exempted from the info gate by it.
- A4: Given a file containing `/* @ssl-disable <slug>;`, when diagnostics are collected, then no diagnostic with that Code appears anywhere in the file, while the same file without the directive does emit it.
- A5: Given `/* @ssl-disable-next-line <slug>;` (optionally followed by a reason after `--`, `—` or `:`) directly above an offending line, when diagnostics are collected, then that line's matching diagnostic is dropped but the same violation on any other line still flags.
- A6: Given `/* @ssl-disable *;`, when diagnostics are collected, then every coded diagnostic in the file is silenced.
- A7: Given a diagnostic check that panics, when diagnostics are collected, then the panic does not propagate and the result is the diagnostics collected before the panicking check — suppression, overrides, and the info gate applied as usual — plus a single error-severity `internal_error` diagnostic.
- A8: Given a URI matching an `ssl.diagnostics.endpointPatterns` substring or a file with a leading-docblock `Endpoint:` marker, when the document is classified, then it is treated as an endpoint script; an `Endpoint:` marker past the leading region does NOT activate endpoint mode.
- A9: Given open documents and a `workspace/didChangeConfiguration` notification, when the new settings are applied, then diagnostics are re-published for every open document.
- A10: Given a data-source document containing only a SQL statement (optionally preceded by `--` or `/* */` SQL comments), when diagnostics are collected, then the result is empty — no SSL diagnostic (dot_property_access or otherwise) fires on SQL syntax.
- A11: Given a data-source document containing SSL code, when diagnostics are collected, then SSL and data-source diagnostics are produced exactly as before — SQL mode only activates on SQL content.
- A12: Given a non-data-source document whose content is a SQL statement, when diagnostics are collected, then SSL diagnostics still run — SQL-mode classification is scoped to data-source files.
- A13: Given a data-source document whose leading lines are builder directives (`:DSN`/`:TABLENAME`/`:NULLASBLANK`/`:INVARIANTDATECOLUMNS` `:= value;`) or a `:PARAMETERS` statement (with or without inline `:=` defaults — a missing one is `datasource_default_required`'s finding) followed by a SQL statement, when diagnostics are collected, then no diagnostic fires on the SQL body while the header lines keep their SSL and data-source checks.
- A14: Given a `.ds` (or `.ds.txt`) file whose content is plain SQL or the hybrid header-then-SQL shape, when it is validated via the `--validate` CLI file path, then the result matches the editor path — no diagnostic fires on SQL content, header lines keep their checks — and an SSL-content `.ds` file keeps the full data-source diagnostic set.
- A15: Given `--validate --stdin --ds`, when stdin content is validated, then it is classified as a data-source document (SQL-mode suppression and data-source rules apply); without `--ds`, stdin content is treated as an ordinary SSL document.
- A16: Given a data-source document containing only terminated SQL comments (`/* banner */`, `--` lines) and whitespace, when diagnostics are collected, then the result is empty; a document that holds only a comment of the unterminated SSL form (`/* text;`) is NOT comment-classified and keeps SSL diagnostics.
- A17: Given a data-source document whose builder-directive / `:PARAMETERS` header is preceded by a terminated `/* ... */` comment, when diagnostics are collected, then hybrid detection still applies — no diagnostic fires on the comment or the SQL body, header lines keep their SSL and data-source checks at unshifted positions.
- A18: Given a data-source document containing a recognized header (optionally preceded by a terminated comment) and nothing after it, when diagnostics are collected, then header lines keep their checks and no comment-related diagnostic fires.
- A19: Given a SQL data-source body whose column or table names collide with SQL builtin-function names (`set FORMAT = …`, `delete from FORMAT`), or whose SQL comments and quoted string literals contain semicolons (`'all;msoffice->pdf'`), when diagnostics are collected, then the document classifies as SQL mode and no diagnostic fires on any of it.
- A20: Given a SQL-mode data-source body containing a `;` outside comments and string literals, when diagnostics are collected, then exactly one `datasource_sql_semicolon` error fires per such semicolon at its position (offset past the header in the hybrid shape, whose own `;` terminators never flag); the error honors rule overrides and never fires outside data-source files.
- A21: Given a SQL-mode data-source body containing a `@name` placeholder outside comments and string literals with no case-insensitive match among the header's `:PARAMETERS` names (all placeholders, when there is no header), when diagnostics are collected, then a `datasource_undeclared_placeholder` warning fires on the placeholder's span; `@@` system functions, declared placeholders, unused declared parameters, and `DECLARE`-scripted bodies stay silent.
- A22: Given a `.ds` data-source document whose SQL body carries no strong SSL marker — a SELECT whose list uses implicit column aliases (`col alias`), or any query that fails strict SQL-statement validation — when diagnostics are collected, then it classifies as SQL mode and no SSL diagnostic (`bare_logical_operator` on lowercase `and`/`or`, `dot_property_access` on `table.column`, or otherwise) fires; conversely, a `.ds` body carrying a strong SSL marker (a non-directive colon keyword **in statement-leading position** — the start of the body or just after a `;`, which is where SSL writes them and where a SQL bind such as `WHERE s = :default` never is (issue #249) — a `:=` assignment other than a default of a `:PARAMETERS` in the body when the header holds one, which the builder sends with the SQL, or a leading unterminated `/* …` comment with no SQL statement below it) classifies as SSL and keeps the full data-source diagnostic set, so a bare `and` in SSL code still flags `bare_logical_operator` (issue #153).
- A27: Given default options, when a document emits an info-severity diagnostic, then it is dropped — the info tier is opt-in (`ssl.diagnostics.infoDiagnostics`); given the setting enabled, the same diagnostic is delivered; and given a rule explicitly configured in `ssl.diagnostics.rules` (including remapped *to* info), that rule's diagnostics are delivered regardless of the gate. Errors, warnings, and hints are never gated.
- A24: Given a data-source document whose leading banner comment closes with `*/;` (optionally with spaces before the `;`) followed by a builder-directive / `:PARAMETERS` header and a SQL body, when diagnostics are collected, then the header still splits — no SSL diagnostic (`dot_property_access`, `bare_logical_operator`, or otherwise) fires on the SQL body, and the header lines keep their checks (issue #208). Masking that `;` is a parsing convenience only: in a SQL-mode document any separator with no statement before it is misplaced, and STARLIMS rejects the document with "Invalid SQL statement: remove any misplaced semicolons(;)", so the unmasked header region is additionally checked and reports a `datasource_sql_semicolon` error. A banner closed with a plain `*/` is clean, and a stray separator no longer ends the header scan (issue #249).
- A25: Given a data-source header whose statements are interleaved with `--` line comments (`:DSN := x;` … `--note` … `:PARAMETERS p := v;`), when diagnostics are collected, then the header split includes every header statement — the comment lines mask to blanks inside the header and no diagnostic fires on them — while a `--` comment run followed by non-header content stays with the body (issue #208).
- A26: Given a SQL data-source body whose only SSL-looking content sits inside line-leading `--` comments (a commented-out directive such as `--:PARAMETERS p := '';`), when diagnostics are collected, then the document classifies as SQL mode — commented-out code is never a strong SSL marker — while a mid-line `--` that reads as SSL's decrement does not suppress marker detection (issue #208; which mid-line `--` is a comment: A45).
- A23: Given a document whose `:REGION` body holds non-SSL payload (HTML with dotted attributes, JavaScript `&&`/`==`, 0-based indexing), when diagnostics are collected, then no diagnostic fires on any body line; a region missing its `:ENDREGION` still reports `unclosed_block`; and formatting the document leaves every body line byte-identical (issue #164).
- A28: Given the `--validate` CLI, when `--info` or `--hungarian` is passed, then the corresponding opt-in option is enabled for that run — info-severity diagnostics are delivered, and `hungarian_notation` / `hungarian_type_mismatch` fire — and without the flag each stays off, so the CLI default matches the editor default.
- A29: Given the `--validate` CLI, when `--strict` is passed, then `undeclared_variable`, `unused_variable`, and `invalid_sql_param` are all enabled for that run, and no other opt-in option is — `--strict` implies neither `--info` nor the Hungarian checks; without it all three stay off, so the CLI default matches the editor default. None of the three is error severity, so a document whose only findings are strict findings stays `valid` (issue #249).
- A30: Given a data-source document, when a caller enables `CheckUndeclaredVars`, `CheckUnusedVars`, or `CheckSQLParams`, then none of the three runs — the data-source dialect does not follow SSL scoping (directive values are bare identifiers used as values, `:PARAMETERS` carries inline `:=` defaults, and the SQL body names columns and keywords), and `checkDataSourceUndeclaredPlaceholders` is its placeholder check instead. The same options on an ordinary SSL document still report (issue #249).
- A31: Given a `.ds` document whose builder-directive / `:PARAMETERS` header is preceded by a banner written in SSL comment style (a `/*` run closed by `;` rather than `*/`), when the header is split, then the banner is masked to blanks like the terminated form and the header scan reaches the directives beneath it — so the body classifies on its own content and a SQL body stays in SQL mode. The leading-unterminated-comment signal decides only the headerless shapes: a comment-only stub and an SSL data source opening with an unterminated comment both still classify as SSL (issue #249, preserving A16/A22). With no header, such a banner above a SQL statement (`SELECT`, `WITH`, `INSERT`, `UPDATE`, `DELETE`, `MERGE`, `EXEC`, `EXECUTE`) and no SSL marker in the document classifies as SQL, and `datasource_sql_unclosed_comment` on each such comment stands in place of the SSL findings; the SQL is checked as it will be read once they are closed (issue #421).
- A32: Given a line holding an emoji (one character, two UTF-16 code units) before a flagged construct — an SSL finding such as `!==`, or an undeclared `@name` placeholder in a SQL data-source body — when diagnostics are published, then the range starts and ends at the construct's UTF-16 offsets, not one unit early; a line without such characters is unaffected (issue #307).
- A33: Given a document producing more than 100 diagnostics, when they are published, then the published 100 are the most severe — errors first, then warnings, info, and hints, each severity in position order — so an error is never dropped while a less severe diagnostic is published, whatever order the checks emitted them in (issue #258).
- A34: Given a finding located on a `?name?` placeholder after non-ASCII text in the same string — `?oX:aIds?` after `'°C → µg/L'` in a `SQLExecute` string, on the string's first line or on a later line of a multi-line string — when diagnostics are collected, then the range covers exactly the placeholder's characters, the same columns as with ASCII text of equal character length in its place (issue #379).
- A35: Given an open document that dispatches to a class file through `ExecFunction`, opened before the workspace index is complete, when indexing finishes, then `execfunction_class_target` is published without an edit; when the target becomes a script on disk, then the finding is withdrawn; and a document whose workspace inputs did not change is not published again.
- A36: Given settings in which some values have the wrong type (`indentSize: "8"`, a rule set to `false`), are counts outside the range CONFIGURATION.md gives the setting (`indentSize: 0`, `maxLineLength: 500`, a negative count), or are not one of the words their setting takes (`indentStyle: "spaces"`, `builtinFunctionCase: "pascalCase"`, a `sql.style`, `sql.keywordCase` or `sql.identifierCase` that is none of its values, a rule set to `"eror"`), when they are applied, then each such value is ignored and named on stderr, for a word with the values the setting takes, the setting keeps the value it had (its default, or the last value that was taken), and every other setting applies; every documented value of such a setting is taken without a word.
- A37: Given an open document with diagnostics, when it is closed, then an empty diagnostic set is published for it.
- A38: Given a SQL data source whose header holds a `/* ... */` comment — on its own lines between two header statements (on one line or several, two on a line, with a `;` in it, holding a commented-out directive, or written the SSL way and closed by `;`), before a header statement on its line or closing on that line, after a directive or after `:PARAMETERS` on its line, or inside the `:PARAMETERS` list (on one line or over several) — or a `--` comment inside the list, or `:PARAMETERS` as the second statement on a line, when diagnostics are collected, then the header splits through the last line of the `:PARAMETERS` statement with every position kept, no diagnostic fires, and the entry parameters are the ones declared; a placeholder that is not declared is still reported below such a header; a comment followed by the SQL and not by a header statement stays with the body; and a `;` inside a quoted default does not end the statement. A finding after a comment on its line (`:PARAMETERS sDay := "", /* Größe */ sLab;`, `/* 日本 */ :parameters ...`, the same with a character outside the basic plane, and after a comment that began on an earlier line) is ranged on the text it names, counted in characters.
- A39: Given a mistake an expression rule reports in a statement (`n > 1 and n < 5`, `oRow.Name`, `Helper(n, 1)` for a procedure of the file, `n === 1`, `aRows[0]`, `n * 1e5`, an unquoted `ExecFunction` target, `"a" + 1`, `"x" .AND. bFlag`, `Me:Total` outside a class, `select *` in a SQL string, `(n + 2]`, a string with no end, and the others listed in the test), when the same text is the body of a code block, then the same rule reports it with the same message and severity at its place in the block — in a block inside a block and in a block over several lines too, each once. A body that is not one expression (`{|n| n n}`, `{|n| n + 1, n + 2}`, `{|n| n +}`, an empty body) gets one `unexpected_token` on the token that breaks it, the closing `}` when the expression is cut short. Correct code in a block, a body that is an assignment, an assignment or an increment inside the body's expression, and a parameter named like a logical word get no diagnostic, and a suppression comment covers a finding in a block on its line.
- A40: Given an open document whose text starts with U+FEFF (a script, a SQL data source, one with a comment on its first line), when diagnostics, references, definition, highlight, rename, formatting and the fixes for each problem are requested, then every range is that of the same text without the mark, one place to the right on the first line, and every edit applied to the client's text leaves the mark as its first character, once; no answer names the place before the mark (the outline, the syntax tree and the call graph start after it), and references, rename, hover and the fixes asked at that place answer as at the place after it.
- A41: Given a mistake that a rule reports from the file around the expression (in a class method `DoProc("Helper", {1})`, `nTotal := 5` and `nTotal + 1` for a field `nTotal`; `Branch("SKIP")` and `Branch("LABEL NOWHERE")`; `aItems:Count` for a variable given an array; `MYUSERNAME := "x"`; and with the opt-in rules on, an undeclared name, a `?name?` no variable matches and `nCount := "a"`), when the same text is the body of a code block (`{|q| ...}` assigned, passed as an argument, or inside another block), then the same code is reported once, inside the body; and a parameter of the block or of a block around it named like a field, a global or nothing declared gets no finding (`{|nTotal| nTotal := 1}`, `{|a, b| AEval(a, {|c| a + b + c})}`, `{|sName| SQLExecute("... ?sName?")}`), and the findings outside the blocks are unchanged.
- A42: Given a SQL data source whose SQL starts on the line its header ends on (`:PARAMETERS sDay := ""; SELECT A FROM T WHERE D = @sDay`, the same after one or two `/* ... */` comments, after a directive and `:PARAMETERS` on one line, and with line ends of CR alone), when diagnostics are collected, then the file is a SQL data source with no finding and `sDay` is its entry parameter; an undeclared `@name` on that line is reported at its own columns, counted in characters after a comment holding a character longer than one byte; and the header is the text in front of the SQL.
- A43: Given a SQL data source whose `:PARAMETERS` list has no `;` and whose SQL starts on the next line (`:PARAMETERS sDay := "", nLab := 1` above `SELECT ...`), when diagnostics are collected, then the file is a SQL data source and the one finding is `missing_semicolon` on the last token of the list; given such a statement above another header statement (`:PARAMETERS nLab := 1` above `:DSN := LIMS;`), then `missing_semicolon` on its last token; and a list with its `;` that runs over lines (after a comma, before a comma, inside an open bracket, after an operator, with the keyword on a line of its own) gets no finding and declares every parameter.
- A44: Given a SQL data source whose `:PARAMETERS` list holds a `/* ... */` comment with a `;` in it, on one line or over several (`:PARAMETERS sDay := "", /* old; kept` / ` for now */ nLab := 1;`), when diagnostics are collected, then the file is a SQL data source with no finding and both parameters are declared.
- A45: Given a data source whose SQL holds a `--` comment after other text on its line with an `:=` or a colon word in it (`SELECT A FROM T -- was x := 1`, with and without a header, after a string holding `--`, and `--:= ...`), when it is classified, then it is a SQL data source with no finding; and an SSL data source that uses the decrement (`n--;`, `Max(n--, 1)`, `:RETURN n-- + 1;`) or holds `--` in a string stays SSL.
- A46: Given an open document that starts with two or three byte-order marks (a script, one whose first statement is a `:PROCEDURE`, one that starts with a comment, a SQL data source with a header, one with a banner comment above the header, one that is SQL alone), when diagnostics and Format Document are requested, then there is no diagnostic, the formatted text is the marks followed by the formatted text of the rest, and a SQL data source is not formatted; a problem in such a file is reported one place further right on the first line than with one mark; references are those of the document with one mark, one place further right on the first line; and rename, formatting and every fix, the Suppress comment included, leave both marks first. A data source with one or two marks at its start, or a mark after white space, is classified and has the entry parameters of the same text without them.
- A47: Given a closed file that starts with a byte-order mark on disk and has an occurrence on its first line, and a client that has an open document it sent with its mark, when definition, references and a cross-file rename are requested, then every range on that file's first line is one place further right than references A25 and rename A32 give, and no range is the place before the mark; a closed file with no mark is unchanged.
- A48: Given an open document whose lines end with CR alone (a script, a class, a SQL data source), when diagnostics, references, highlights, definition, prepare rename, rename and the fixes are requested, then every range is that of the same text with LF line ends, and each edit applied to the client's text leaves its CR line ends; Format Document gives the formatted text of the LF document, with a CR inside a string kept, also with marks at the start and for a text that needs no other change; a problem below a string that holds a CR is on the line the client counts; Format Selection lays out the selected lines of a document of CR lines with LF line ends and answers nothing when a string of the document holds a CR; and a change the client sends by range (on a later line, past the end of a line, inserting a CR or CR LF) is written where the client has it.
- A49: Given two open documents, one calling a procedure or method of the other, when the other is changed in the editor and not saved so that the procedure appears or goes, then the problems of the first follow the edit as they follow a save (`diag.unknown_procedure`, and every problem taken from other files, A35); a document whose inputs did not change is not published again.
- A50: Given a client that announces `workspace.configuration` and answers for three folders with other settings, when a document of each is open, then the server has asked for section `ssl` with each folder's address, and each document's diagnostics and formatting go by its own folder's settings; of two folders one of which holds the other, a document in the inner one goes by the inner one's.
- A51: Given that client and a folder it answers `null` for, or with only some of the settings, when a document of that folder is checked or formatted, then `initializationOptions` hold for what the answer does not have.
- A52: Given that client, when it sends `workspace/didChangeConfiguration` with no settings, or adds or removes a workspace folder, then the server asks again and publishes diagnostics by the new answers; a document outside every folder is asked for by its own address; and an error, an answer with too few settings, or one that comes after a later question changes nothing.
- A53: Given a client that does not announce `workspace.configuration`, when documents are opened and settings change, then no `workspace/configuration` request is sent and the settings hold for every document.

## Rationale

Stable Codes (PR #3, v0.4.0) turn diagnostics from prose into an API:
suppression, overrides, and quick fixes all key off the slug, so codes are
a compatibility surface. Overrides and suppression (PR #4, v0.5.0) live
inside collection rather than the LSP handler so `--validate` and future
consumers cannot diverge from the editor; suppression-before-overrides
ordering means "off" and `@ssl-disable` compose without surprises, and the
unknown-value no-op (A3) exists because silently dropping diagnostics on a
typo would be the worst possible failure mode for a config surface.
Endpoint classification (60c10bd, v0.7.7) is opt-in by pattern or by
in-file marker and restricted to the leading docblock precisely to keep
zero false positives — an "Endpoint:" mention in a random comment must not
change diagnostic behavior. Panic recovery (5814391, v0.7.1) exists because
a single misbehaving check previously took down the whole server ("all
goroutines are asleep"); one loud `internal_error` diagnostic keeps the
editor usable and makes bug reports actionable. SQL-mode data sources
(#77) originally reused the formatter's structural SQL detection —
first-token-is-a-command-keyword plus statement validation — to decide
SQL vs SSL. That detector is tuned to reject English prose inside SSL
string literals, so it has false negatives on real queries: a SELECT list
with implicit column aliases (`col alias`) is indistinguishable from prose
(`the samples`) and failed validation, leaking SSL diagnostics like
`bare_logical_operator` onto a legitimate SQL `and` (#153). The fix
inverts the default (#153): a `.ds` file is overwhelmingly a SQL data
source, so it is SQL unless its body carries a *strong SSL marker* — a
construct SQL never contains. Because the SSL lexer emits a keyword token
only off a leading colon and SQL has no `:KEYWORD` syntax or bare `:=`, a
non-directive colon keyword or a body `:=` is decisive and cheap to detect
(strings and comments are consumed as single tokens, so a marker inside
them does not count). The one SSL keyword that is also a header directive,
`:PARAMETERS`, and its inline `:=` defaults are excluded by splitting the
header off first. Header-comment handling (#148) supplies the last marker:
only a *terminated* `/* ... */` is a SQL comment, so an unterminated
leading `/*` — detected by masking terminated leading comments and seeing
whether a bare `/*` remains, which sidesteps the SSL lexer's habit of
stopping a comment at the first `;` — marks SSL and keeps its
comment-termination diagnostic.
