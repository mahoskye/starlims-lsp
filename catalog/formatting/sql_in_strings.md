---
id: fmt.sql_in_strings
title: SQL formatting inside string literals
kind: formatter
status: active
authority: tool
schema_ref: null
config:
  - ssl.format.sql.enabled
  - ssl.format.sql.style
  - ssl.format.sql.keywordCase
  - ssl.format.sql.indentSize
  - ssl.format.sql.maxLineLength
  - ssl.format.sql.detectSQLStrings
spec_options:
  sql.detect_sql_strings: true
tests:
  - internal/providers/sql_formatter_test.go
  - internal/providers/sql_formatter_preservation_test.go
  - internal/providers/sql_detection_shape_test.go
  - internal/providers/sql_name_casing_test.go
  - internal/providers/formatting_sql_variable_test.go
history:
  - date: 2025-11-19
    ref: "vs-code-ssl-formatter v1.1.0, issues #8/#28"
    note: >-
      Original extension policy: never modify content inside string
      literals — spacing and indentation in strings are literal text.
  - date: 2025-12-05
    ref: "vs-code-ssl-formatter PRs #50/#51 (v1.2.x)"
    note: >-
      Policy reversed for detected SQL: SQL formatting inside strings
      enabled by default on the canonicalCompact engine.
  - date: 2026-05-01
    ref: "vs-code-ssl-formatter#64; commits 486e596..f387b3e, dc510af (v0.7.3)"
    note: >-
      LSP re-guarded the same policy after the formatter mangled
      single-line SQL assignments: single-line SQL that fits its line is
      left untouched; rules A–F pin the multi-line layout.
  - date: 2026-07-22
    ref: "issue #81"
    note: >-
      Bracket-quoted strings reflow with a ']' closer. The reflow used to
      write the opening delimiter at both ends, leaving an unterminated
      bracket string that swallowed the rest of the file on the next pass.
  - date: 2026-07-22
    ref: "issue #82"
    note: >-
      Detection hardened against English prose: runs of three or more
      bare words, prose-shaped SELECT lists, and SET/target clauses
      without SQL shape are rejected; only argument 0 of a known SQL
      function is a SQL candidate.
  - date: 2026-08-07
    ref: "issue #140"
    note: >-
      Split SQL-string assignments rejoin: a source line break between
      ':=' and a detected SQL string, or between the string and its ';',
      was preserved forever — the layout depended on how the input
      happened to be split instead of converging on rule F / the
      fits-inline form. Single line breaks at those two seams now join
      before layout so every input reaches the same canonical shape.
  - date: 2026-08-28
    ref: "issue #216 (production-corpus formatting review H2)"
    note: >-
      Odd-quote guard added: concatenation-continued character literals
      were being respaced inside the literal (newlines injected into
      {d '...'} date escapes, IN/LIKE patterns gaining whitespace — one
      corpus mutation surfaced as a new validation error). Detected-SQL
      strings with an unbalanced single-quote count are now
      byte-preserved.
  - date: 2026-08-28
    ref: "issue #218 (production-corpus idempotence)"
    note: >-
      SQL '--' line comments force a line break before the next token:
      the reflow was gluing following code into the comment ('-- note' +
      'NOT EXISTS' -> '-- noteNOT EXISTS'), which a DBMS reads as the
      predicate swallowed by the comment — a content-semantics hazard
      found via the idempotence sweep.
  - date: 2026-08-28
    ref: "issue #217"
    note: >-
      ODBC escapes and placeholders made atomic (issue #217, production-
      corpus review H3/H4/H5): '}' no longer glues to a following alias,
      placeholder spans with quoted interiors are byte-preserved instead
      of respaced, scalar-function names after '{fn' and SQL_* type
      names are uppercase, and escape interiors keep the author's
      identifier casing.
  - date: 2026-08-28
    ref: "issue #219 (style-review decisions)"
    note: >-
      2026-08-28 style-review decisions (issue #219, corpus owner):
      identifierCase preserve|lower|upper added with preserve default
      (force-folding is wrong on SQL Server CS collations and rewrites
      the uppercase house style); 'compact' retired as a deprecated
      alias for canonicalCompact; 'standard' now respects MaxLineLength
      (proactive wrapping) with fixed one-level continuation indent
      instead of open-paren alignment; rewrites always take the rule-F
      multi-line form, never in-place padding; and the SELECT item after
      a multi-line group starts a fresh continuation line so aliases
      stay with their block (C3).
  - date: 2026-10-13
    ref: "issue #271"
    note: >-
      CASE lays out the same way in every clause, as the compact SQL
      reference shows it: outside the SELECT list CASE used to move to
      its own line at the clause column with WHEN/ELSE only 2 under it
      (in UPDATE SET, left of its own assignment), a nested CASE in a
      THEN lost its indent, and THEN values never broke. CASE now stays
      where it is written, WHEN/ELSE sit 4 past it, END aligns with it,
      and THEN values break 4 past WHEN as a set. A sign after a keyword
      such as ELSE stays attached ('ELSE -1' had become 'ELSE - 1').
  - date: 2026-10-13
    ref: "issue #286"
    note: >-
      A WHEN predicate that fits on its WHEN line keeps its AND/OR inline,
      as the style guide's §5.2 example does; only an overflowing
      predicate breaks before each AND/OR (Rule B). Corpus: 30 of 6,228
      files format differently, all idempotent.
  - date: 2026-10-13
    ref: "issue #327"
    note: >-
      A complex placeholder (`?sPrefix + sSuffix?`) is atomic. The SQL
      lexer's lookahead stopped at the first space or operator, so the
      reflow respaced its interior (`? sPrefix + sSuffix ?`), changing the
      expression SSL binds.
  - date: 2026-10-13
    ref: "issue #327"
    note: >-
      The SQL engine measures the SSL indent it sits at in columns, a tab
      as ssl.format.indentSize. It counted the indent string's bytes, a
      tab as one column, so packed SQL lines inside a procedure reached
      91-94 columns.
  - date: 2026-10-13
    ref: "issue #327"
    note: >-
      Detection gaps closed: a statement led by a SQL comment or hint, one
      holding COLLATE (now a keyword, so `col COLLATE name` is no longer a
      three-bare-word prose run), and one naming double-quoted identifiers
      (`FROM "Orders"`) are SQL. A block comment stays separated from the
      code after it. The fits-inline test counts the code that must stay
      on the line after the string (`");`, up to the first comma or
      operator break), so a query ending exactly at the limit is reflowed
      instead of the statement wrapping after ':='.
  - date: 2026-10-13
    ref: "issue #327"
    note: >-
      A multi-line CASE in the SELECT list counts as a multi-line group, so
      the item after its END starts a fresh continuation line (C3,
      reference §2.1); it used to stay on the END line.
  - date: 2026-10-13
    ref: "issue #327"
    note: >-
      A parenthesized predicate group that fits on its line keeps its
      AND/OR inline (`AND (a = 1 OR b = 2)`, MERGE `ON (… AND …)`;
      reference §2.3, §2.12); one that does not still aligns under its
      first condition (S45). MERGE's INSERT column list and VALUES list
      take the block-paren layout, both indented under their WHEN branch
      (reference §2.12, §7.4); VALUES used to drop to the clause column.
  - date: 2026-10-14
    ref: "formatter preview review"
    note: >-
      A comment that leads the statement sits on its own line and the
      statement starts on the next (`/* recent */ ⏎ WITH ...`), like a
      line comment does; it used to stay on the first code line. A
      comment inside the statement still stays inline.
  - date: 2026-10-14
    ref: "formatter preview review"
    note: >-
      MERGE's UPDATE SET takes the same layout as a plain UPDATE: SET ends
      its line and each assignment starts its own line one level in. The
      first assignment used to stay on the UPDATE SET line with the rest
      aligned under it (reference §2.12/§7.4, to be updated to match
      §2.10).
  - date: 2026-10-14
    ref: "issue #342"
    note: >-
      A MERGE's `DELETE WHERE` stays on one line, indented under its WHEN
      like UPDATE SET and INSERT; the WHERE used to break to column 0, where
      it read as a top-level clause of the MERGE. Its AND/OR conditions sit
      one level past the DELETE.
  - date: 2026-12-15
    ref: "v0.34.0 audit"
    note: >-
      Layout no longer joins or splits a token. Spaces were dropped beside
      `#`, `$` and `@` (`JOIN #tmp` became `JOIN#tmp`), and added inside
      bracketed names, `=>`, `->>`, `0x1F`, `X'1F'` and the closer of a
      nested comment. Names spelled like a keyword kept losing their
      casing after a `.` or AS. A string continued with `+` got a line
      break before its closing quote, which split `"... FROM log_" +
      sYear` in two. Prose and SPARQL that passed for SQL is left alone.
      `#Work` and `##Shared` are read as one name. A query whose first
      table was a temporary table was not detected as SQL and kept its
      layout.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      Detection outside a SQL function call is off by default. The guard
      against prose holds for the sentences it was written from and not
      for the next one: of 34 long everyday messages that start with a SQL
      verb, 2 were rewritten on one line and 5 written over two lines,
      and of 38 short ones written over two lines, 20. The examples below
      run with `ssl.format.sql.detectSQLStrings` on, so they still pin
      what detection does when it is asked for.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Three changes. With detection on, a string no SQL function takes
      must read as a statement from its first word to its last
      (feature.formatting A20): of 111 everyday messages that start with a
      SQL verb, written for the test on one line and over two, 48 of the
      222 forms were rewritten before (4 on one line, 44 over two) and
      none is now; 60 queries are still found in both forms, and laid out
      as they are in a SQL function. By default
      a query held in a variable is followed to the SQL function that
      runs it (feature.formatting A21): `sSQL := "select ...";` then
      `SQLExecute(sSQL)` was left on one line. And a column, alias or
      table spelled like a SQL word is a name: `select Count, Year, Level`
      came back as `SELECT COUNT, YEAR, LEVEL` under `identifierCase:
      preserve`, and `update summary set Level = 2` was not taken for SQL
      at all.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The `expanded` style puts each column of a SELECT with several on
      its own line, one level in, as CONFIGURATION.md 4.2 shows it; it
      laid them out on the SELECT line as `canonicalCompact` does. A
      subquery's own columns stay on its SELECT line. Found by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A string before `+` whose last line is a `--` comment keeps its
      closing quote on that line, though it ends in whitespace: the line
      break ended the comment, and the SQL joined after it, which the
      comment hid, ran (the SSL runner: 4 before the format, 0 after).
      Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A string passed to a like-named method of an object
      (`oLog:SQLExecute("…")`, `o:LSearch(…)`) is the object's own
      argument and is left as written when detection is off; it was laid
      out as a query (the SSL runner: Len 83 before, 107 after). A
      variable a name built from pieces may read (`GetByName("s" +
      "SQL")`) keeps its string. Raised by an independent checker.
issues: ["#81", "#82", "#327"]
---

## Behavior

This entry owns the *string boundary* — when a string is handed to the
SQL engine and how the quotes and surrounding SSL lay out (rules A–F
below). The multi-line SQL layout itself (clause breaks, indents,
INSERT/VALUES/DECODE/MERGE/CTE shapes) is governed by
`sql-canonical-compact-reference.md` in the ssl-style-guide repo — the
authoritative S-rules; layout fixes cite that document, not this entry.

String literals are literal text and are never reformatted — with one
deliberate exception: a string whose content is detected as a SQL statement
is formatted by the SQL engine when `ssl.format.sql.enabled` is on
(default). By default only a string the code says is SQL is considered:
one inside a known SQL function call (SQLExecute, LSearch, RunSQL, …), and
one held in a variable that is used for nothing else than such a call
(below). With `ssl.format.sql.detectSQLStrings` on, detection applies to
any string literal, and a message with the shape of a query can then be
taken for one. Within the exception:

- Single-line SQL that fits within `ssl.format.maxLineLength` on its
  current line is left exactly as written — including its keyword casing
  and spacing (vs-code-ssl-formatter#64).
- Single-line SQL that overflows the line, and any SQL string already
  containing newlines, is reflowed to the configured
  `ssl.format.sql.style` / `ssl.format.sql.keywordCase` /
  `ssl.format.sql.identifierCase` (defaults: canonicalCompact, upper,
  preserve). Under `expanded`, each column of a top-level SELECT that
  lists several goes on its own line, one level in. A rewrite ALWAYS takes the rule-F multi-line form — a
  changed string is never emitted as a padded single line (issue #219
  decision: the string's runtime value changes only when real relayout
  happens). The opening quote stays on the assignment line
  (rule F), the SQL starts on the next line with each clause indented by
  `ssl.format.sql.indentSize` spaces past the statement's base indent, and
  the closing quote lands on its own line at the base indent, glued to the
  trailing punctuation (rule E).
- A string whose content holds an unbalanced (odd) number of single
  quotes is byte-preserved even when it is detected as SQL: it ends or
  begins inside an open SQL character literal continued across SSL
  concatenation (`"… where d = {d '" + sDate + "'}"`), and any respacing
  there rewrites literal content — broken ODBC `{d '…'}` escapes,
  `IN ('`/`LIKE ('` patterns gaining whitespace (issue #216, production
  corpus: 403 exposed files). Fragments are not statements; skipping
  them loses nothing.
- The closing quote stays on the last character of the SQL when more text
  is joined directly onto it at run time: the string is the left operand
  of `+` and does not itself end in whitespace, it is the left operand of
  `-` (which trims trailing spaces), or the SQL stops inside a name (its
  last character is `_`, `.` or `@`). A line break there would become part
  of the statement and split `log_` from the year in
  `"... FROM log_" + sYear`. So does a string before `+` whose last line
  is a `--` comment, which hides what is joined after it: a line break
  would end the comment and run that text. Any other string before `+`
  that ends in whitespace takes the normal closing line.
- Layout only adds or removes space between tokens; it never joins two or
  splits one. These are single tokens, kept as written: names holding `#`,
  `$` or `@` (`#tmp`, `@x`, `v$x`, `$to_char(`); bracketed names, interior
  included (`[Order-Date]`); numbers with a prefix or suffix (`0x1F`,
  `10d`); literals with a type prefix (`N'x'`, `X'1F'`); operators of
  several characters (`=>`, `->`, `->>`, `**`, `+=`, `*=`, `!<`); and
  block comments, nested ones too. Any other character the SQL engine does
  not know keeps the author's spacing on both sides.
- Keyword casing does not apply to a word that stands where only a name
  can: after a `.` (`t.Key`, `doc.modify(...)`; the pseudo-columns
  `NEXTVAL` and `CURRVAL` excepted), before one, or as an alias after AS
  (`AS Level`). A type in `CAST(x AS DATE)` is still a keyword.
- Nor does it apply to a word of the keyword or function list that is
  used as a name. Such a word is an identifier: it follows
  `ssl.format.sql.identifierCase`, which by default keeps the casing it
  was written in (`SELECT Count, Year, Level`, `SET Key = ?sKey?`,
  `GROUP BY Year`). SQL is not parsed, so the use is read from where the
  word stands, and a word whose place does not show a name stays what the
  list says it is:
  - A function name is a name when it is not called, that is, when no `(`
    follows it (`Count`, `Year`, `Max`, `Format`). The functions written
    without brackets stay functions (`SYSDATE`, `SYSTIMESTAMP`,
    `CURRENT_DATE`, `CURRENT_TIME`, `ROWNUM`, `ROWID`), and so do
    `CONNECT_BY_ROOT` and the `DENSE_RANK` of `KEEP (DENSE_RANK FIRST …)`.
    A date part stays a keyword after `INTERVAL '1'` and beside `TO`
    (`INTERVAL '1' YEAR`, `YEAR TO MONTH`).
  - Of the keywords, these are also everyday names: KEY, DATE, LEVEL,
    NUMBER, FIRST, LAST, NEXT, START, ROW, ROWS, RANGE, LIMIT, OFFSET,
    PERCENT, SEQUENCE, PARTITION, INTERVAL and PRIOR. One of them is a name
    when it is a whole operand (it follows `,`, `(`, an operator or a
    keyword an operand follows, such as SELECT, WHERE, AND, ON, BY, SET;
    and what comes after it ends an operand: `,`, `)`, an operator, the
    end, or a keyword such as FROM, AS, AND, IS, IN, ASC); when it is a
    table (it follows FROM, JOIN, INTO or UPDATE); or when it is an alias
    written without AS before a `,` or FROM (`MAX(lvl) Level,`), except
    in a statement that defines types (CREATE, ALTER, DECLARE), where
    `d DATE,` is a column and its type. Every other keyword is a keyword
    wherever it stands: the words that carry a statement's structure
    (SELECT, FROM, JOIN, CASE, END …) are no column's name in practice,
    and layout depends on them.
  - The first argument of a function that takes a date part or a type is
    a keyword: `DATEADD(DAY, 1, d)`, `DATEDIFF(MONTH, a, b)`,
    `CONVERT(DATE, d)`. LEVEL is the pseudo-column, and a keyword, in a
    statement that holds CONNECT. `ROWS` and `RANGE` directly after a `(`
    and before BETWEEN open a window frame.
  - A word followed by `(` is never read as a name, so a table in
    `INSERT INTO Level (…)` is still cased as the keyword. So is a column
    in a table definition (`Key INT`), and an alias without AS that is
    not followed by `,` or FROM.

  Detection reads the same keywords as names after FROM, INTO and SET,
  so `UPDATE summary SET Level = 2` and `FROM Sequence s` are taken for
  SQL; they used to be left as written.
- A query held in a variable is followed to the SQL function that runs it
  (feature.formatting A21). The string is formatted as the function's own
  argument is, and only when the code leaves no doubt that it is nothing
  but that query. All of this must hold, and the string is left alone
  when any of it does not:
  - the variable is declared with `:DECLARE` in the procedure (outside
    any procedure: at the top of the script), and is neither a parameter
    nor `:PUBLIC`;
  - it is assigned once there, by a statement that is `name := "literal";`
    and nothing more: no `+`, no `+=`, no second assignment;
  - every other place the name stands in the procedure is as the whole
    SQL argument (position 0) of a SQL function called by its name:
    `SQLExecute(sSQL)`, `GetDataSet(sSQL, "orders")`. Passing it to any
    other function, joining it to more text, testing it, returning it or
    passing it to a method of that name (`oDb:SQLExecute(sSQL)`) each
    make it more than a query;
  - no other procedure in the file names it without declaring it itself,
    and no other string, code block or `:REGION` body in the file holds
    the name as a word (`?sSQL?`, `{|| sSQL}`), in case the variable is
    read there.

  Format Selection reads what the variable is used for from the whole
  document, so a range on the assignment gives what Format Document
  gives.
- Strings not detected as SQL are byte-preserved regardless of settings.
  Detection is structural and rejects English prose even when it contains
  SQL trigger words: a run of three or more consecutive bare words, a
  SELECT list that is not `*` / a single expression / comma-separated, a
  SET clause with no `ident =` shape, or a FROM/INTO target followed by
  more prose all disqualify the string (issue #82). So does punctuation
  SQL does not have: a lone `?` written against a bare name
  (`Delete from cart?`), a `.` followed by an operator other than `*`
  (`Select item. - first`), and `{?` (SPARQL). A T-SQL temporary
  table (`#Work`, `##Shared`) is a table name like any other.
- A string no SQL function takes must also read as a statement from its
  first word to its last (feature.formatting A20). The checks above ask
  whether a string starts like a statement; a sentence that starts with a
  SQL verb often does ("Select Sample, Test, Result from the grid and
  click Export"). The statement is read clause by clause at its top
  level, the text inside brackets counting as one operand:
  - `SELECT` list `FROM` tables, `INSERT INTO` table, `UPDATE` table `SET`
    name `=` value, `DELETE FROM` table, `MERGE INTO` table `USING`,
    `WITH` name `AS (…)`, `CREATE` / `ALTER` / `DROP` / `TRUNCATE` with
    the kind of object and its name, `EXEC` / `CALL` name, `GRANT` /
    `REVOKE` … `TO` / `FROM`. A `SELECT` with no `FROM` holds values,
    calls and variables only (`SELECT 1`, `SELECT GETDATE()`), since a
    plain word needs a table to come from.
  - After the tables only clauses follow: a join with its `ON`, `WHERE`,
    `GROUP BY`, `HAVING`, `ORDER BY`, a set operator with another
    `SELECT`, and the like. `and` cannot follow a table.
  - Every condition of a `WHERE`, `ON` or `HAVING` holds a comparison
    (`=`, `<`, `LIKE`, `IN (…)`, `IS NULL`, `BETWEEN`, `EXISTS (…)`) or
    is a call or a bracketed group by itself.
  - Two plain words side by side are a name and its alias, and nothing
    else: a third ends the reading.
  - No name is an article or a possessive (the, this, that, these, those,
    your, our, their, its, my). "Select one from the list" has every
    clause a query needs, and only `the` says it is none.
  - A string that ends in `.` is a sentence, unless more text is joined
    on with `+` (`"… from dbo." + sTable`).

  A statement may stop anywhere after its opening clause, because strings
  are joined into statements at run time (`"… where custid = " + nCust`).
  What a SQL function takes is not put to this test: there the code says
  what it is. What still passes is a short message made of exactly the
  words of a statement and none of the words above ("Select date from
  calendar", "Insert into rack"). Detection stays a guess from the shape
  of the text, which is why it is asked for and never assumed.
- Within a known SQL function call, only the SQL argument (position 0) is
  ever a candidate — friendly names, LSearch default values, and parameter
  arrays are byte-preserved even when they look like SQL (issue #82).
- SQL parameter placeholders (`?param?`) are preserved verbatim — as an
  atomic span whatever the interior holds, quoted content included
  (`?'<<name>>'?`), and a complex expression too (`?sPrefix + sSuffix?`,
  recognized by the same grammar complex_sql_placeholder uses, so the
  diagnostic and the formatter agree on its extent; issue #327). A
  positional `?` is never merged with what follows it: an interior holding
  `=`, `<` or `>` is not a placeholder (`a=?AND b=?`). (`?'<<name>>'?` is
  a corpus pattern of dubious validity: the formatter
  neither legitimizes nor rewrites it; byte-preservation is the only
  safe treatment for suspect spans, and flagging them is diagnostic
  territory, not layout).
- ODBC escape sequences (`{fn …}`, `{d …}`, `{ts …}`, …) are atomic
  spans of ODBC grammar, not schema identifiers (issue #217): a space
  separates the closing `}` from a following token (`… )} AS alias`);
  the marker is canonical lowercase; the scalar-function name after
  `{fn` and any `SQL_*` token are uppercase; every other interior token
  keeps the author's casing — escape interiors are never
  identifier-folded.
- Split assignments converge (issue #140): a single source line break
  between `:=` and a detected SQL string, and between the string and its
  terminating `;`, is joined before layout — so
  `sSQL :=` / `"SELECT ..."` / `;` on three lines reaches the same
  canonical result as the one-line form (inline when it fits, rule F
  when it doesn't). Non-SQL strings keep their user line breaks, and
  blank lines (two or more newlines) at those seams are never joined.

- CASE expressions lay out the same way in every clause (issue #271,
  reference §2.3, §2.10, §5.1–5.3). A multi-line CASE stays where it is
  written — `WHERE CASE`, `ORDER BY CASE`, `SET col = CASE`, after
  `AND` or an operator — with three exceptions: a CASE item following a
  comma in the SELECT list starts its own line at the SELECT-list
  column; a CASE that is a THEN/ELSE value starts its own line 4 past
  its WHEN/ELSE; and a CASE written too far right for its WHEN lines
  (or whose THEN values fit only once moved) continues on the next
  line like any other wrap. WHEN/ELSE sit 4 columns past CASE, END
  aligns with CASE. A WHEN predicate stays on its WHEN line when
  `WHEN <predicate> THEN` fits there; otherwise it breaks before each
  top-level AND/OR, which sit one indent past WHEN (Rule B). A predicate
  holding a subquery always breaks. THEN values are inline or broken as a set: when
  any branch would overflow with its value inline, or any value is
  itself a CASE, every THEN value of that CASE starts its own line 4
  past its WHEN (a value opening a subquery stays on the THEN line —
  subqueries open on their parent line). An ELSE value stays inline
  unless it overflows or is a CASE. A predicate that leaves no room for
  THEN wraps THEN to the WHEN column with the value following it. A
  CASE that fits on its line inside a function's argument list or
  other parenthesized expression (`SUM(CASE WHEN … END)`), or inside
  an `OVER (…)` spec, stays inline whole. Layout never alters a token:
  a sign after an operand-introducing keyword stays attached
  (`ELSE -1`, `THEN -x`), while `END - 1` remains a subtraction.
- Scope: this entry covers SQL inside SSL string literals. A data
  source whose whole body is SQL (SQL mode, DECISIONS.md D15) is not
  reformatted at all — not by the editor's formatting requests and not
  by `--format`, which applies the same content classifier. That
  pass-through is intended and is specified by feature.formatting A9:
  formatting such bodies with the SQL engine is deferred until the SQL
  lexer understands Oracle-style `:bind` variables.

## Examples

The examples run with `ssl.format.sql.detectSQLStrings` on (this entry's
`spec_options`), since most hold a query in a variable.

Short SQL that fits its line is untouched, casing and all; non-SQL strings
are always untouched:

### Idempotent

```ssl
sSql := "select * from users where id = ?id?";
sMsg := "sample not found for the given identifier";
```

English strings containing SQL trigger words are byte-preserved whether
multi-line or over-long single-line — under the pre-#82 detector these
were rewritten as SQL (the over-long fence also relies on the #85 no-gain
wrap guard; SQL-function default-value arguments are pinned by Go tests):

### Idempotent

```ssl
sMsg := "Select the samples from the rack
and update the status column";
sMsgA := "Select the samples from the rack and update the status column before continuing with the run";
```

Concatenation-continued character literals (odd single-quote count) are
byte-preserved even though the content is detected as SQL — respacing
would rewrite the `{d '…'}` escape interior and the IN-list pattern
(issue #216). Over-long lines of this shape may still wrap at the `+`
(ordinary SSL wrapping); the string bytes themselves never change:

### Idempotent

```ssl
sSql := "update runs set fromsampd = {d '" + sDate + "'} where sessionid = ?";
sSql2 := "delete from quotedetails where product not in('" + sList + "')";
```

ODBC escapes format as atomic spans — `}` separated from a following
alias, `{fn` names and `SQL_*` tokens uppercase, interior identifiers
keeping the author's casing — and a placeholder's interior is never
respaced:

### Before

```ssl
aRows := SQLExecute("select {fn ifnull(sc.owner,'')} as owner, {fn convert(SC.ITEMID, SQL_VARCHAR)}itemid from limssourcecontrol sc where sc.owner = ?sUser? and sc.moddate > {fn timestampadd(SQL_TSI_DAY, -30, current_timestamp)}");
```

### After

```ssl
aRows := SQLExecute("
    SELECT {fn IFNULL(sc.owner, '')} AS owner, {fn CONVERT(SC.ITEMID, SQL_VARCHAR)} itemid
    FROM limssourcecontrol sc
    WHERE sc.owner = ?sUser?
      AND sc.moddate > {fn TIMESTAMPADD(SQL_TSI_DAY, -30, current_timestamp)}
");
```

A `--` line comment inside reflowed SQL always ends its output line —
the following token starts a new line at the current nesting indent, or
the DBMS would read it as part of the comment:

### Before

```ssl
aRows := SQLExecute("select r.id from rules r where r.active = 1
  and ( -- rules with no mappings
    not exists (select m.id from mappings m where m.ruleid = r.id)
  ) and r.site = ?sSite?");
```

### After

```ssl
aRows := SQLExecute("
    SELECT r.id
    FROM rules r
    WHERE r.active = 1
      AND ( -- rules with no mappings
        NOT EXISTS (
            SELECT m.id
            FROM mappings m
            WHERE m.ruleid = r.id
        ))
      AND r.site = ?sSite?
");
```

A single-line SQL string that overflows 90 columns is reflowed by the SQL
engine (canonicalCompact, uppercase keywords), placeholders intact:

### Before

```ssl
sSql := "SELECT sample_id, sample_name, sample_status FROM samples WHERE sample_status = ?status? ORDER BY sample_id";
```

### After

```ssl
sSql := "
    SELECT sample_id, sample_name, sample_status
    FROM samples
    WHERE sample_status = ?status?
    ORDER BY sample_id
";
```

Bracket-quoted strings (the idiomatic style for SQL holding embedded
quotes) reflow the same way; the opening `[` closes with `]` (issue #81):

### Before

```ssl
sSql := [SELECT sample_id, sample_name, sample_status FROM samples WHERE sample_status = ?status? ORDER BY sample_id];
```

### After

```ssl
sSql := [
    SELECT sample_id, sample_name, sample_status
    FROM samples
    WHERE sample_status = ?status?
    ORDER BY sample_id
];
```

A split assignment — line break after `:=` and a dangling `;` — rejoins
and then takes the normal layout: inline when short (issue #140):

### Before

```ssl
sSQL :=
	"SELECT 1"
;
```

### After

```ssl
sSQL := "SELECT 1";
```

The same split shape with an over-long SQL string rejoins and reflows to
rule F:

### Before

```ssl
sSql :=
	"SELECT sample_id, sample_name, sample_status FROM samples WHERE sample_status = ?status? ORDER BY sample_id"
;
```

### After

```ssl
sSql := "
    SELECT sample_id, sample_name, sample_status
    FROM samples
    WHERE sample_status = ?status?
    ORDER BY sample_id
";
```

A message that starts with a SQL verb is no statement, on one line or
over several:

### Idempotent

```ssl
sMsg := "Delete from the list every sample that has been reported,
then select the next batch from the queue and update the status";
sAsk := "Select one from the list, or insert a new one into the rack";
```

A column spelled like a SQL word keeps its casing, and the same word
called as a function is cased as a keyword:

### Before

```ssl
sSql := "select Count, Year, count(*) as Total, year(LogDate) as LogYear from Summary where Level > 1 and Year = 2026 group by Count, Year, year(LogDate)";
```

### After

```ssl
sSql := "
    SELECT Count, Year, COUNT(*) AS Total, YEAR(LogDate) AS LogYear
    FROM Summary
    WHERE Level > 1
      AND Year = 2026
    GROUP BY Count, Year, YEAR(LogDate)
";
```

A split non-SQL string keeps its user layout — joining is scoped to
detected SQL:

### Idempotent

```ssl
sMsg :=
	"sample not found for the given identifier"
;
```

SQL that already spans lines is renormalized to the same layout:

### Before

```ssl
sSql := "SELECT sample_id
FROM samples
WHERE sample_status = ?status?";
```

### After

```ssl
sSql := "
    SELECT sample_id
    FROM samples
    WHERE sample_status = ?status?
";
```

CASE keeps its place after the clause keyword in `WHERE`, with WHEN/ELSE
4 past CASE and END aligned with it — the reference's own "CASE in WHERE"
example (issue #271; CASE used to drop to the clause column with WHEN 2
under it):

### Before

```ssl
aRows := SQLExecute("SELECT ordno, testcode, result_value FROM ordresult r INNER JOIN specifications s ON s.testcode = r.testcode WHERE CASE WHEN r.result_value IS NULL THEN 'Missing' WHEN r.result_value < s.low_limit THEN 'Below' ELSE 'Pass' END != 'Pass'");
```

### After

```ssl
aRows := SQLExecute("
    SELECT ordno, testcode, result_value
    FROM ordresult r
    INNER JOIN specifications s
      ON s.testcode = r.testcode
    WHERE CASE
              WHEN r.result_value IS NULL THEN 'Missing'
              WHEN r.result_value < s.low_limit THEN 'Below'
              ELSE 'Pass'
          END != 'Pass'
");
```

The same shape in `ORDER BY`:

### Before

```ssl
aRows := SQLExecute("SELECT ordno, testcode FROM ordtask ORDER BY CASE WHEN status = 'L' THEN 1 WHEN status = 'C' THEN 2 ELSE 3 END, ordno");
```

### After

```ssl
aRows := SQLExecute("
    SELECT ordno, testcode
    FROM ordtask
    ORDER BY CASE
                 WHEN status = 'L' THEN 1
                 WHEN status = 'C' THEN 2
                 ELSE 3
             END, ordno
");
```

And in an `UPDATE ... SET` assignment, where WHEN used to land left of
the assignment it belongs to:

### Before

```ssl
RunSQL("UPDATE ordtask SET status = CASE WHEN result_value > high_limit THEN 'High' WHEN result_value < low_limit THEN 'Low' ELSE 'Normal' END WHERE ordno = ?", "", {sOrdNo});
```

### After

```ssl
RunSQL("
    UPDATE ordtask SET
        status = CASE
                     WHEN result_value > high_limit THEN 'High'
                     WHEN result_value < low_limit THEN 'Low'
                     ELSE 'Normal'
                 END
    WHERE ordno = ?
", "", {sOrdNo});
```

A CASE that is a THEN value starts its own line 4 past its WHEN, with its
own branches 4 past it (reference §5.3; it used to collapse back to the
outer CASE's column):

### Before

```ssl
aRows := SQLExecute("SELECT ordno, CASE WHEN status = 'Complete' THEN CASE WHEN result_value IS NULL THEN 'No Result' WHEN result_value > threshold THEN 'OOS' ELSE 'Within Spec' END ELSE 'Incomplete' END AS evaluation FROM ordresult");
```

### After

```ssl
aRows := SQLExecute("
    SELECT ordno,
           CASE
               WHEN status = 'Complete' THEN
                   CASE
                       WHEN result_value IS NULL THEN 'No Result'
                       WHEN result_value > threshold THEN 'OOS'
                       ELSE 'Within Spec'
                   END
               ELSE 'Incomplete'
           END AS evaluation
    FROM ordresult
");
```

When a branch would overflow with its value inline, every THEN value of
that CASE goes 4 past its WHEN; a short ELSE stays inline, and its sign
stays attached (reference §5.2; `ELSE -1` used to become `ELSE - 1`):

### Before

```ssl
aRows := SQLExecute("SELECT ordno, testcode, CASE WHEN status = 'Complete' THEN ROUND(result_value / baseline_value * 100, 2) + bias_adjustment WHEN status = 'Pending' THEN 0 ELSE -1 END AS pct_of_baseline FROM ordresult");
```

### After

```ssl
aRows := SQLExecute("
    SELECT ordno, testcode,
           CASE
               WHEN status = 'Complete' THEN
                   ROUND(result_value / baseline_value * 100, 2) + bias_adjustment
               WHEN status = 'Pending' THEN
                   0
               ELSE -1
           END AS pct_of_baseline
    FROM ordresult
");
```

A CASE that fits inside an aggregate's argument list stays inline
(reference §2.7):

### Before

```ssl
aRows := SQLExecute("SELECT customer_id, COUNT(*) AS total_tasks, SUM(CASE WHEN status = 'Complete' THEN 1 ELSE 0 END) AS done FROM order_tasks GROUP BY customer_id");
```

### After

```ssl
aRows := SQLExecute("
    SELECT customer_id, COUNT(*) AS total_tasks,
           SUM(CASE WHEN status = 'Complete' THEN 1 ELSE 0 END) AS done
    FROM order_tasks
    GROUP BY customer_id
");
```

A short WHEN predicate keeps its AND/OR on the WHEN line; a long one
breaks before each AND/OR, one step past WHEN (issue #286):

### Before

```ssl
aRows := SQLExecute("SELECT s.sample_id, CASE WHEN s.status = 'A' AND s.priority = 1 THEN 'urgent' WHEN s.status_code_for_the_sample = 'B' AND s.priority_level_of_the_sample = 2 AND s.department_code = 'QC' THEN 'review' ELSE 'normal' END AS label FROM samples s");
```

### After

```ssl
aRows := SQLExecute("
    SELECT s.sample_id,
           CASE
               WHEN s.status = 'A' AND s.priority = 1 THEN 'urgent'
               WHEN s.status_code_for_the_sample = 'B'
                   AND s.priority_level_of_the_sample = 2
                   AND s.department_code = 'QC' THEN 'review'
               ELSE 'normal'
           END AS label
    FROM samples s
");
```

A string continued with `+` keeps its closing quote on its last character,
so the table name stays whole:

### Before

```ssl
sSql := "select ordno, status
from orders_" + sYear + " where status = 'A'";
```

### After

```ssl
sSql := "
    SELECT ordno, status
    FROM orders_" + sYear + " where status = 'A'";
```

Temporary tables, variables, bracketed names and named arguments keep
their spelling, and an alias or column spelled like a keyword its casing:

### Before

```ssl
sSql := "select t.Key, t.lvl as Level, emp# from tests t inner join #tmp o on o.[Line-No] = t.lvl
where t.id = @id and calc(qty=>1) = 0x1F";
```

### After

```ssl
sSql := "
    SELECT t.Key, t.lvl AS Level, emp#
    FROM tests t
    INNER JOIN #tmp o
      ON o.[Line-No] = t.lvl
    WHERE t.id = @id
      AND calc(qty => 1) = 0x1F
";
```

A complex placeholder keeps its interior byte for byte (issue #327):

### Before

```ssl
:DECLARE aRows, sPrefix, sSuffix, nBase;
aRows := SQLExecute("select ordno, ordkey, ordseq, status from orders where ordkey = ?sPrefix + sSuffix? and ordseq > ?nBase * 2?");
```

### After

```ssl
:DECLARE aRows, sPrefix, sSuffix, nBase;

aRows := SQLExecute("
    SELECT ordno, ordkey, ordseq, status
    FROM orders
    WHERE ordkey = ?sPrefix + sSuffix?
      AND ordseq > ?nBase * 2?
");
```

A comment that leads the statement sits on its own line:

### Before

```ssl
:DECLARE bOk;
bOk := RunSQL("/* recent orders */ WITH recent AS (SELECT ordno FROM orders) SELECT ordno FROM recent");
```

### After

```ssl
:DECLARE bOk;

bOk := RunSQL("
    /* recent orders */
    WITH recent AS (
        SELECT ordno
        FROM orders
    )
    SELECT ordno
    FROM recent
");
```

MERGE's `UPDATE SET` lays out like a plain `UPDATE`: `SET` ends its
line and each assignment starts its own line:

### Before

```ssl
:DECLARE bOk;
bOk := RunSQL("merge into ordtask_summary tgt using source src on (tgt.ordno = src.ordno) when matched then update set tgt.result_count = src.cnt, tgt.updated_date = sysdate");
```

### After

```ssl
:DECLARE bOk;

bOk := RunSQL("
    MERGE INTO ordtask_summary tgt
    USING source src
    ON (tgt.ordno = src.ordno)
    WHEN MATCHED THEN
        UPDATE SET
            tgt.result_count = src.cnt,
            tgt.updated_date = SYSDATE
");
```

A `DELETE WHERE` under `WHEN MATCHED` keeps its `WHERE` with the `DELETE`
(issue #342):

### Before

```ssl
:DECLARE bOk;
bOk := RunSQL("merge into ordtask_summary tgt using source src on (tgt.ordno = src.ordno) when matched then update set tgt.status = src.status delete where tgt.status = 'X' and tgt.cnt = 0");
```

### After

```ssl
:DECLARE bOk;

bOk := RunSQL("
    MERGE INTO ordtask_summary tgt
    USING source src
    ON (tgt.ordno = src.ordno)
    WHEN MATCHED THEN
        UPDATE SET
            tgt.status = src.status
        DELETE WHERE tgt.status = 'X'
            AND tgt.cnt = 0
");
```

A query on a temporary table is SQL like any other:

### Before

```ssl
:DECLARE aRows;
aRows := SQLExecute("select ORDNO, STATUS from #Work where STATUS = 'Logged' and ORDNO <> 'X' and OWNER = ?sOwner?");
```

### After

```ssl
:DECLARE aRows;

aRows := SQLExecute("
    SELECT ORDNO, STATUS
    FROM #Work
    WHERE STATUS = 'Logged'
      AND ORDNO <> 'X'
      AND OWNER = ?sOwner?
");
```

## Rationale

This is the formatter's most-reversed decision (see history): "never touch
strings" lost to the value of readable embedded SQL, then over-eager SQL
rewriting broke short assignments (#64). The settled contract is the narrow
middle: only detected SQL, only when it doesn't already fit on one line,
everything else byte-preserved. Any future change to this boundary edits
this entry first.
