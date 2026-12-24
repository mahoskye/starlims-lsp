---
id: diag.datasource_default_required
title: Data source parameter missing its inline default
kind: diagnostic
status: active
authority: authoritative
schema_ref: module_structure.data_source_modules.lint_rules.datasource_default_required
default_severity: error
config:
  - ssl.diagnostics.rules
severity_overridable: true
suppressible: true
spec_options:
  is_data_source_file: true
tests:
  - internal/providers/providers_test.go
  - internal/providers/parameter_defaults_test.go
history:
  - date: 2026-03-30
    ref: "commit f6e78ef"
    note: >-
      Introduced with data source file support (.ds/.ds.txt): data sources
      declare parameter defaults inline in :PARAMETERS rather than via
      separate :DEFAULT statements.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-08-07
    ref: "issue #147, ssl-style-guide#48"
    note: >-
      Removed. The rule's premise was judged wrong: production .ds files
      appeared to use `:PARAMETERS p1;` with no inline default, so the
      rule was taken to false-flag valid files, and the style-guide schema
      was changed to `default_required: false` (ssl-style-guide#48).
      Constant, check, and tests deleted.
  - date: 2026-10-13
    ref: "issues #263, #269; ssl-style-guide#82, PR ssl-style-guide#104"
    note: >-
      Reinstated, narrowed to the script-level :PARAMETERS. On STARLIMS 12
      a data source in SSL or SQL mode whose :PARAMETERS has a name
      without an inline default fails when it runs ("No default value for
      one or more parameters."), whatever the caller passes; the reference
      (keywords/PARAMETERS.md) and the style guide (default_required: true,
      lint at error) now both say so. The 2026-08 removal is explained by
      scope, not by the runtime: the old check read every :PARAMETERS
      statement in the file, including the signatures of procedures
      defined inside a data source, which are ordinary procedure
      parameters and never take inline defaults. Those were the
      "defaultless" production cases. On the production corpus (1,608
      .ds files) the narrowed rule reports nothing: every script-level
      data-source parameter there has a default.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The data source's parameters are its first :PARAMETERS, wherever it
      stands, as the builder reads them: a helper procedure written above
      the data source's own :PARAMETERS has its names checked, and fails
      in the SSL runner without defaults. Before, only a :PARAMETERS
      outside every procedure was checked.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A comment holding a `;` inside the first `:PARAMETERS` is flagged:
      the builder cuts the list at that `;`, and the SSL runner's RunDS
      fails `:PARAMETERS nLab := 1, /* the lab;` then `nB := 2;` with "No
      default value for one or more parameters", in an SSL and a SQL data
      source. It got no finding. Found by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A `:=` with nothing after it (`nA :=;`, `nA :=, nB := 2;`) passed; the
      builder reads it as no default ("No default value for one or more
      parameters"). It is now reported. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      An empty item in a data source's own :PARAMETERS (`nA := 1,, nB := 2`,
      a leading or a trailing comma) got no finding, and RunDS refuses each
      ("Incorrect syntax in :PARAMETERS"). It is reported at the comma. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A comment holding `;` inside the last default (`sB := "a" + /* c;` then
      `"b";`) was reported; RunDS gives 'ab'. The builder cuts the list at that
      `;` only at depth 0, and refuses the cut item only when it has no `:=`
      with a value, as after a comma; the rule reads it so now. Raised by an independent checker.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      The fourteenth pass read every comment cut in a last default as harmless.
      RunDS fails one whose rest holds a `,` of the list or a closed comment's
      `*/`, and in a SQL data source every one; a `:PARAMETERS` in a `:REGION`
      body before the data source's own was missed. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A comment holding a comma, cut by its ';' after the last default, had no
      finding; the builder reads an item with no default after the comma
      (RunDS: "No default value for one or more parameters"). Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A comma in any comment of the first :PARAMETERS, closed by `*/` or not,
      had no finding: the builder splits the list at it and reads a parameter
      with no default (RunDS: "No default value for one or more parameters").
      It is flagged on the comment now, and a name after it is not. Raised by
      an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      An SSL data source's parameters are read from the file's text as
      the data source builder reads them, in place of several readings
      of its statements that each missed a case: a comment closed with
      `*/` in the list, a quote or bracket in a comment the list ends
      in, a `:PARAMETERS` in quotes in a :REGION body before the data
      source's own (flagged where the builder skips it), and a quote a
      :REGION body opens that hides the data source's own (not flagged,
      and RunDS fails). A `:parameters` in lowercase is plain SSL to the
      builder: with no inline default it runs and is no longer flagged,
      and its inline defaults are. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A comment in any item of an SSL data source's list is read as SSL
      reads the :DEFAULT line the builder writes for it: one closed with
      `*/` in the last default (`1 + /* c */ 2;`, `:=/* c */ 2;`), and
      one whose `;` stands in a bracket the builder skips (`1 /* see
      [a;, nB := [b];`), had no finding where RunDS fails. Raised by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A comment's quote that the builder pairs with a string's, a
      comment in a name or an earlier item that runs past it, and a
      bracket string holding a quote (read as SQL, and so reported
      falsely or not at all) are read as the builder reads them. Raised
      by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      An item of an SSL data source's own :PARAMETERS that is not a name
      and one expression is flagged on the first token its `:DEFAULT`
      line does not read: a missing `,` between two items validated
      clean (RunDS: "Expected ;, found nB"). Each shape run in the SSL
      runner. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A default glued to its exponent (`1e2`) in an SSL data source is
      left to scientific_notation (the SSL runner: RunDS gives 100); it
      was also called a value the builder cannot write. Raised by an
      independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      The finding on a `:PARAMETERS` in a `:REGION` body no longer says
      the data source fails: the SSL runner runs one with no :PARAMETERS
      of its own (5) or with one without defaults, and fails only on an
      inline default there ("Expected ;, found :="). It says the builder
      rewrites the region's text and leaves the data source's own list
      plain SSL. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A comment in the last default whose ';' had text after it (`nA
      := /* a;b */ 3`) was not flagged where that text does not go
      on with the value as code (RunDS: "Expected expression, found
      /"); the :DEFAULT line the builder writes is now parsed whole,
      value and the code after the comment, which also covers what
      three token checks did. A comment begun in a name that SSL
      ends past its `:=` takes the ',' the builder writes after the
      name, and is flagged ("Expected IDENT, found :"). Raised by an
      independent checker.
  - date: 2026-12-24
    ref: "issue #411"
    note: >-
      `:= /* c; */ 3` is comment_text_after_terminator's now, which names
      the `*/`; the default is right once that is gone.
issues: []
---

## Behavior

Data-source-only rule (the file must be detected as a data source — URI
ending in `.ds` or `.ds.txt`; the spec fences run with
`is_data_source_file: true`). Applies in both data-source modes: in an SSL
data source to the whole file, in a SQL data source to the
`:PARAMETERS` header (after any masked header comment).

In an SSL data source the file's text is read as the data source builder
reads it (the SSL runner's model of it, from the compiler's source), not
as SSL statements. The builder takes the first `:PARAMETERS`, written in
capitals and followed by white space, that stands outside a quoted span
(`'…'` or `"…"`, over lines), a bracket span (`[…]`) and a comment up to
its first `;`. A quote that a `:REGION` body opens pairs with the next
one wherever it is, so it can hide the data source's own `:PARAMETERS`.
Its list runs to the first `;` outside quotes and brackets, splits at
every `,` there, and counts the quotes, brackets, parentheses and braces
of a comment as well: a comment's `*/` closes nothing to it. The builder
rewrites the list into `:DEFAULT` lines, and every later `:PARAMETERS` is
plain SSL. So it flags, at error severity:

- a name of the list with no inline `:=` default, or with nothing after
  its `:=`, ranged on the name ("No default value for one or more
  parameters");
- a piece the builder reads as a parameter because a comment holds the
  `,` or `;` it cuts at (`nLab := 1, /* the lab;` then `nB := 2;`,
  `nLab := 1, /* the lab */ ;`, `/* lab, site */`), ranged on the comment;
  a name after it, which the builder never reads, is not flagged;
- a comment in an item that leaves its `:DEFAULT` line failing: the
  builder writes each item as `:DEFAULT name, value;`, and SSL ends a
  comment at the next `;`. One the item's text does not end takes that
  line's `;`, and what follows continues the expression: the next item's
  `:DEFAULT`, or after the last item the file's next statement
  (`1 + /* c */ 2;`, `1 /* c */;`, `Max(1, /* c */ 2)`, "Expected ;,
  found nA"); a `,` of the list after it (`1 /* c;` then `, nB := 2;`)
  fails alike. A `*/` after the comment's `;` (`:= /* c; */ 3`) does too,
  but is all that is wrong there: comment_text_after_terminator reports it
  and this rule does not. Only the rest of a
  statement that goes on with the value runs (`"a" + /* c;` then `"b";`,
  `Max(2 /* c; , 3)`). One ended at a `;` the builder skipped, in a
  bracket or quote to it, leaves the item's text after it as code
  (`1 /* see [a;, nB := [b];`, "Expected ,, found :="). The builder
  writes a name in both lines, so a comment in a name that ends at its own
  `;` leaves the name (`/* [x; nA := [b];` runs); one in a name, or in an
  item before the last, that runs past it takes its line's `;`, and the
  builder's next line goes on from it (`nA /* c */ := 1, nB := 1 /* e;;`,
  "Expected ;, found :"). A second comment in the statement a first one
  runs into takes the next `;` alike. Ranged on the comment;
- a quote in a comment of the list that the builder pairs with a string's,
  so that the `;` it ends the list at stands in that string
  (`/* the user's list; sSep := ';', nMax := 10;`, "Expected ,, found
  :="); ranged on the comment. A quote in a bracket string (`[it's]`)
  opens nothing to the builder, which reads the bracket as one span;
- an item whose `:DEFAULT name, value;` line does not compile: a name
  that is not one name (`n A := 1`, `1x := 1`, `nA[1] := 1`), or a value
  that is not one expression (`nA := 1 2`, `nA := (1, 2)`), a missing
  `,` between two items among them (`nA := 1` then `nB := 2;`, "Expected
  ;, found nB"); ranged on the first token the line does not read;
- a list the builder refuses ("Incorrect syntax in :PARAMETERS"): an empty
  item (`nA := 1,, nB := 2`), a quote, bracket, parenthesis or brace
  never closed or closing nothing, one in a comment too (`/* the user's
  day;` then `;`), or no `;` to end it; ranged on that character, or on
  the comment that holds it;
- a `:PARAMETERS` in a `:REGION` body before the data source's own, which
  the builder takes; ranged on it;
- the inline defaults of a `:PARAMETERS` the builder does not take (one
  not in capitals, or one a quote opened before it runs past): they are
  plain SSL, and do not compile ("Expected ;, found :="); ranged on the
  first of them. A `:parameters` with no inline default is plain SSL that
  runs, and is not flagged.

In a SQL data source the `:PARAMETERS` header reaches the rules with its
comments rewritten, and is read from its statements: each name of the
first `:PARAMETERS` with no inline default, a comment whose `;` the
builder cuts the list at, the rest being no SQL (a comment closed with
`*/` there, `/* old; kept */`, and a `;` in a quoted default, the builder
skips; feature.data_sources A38), and an empty item are flagged.

It must NOT flag:

- a name that has an inline default;
- a later `:PARAMETERS`, such as that of a `:PROCEDURE` defined after the
  data source's own: an ordinary procedure signature, not the data
  source's interface (an inline default there is
  `inline_default_outside_datasource`'s);
- any `:PARAMETERS` in a file that is not a data source (there,
  `inline_default_outside_datasource` reports the opposite form).

## Examples

### Flags

```ssl
:PARAMETERS sStatus := "A", nMaxRows;
:RETURN SQLExecute("SELECT sample_id FROM sample WHERE status = ?sStatus?");
```

### Flags

```ssl
/* Orders by status */
:PARAMETERS sStatus;
SELECT order_id FROM orders WHERE status = @sStatus
```

### Flags

```ssl
:PROCEDURE Helper;
	:PARAMETERS nInner;
	:RETURN nInner * 2;
:ENDPROC;
:PARAMETERS nOuter := 1;
:RETURN nOuter + DoProc("Helper", {2});
```

### Does not flag

```ssl
:parameters sStatus;
:RETURN sStatus;
```

### Does not flag

```ssl
:PARAMETERS sStatus := "A", aIds := {1, 2}, sMode := Upper("a,b");
:RETURN SQLExecute("SELECT sample_id FROM sample WHERE status = ?sStatus?");
```

### Does not flag

```ssl
:PARAMETERS sStatus := "A";
:PROCEDURE Helper;
	:PARAMETERS sInner;
	:RETURN sInner;
:ENDPROC;
:RETURN DoProc("Helper", {sStatus});
```

## Rationale

The data source builder needs a default for each parameter it rewrites;
without one the data source fails at run time with "No default value for
one or more parameters.", even when the caller passes that parameter.
That is a hard failure, so the severity is error, matching the style
guide's `datasource_default_required` (level authoritative, severity
error). The 2026-08 removal record above is kept: its lesson is that the
false positives came from checking procedure signatures, and the rule is
now scoped so they cannot recur.
