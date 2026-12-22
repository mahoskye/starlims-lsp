---
id: diag.missing_semicolon
title: Last statement of the file has no semicolon
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/missing_semicolon_test.go
history:
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      New. A file whose last statement has no `;` got no finding at all:
      `unexpected_token` names a token that should not be there, and at
      the end of the file there is none, so its entry left the case to "a
      missing-terminator rule of its own". Found while a SQL data source
      whose `:PARAMETERS` list has no `;` was being mended. The SSL runner
      built from the compiler's source refuses each such file with
      "Expected ;, found end of input": a declaration, an assignment, a
      `:RETURN`, a call and an `:ENDPROC` were tried.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Two statements the rule passed over are flagged: an `:INCLUDE` or
      `:INHERIT` whose dotted path ends the file with no `;`, whose last
      part the lexer reads as a token it does not know, and a SQL data
      source's header statement with no `;` above another header
      statement, which the data source builder of the sibling project
      refuses ("Incorrect syntax in :PARAMETERS") or drops. Found by an
      independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      In a SQL data source whose header's last statement has no `;`, the
      message says it is not ended before the SQL, not that it is the
      file's last. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A SQL data source's directive whose value ends in a dotted
      name, with no `;` (`:TABLENAME := dbo.T`,
      `:INVARIANTDATECOLUMNS := dX, T.dY`), got no finding, though
      `:TABLENAME := T` did; RunDS sent the directive to the
      database ("near ":TABLENAME": syntax error"). The dotted part
      is read as the name it is, as in an :INCLUDE path.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-sixth pass (C13): a SQL data source's last directive
      whose value is empty or goes on (`:TABLENAME :=`, `T,`, `T +`,
      a comment alone) with no `;` took the SQL below as its value,
      where no rule looks, and nothing was reported; the builder
      sends it to the database ("near ":TABLENAME": syntax error").
      It is flagged on the directive's keyword.
issues: []
---

## Behavior

Flags a file whose last statement does not end with `;`. Every SSL statement ends with one, the last of the file included — `:ENDINLINECODE;`
included, consistent with `diag.unclosed_block` and `feature.formatting` — and the
compiler refuses a file that stops before it. The range covers the last token of
the statement, after which the `;` belongs; the message is `Missing ';' -
the last statement of the file is not ended`.

White space and comments after the statement do not end it. A comment is a
statement of its own with its own `;`, so `x := 1 /* why;` still lacks the
statement's.

An `:INCLUDE` or `:INHERIT` is a statement like any other: with a dotted
path and no `;` at the end of the file it is flagged on the last part of
the path, and the SSL runner refuses it the same way. A SQL data
source's last builder directive with no `;` whose value ends in a dotted
name (`:TABLENAME := dbo.T` before the SQL), or is empty or goes on
(`:TABLENAME :=`, `T,`, `T +`), taking the SQL below it as its value,
goes to the database ("near ":TABLENAME": syntax error"); it is flagged
on the directive's keyword.
A `:PARAMETERS` left so is reported where its list stops reading.

At most one finding at the end of a file. While a line is being typed it is the last
statement and has no `;` yet, so the finding stands at the end of the file
until the line is finished; it is true for as long as it shows.

It applies to whatever the pipeline reads as SSL: a script, a class file,
an SSL-mode data source, and the directive header of a SQL data source
(feature.diagnostics_pipeline), where a `:PARAMETERS` list with no `;`
makes the data source fail to build. There a header statement with no
`;` above another header statement (`:PARAMETERS nLab := 1` above
`:DSN := LIMS;`) is flagged too, with the message `Missing ';' - the
header statement is not ended before the next one`: the data source
builder refuses the list, and drops a directive written so.

One finding per cause across rules. It must NOT flag:

- a file that ends with `;`, with or without a line break after it, and a
  file with no statement at all (empty, blank, comments only);
- text that runs to the end of the file for a cause another rule reports:
  a string with no closing quote (`unterminated_string`), a comment with
  no `;` (`comment_termination`), a code block or another opener with no
  closer (`unclosed_delimiter`), a `:REGION` with no `:ENDREGION`
  (`unclosed_block`);
- a last statement the parser could not read, which already carries an
  `unexpected_token` or `unknown_token`: where such a statement ends is
  not known, and what is wrong with it is already said.

## Examples

### Flags

```ssl
:DECLARE nCount;
nCount := 1;
:RETURN nCount
```

### Flags

```ssl
:PROCEDURE Total;
	:PARAMETERS nA, nB;
	:RETURN nA + nB;
:ENDPROC
```

### Flags

```ssl
:DECLARE nCount;
nCount := Len("abc") /* the comment has its own semicolon;
```

### Does not flag

```ssl
:DECLARE nCount;
nCount := 1;
:RETURN nCount;
```

### Does not flag

```ssl
:DECLARE sText;
sText := "a string that never closes
```

### Does not flag

```ssl
:DECLARE nCount;
nCount := Len("abc"
```

### Does not flag

```ssl
/* a file of comments only;
```

## Rationale

The file does not compile, and `--validate` called it valid. The finding
is placed on the statement's last token and not at the very end of the
file, because that is where the `;` is typed, and because a position past
the last character is not one every client can show. A statement that
does not parse is left to the rule that says why: adding "and its `;` is
missing" there would be a second finding for one mistake, about an end the
parser never found.
