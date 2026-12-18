---
id: diag.declare_initializer
title: ":DECLARE or :PUBLIC with inline initializer"
kind: diagnostic
status: active
authority: authoritative
schema_ref: declarations.declare_rule
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-08-07
    ref: "issue #138"
    note: >-
      Introduced: :DECLARE statements carrying inline initializers
      (:DECLARE x := 1;) were silently accepted as valid. Authoritative SSL
      permits only a comma-separated identifier list; class-level fields
      "initialized" this way are silently never assigned at runtime.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Rationale no longer says both 'syntax error' and 'silently never
      assigned'; the generated code passed this tool's validation while
      the language rejects it.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      A list that is missing its `;` ends where unexpected_token reports it
      broken. The rule read on to the next `;` and reported the `:=` of the
      next statement as an initializer.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A `:=` in a `:PUBLIC` list is reported too. `:PUBLIC gCount := 1;`
      got no diagnostic: unexpected_token leaves a `:=` in a declaration
      list to this rule, and this rule read `:DECLARE` only. The statement
      does not compile, as `:DECLARE gCount := 1;` does not.
issues: []
---

## Behavior

Flags each `:=` operator appearing inside a `:DECLARE` or a `:PUBLIC`
statement (from the keyword through its terminating `;`). The message
names the keyword. `:PUBLIC` takes a list of names as `:DECLARE` does
(grammar: `PublicStatement ::= ":" "PUBLIC" IdentifierList`), and a `:=`
in it fails to compile in the same way. Authoritative SSL accepts
only `:DECLARE ident(, ident)*;` — in every context: procedure locals,
script level, class fields, and data-source files alike. Initialization must
be a separate assignment statement (for class fields, in the Constructor).
One diagnostic per initializer, ranged on the `:=` operator. A list that is
missing its `;` ends where a `,` or `;` was due (`:DECLARE nCount, nTotal`
and then `nCount := 1;` on the next line): `unexpected_token` reports the
missing `;`, and the `:=` of the statement after it is not an initializer.

The check runs in ordinary SSL files and in SSL-mode data-source files. (In
data-source files `:PARAMETERS` takes inline `:=` defaults — that form is
required there, see `datasource_default_required` — but `:DECLARE` never
does; data-source coverage is pinned by a Go test since this entry's spec
fences run without `is_data_source_file`.)

It must NOT flag:

- `:DECLARE` with a plain identifier list, single or comma-separated;
- assignment statements on lines after the `:DECLARE`;
- `:=` in any other statement, including `:PARAMETERS p := v` data-source
  headers;
- `:=` in comments or string literals.

## Examples

### Flags

```ssl
:PUBLIC gCount := 1;
```

### Flags

```ssl
:PROCEDURE Demo;
	:DECLARE nCount := 1;
:ENDPROC;
```

### Flags

```ssl
:CLASS Demo;
:DECLARE sName := "X";
```

### Flags

```ssl
:PROCEDURE Demo;
	:DECLARE nOne := 1, nTwo := 2;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE nCount;
	nCount := 1;
:ENDPROC;
```

### Does not flag

```ssl
:CLASS Demo;
:DECLARE sName, nCount;
:PROCEDURE Constructor;
	sName := "X";
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE sText;
	sText := "a := b";
	/* comment with x := 1;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
:DECLARE nCount, nTotal
nCount := 1;
nTotal := nCount;
:RETURN nTotal;
:ENDPROC;
```

## Rationale

Authoritative language behavior (issue #138): the runtime accepts only an
identifier list after `:DECLARE`, so an inline initializer is a syntax error
— hence error severity. The missing diagnostic was actively dangerous:
generated code containing `:DECLARE CONST_X := ...;` lines passed this
tool's validation cleanly, so the invalid declarations surfaced only when
the code met STARLIMS. The tree-sitter-ssl grammar (`declaration_statement_declare` =
identifier list only) already agreed with this rule; the LSP was the
outlier.
