---
id: diag.bare_keyword_statement
title: Statement keyword written without its colon
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/bare_keyword_statement_test.go
history:
  - date: 2026-12-24
    ref: "issue #403"
    note: >-
      New. `EXITFOR;` for `:EXITFOR;` compiles as the reading of a variable
      and fails when the line runs; no rule reported it. An error by
      default, so breaking under D16. The production corpus has twelve
      such statements, all `return;` in JavaScript that an
      `:BEGININLINECODE` body holds, and gets no finding.
issues:
  - 403
---

## Behavior

Flags a statement that is one bare word, `EXITFOR`, `EXITWHILE`,
`EXITCASE`, `LOOP` or `RETURN` in any letter case. Without its colon the
word is the name of a variable; the statement reads it, and fails when the
line is reached. The message gives the keyword with its colon, the range
covers the word, and a preferred quick fix writes the colon
(feature.code_actions).

The word is the one finding. `undeclared_variable` does not report it too,
and `prefer_exitcase` takes a branch that ends in a bare `EXITCASE;` or
`RETURN;` as one that ends in the keyword.

It must NOT flag:

- the keyword itself (`:EXITFOR;`);
- a word the file declares or assigns: it is a variable there;
- the word in a longer statement (`RETURN nA;` does not parse, and is
  `unexpected_token`'s);
- the text of an `:BEGININLINECODE` body or a `:REGION`, a string or a
  comment;
- a block keyword without its colon (`ENDIF;`, `NEXT;`), which leaves its
  block open: `unclosed_block` reports that.

## Examples

### Flags

```ssl
:DECLARE i, aItems;
aItems := {1, 2, 3};
:FOR i := 1 :TO Len(aItems);
	:IF aItems[i] == 2;
		EXITFOR;
	:ENDIF;
:NEXT;
```

### Flags

```ssl
:PROCEDURE Demo;
	:DECLARE nA;
	nA := 1;
	Return;
:ENDPROC;
```

### Does not flag

```ssl
:DECLARE i, aItems;
aItems := {1, 2, 3};
:FOR i := 1 :TO Len(aItems);
	:IF aItems[i] == 2;
		:EXITFOR;
	:ENDIF;
:NEXT;
```

### Does not flag

```ssl
:DECLARE Loop;
Loop := 1;
Loop;
```

### Does not flag

```ssl
:BEGININLINECODE Script;
function stop() {
	halt();
	return;
}
:ENDINLINECODE;
```

## Rationale

The line looks like the statement it is not, and the loop or the branch
goes on. A statement that is one name does nothing in SSL, so the only
other reading is a variable of that name, which a file that has one
declares or assigns.
