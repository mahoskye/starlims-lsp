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
      such statements, all `return;` in JavaScript that a `:REGION`
      holds, and gets no finding.
  - date: 2026-12-24
    ref: "inline-code bodies"
    note: >-
      The word is flagged in a `:BEGININLINECODE` body too. The entry
      took a body for free text, with JavaScript as its example; the
      reference (keywords/BEGININLINECODE) has it as SSL that must
      compile, and free text belongs in a `:REGION`. The history above
      also named the wrong block for the corpus's twelve. None of the
      corpus's five bodies holds such a statement.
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

A `:BEGININLINECODE` body is SSL that runs when `ExecUdf` is given it, so
the word is flagged there too. As for every finding in a body, no quick fix
edits it (feature.code_actions A15).

It must NOT flag:

- the keyword itself (`:EXITFOR;`);
- a word the script declares or assigns: it is a variable there, and in an
  inline-code body, since `ExecUdf` code sees the variables of the script
  that runs it. A word a body declares or assigns is a variable in that
  body only;
- the word in a longer statement (`RETURN nA;` does not parse, and is
  `unexpected_token`'s);
- the text of a `:REGION`, a string or a comment;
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

### Flags

```ssl
:BEGININLINECODE FirstTwo;
:DECLARE i;
:FOR i := 1 :TO 10;
	:IF i == 2;
		EXITFOR;
	:ENDIF;
:NEXT;
:RETURN i;
:ENDINLINECODE;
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
:REGION Script;
function stop() {
	halt();
	return;
}
:ENDREGION;
```

## Rationale

The line looks like the statement it is not, and the loop or the branch
goes on. A statement that is one name does nothing in SSL, so the only
other reading is a variable of that name, which a file that has one
declares or assigns.
