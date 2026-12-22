---
id: diag.exitcase_last_in_branch
title: EXITCASE not the last statement directly in its branch
kind: diagnostic
status: active
authority: authoritative
schema_ref: blocks.case.exitcase_placement
default_severity: error
config:
  - ssl.diagnostics.rules
severity_overridable: true
suppressible: true
tests:
  - internal/providers/exitcase_placement_test.go
history:
  - date: 2026-10-13
    ref: "issues #265, #273"
    note: >-
      Introduced. The reference (keywords/EXITCASE.md, verified on
      STARLIMS 12) and the style guide's exitcase_last_in_branch rule
      state that :EXITCASE is valid only as the last statement directly
      in a :CASE/:OTHERWISE branch; v0.24.0 reported neither a nested
      :EXITCASE nor a statement after one. Zero findings on the
      production corpus (6,228 files), as expected for code that
      compiles.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      The end of the file counted as a statement, so a branch being typed
      was reported the moment `:EXITCASE;` was written with nothing after
      it, at the place after the `;`. The end of the text is no longer a
      statement. A statement after the `:EXITCASE` is reported as before,
      also when the file ends in it.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A :REGION after :EXITCASE was called a statement that does not compile;
      the SSL runner runs it. A region is text, no statement. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A :PROCEDURE or :ENDPROC ends every block left open before it
      (unclosed_block's): a clause in the next procedure is no clause of
      that block. Raised by an independent checker.
issues: []
---

## Behavior

Flags an `:EXITCASE` that is not the last statement directly in the body
of its `:CASE` or `:OTHERWISE` branch. Each form is a compile error
(`unexpected token`), so the severity is error. Three cases:

- **Nested.** An `:EXITCASE` inside a block (`:IF`, `:WHILE`, `:FOR`,
  `:TRY`, including their `:ELSE`/`:CATCH`/`:FINALLY` parts) within the
  branch. The range covers that `:EXITCASE`.
- **Not last.** A statement after a direct `:EXITCASE`, before the
  branch's next `:CASE`, `:OTHERWISE` or `:ENDCASE`. The range covers the
  first such statement's first token, once per branch. A second
  `:EXITCASE` counts as a statement.
- **Outside.** An `:EXITCASE` with no enclosing `:BEGINCASE`.

Blocks are tracked on a stack, so a nested `:BEGINCASE` inside a branch
has its own branches: an `:EXITCASE` that ends an inner branch is direct
there, and the outer branch can still end with its own `:EXITCASE` after
the inner `:ENDCASE`.

It must NOT flag:

- an `:EXITCASE` that is the last statement of its branch, including
  after a `:RETURN` (`exitcase_after_return` reports that pair as
  unreachable, at hint);
- comments after the `:EXITCASE`: they are not statements;
- an `:EXITCASE;` with nothing after it but the end of the file, as
  stands while the block is being typed: the end of the text is not a
  statement (`unclosed_block` reports the open `:BEGINCASE`);
- a branch with no `:EXITCASE` (that is `prefer_exitcase`).

`prefer_exitcase` still counts a nested `:EXITCASE` as ending its branch,
so the clause is reported once, here, as the compile error, not twice.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
	:PARAMETERS nX, bY;
	:BEGINCASE;
	:CASE nX == 1;
		:IF bY;
			:EXITCASE;
		:ENDIF;
	:OTHERWISE;
		:EXITCASE;
	:ENDCASE;
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
	:PARAMETERS nX;
	:DECLARE nZ;
	:BEGINCASE;
	:CASE nX == 2;
		:EXITCASE;
		nZ := 1;
	:OTHERWISE;
		:EXITCASE;
	:ENDCASE;
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
	:EXITCASE;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:PARAMETERS nX, bY;
	:DECLARE nZ;
	:BEGINCASE;
	:CASE nX == 1;
		:BEGINCASE;
		:CASE bY;
			nZ := 1;
			:EXITCASE;
		:ENDCASE;
		:EXITCASE;
	:OTHERWISE;
		nZ := 2;
		:EXITCASE;
		/* trailing comment;
	:ENDCASE;
:ENDPROC;
```

### Does not flag

The block is being typed and the file ends after the `:EXITCASE;`.

```ssl
:PROCEDURE Demo;
	:PARAMETERS nX;
	:BEGINCASE;
	:CASE nX == 1;
		:EXITCASE;
```

## Rationale

The reference says `:EXITCASE` "is valid only as the last statement of a
`:CASE` or `:OTHERWISE` branch ... directly in the branch body", and lists
both a statement after it and an `:EXITCASE` inside an `:IF` as
compile-time errors. The style guide records the same rule as
`exitcase_last_in_branch` (`level: authoritative`, severity error), so
this entry uses that slug. The LSP reports it so the compile failure is
seen before check-in. The outside-`:BEGINCASE` form follows from the same
"valid only" statement.
