---
id: diag.unclosed_block
title: Block opened but never closed
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
  - internal/lexer/lexer_test.go
history:
  - date: 2026-01-10
    ref: "commit 442fa69 (initial commit)"
    note: >-
      checkUnclosedBlocks shipped in the initial commit, including the
      recovery path that reports skipped openers when an end keyword
      matches a block deeper in the stack.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0, commit d744511)"
    note: Stable diagnostic code assigned; behavior unchanged.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      An :ENDFOR closing an open :FOR (endfor_invalid's finding) now
      closes that loop, so the typo no longer also reports
      unclosed_block on the :FOR.
  - date: 2026-10-13
    ref: "issue #255 (diagnostics audit, batch D)"
    note: >-
      Catalog audit: `:ENDFOR` now closes its `:FOR` silently. It is not
      SSL and endfor_invalid reports it, but leaving the `:FOR` on the
      stack also reported the loop as unclosed — two errors for one typo.
  - date: 2026-10-13
    ref: "issue #304"
    note: >-
      A `:REGION` whose closer shares a line with the end of its payload
      (`}:ENDREGION;`) is closed. The lexer only accepted a line-leading
      `:ENDREGION`, so the region swallowed the rest of the file and
      reported unclosed; shipped product code stores a JSON template in
      exactly this shape. A mid-line `:ENDREGION` still needs its `;` to
      close the region (feature.diagnostics_pipeline).
issues: []
---

## Behavior

Flags a block opener that is never closed. The tracked pairs are
`:IF`/`:ENDIF`, `:WHILE`/`:ENDWHILE`, `:FOR`/`:NEXT`,
`:BEGINCASE`/`:ENDCASE`, `:BEGININLINECODE`/`:ENDINLINECODE`,
`:TRY`/`:ENDTRY`, `:PROCEDURE`/`:ENDPROC`, `:REGION`/`:ENDREGION`.
The range covers the opener and the message names the expected terminator
(`Unclosed ':IF' - expected ':ENDIF'`). For `:REGION` and `:BEGININLINECODE`,
the closing keyword must be terminated by `;` (with only optional whitespace
between the keyword and `;`), matching the SSL style guide and
`feature.formatting` — a bare `:ENDINLINECODE` without `;` is treated as
body text rather than the block closer.

Two paths emit this code:

- **End of file**: every opener still on the stack when the file ends is
  reported.
- **Recovery**: when an end keyword does not match the innermost open
  block but does match one deeper in the stack, every opener above the
  match is reported as unclosed and the stack unwinds to the match — so
  an `:IF` missing its `:ENDIF` inside a procedure is caught at the
  `:ENDPROC`, on the `:IF` line, without cascading.

Always runs; per-rule severity/off is available through
`ssl.diagnostics.rules`.

It must NOT flag:

- correctly paired blocks, however deeply nested;
- a `:FOR` closed by the invalid `:ENDFOR` — `endfor_invalid` reports the
  token, and the scanner pairs it with the `:FOR` so one typo stays one
  finding;
- a stray end keyword with nothing open — that is `unmatched_block_end`;
- an end keyword that matches no open block at any depth — that is
  `mismatched_block_end`, and no opener is popped;
- a `:FOR` closed by the invalid `:ENDFOR` — `endfor_invalid` reports the
  typo, and the `:ENDFOR` still closes the loop it was meant to close
  (issue #255);
- a `:REGION` closed by a `:ENDREGION;` on the payload's last line
  (`}:ENDREGION;`): the complete closer ends the body wherever it sits on
  the line (issue #304, feature.diagnostics_pipeline).

## Examples

### Flags

```ssl
:IF nCount > 0;
	nCount := 1;
```

### Flags

```ssl
:PROCEDURE Demo;
	:IF nCount > 0;
		nCount := 1;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:DECLARE i;
	:FOR i := 1 :TO 10;
	:ENDFOR;
:ENDPROC;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:IF nCount > 0;
		nCount := 1;
	:ENDIF;
:ENDPROC;
```

### Does not flag

```ssl
:DECLARE i;
:FOR i := 1 :TO 3;
:ENDFOR;
```

### Does not flag

```ssl
:PROCEDURE BuildPayload;
	:RETURN GetRegion("Payload");
:ENDPROC;

:REGION Payload;{
	"total": $nTotal$
}:ENDREGION;
```

## Rationale

An unterminated block swallows the rest of the file, so this is an error
reported on the opener — the line the user must return to. The recovery
path is the important design decision: without it a single missing
`:ENDIF` would misalign every later block and produce a wall of
mismatches; with it the one real culprit is named and matching resumes at
the enclosing block, which is exactly what the second Flags fence pins.
