---
id: diag.prefer_exitcase
title: CASE block without EXITCASE
kind: diagnostic
status: active
authority: style_only
schema_ref: lints.coding_standards.prefer_exitcase
default_severity: warning
config:
  - ssl.diagnostics.rules
severity_overridable: true
suppressible: true
tests:
  - internal/providers/providers_test.go
history:
  - date: 2026-01-14
    ref: "commit 567b287"
    note: >-
      Introduced (checkMissingExitCase) with the first batch of
      SSL-specific rule checks.
  - date: 2026-04-30
    ref: "PR #3 (v0.4.0)"
    note: Stable diagnostic code assigned when Code was populated on every diagnostic.
  - date: 2026-08-07
    ref: "issue #139"
    note: >-
      :RETURN as the clause's final statement now satisfies the rule — an
      :EXITCASE after it would be unreachable. Only the final-statement
      position counts: a conditional :RETURN mid-clause (inside :IF etc.)
      still flags because fall-through remains possible.
  - date: 2026-10-13
    ref: "issue #265"
    note: >-
      Re-checked against the reference's last-in-branch rule. A nested
      :EXITCASE still satisfies this rule on purpose: the new
      exitcase_last_in_branch error reports it, and reporting the clause
      here too would double-count one mistake.
  - date: 2026-12-24
    ref: "issue #403"
    note: >-
      A clause that ends in a bare `EXITCASE;` or `RETURN;` is not
      reported: `bare_keyword_statement` reports the word, and its fix
      completes the clause.
issues: []
---

## Behavior

Flags each `:CASE` and `:OTHERWISE` clause inside a
`:BEGINCASE`...`:ENDCASE` block that does not contain an `:EXITCASE`
before the next `:CASE`/`:OTHERWISE`/`:ENDCASE`, at the clause keyword's
range — one diagnostic per unterminated clause. Nested `:BEGINCASE`
blocks are tracked on a stack, so an `:EXITCASE` inside an inner block
does not satisfy the enclosing clause. `:OTHERWISE` is held to the same
requirement as `:CASE`, even though nothing follows it, because the
style guide says to always include `:EXITCASE`.

It must NOT flag:

- clauses that contain an `:EXITCASE` anywhere in the clause body,
  including inside nested `:IF`s at the same BEGINCASE depth. A nested
  `:EXITCASE` does not compile; `exitcase_last_in_branch` reports it as an
  error, so this rule does not report the same clause a second time
  (issue #265);
- clauses whose **final statement** is a `:RETURN` (issue #139) — the
  procedure exits, so an `:EXITCASE` after it would never execute.
  Only the final-statement position qualifies: a `:RETURN` earlier in
  the clause (for example inside an `:IF`) does not satisfy the rule,
  because execution can continue past it and fall through. Comments
  after the final `:RETURN` are transparent;
- clauses that end in a bare `EXITCASE;` or `RETURN;`, the keyword without
  its colon: `bare_keyword_statement` reports the word (issue #403);
- code outside any `:BEGINCASE` block — stray `:CASE` tokens without a
  `:BEGINCASE` are ignored by this rule.

There is no exemption for intentional multi-match fall-through; authors
who rely on it must suppress the diagnostic.

## Examples

### Flags

```ssl
:BEGINCASE;
:CASE nVal == 1;
    x := 1;
:CASE nVal == 2;
    x := 2;
    :EXITCASE;
:ENDCASE;
```

### Does not flag

```ssl
:BEGINCASE;
:CASE nVal == 1;
    x := 1;
    :EXITCASE;
:OTHERWISE;
    x := 0;
    :EXITCASE;
:ENDCASE;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	:PARAMETERS nVal;
	:BEGINCASE;
	:CASE nVal == 1;
		:RETURN nVal;
	:OTHERWISE;
		:RETURN 0;
		/* trailing comment is transparent;
	:ENDCASE;
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Demo;
	:PARAMETERS nVal, bFlag;
	:BEGINCASE;
	:CASE nVal == 1;
		:IF bFlag;
			:RETURN nVal;
		:ENDIF;
	:OTHERWISE;
		:EXITCASE;
	:ENDCASE;
	:RETURN 0;
:ENDPROC;
```

## Rationale

The schema lists `prefer_exitcase` under `lints.coding_standards` with
`severity: warning` (style_only): ":EXITCASE is syntactically optional,
but without it later :CASE expressions are still evaluated and
additional matching bodies may execute... Always include :EXITCASE
unless multi-match behavior is intentional." Because a missing
`:EXITCASE` silently changes control flow (multiple case bodies can
run), this earns a warning rather than a hint, while staying overridable
for codebases that use multi-match deliberately. One of the oldest rules
in the pipeline (history, 2026-01-14). The `:RETURN` exemption (issue
#139) is deliberately strict — final statement only — because unlike a
conditional `:EXITCASE` (which exists solely to exit the case and so
signals intent), a conditional `:RETURN` is ordinary control flow and
fall-through past it is usually an accident.
