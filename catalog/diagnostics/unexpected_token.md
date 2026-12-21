---
id: diag.unexpected_token
title: Unexpected token in a statement
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: error
severity_overridable: true
suppressible: true
tests:
  - internal/parser/expr_test.go
  - internal/providers/unexpected_token_test.go
  - cmd/starlims-lsp/validate_test.go
history:
  - date: 2026-09-19
    ref: "issue #240"
    note: >-
      Specified after reproducing #240 against v0.21.0: `:FOR EACH x IN y;`,
      a line of English prose, `foo bar baz;`, and a statement missing its
      `;` before the next line all validated clean. The parser already
      computes statement completeness (StatementExprs.Complete) and knows
      the first leftover token, but nothing surfaces it — the only consumer
      used the flag to suppress call checks. Maintainer framing: this is a
      syntax-level error independent of declaration state. LIMS accepts
      undeclared variables; what it rejects is a token after an expression
      that is not a valid continuation. So it is default-on at error
      severity per DECISIONS.md D5 and never routes through
      undeclared_variable.
  - date: 2026-09-19
    ref: "issue #240 (implementation)"
    note: >-
      Implemented on the expression AST: the expression parser now records
      the first token it could not accept, the statement extractor turns
      that plus any leftover into StatementExprs.Unexpected/Expected, and
      checkUnexpectedTokens owns the wording and the deferrals. Two things
      the spec-first pass surfaced and the code honors: a bare `:RETURN;`
      is an optional operand, not a missing one; and the deferral list is
      wider than first written — unknown_keyword, scientific_notation,
      and the delimiter rules also name tokens this rule would otherwise
      report twice.
  - date: 2026-09-19
    ref: "issue #240 (production-corpus gate)"
    note: >-
      First run over 6,228 production files: 26 hits, no other rule's
      count moved. 20 of the 26 were assignment used as an expression —
      chained `a := b := c`, an element of an array literal, a `:RETURN`
      value — which that codebase uses freely and LIMS compiles, so the
      AST now parses assignment as an expression in every value position
      and the entry says so. One was a line-leading member call the lexer
      reads as a keyword, already a false positive of unknown_keyword;
      this rule now defers to it. The remainder are true positives: empty
      `:DEFAULT x,;` values and `*****` banner lines standing outside a
      header comment that a stray `;` ended early (the style guide has no
      `*` comment form, so those lines are code to LIMS).
  - date: 2026-09-20
    ref: "issue #240 follow-up"
    note: >-
      The lexer now reads a line-leading `:Method(` after a receiver as
      member access, so the call-chain fence holds by being complete
      rather than by deferring to unknown_keyword; the deferral itself
      stays for genuine unknown keywords.
  - date: 2026-09-20
    ref: "issue #244"
    note: >-
      Unary plus settled: SSL's unary operators are `-`, `!`, and `.NOT.`
      only (ssl-ebnf-grammar.md, UnaryOperator), and a numeric literal
      never carries a leading sign, so `x := +5;` does not compile. The
      flag the parser already produced is now pinned by a fence and a
      test rather than left incidental.
  - date: 2026-09-20
    ref: "issue #246"
    note: >-
      The scientific_notation deferral narrowed to the shapes that rule
      actually reports (a number with no decimal point, or one starting
      with the point, glued to an `e` identifier). A well-formed number
      glued to a stray `E` — `2.0E+nVar`, which used to defer to a rule
      that then stayed silent — is now reported here.
  - date: 2026-10-13
    ref: "issue #260"
    note: >-
      Re-checked against the reference verified on STARLIMS 12. Three
      behaviors already matched and are now pinned by fences: `**=` is
      not an SSL compound assignment (operators/index.md lists only
      `:=`, `+=`, `-=`, `*=`, `/=`, `%=`, `^=`), so its `=` is
      unexpected; a `*****` banner line left outside a comment is code
      and does not parse; and `++`/`--` on a variable, an array element,
      or an object property, prefix or postfix, are complete statements
      (operators/increment.md, operators/decrement.md).
  - date: 2026-10-13
    ref: "issue #255 (diagnostics audit, batch B)"
    note: >-
      Two refinements from the diagnostics audit: the name in a C-style
      `PROCEDURE Name(` declaration is deferred to procedure_declaration_syntax
      (it was reported by both), and a `:FOR` limit glued to `:STEP` gets a
      hint naming the missing space.
  - date: 2026-10-13
    ref: "issue #255"
    note: >-
      Defers the operand after a prefix bare `Not` (`:IF Not bReady;`)
      to bare_logical_operator, which already reports the cause; the old
      deferral looked only at the unexpected token itself.
  - date: 2026-10-13
    ref: "issues #255, #291"
    note: >-
      Deferral list corrected in both directions. Added: an unterminated
      string (unterminated_string names its opener; `s := 1 "abc;` used to
      be reported by both rules). Removed: unknown_keyword, which stays a
      warning because a gap in the keyword list must not fail validation —
      deferring to it let an unknown colon form the grammar cannot place
      validate as `valid: true`. 0 new findings over 6,228 production
      files. The rules still deferred to (unknown_token,
      scientific_notation, and the delimiter, operator, and endfor rules)
      are all errors, so no parse failure is reported at warning severity
      alone.
  - date: 2026-10-13
    ref: "issue #328"
    note: >-
      A lone ':' starting a statement is reported (`:;`, `: IF x;`, a
      trailing `:`); no rule named it. Production corpus: no
      occurrence.
  - date: 2026-10-14
    ref: "issue #323"
    note: >-
      Declaration lists are judged. `:DECLARE`, `:PARAMETERS`, and
      `:PUBLIC` take bare names and carry no expressions, so a keyword
      inside one — `:PARAMETERS sIn :DEFAULT sIn, "";`, a list missing
      its `;` — went unreported. The first keyword before the list's `;`
      is now reported (the compiler expects `;` there). A `:DEFAULT`
      inside a `:DECLARE` list defers to default_on_declare_line.
  - date: 2026-10-14
    ref: "issue #343"
    note: >-
      Defers a statement of comment text stranded by a `;` to
      comment_text_after_terminator, now an error that reports the cause
      once at the comment's `;`. A `*****` banner line after a comment is
      that rule's; the same line with no comment before it stays here.
  - date: 2026-11-25
    ref: "PR #376 (found by FuzzFormatRangeStable)"
    note: >-
      Keyword statements that take nothing, and the `:PROCEDURE` header,
      are in scope. The statement extractor carries no expression for
      them, so whatever followed the keyword went unjudged: `:ENDIF 1;`,
      `:ELSE nX := 1;`, `:PROCEDURE 123;`, `:PROCEDURE Run Extra;`, and an
      `:ENDIF` whose `;` is missing before the next statement all
      validated clean. The first token that is not the `;` (or, in a
      header, the name) is now reported. On the production corpus all
      53,343 such keywords and all 7,488 procedure headers already have
      the strict shape; the one new finding is in a file that already
      failed validation.
  - date: 2026-11-26
    ref: "PR #376"
    note: >-
      The same gap closed for the other statements the parser does not
      model. A `:DECLARE`, `:PARAMETERS` or `:PUBLIC` list is judged as
      names separated by commas (`:DECLARE 1;`, `:DECLARE nA nB;`,
      `:DECLARE nA,;` and `:PUBLIC;` validated clean), and `:CLASS`,
      `:REGION`, `:INHERIT` and `:INCLUDE` are judged for a missing name
      and for a second word. The name itself is not judged: a first
      version read it token by token and flagged two shapes found in
      production code, a dotted name with a digit in a segment and a
      class named `Name[]`. On the production corpus the final rule adds
      one finding, in a file that already failed validation.
  - date: 2026-11-27
    ref: "issue #372"
    note: >-
      The shapes the two notes above added were run on STARLIMS 12, and
      each one stops with a compile error: a word after `:NEXT`, `:ENDIF`,
      `:ELSE` or `:ENDPROC`, an `:ENDIF` with no `;`, a second name or a
      number in a `:PROCEDURE` header, a second name in a `:CLASS` header,
      a declaration list with a missing comma, a number, a string, a
      subscript, a trailing comma or no name, and `:INCLUDE` and `:REGION`
      with no name or with two. No behavior change. A quoted `:INHERIT`
      parent, which this entry had listed as unreported, failed in the
      same run and is now `inherit_qualified_name`'s.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      One finding per cause for a declaration list that is missing its `;`.
      `declare_initializer` and `redeclare_is_noop` read on to the next `;`,
      so the statement after the list was reported as an initializer and as
      a second declaration of its own name (`:DECLARE a, b` then `a := 1;`).
      Both rules now end the list where this rule reports it broken.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      The body of a code block is judged: it is one expression, and a
      block was one token no rule looked into, so `{|n| n n}`,
      `{|n| n + 1, n + 2}` and an empty body got no diagnostic
      (feature.diagnostics_pipeline A39).
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      `:DEFAULT nA, 1, nB, 2;` is a whole statement: the compiler reads pairs
      until the `;`, and the SSL runner gives {1, 2}. Raised by an independent
      checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A statement starting with a number, a string, `{` or .T., .F. or NIL was
      never parsed, so `5 when;` and the rest of a comment a `;` ended (`/*
      Limit; 100 rows per page;`) had no finding while the SSL runner refused
      them; and an initializer .T. or NIL in a declaration list got a second
      error saying the list missed its `;`. Raised by an independent checker.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A statement starting with a comma (a list's `;` typed too early:
      `:DECLARE nA;⏎, nB;`) had no finding; the SSL runner refuses it
      ("Expected expression, found ,"). Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Unary plus is a sign, reversing issue #244: the compiler's parser
      takes `+` with `-`, `!` and `.NOT.`, and the SSL runner gives 5 for
      `x := +5;` and 8 for `2 * +y` with y 4. Read as nothing, its operand
      was misread too, so rename from `+nK` also renamed a member `o:nK`.
      Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A whole-line comment between a receiver and the `:` that continues
      its member chain is passed over, as the lexer passes it: `oReq⏎/*
      c;⏎:body;` got an error, and the SSL runner gives "x". Raised by an
      independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      `.AND`, `.OR` or `.NOT` with no closing dot, after an operand and
      before one (`b .AND b`), is reported as the operator misspelt, with
      no fix; the SSL runner refuses it ("Unexpected character '.'"). It
      was dot_property_access, whose fix wrote `b :AND b`. Raised by an
      independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      A statement between `:BEGINCASE;` and its first clause is flagged:
      the SSL runner refuses one ("Expected :, found x"), and it had no
      finding. Comments and regions, which the runner strips first, may
      stand there. Raised by an independent checker.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-sixth pass (C13): a member named NIL (`o:NIL := 1`,
      which the SSL runner sets and reads) was lexed as the NIL
      value and got "Unexpected ':'" twice; a word after a member's
      `:` is a name.
  - date: 2026-12-20
    ref: "second audit round before v0.36"
    note: >-
      Forty-seventh pass (C14): a procedure named NIL (`:PROCEDURE
      NIL;`, which the SSL runner runs with DoProc("NIL") and
      Me:NIL()) was lexed as the value: the word after :PROCEDURE is
      a name. `.AND` or `.OR` with no closing dot before a sign or a
      `[` (`b .AND-1 < 0`) got dot_property_access and its colon
      fix, whose `b :AND-1` passed clean and failed ("Invalid
      property: AND"); it gets the closing-dot message.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-eighth pass (C15): `.AND` with no closing dot before
      `++`, `--` or a comment got dot_property_access and a colon
      fix that still failed; it gets the closing-dot message. A
      dotted name set apart by a space in a :CLASS, :REGION,
      :INHERIT or :INCLUDE head (`:CLASS A .B;`) passed (the runner:
      "Unexpected character '.'"). A comment that takes a :REGION
      head's `;` is the finding, not the body after it.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Forty-ninth pass (C16): a name of a declaration list split at
      its dot (`:DECLARE a .b;`, :PUBLIC, :PARAMETERS, :DEFAULT,
      :FOR) got dot_property_access and a colon fix that gave
      another error; it is this rule's, with no fix. A comment that
      takes a :BEGININLINECODE head's `;` is reported, as one in a
      :REGION head is.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fiftieth pass (C17): a comment before an inline-code name
      (`:BEGININLINECODE /* c */ Q;`) drew no finding; it takes the
      head's `;` and no inline code is made.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fifty-first pass (C18): a region or inline-code head the
      compiler makes no block of (a name with `.`, `-`, `$` or a
      non-ASCII letter, a word after a quoted inline-code name)
      validated clean; an assignment to a literal, call or
      expression (`:IF a == 1 .AND. b := 2;`) drew none, though none
      compiles. After a value, `:LabelText` and `:Label...` not in
      capitals, on the next line too, and any keyword on the value's
      line in a statement that reads an expression (`o :Default`, `o
      :Error + 1`) are members, and drew keyword_uppercase and this
      rule; `o:LABELID` in capitals, which does not compile, drew
      nothing.
      A comment after a quoted inline-code name is reported where
      it stands, not at the next line's first token.
  - date: 2026-12-21
    ref: "second audit round before v0.36"
    note: >-
      Fifty-second pass (C19): a keyword-named member on the line
      after a value, by what follows it; `:TO` and `:STEP` where a
      FOR head is due them; an assignment in a subscript is
      accepted; a member of a bracketed literal or operation, and a
      comment before an inline head's `;`, are reported.
issues: ["#240", "#244", "#246", "#291"]
---

## Behavior

Flags the first token in a statement that the SSL statement grammar cannot
accept at that position. A statement's tokens are consumed as one
grammatical statement; when consumption stops before the terminating `;`
(or before end of file when there is no terminator), the token it stopped
on is unexpected. The range covers that token and the message names its
class, its text, and what was expected
(`Unexpected identifier 'is' - expected an operator or ';'`).

The body of a code block is one expression, and it is judged the same
way: the first token that is not part of that expression is unexpected —
a word where an operator was due (`{|n| n n}`), the comma before a second
expression (`{|n| n + 1, n + 2}`), or the closing `}` where the
expression is cut short or missing (`{|n| n +}`, `{|n|}`). What ends a
body is its `}`, so the message names that where a statement's names the
`;` (`Unexpected identifier 'n' - expected an operator or '}'`). A body
that is an assignment is one expression. In a block inside a block each
body is judged on its own. An opener left open in a body, a closer with
no opener, and a string with no end are their own rules' findings there
as in a statement.

A `:` that starts a statement with nothing before it to be a
member-access receiver — `:;`, `: IF x;`, a trailing `:` — is unexpected
too, the parser forming no statement around it; when a keyword name
follows after a space the message suggests the joined form (`':IF'`,
issue #328).

The statements in scope are the ones the parser models:

- expression and assignment statements (`nX := expr;`, `DoProc(...);`,
  `nX++;`). After a complete expression the only acceptable continuations
  are an operator, an assignment operator, a call `(`, a subscript `[`,
  member access `:`, a constructor `{`, or the `;`;
- keyword statements that carry an expression: `:IF`, `:WHILE`, `:CASE`,
  `:RETURN`, `:DEFAULT`;
- the `:FOR` header, whose only accepted shape is
  `:FOR <identifier> := <expr> :TO <expr> [:STEP <expr>];`. The first token
  that departs from that shape is flagged and the message names the
  expected piece (`Unexpected identifier 'nItem' in ':FOR' header -
  expected ':='`). When the loop-variable position holds the word `EACH`
  the message also says SSL has no `:FOR EACH` form. When the limit is
  glued to `:STEP` (`:TO nMax:STEP 2`), the keyword parses as a member of
  the limit and the step value is unexpected; the message then asks
  `(missing space before ':STEP'?)` (`diag.step_spacing` covers the
  numeric-limit form, where `:STEP` still lexes as the keyword). Block pairing is
  independent of header validity: a malformed header still opens its
  `:FOR` block, so `unclosed_block` and `mismatched_block_end` are
  unaffected.

- the declaration lists `:DECLARE`, `:PARAMETERS`, and `:PUBLIC`, which
  take bare names. A keyword before the list's `;` can only mean the list
  is missing its terminator (`:PARAMETERS sIn :DEFAULT sIn, "";`), so the
  first such keyword is flagged and the message asks whether the list is
  missing its `;` (issue #323). A `:DEFAULT` inside a `:DECLARE` list is
  `default_on_declare_line`'s finding, which names the fix, and is
  deferred to it.

- keyword statements that take nothing: `:ELSE`, `:ENDIF`, `:ENDWHILE`,
  `:EXITWHILE`, `:NEXT`, `:EXITFOR`, `:LOOP`, `:BEGINCASE`, `:OTHERWISE`,
  `:ENDCASE`, `:EXITCASE`, `:TRY`, `:FINALLY`, `:ENDTRY`, `:ENDPROC`,
  `:ERROR`, `:RESUME`, `:ENDREGION` and `:ENDINLINECODE`. Each is complete
  at its keyword (grammar: `":" "ENDIF" ";"`), so the first token after it
  that is not its `;` is flagged and the message names the keyword
  (`Unexpected identifier 'i' - expected ';' after ':NEXT'`). That covers
  an operand the keyword does not take (`:NEXT i;`, `:ENDPROC Run;`), a
  statement written on the keyword's line (`:ELSE nX := 1;`), and a
  keyword whose `;` is missing before the next statement, where the
  message asks whether it is. After `:BEGINCASE;` the next statement
  must be a `:CASE`, an `:OTHERWISE` or the `:ENDCASE`: comments and
  regions may stand between, and anything else is flagged
  (`Unexpected identifier 'x' - expected ':CASE', ':OTHERWISE' or
  ':ENDCASE' after ':BEGINCASE'`); an `:EXITCASE` there is
  `exitcase_last_in_branch`'s. `:CATCH` is such a keyword too;
  `catch_clause_form` reports what follows it;

- the `:PROCEDURE` header, which is the keyword, one name and the `;`
  (grammar: `":" "PROCEDURE" Identifier ";"`). A token that is not a name
  where the name is due is flagged (`:PROCEDURE;`, `:PROCEDURE 123;`,
  `:PROCEDURE NIL;`), and so is a token that is not the `;` after the name
  (`:PROCEDURE Run Extra;`, or the next statement's keyword when the `;`
  is missing). `:PROCEDURE Name(` is `procedure_declaration_syntax`'s.

- the items of a declaration list. A `:DECLARE`, `:PARAMETERS` or
  `:PUBLIC` list is one or more names separated by commas (grammar:
  `Identifier {"," Identifier}`). Flagged: a list with no name
  (`:DECLARE;`, `:PUBLIC;`), an item that is not a name (`:DECLARE 1;`,
  `:PARAMETERS "x";`), a name followed by anything but a `,` or the `;`
  (`:DECLARE nA nB;`, `:DECLARE aX[10];`, or the next statement's first
  word when the `;` is missing), and a comma with no name after it
  (`:DECLARE nA,;`). Left to the rule that names them: `:PARAMETERS;`
  (`empty_parameters`), a `:=` in the list (`declare_initializer`,
  `inline_default_outside_datasource`), and a keyword in the list (the
  missing-terminator finding above);

- the headers that take one name: `:CLASS`, whose name is optional,
  `:REGION`, and `:INHERIT` and `:INCLUDE`, whose name may be dotted. A
  token that is not a name where the name is due is flagged (`:INHERIT;`,
  `:REGION;`, `:INCLUDE;`, `:CLASS 123;`), and so is a second word after
  the name (`:CLASS A B;`, `:INHERIT Rules.Base Extra;`). The name is the
  identifier and everything written against it with no space, and it is
  not judged: the lexer gives the rest of a dotted name as several
  tokens, and a name it cannot read whole (`:CLASS Name[];`) is left
  alone. A `:REGION` or `:BEGININLINECODE` name is judged: the compiler
  takes letters, digits and `_` alone (`:REGION\s+name\s*;`), or for
  inline code a quoted name and then the `;`, and with any other head
  (`:REGION Sql.Main;`, `R-1`, `R$`, `Ré`, `:BEGININLINECODE "R" x;`)
  makes no block: a region's text runs as code, an inline body not at
  all (the SSL runner).

- an assignment to what is no variable, member or element, in brackets
  or not (`1 := 2;`, `Len(x) := 2;`, `a + n := 20;`, and the condition
  `:IF a == 1 .AND. b := 2;`, which is `(a == 1 .AND. b) := 2`), flagged
  on its operator: none compiles, even where it never runs (the SSL
  runner: "Assignment: invalid left-hand side"). `(x) := 1`, `{a}[1] :=
  3`, `x := y := 3` and an assignment in a subscript (`a[y := 1]`)
  compile.

- a member of a literal or an operation in brackets (`(NIL):Name`,
  `("a"):Name`, `({1}):Name`, `(1 + 2):Name`, `(-o):Name`, `(o :=
  o):Name`), flagged on its `:`: none compiles, even where it never runs.
  `(o):Name`, `(Len("a")):Name` and `(o:Name):Name` run.

- a comment between a `:BEGININLINECODE` name and its `;`
  (`:BEGININLINECODE Q /* c;;`): the comment takes the head's `;`, and no
  inline code is made.

A `:Word` after a value, on its line or the next, is a member when what
follows it can only go on from one (`x := o` then `:Default;`,
`:Default (21);` or `:Return;`), as the SSL runner reads it; it is the
keyword where a name follows it, where a block keyword stands alone, or
where an operand begins after a space following `:RETURN`, `:IF`,
`:WHILE`, `:CASE`, `:TO` or `:STEP`, and then the lost `;` is reported.
In a `:FOR` head `:TO`, then `:STEP`, is the keyword wherever it is
due, glued or not (`:TO nMax:STEP 2`).

A quoted `:INCLUDE` target is `include_quoted_target`'s, and
  `:INHERIT` with an unqualified or a quoted name is
  `inherit_qualified_name`'s.

A required operand that is missing is unexpected at whatever token stands
in its place, including the `;` itself (`nCount := ;`, `:IF;`). Where the
operand is optional the terminator is expected: `:RETURN;` is complete.
The unary operators are `-`, `+`, `!` and `.NOT.`: `x := +5;` and
`2 * +y` are whole expressions. A sign with no operand after it is
unexpected at the token in its place (`x := + ;`).

`++` and `--` take a variable, an array element, or an object property
(`nHits++`, `aCounts[1]++`, `oStats:nHits++`), in prefix or postfix
position; each is a complete statement. The compound assignments are
`+=`, `-=`, `*=`, `/=`, `%=` and `^=` only: `**` is a power operator but
`**=` is not an assignment, so in `nX **= 3;` the `=` is unexpected
where the right operand of `**` was due (issue #260).

Assignment is an expression wherever an operand can stand. `a := b := c;`,
`oObj:Prop := oObj:Items[1] := x;`, `:RETURN x := .T.;`, `{ .T., n += 1 }`,
`DoProc("P", {a := 1})`, and `(i += 1) <= n` all parse in full — the tree
carries the assignment as a binary node nesting to the right — so an
assignment operator is unexpected only where no operand precedes it.

One diagnostic per statement, on the first unexpected token. The rest of
the statement through its `;` is skipped and checking resumes at the next
statement, so one bad line never cascades. A run of keyword lines that
have lost their `;` is one statement by that measure and gets one finding,
whichever of them it is first found on. When the unexpected token is
the first significant token on its line, the message adds that the
previous statement may be missing its `;`.

Declaration state is irrelevant. An undeclared identifier inside a
well-formed expression belongs to `undeclared_variable` (opt-in); a
declared identifier followed by a token that cannot act on it belongs
here. Neither rule consults the other.

Always on; there is no configuration key. Per-rule severity or `off` is
available through `ssl.diagnostics.rules`.

It must NOT flag:

- prose inside a comment or a string literal — that is literal text
  (DECISIONS.md D7);
- a statement continued across lines. Newlines are whitespace, so
  `nTotal := nA` / `+ nB;` and a `:FOR` header broken before `:TO` are
  single well-formed statements;
- a statement whose first unexpected token is already reported by a
  lexer- or operator-level rule: an unknown token (`unknown_token`,
  including the `.identifier` shape that `dot_property_access` owns), a
  C-style operator or glued `===`/`!==` pair
  (`invalid_operator_sequence`), a bare `AND`/`OR`/`NOT` word in operator
  position (`bare_logical_operator`) — including the operand after a
  prefix bare `Not`, where the parser read `Not` as a value and stopped
  on what followed (issue #255) — a colon form that is `:ENDFOR`
  (`endfor_invalid`), the exponent shapes
  `scientific_notation` owns — an identifier glued to a number that has
  no decimal point (`7e2`, `9E+1`) or starts with one (`.5e1`) — the
  name after a bare `PROCEDURE` when a `(` follows it
  (`procedure_declaration_syntax`), a
  closer with no matching opener (`unmatched_delimiter` /
  `mismatched_delimiter`), or any token inside a statement whose opener is
  never closed (`unclosed_delimiter`, which swallows the rest of the file
  into that statement), or an unterminated string literal
  (`unterminated_string`, which names its opener), or any token of a
  statement that is comment text stranded by a `;`
  (`comment_text_after_terminator`, which reports it once at that `;`,
  issue #343). One finding per cause,
  and every rule deferred to is an error, so a parse failure is never
  reported at warning severity alone. An unknown colon form is *not*
  deferred: `unknown_keyword` is a warning (a gap in its list must not
  fail validation), so where such a form stands in a position the grammar
  cannot accept, this rule reports the parse failure as well. A closer that does match
  but arrives where an operand was due (`x := (1 + );`) is this rule's. A
  `:=` inside a condition is an assignment expression, complete and
  `assignment_in_condition`'s to warn about;
- a bare expression statement such as `This;` — nothing follows the
  expression but its terminator;
- a final statement that ends at end of file with no `;`. No token follows
  it, so nothing is unexpected; `missing_semicolon` reports it;
- data-source files, for which the rule is off entirely — their SSL is
  directive syntax outside the expression grammar and their bodies are
  SQL (feature.diagnostics_pipeline) — and `:REGION` bodies, which the
  lexer never reads as SSL.

An unterminated string literal swallows the rest of the file and hides
everything this rule would otherwise see. That is `unterminated_string`'s
to report; when consumption stops on the unterminated string itself, this
rule defers.

## Examples

### Flags

```ssl
:DECLARE nCount;
: IF nCount > 0;
:ENDIF;
```

### Flags

```ssl
:DECLARE nCount;
nCount := 1;
This is a bunch of text but it does not evaluate as wrong
nCount := 2;
```

### Flags

```ssl
:DECLARE aItems, nTotal;
:FOR EACH nItem IN aItems;
	nTotal += nItem;
:NEXT;
```

### Flags

```ssl
:DECLARE i;
:FOR i := 1 10;
:NEXT;
```

### Flags

```ssl
:DECLARE nCount;
nCount := 1
nCount := 2;
```

### Does not flag

A prefix bare `Not` is `bare_logical_operator`'s finding; the operand
after it is not reported again.

```ssl
:PROCEDURE Demo;
:PARAMETERS bReady;
:IF Not bReady;
	bReady := .T.;
:ENDIF;
:ENDPROC;
```

### Does not flag

```ssl
:DECLARE i, aItems;
:FOR i := 1 :TO Len(aItems);
:NEXT;
:FOR i := 10 :TO 1 :STEP -1;
:NEXT;
```

### Does not flag

```ssl
:DECLARE sText;
/* This is a bunch of text but it does not evaluate as wrong;
sText := "This is a bunch of text but it does not evaluate as wrong.";
```

### Does not flag

```ssl
:DECLARE nTotal, nA, nB, i, nMax;
nTotal := nA
	+ nB;
:FOR i := 1
	:TO nMax;
:NEXT;
```

### Does not flag

```ssl
:PROCEDURE Demo;
	nTotal := nMissing + 1;
	:RETURN;
:ENDPROC;
```

### Does not flag

```ssl
:DECLARE nTotal, oObj, bA, bB;
nTotal := oObj.Value;
:IF bA AND bB;
	nTotal := 1;
:ENDIF;
```

### Does not flag

```ssl
:DECLARE nCount, nTotal, x;
:IF nCount := 1;
	nTotal := 7e2;
:ENDIF;
x := (1 + 2;
```

### Does not flag

```ssl
:DECLARE a, b, c, x, n, oObj, txt, sTitle;
a := b := c;
oObj:Prop := oObj:Items[1] := x;
:RETURN { .T., n += 1 };
:RETURN txt:ToString()
	:Replace("##TITLE##", sTitle);
```

### Flags

```ssl
:DECLARE x;
x := (1 + );
```

### Flags

```ssl
:DECLARE x;
x := + ;
```

### Does not flag

```ssl
:DECLARE x, y;
y := 4;
x := +5 + 2 * +y;
```

### Flags

```ssl
:DECLARE nX, nVar;
nX := 2.0E+nVar;
```

### Flags

```ssl
:DECLARE nX;
nX := 2;
nX **= 3;
```

### Does not flag

Text stranded after a comment's `;` is `comment_text_after_terminator`'s.

```ssl
:DECLARE nX;
/* Totals for the day;
**********************
nX := 1;
```

### Flags

The same banner line with no comment before it.

```ssl
:DECLARE nX;
**********************
nX := 1;
```

### Does not flag

```ssl
:DECLARE nHits, aCounts, oStats;
nHits := 0;
aCounts := {0, 0};
oStats := CreateUdObject();
oStats:nHits := 0;
nHits++;
nHits--;
++nHits;
--nHits;
aCounts[1]++;
aCounts[2]--;
++aCounts[1];
--aCounts[2];
oStats:nHits++;
oStats:nHits--;
++oStats:nHits;
--oStats:nHits;
```

### Does not flag

```ssl
:DECLARE sText;
sText := 1 "never closed;
```

### Flags

```ssl
:DECLARE nCount;
nCount := 1 :FOOBAR 2;
```

### Flags

A declaration list missing its `;` (issue #323).

```ssl
:PROCEDURE Demo;
	:PARAMETERS sIn :DEFAULT sIn, "";
	:RETURN sIn;
:ENDPROC;
```

### Does not flag

A `:DEFAULT` inside a `:DECLARE` list is `default_on_declare_line`'s.

```ssl
:DECLARE nCount :DEFAULT 0;
:RETURN nCount;
```

A keyword that takes nothing is followed by its `;` and nothing else:

### Flags

```ssl
:DECLARE i, nSum;
:FOR i := 1 :TO 3;
	nSum := nSum + i;
:NEXT i;
```

### Flags

```ssl
:DECLARE nX;
:IF nX > 1;
	nX := 1;
:ELSE nX := 2;
:ENDIF;
```

An `:ENDIF` that has lost its `;` takes the next statement's first token:

### Flags

```ssl
:DECLARE nX;
:IF nX > 1;
	nX := 1;
:ENDIF
nX := 2;
```

A `:PROCEDURE` header is the keyword, one name and the `;`:

### Flags

```ssl
:PROCEDURE 123;
	:RETURN 1;
:ENDPROC;
```

### Flags

```ssl
:PROCEDURE Run Extra;
	:RETURN 1;
:ENDPROC;
```

### Does not flag

A comment may stand between a keyword and its `;`. A last statement with
no `;` is `missing_semicolon`'s and not this rule's.

```ssl
:PROCEDURE Run;
	:PARAMETERS nX;

	:IF nX > 1;
		nX := 1;
	:ELSE /* nothing to cap;
	;
	:ENDIF;

	:RETURN nX;
:ENDPROC
```

A declaration list is names separated by commas:

### Flags

```ssl
:DECLARE nFirst nSecond;
nFirst := 1;
```

### Flags

```ssl
:DECLARE nFirst, 2;
nFirst := 1;
```

A header that takes one name has one:

### Flags

```ssl
:CLASS DueRule Extra;

:PROCEDURE Days;
	:RETURN 1;
:ENDPROC;
```

### Flags

```ssl
:INCLUDE;
:RETURN 1;
```

### Does not flag

A dotted name is one name however the lexer splits it, and `:CLASS` may
stand without one.

```ssl
:CLASS;
:INHERIT Rules.Level2Rule;
:DECLARE nDays, nLimit,
	sLabel;

:PROCEDURE Days;
	:RETURN Me:nDays;
:ENDPROC;
```

### Does not flag

`:PROCEDURE Name(` is `procedure_declaration_syntax`'s, and what follows
`:CATCH` is `catch_clause_form`'s.

```ssl
:PROCEDURE Run(nX);
	:TRY;
		nX := 1;
	:CATCH oErr;
		nX := 0;
	:ENDTRY;
:ENDPROC;
```

## Rationale

Code that reaches this rule cannot compile. LIMS rejects a token the
grammar cannot place, whatever the identifiers around it are declared as,
and per DECISIONS.md D5 that is the definition of a default-on error. It
is also the one class of finding that has to flip the `--validate` CLI's
`valid` flag, which warnings never do. The rule was specified after #240
showed the parser already knew each of the four Flags fences was
incomplete and threw the knowledge away.

Two decisions keep it quiet. The anchor is the single token consumption
stopped on, with recovery at the statement's `;`, so nothing cascades. And
it defers to any lexer- or operator-level rule that already names the same
token, so a user sees one finding per mistake. Declaration-independence
is deliberate: `undeclared_variable` stays opt-in because LIMS tolerates
what it reports; this rule reports only what LIMS refuses.
