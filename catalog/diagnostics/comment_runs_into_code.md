---
id: diag.comment_runs_into_code
title: Comment with no ';' of its own runs into the statement below it
kind: diagnostic
status: active
authority: tool
schema_ref: null
default_severity: warning
severity_overridable: true
suppressible: true
tests:
  - internal/providers/comment_runs_into_code_test.go
history:
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Added. The round asked for a rule that reports a comment with no `;`
      that takes the next statement with it: `/* reset the count` and then
      `nCount := 0;` validated clean, and the assignment did not run.
      `comment_swallows_code` reports this only for a comment closed with
      `*/`, `comment_termination` only for one that never ends, and
      `comment_text_after_terminator` reports the opposite mistake. The
      rule is narrow on purpose (see Rationale): 33 comments written for
      its test, prose, headers, lists, examples and code commented out,
      are not reported. In the scenario suite one existing file gains the
      finding (`unterminated_comment_swallows_procedure`, which records
      this very mistake and until now showed only the `unmatched_block_end`
      it leads to); none loses one.
issues: []
---

## Behavior

An SSL comment ends at the first `;`. A comment whose text was given none
runs on through the following lines to the `;` of the next statement, and
that statement is comment text: it reads as code and never runs.

```text
/* reset the count
nCount := 0;
```

Flags, at warning severity, a `/*` comment over more than one line when
all of this holds:

- **A later line begins like a statement.** After the first line that
  holds text, a line begins with a colon keyword (`:IF`, `:RETURN`,
  `:DECLARE`, `:PROCEDURE`, `:ENDIF`, in any letter case) or with an
  assignment to a name, a property or an element (`nCount := 0`,
  `oRow:Name := sName`, `aRows[1] += 2`).
- **From that line to the comment's `;` the text is one statement.** It
  is exactly one statement the statement grammar accepts, and the `;`
  stands on the statement's last line: it is the statement's own `;`, not
  one the comment was given. The first line that begins like a statement
  decides; later ones are not tried.
- **The comment's own text does not begin with code.** A comment that
  begins with a keyword, an assignment or a call is code commented out.

The range covers the comment's first line, from `/*` to the end of that
line: that is where the `;` is missing, and where a suppression comment
goes. The message names the statement and its line, and says both ways
out: end the comment text with `;` to let the statement run, or give the
statement its own `/*` to keep it switched off. Either leaves nothing to
report.

It must NOT flag:

- a comment on one line, whatever it holds (`/* nCount := 0;`);
- prose, a header, a banner or a list over several lines, ended on its
  last line or with a `;` on a line of its own, also when a line names a
  keyword or holds a `:=` in its middle;
- a labelled line of a header that holds an assignment
  (`Result: nDue := 0;`): a property is written with no space after its
  colon, so this does not begin like a statement;
- an example in documentation whose `;` stands on a line of its own:
  that is the layout of a comment over several lines, and the comment was
  ended on purpose;
- a line that begins like a statement and is not one with what follows
  it: an example followed by more prose, a list of settings
  (`nMax := 10 when nothing is set`), a list of keywords, or two
  statements whose `;` were taken out;
- code commented out, on one line or several: `/* nA := 1` / `nB := 2;`
  with the first `;` taken out, a block under one opener, the opener on a
  line of its own above the code, and the `/*/` and `/*/*` forms;
- a call below prose (`/* send the feed` / `DoProc("SendFeed");`). A call
  is not judged: see Rationale;
- a comment with a `*/` that `comment_swallows_code` reports, and a
  comment that never ends, which is `comment_termination`'s: one finding
  per cause;
- a SQL data source, where `/* ... */` is the comment form.

## Examples

### Flags

```ssl
:PROCEDURE Demo;
:DECLARE nCount, nTotal;
/* reset the count
nCount := 0;
nTotal := nCount;
:RETURN nTotal;
:ENDPROC;
```

`nCount := 0;` is inside the comment.

### Flags

The `:IF` line is comment text, so its `:ENDIF` has nothing to close
(`unmatched_block_end` reports that; this rule says why).

```ssl
:PROCEDURE Demo;
:DECLARE nCount;
nCount := 1;
/* skip the empty ones
   before the totals are written
:IF nCount > 0;
	nCount := 0;
:ENDIF;
:RETURN nCount;
:ENDPROC;
```

### Flags

A lead-in and one statement. Whether the statement was meant to be
switched off cannot be told from the text, and a reader cannot tell
either; the message gives both ways out.

```ssl
:DECLARE nDue;
/* off until the feed is mended
nDue := 0;
```

### Does not flag

Ended properly: at the end of the prose, and on a line of its own.

```ssl
:DECLARE nCount;
/* reset the count
   before the loop starts;
nCount := 0;
/*
The total of the open orders
;
nCount := nCount + 1;
```

### Does not flag

A header, a banner and lists.

```ssl
/*
 * Procedure: DueDate
 * Parameters: dReceived - the day the sample came in
 * Returns: the day the result is due
;
/* ==============================
   Totals
   ============================== ;
/* Defaults:
   nMax := 10 when nothing is set
   nMin := 1;
/* Blocks this script uses:
   :IF and :ENDIF
   :WHILE and :ENDWHILE;
:DECLARE nMax;
nMax := 10;
```

### Does not flag

Examples in documentation: one with the comment's `;` on a line of its
own, one followed by more prose.

```ssl
/* Call it like this:
nDue := DoProc("DueDate", {dReceived, 3})
;
/* Call it like this:
nDue := DoProc("DueDate", {dReceived, 3})
and keep the result;
:DECLARE nDue;
nDue := 0;
```

### Does not flag

Code commented out: three statements under one opener with their own
`;` taken out, a block under one opener, the opener on a line of its
own, and a lead-in before two statements.

```ssl
:DECLARE nA, nB, nC;
/* nA := 1
nB := 2
nC := 3;
/* :IF nA > 0
	nA := 0
:ENDIF;
/*
nA := 0;
/* the old way, kept for the audit
nA := 1
nB := nA;
nC := 0;
```

### Does not flag

A call below prose is not judged, and a comment closed with `*/` is
`comment_swallows_code`'s.

```ssl
:DECLARE nDue;
/* send the feed
DoProc("SendFeed", {nDue});
/* reset the count
*/
nDue := 0;
```

## Rationale

The mistake is silent: the file validates, and the statement that looks
like code does not run. `comment_swallows_code` reported it only when a
`*/` showed where the author thought the comment ended. Without one there
is nothing in the text that says so, and a comment over several lines is
an ordinary thing. So the rule has to be narrow, or it is turned off.

Three decisions keep it narrow.

The swallowed text has to be one whole statement ending in its own `;`.
That is what the mistake always looks like, because the first `;` ends
the comment: prose with no `;`, then exactly one statement. Text that
goes on after the statement, a `;` on a line of its own, and lines that
do not parse are how documentation and lists look.

Code commented out is not reported. A developer who comments out three
statements with one `/*` takes out the first two `;`, so that the comment
runs to the last: the comment's text then begins with code, and the lines
after the first are not one statement. Both are silent. The one shape
that cannot be told apart is a lead-in followed by a single statement
(`/* off until the feed is mended` / `nDue := 0;`): it is the mistake's
own shape. It is reported, and the message says what to do in either
case. Giving the statement its own `/*` also makes the intent plain to
the next reader, who cannot tell either.

Only a keyword or an assignment begins a statement here. A call
(`DoProc("SendFeed");`) is as easily swallowed, and is not reported:
comments that end by naming a call are common, and no corpus count backs
a wider rule yet. That is a known limit. As it stands the rule reports 8
of the 6,228 files of the production corpus, once each.

Warning, not error: the construct is valid SSL, and the author may have
meant it. The severity matches `comment_swallows_code`, the same mistake
with a `*/` in it.
