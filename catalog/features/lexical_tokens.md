---
id: feature.lexical_tokens
title: Lexical tokens (ssl/lexicalTokens)
kind: feature
status: active
authority: tool
schema_ref: null
config: []
tests:
  - internal/providers/lexical_tokens_test.go
  - internal/providers/string_context_test.go
  - internal/server/custom_requests_test.go
  - internal/server/lexical_tree_agree_test.go
history:
  - date: 2026-11-25
    ref: "issue #375"
    note: >-
      New custom request for a client that may not read SSL itself and
      still has to tell code from a comment or a string, and a keyword
      from a name (SSL Studio's table hover and its search of a script
      outside its comments). The issue asked for `comment`, `string` and
      `keyword` semantic tokens; those would colour over the client's
      grammar, so the lexer answers through a request of its own (D21).
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A token with no end runs to the end of the text, final line breaks
      included (A14, and A8 as it was written). The range was cut back
      before the line breaks a token ends in, so an unended comment or
      string stopped short of where `ssl/syntaxTree` ends the same node, and
      a `:REGION` body stopped before the line break ahead of `:ENDREGION`.
      What is typed at the end of the text belongs to the unended token; the
      two requests now say so alike.
  - date: 2026-12-18
    ref: "second audit round before v0.36"
    note: >-
      A bracket after an array literal's `}` is a subscript (A6):
      `{"a", "b"}[n]`, which the SSL runner runs, was read as the bracket
      string `[n]` and reported as an unexpected token.
  - date: 2026-12-21
    ref: "feature-assurance review"
    note: >-
      Aligned A12 with feature.semantic_tokens (commit 939e220f): a resolved
      dispatch target inside a codeBlock literal is allowed as a function
      semantic token, just like one inside a string. Aligned A14 with
      lexical_tree_agree_test.go and STARLIMS GetRegion(): an ended :REGION
      body ends at :ENDREGION, keeping leading indentation on that line.
  - date: 2027-01-01
    ref: "issue #420"
    note: >-
      A string says what it stands in (A15, A16): the call and the argument,
      the assignment, the operator that joins it. A client that works on the
      SQL in a string had to read the brackets and names around it itself.
      Fields of the token, not a request of its own: the client already
      asks for the strings.
issues: []
---

## Behavior

The server answers the custom request `ssl/lexicalTokens`, with params
`{ "textDocument": { "uri": ... } }`, for a document the client has open:

```json
{ "uri": "file:///...", "version": 7, "tokens": [ { "kind": "comment", "range": { ... } } ] }
```

`version` is the document version the tokens were read from, so a client
can drop a result a later edit has made stale. A document the client has
not opened has no tokens: the result is `null`. Positions are UTF-16, like
every position this server sends.

Each token has a `kind` and a `range`. The tokens lie in document order and
do not overlap. A range may span lines: a token is reported whole, the line
breaks it ends in included. A comment, a string or a code block with no end
therefore ends where the text ends, after its last line break, and a
`:REGION` body ends at its `:ENDREGION`. These are the ends
`ssl/syntaxTree` gives the same spans (feature.syntax_tree).

| Kind | What it is |
|------|------------|
| `comment` | A comment, from `/*` through the `;` that ends it |
| `string` | A string literal, quotes included: `"..."`, `'...'` or `[...]` |
| `keyword` | A colon keyword, colon included (`:IF`, `:TO`) |
| `text` | The body of a `:REGION` block: stored text, not code |
| `codeBlock` | A `{\|params\| body}` literal |

The tokens are the ones the lexer gives every other feature, so they follow
SSL's own rules, which are not the ones a reader of C-like code would
guess:

- **A comment ends at its first `;`**, and a `*/` ends nothing. A comment
  with no `;` runs to the end of the document.
- **A string has no escapes.** It ends at the next quote of its own kind,
  whatever comes before that quote; a `[` opens a string only where a value
  can start, so the `[1]` of `aRows[1]` is a subscript. A string that is
  never closed runs to the end of the document.
- **A comment is a token wherever it stands**, between the lines of one
  statement included.
- **A keyword is a `:` word in keyword position.** The `:` after a
  receiver is member access, so `oRule:Return` holds no keyword, and a line
  that starts with `:Trim()` after a line ending in a value continues that
  line's member chain. The word's case does not matter. A colon word in
  keyword position that is not a keyword of the language is reported too:
  that is how the lexer read it, and diag.unknown_keyword says so.
- **Opaque spans are reported whole.** The server does not read inside a
  `:REGION` body or a code-block literal, so nothing inside one is reported
  on its own: a quote or a `/*` in a region body is text.

Everything else gets no token: names, numbers, operators, punctuation, and
the literal words `NIL`, `.T.` and `.F.`, which are values. Names are
semantic tokens' (feature.semantic_tokens).

**What a string stands in.** A `string` token has a `context` when the
statement around it parses to its end. Without one, nothing is known: the
statement is broken or half typed, or it holds no expression (`:DECLARE`,
`:PARAMETERS`, `:INCLUDE`).

```json
{ "kind": "string", "range": { ... },
  "context": { "in": "argument", "call": { "name": "SQLExecute", "argument": 1 },
               "operator": "+", "expression": { ... } } }
```

`in` is the nearest place that takes the value the string is part of:

| `in` | The value is | With |
|------|--------------|------|
| `argument` | an argument of a call, or of a built-in class (`Email{...}`) | `call`: `name` as written (`oDs:Open`), `argument` from 1 with skipped ones counted, and `class: true` for a class |
| `assignment` | assigned, by a statement or inside an expression | `assignment`: `target` as written, and `operator`: `:=`, a compound one (`+=`), or `:DEFAULT` for that statement |
| `return` | returned by `:RETURN` | |
| `receiver` | what a member, a call or a subscript is taken of (`{"a", "b"}[n]`) | |
| `subscript` | between the brackets of a subscript | |
| `other` | anything else: a condition, a `:FOR` bound, a statement of its own | |

- **`operator`** is the operator the string is an operand of, as written,
  the nearest one; `expression` is then the range of the whole expression
  the string is part of, up to the place or the array that takes it. A
  string that stands alone has neither, brackets around it or not. So a
  string is the whole value of its place exactly when it has no `operator`,
  no `array`, and no compound assignment.
- **`array: true`** says that the string is an item of an array literal, at
  any depth, and that the array is what goes to the place.
- Names and targets are as written, without the white space and the comments
  in them.

`context` is an added field and does not raise the version. A client takes
an `in` it does not know for `other`.

**Data sources.** A plain SQL data source is not SSL and has no tokens.
With a directive or `:PARAMETERS` header above an SQL body, only the header
has tokens. An SSL data source has them throughout. This is the split
semantic tokens use (feature.semantic_tokens A12).

The request is advertised as `capabilities.experimental.ssl.lexicalTokens`,
whose value is the version of the result's shape (D19). A new kind does not
raise it: a client ignores the kinds it does not know.

## Acceptance

- A1: Given an open document at version 7, when the client sends `ssl/lexicalTokens`, then the result carries its URI, version 7 and the tokens with UTF-16 positions; a document with nothing to report answers an empty `tokens`, and a document that is not open answers null.
- A2: Given an initialize request, when the server answers, then `capabilities.experimental.ssl.lexicalTokens` is the shape version, 1.
- A3: Given a comment, a statement with a string, and a comment whose text holds `*/`, when tokens are built, then each comment runs to its own `;` and the string between them is a `string`: the `*/` ends nothing.
- A4: Given a string that ends in a backslash before its closing quote, followed by a comment, when tokens are built, then the string ends at that quote and the comment is a `comment`.
- A5: Given a statement of two strings with a comment on a line between them, when tokens are built, then there are two `string` tokens and one `comment` token.
- A6: Given strings in double quotes, single quotes and brackets, each holding the other kinds of quote, an empty string, a subscript `aRows[1]` and a subscripted array literal `{"a", "b"}[n]`, when tokens are built, then each string is one `string` token with its quotes and the subscripts have none.
- A7: Given colon keywords in any case, a `:FOR` header with `:TO` and `:STEP`, a member named like a keyword, a member chain continued on a line of its own, and `NIL`, `.T.`, `.F.` and the logical operators, when tokens are built, then exactly the colon keywords are `keyword` tokens, each covering its colon and word; a colon word in keyword position that the language does not have is one too.
- A8: Given a comment and a string that span lines, when tokens are built, then each is one token whose range spans those lines; a comment or a string that is never ended runs to the end of the document's text.
- A9: Given a `:REGION` body holding a `/*` and a quote, and a code-block literal holding a string, when tokens are built, then the body is one `text` token, the literal one `codeBlock` token, and nothing inside either is reported.
- A10: Given a plain SQL data source, when tokens are built, then there are none; given a `:PARAMETERS` header above an SQL body, only the header has tokens; given an SSL data source, it has them throughout; and the same text in a script is read as SSL.
- A11: Given any SSL fixture in the repository or a fuzzed input, when tokens are built, then they lie in document order without overlap, each non-empty, inside the document and of a listed kind, and every comment and string the lexer read is reported exactly once.
- A12: Given any SSL fixture in the repository, when lexical and semantic tokens are built for it, then no semantic token overlaps a `comment`, `keyword` or `text` token, and one that overlaps a `string` or `codeBlock` is a dispatch target lying inside it.
- A13: Given params that are not a JSON object of this shape, when the client sends `ssl/lexicalTokens`, then the request fails with an error.
- A14: Given a comment with no `;`, a string with no closing quote (`"`, `'` or `[`), a code block with no `}` or a `:REGION` body with no `:ENDREGION`, followed by nothing, one line break or several, LF or CR LF, when tokens are built, then the token ends at the end of the text, where the syntax tree ends the node that holds it; an ended `:REGION` body ends at `:ENDREGION`; an ended comment or string ends after its `;` or its quote.
- A15: Given strings as an argument of a call, of a member call, of a built-in class and after a skipped argument, in an array in an argument, as the value of `:=`, `+=`, `:DEFAULT` and an assignment inside an expression, in `:RETURN`, a condition and a subscript, and as a receiver, when tokens are built, then the `context` of each names that place, with the call and the argument's number or the target and the operator; a string joined with `+` has the nearest `operator` and the range of the whole `expression`, in UTF-16, and one alone in brackets has neither.
- A16: Given a string in a statement that does not parse to its end, in a `:DECLARE`, `:PARAMETERS` or `:INCLUDE` statement or in the header of a SQL data source, and a token that is no string, when tokens are built, then it has no `context`.

## Rationale

A client that may not read SSL (D19) still needs to know where code stops
and text starts: to search a script for a name outside its comments, or to
offer a hover only on a word that could be a name. Worked out in the
client, those answers go wrong exactly where SSL differs from the
languages its syntax resembles. A reader that closes a comment at `*/`
takes the code after an early `;` for comment text, and one that honours a
backslash reads a Windows path straight through its closing quote. The
lexer already decides both, for every feature, so the request is a view of
its tokens and cannot disagree with the diagnostics or the formatter.

It is a request of its own, not more semantic-token types, because those
are a colour channel (D21). The kinds are the ones the need names, plus the
two spans the lexer keeps opaque, so a client is never told nothing about
text the server did not read. A range spans lines because the result is
data: a client asking whether an offset lies in a comment wants one range
to test, not one per line.

Only open documents are answered, as for the syntax tree. What a client
does with the answer, such as finding the tables a script's SQL names, is
the client's feature and not the server's (issue #370).
