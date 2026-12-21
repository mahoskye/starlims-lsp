---
id: feature.signature_help
title: Signature help
kind: feature
status: active
authority: tool
schema_ref: null
config:
  - ssl.intellisense.signatureHelp.autoTrigger
tests:
  - internal/server/signature_help_datasource_test.go
  - internal/providers/providers_test.go
  - internal/providers/signature_help_context_test.go
  - internal/providers/hover_reference_test.go
  - internal/providers/element_reference_test.go
  - internal/server/handler_test.go
  - internal/server/server_test.go
history:
  - date: 2026-05-01
    ref: "e628475 (#1, v0.3.0)"
    note: Constructor signature help added for built-in class instantiation
      (`ClassName{...}`), one signature per documented constructor form —
      in the text-based provider entry point only; never wired into the LSP
      handler (see Known gaps).
  - date: 2026-05-06
    ref: "f233735 / PR #10 (v0.7.4), issues #8/#9"
    note: Stopped aggressive signature-help re-trigger that obscured the
      current line; no trigger characters advertised by default. Opt back in
      via ssl.intellisense.signatureHelp.autoTrigger.
  - date: 2026-07-02
    ref: "issue #40"
    note: >-
      Constructor signature help wired into the token-based path the
      handler actually calls (brace-context detection); the unwired
      text-based GetSignatureHelp entry point deleted. Array-literal
      commas no longer advance the enclosing call's parameter index.
  - date: 2026-10-13
    ref: "#252"
    note: >-
      Labels and parameter documentation now come from the
      reference-generated signatures shared with hover (A10): reference
      parameter names, optional parameters bracketed, and each
      parameter's type, optional status, and default in its
      documentation. `CreateUdObject` shows one signature per call form
      (A9).
  - date: 2026-11-27
    ref: "issue #379"
    note: >-
      The token under the cursor is found by character count (A11). Its
      end was the start column plus the text's UTF-8 byte length, so a
      string argument holding `°`, `µ`, `é` or `ß` reached one column
      past its real end for each extra byte: the cursor after the comma
      that follows it was still read as inside the string, the comma was
      not counted, and `activeParameter` stayed on the first parameter
      until more was typed.
  - date: 2026-12-17
    ref: "QA round before v0.36"
    note: >-
      A comma between the indexes of a subscript advanced the active
      parameter: in `SubStr(aRows[nI, 1], 2, 3)` every argument after the
      first was one too far. Brackets are tracked like parentheses now
      (A12).
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      A call in the body of a code block is found (A13). The lexer keeps
      `{|x| SubStr(x, 1)}` as one token, so with the cursor in `SubStr`
      the answer was the call around the block (`AEval`, second
      parameter), and nothing when the block was assigned to a variable.
      A member call is no longer answered with the built-in function of
      its name (A14): `sName:Replace("a", ` showed `Replace(sSource, ...)`.
      Parentheses that group an expression are no call (A15):
      `SubStr((nA + nB), 2)` answered nothing inside the inner pair.
  - date: 2026-12-18
    ref: "QA round before v0.36"
    note: >-
      Signature help in the SQL of a SQL data source answered with SSL's
      function of the name (`SELECT Left(NAME, 2)` gave `Left(sSource,
      nLength)`). Completion had been taught the same place in this round
      (completion A25-A26); signature help now answers nothing there
      (A16). The sentence that called the constructor form unreachable
      over LSP is gone: A8 has held since issue #40.
  - date: 2026-12-19
    ref: "second audit round before v0.36"
    note: >-
      A call left open answered signature help at every later position of the
      file; it stops at the ';' that ends its statement now (A7). Raised by an
      independent checker.
issues: ["#40", "#252"]
---

## Behavior

- Signature help MUST return the full signature label, Markdown description,
  and per-parameter labels/documentation for the 330 canonical built-in
  functions and the dispatch helpers `DoProc` / `ExecFunction`.
- `activeParameter` MUST reflect the argument under the cursor, counting
  top-level commas only: commas inside nested parentheses, the brackets of
  a subscript or string literals MUST NOT advance it. A string argument's extent is counted in characters,
  the unit of the cursor column, so non-ASCII text in an argument never
  hides the comma after it.
- With the cursor inside nested calls, the innermost enclosing call's
  signature MUST be shown; after the inner call closes, the outer one.
- A call in the body of a code block (`{|x| SubStr(x, 1)}`) is such a
  call, in a block inside a block and in a block over several lines
  alike. The block's own parameter list is not part of its body: its
  commas advance no parameter. With the cursor in that list, or in the
  body and in no call there, the innermost call is the one around the
  block, whose argument the block is.
- Parentheses that group an expression (`(nA + nB) * 2`) are no call: the
  call around them is the innermost one.
- A member call (`sName:Replace(`, `Me:Bump(`, `"abc":Trim(`,
  `aRows[1]:Left(`) is not the built-in function of the same name, and
  the server holds no parameter list for any member: the response is
  null. It is still the innermost call, so the signature of a call around
  it is not shown in its place.
- Inside built-in class instantiation `ClassName{...}`, constructor signature
  help MUST be shown, one signature per documented constructor form.
- In the SQL of a SQL data source (below its header) no signature is
  shown: a function called there is the database's, and SSL's function of
  the same name has other parameters. A default in the header is SSL and
  is answered as anywhere.
- Function lookup MUST be case-insensitive. The label MUST use the
  reference parameter names with optional parameters bracketed and the
  return type appended (e.g. `SQLExecute(sCommandString,
  [sConnectionName], ...) → any`); each parameter's documentation MUST
  give its type, optional status, and documented default before its
  description.
- A function the reference documents with alternative call forms
  (`CreateUdObject`) MUST return one signature per form, with the active
  signature the first form that has a parameter at the active index.
- By default the server MUST NOT advertise any trigger characters — help
  appears only on explicit invocation. When
  `ssl.intellisense.signatureHelp.autoTrigger` is `true`, `(` and `,` MUST be
  advertised as trigger characters (`,` as retrigger).
- Signature help MUST return null for: unrecognized function names, direct
  user-procedure calls (`MyProc(...)` — invalid SSL; dispatch goes through
  DoProc/ExecFunction), member calls, and positions outside any call's
  argument list.
- A same-file `:PROCEDURE` sharing a built-in's name does not shadow it: the
  built-in signature is still returned.

## Acceptance

- A1: Given the cursor immediately after `SQLExecute(`, when signature help is invoked, then the SQLExecute signature is returned with its parameter list and `activeParameter` 0.
- A2: Given `SQLExecute("SELECT a, b, c FROM t", ` with the cursor after the top-level comma, when signature help is invoked, then `activeParameter` is 1 (the commas inside the string do not count), and it remains 1 while typing the second argument.
- A3: Given `Upper(AllTrim(` with the cursor inside the inner call, when signature help is invoked, then the AllTrim signature is shown, not Upper's; after the inner `)` closes, Upper's is shown.
- A4: Given a same-file `:PROCEDURE Calculate;` and the cursor inside `Calculate(`, when signature help is invoked, then the response is null — direct user-procedure calls must not produce signature help, regardless of casing or arity.
- A5: Given `UnknownFunc(` for a name not in the inventory, when signature help is invoked, then the response is null.
- A6: Given default configuration, when the server capabilities are advertised, then no signature-help trigger characters are declared; given `ssl.intellisense.signatureHelp.autoTrigger: true`, then `(` and `,` are declared with `,` as retrigger.
- A7: Given the cursor on a statement outside any function call (e.g. after `x := 5;`), when signature help is invoked, then the response is null.
- A8: Given the cursor inside `Email{`, when signature help is requested over LSP, then the Email constructor signatures are returned, one per documented constructor form.
- A9: Given the cursor after `CreateUdObject("Cat.Cls", `, when signature help is invoked, then three signatures are returned (one per call form) and the active one is `CreateUdObject(sClassName, [aArgs])`.
- A10: Given the cursor after `SQLExecute(sSQL, `, when signature help is invoked, then the label begins `SQLExecute(sCommandString, [sConnectionName], ` and ends `→ any`, and the second parameter is `sConnectionName` with documentation naming its default; every built-in's signature-help parameter labels are its reference parameter names.
- A11: Given `Left("25 °C",` (or `"Grüße"`, or `"°C → µg/L"`) with the cursor directly after the comma, when signature help is invoked, then `activeParameter` is 1, exactly as for `Left("25 C",`, and it stays 1 at every position typed after it; with the cursor directly after the closing quote and before the comma it is 0 (issue #379).
- A12: Given `SubStr(aRows[nI, 1], 2, 3)`, when signature help is invoked inside the subscript after its comma or directly after the `]`, then `activeParameter` is 0; after the comma that follows the `]` it is 1, and after the next comma 2.
- A13: Given `AEval(aRows, {|x| SubStr(x[1, 2], 3)})`, when signature help is invoked in the arguments of `SubStr`, then the `SubStr` signature is shown with `activeParameter` 0 before its top-level comma and 1 after it; given `fn := {|x, y| SubStr(x, 1)};`, the same, the comma between `x` and `y` advancing nothing; with the cursor in the block's parameter list, in its body outside the call, or after the call closes, the answer is the one for the code around the block (`AEval`, `activeParameter` 1; null for the assignment); a call in a block inside a block, in a block over several lines, and in a block still being typed is found the same way.
- A14: Given `sName:Replace("a", `, `Me:Left(`, `oX: Left(`, `aRows[1]:Left(`, `"abc":Left(` or `Email{}:Left(`, when signature help is invoked in the arguments, then the response is null; given `Left(sName:Replace("a", ` it is null too, and `Left`'s signature is shown again once the member call has closed; given `Left(oX:Name, `, where the member is not called, `Left`'s signature is shown with `activeParameter` 1.
- A15: Given `SubStr((nA + nB), 2)`, when signature help is invoked inside the inner parentheses, then the `SubStr` signature is shown with `activeParameter` 0; given `SubStr(sText, (nA + nB) * 2, 1)`, with `activeParameter` 1; given `:IF (nA > 1);`, the response is null.
- A16: Given a SQL data source `:PARAMETERS sCode := Left("ABC", 2);` over `SELECT Left(NAME, 2), Upper(CODE) FROM ORDERS`, when signature help is invoked in the arguments of `Left` or `Upper` in the SQL, then the answer is null; in the default of the header, in an SSL data source and in a script the SSL function's signature is shown.

## Rationale

Auto-trigger on `(`/`,` made the popup reappear on every keystroke inside a
call and physically obscured the line being written, so PR #10 (v0.7.4,
issues #8/#9) made no-trigger the default and gated the old behavior behind
`ssl.intellisense.signatureHelp.autoTrigger`; hover and explicit invocation
work regardless. The null response for `MyProc(...)` is deliberate: direct
procedure calls are invalid SSL (the `direct_procedure_call` diagnostic flags
them), and offering a signature there would legitimize the pattern. Comma
counting ignores nested parens and strings because SQL text and nested calls
are the dominant argument shapes in real SSL.

## Known gaps

(None currently — the constructor-path gap and the duplicate text-based
entry point were resolved together in the issue #40 fix.)
