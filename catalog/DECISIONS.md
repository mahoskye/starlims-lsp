# Cross-cutting decisions

Decisions that shape the whole catalog rather than any single entry.
Per-entry decisions live in that entry's `history:` field. Release history
lives in CHANGELOG.md. Newest first.

## D24 — Conservative simplicity boundary for dynamic-scoping rename safety (2026-12-22)

SSL's runtime resolves variable names dynamically up the call stack, allows
arbitrary strings and code blocks to execute in the caller's scope (`ExecUdf`,
`Eval`, `SQLExecute`, `LimsType`, `LCase`, `GetByName`, `SetByName`), and
maintains request-wide mutable `:BEGININLINECODE` registrations. Deciding
precisely whether an arbitrary multi-layer dynamic construct reads or clobbers
a given name is statically undecidable (the same underlying reason D22 rejects
call-site variable-existence diagnostics).

Rename safety therefore favors **small, conservative, easy-to-verify rules**
over deep flow-sensitive theorem proving:

- **Safe refusal beats silent mis-rename — and simplicity beats precision in
  meta-eval edge cases.** When a file mixes dynamic execution with unbound
  reads, dynamic variable lookup, or dynamically built dispatch targets, a
  conservative refusal is acceptable and preferred over fragile multi-pass
  clobber or dataflow tracking.
- **`GetInlineCode` self-ownership is top-level straight-line only.** Only a
  direct top-level `GetInlineCode("Name", ...)` call registered before it at
  top level (outside procedures and control flow, with no intervening clobber
  or argument clobber, `ownInlineFetches`) is proven self-owned. Any
  `GetInlineCode` appearing inside a nested dynamic context before a
  top-level `:DECLARE` (`ExecUdf`/`LimsType`/`LCase` code strings,
  `TokenCodeBlock` bodies, SQL `?...?` spans, `:REGION` bodies, or nested
  `:BEGININLINECODE` bodies) is conservatively refused rather than attempting
  to prove whether an outer or deferred call could clobber the registration.
- **No unbounded static-analysis arms race.** QA and hardening must cover
  real-world SSL patterns and unambiguous soundness bugs, but must not chase
  ever-deeper synthetic multi-layer meta-eval puzzles (`ExecUdf` inside SQL
  inside deferred blocks inside loops) by piling on ad-hoc analyzers. Where
  tightening a dynamic-rename corner would require substantial flow-sensitive
  machinery, either refuse conservatively in a few obvious lines or stop and
  escalate to the maintainer.

## D23 — `:BEGININLINECODE` bodies are SSL, stored as text, with standalone inline-code scope (2026-12-21, corrected 2026-12-24)

STARLIMS returns the text between `:BEGININLINECODE Name;` and `:ENDINLINECODE;`
verbatim at run time via `GetInlineCode(Name)` (optionally substituting listed
variable names), and callers pass it to `ExecUdf` as standalone SSL. The body
must itself be valid SSL: a syntax error in it fails the script's compilation
(reference keywords/BEGININLINECODE). Text in another language, such as
JavaScript, HTML or SQL, belongs in a `:REGION`, which is not checked. This
decision first said that a body may be SQL or template text; that was wrong,
and an error reported on such text in a body is correct. Across features,
`:BEGININLINECODE` bodies follow one uniform contract:

- **Formatting preserves every byte** between `:BEGININLINECODE Name;` and the
  closing `:ENDINLINECODE;` (matching `:REGION` and `GetInlineCode()`,
  feature.formatting). A `:ENDINLINECODE` without a trailing `;` is body text,
  not the closer.
- **Code actions never edit or insert suppression inside the body**
  (feature.code_actions A15).
- **Host-script symbols, navigation, index, and call graph treat the body as
  opaque:** `:PROCEDURE`, `:DECLARE`, `:PUBLIC`, `:INCLUDE`, `:INHERIT`,
  `:LABEL`, calls, and receiver assignments inside `:BEGININLINECODE` never
  pollute the host script's outline, folding, workspace index, class
  fields/methods, semantic tokens, hover, completion, definition, references,
  document highlight, inlay hints, signature help, or `ssl/callGraph`, and
  requests whose cursor stands inside the body answer empty/null.
- **Diagnostics lex the body independently as its own inline-code scope**
  and report what is wrong in it, with no exemption for text that does not
  look like SSL (standalone checks such as `parameters_first` #168,
  `stray_block_keyword`, `unclosed_block`, `unclosed_delimiter` and
  `bare_keyword_statement`), while isolating it from
  host-script structural rules (`duplicate_procedure`, `unknown_method`,
  `inherit_position`, `base_requires_inherit`, `branch_target_label`,
  `undeclared_variable`, and `@ssl-disable` directives).
- **Rename inspects bodies only through `GetInlineCode` substitution** (editing
  or refusing when a fetched body names a renamed symbol, feature.rename).
  It also reads a body a script uses as SQL, which is the cautious reading
  and stays.

## D22 — No rule judges from one call site whether a variable is there (2026-11-27, issue #372)

Issue #372 asked for a diagnostic when a procedure reads a script-level
variable, its own script's or one an `:INCLUDE` brings in, and another
script enters the procedure by its three-part name. Entered that way the
script's top-level code has not run, so the variable was never created
there, and the read raises `Variable [NAME] is undefined!` (verified on
STARLIMS 12). The failure is real. No diagnostic is added for it, and none
is to be built as a check of the call site.

- **A name is resolved through the call stack**, not through the script
  it is written in (reference guides/variable-scope.md): the current
  scope, then the scope of every routine on the stack, then publics.
  Verified on STARLIMS 12 for this case: a procedure entered by its
  three-part name reads a variable the calling code declared, whether at
  the caller's script level, inside the calling procedure, as one of its
  parameters, two scripts up, or through the caller's own `:INCLUDE`. It
  is the same variable, so an assignment in the called procedure changes
  the caller's value.
- **So whether the read fails depends on everything up the stack**, and a
  call site shows one frame of it. Who calls the caller is not known
  statically (D10), and an entry from outside SSL, a client script or a
  scheduled job, is not in the workspace at all.
- **Measured on the production corpus.** 42 procedures read a
  script-level variable and are referenced somewhere by a three-part
  name. In 26 every calling script declares the name. In the other 16, 14
  read it only as an argument of `RaiseError` on a failure path, one only
  under a debug flag, and one reads a variable the platform supplies. A
  call-site rule would have reported those 16, and each report would have
  been wrong or of no use.
- **What stays.** `undeclared_variable` remains the opt-in, file-wide
  advisory it is, for the reason given here. The remedy is in how the
  procedure is written: one that other scripts enter by name takes what it
  needs as parameters, or declares and sets it itself.

A rule becomes possible only with a view of every entry point of a
program. Adding that view is a new decision.

## D21 — Lexical facts are a custom request; semantic tokens stay names (2026-11-25, issue #375)

A client that may not read SSL itself (D19) still has to tell code from a
comment or a string, and a keyword from a name, for work that is not
colouring: searching a script for a name outside its comments, or offering
a hover only on a word that could be a name. SSL's rules here are not the
ones a client would guess (a comment ends at its first `;`, a backslash
escapes nothing), so the lexer has to answer.

- **The answer is `ssl/lexicalTokens`** (feature.lexical_tokens), under
  D19's conventions, not `comment`, `string` and `keyword` semantic-token
  types. Semantic tokens are a colour channel. A `string` token over a
  string paints over what the grammar colours inside it, such as the
  `?name?` placeholders of an SQL string, and a `keyword` token flattens
  the grammar's keyword scopes, in every client whose theme has semantic
  highlighting on, the asking client included. D20 stands as written.
- **Names stay with semantic tokens.** The name a `:CLASS` or `:LABEL`
  statement declares gets a token like a `:PROCEDURE` name does
  (feature.semantic_tokens A18). Both types are standard, so this is D20's
  first rule applied, not an exception to it.
- **What the client does with the answer is the client's.** The server
  says where the comments, strings and keywords of an open document are.
  It does not say which tables a script's SQL names (issue #370,
  withdrawn), nor answer for files the client has not opened.

## D20 — Semantic tokens add only what a grammar cannot know (2026-11-03, issue #366)

Clients highlight SSL with a TextMate grammar, which sees text. The server
answers the standard semantic-token requests so they can tell names apart,
under three rules:

- **Names only.** Keywords, operators, literals, strings and comments stay
  with the grammar. The one string that gets a token is a `DoProc` /
  `ExecFunction` target that resolves: it names code, and the colour change
  is what tells the reader it resolves. A token changes no text, so D7 is not
  at stake.
- **Standard types, two server modifiers.** `public` marks a `:PUBLIC`
  variable and `unknown` an undeclared name; LSP has no standard modifier for
  either, and a client that does not know a modifier ignores it, so the token
  still reads as a `variable`.
- **`unknown` is not gated by D5.** D5 makes the undeclared-variable check
  opt-in because a false finding is noise. A modifier is silent until a theme
  colours it, so it follows the check's verdict whether the check is on or
  off. The verdict is the check's own: the two share one walk.

There is no setting to turn the feature off. A client that wants the grammar
alone does not request tokens, and an editor has its own switch
(`editor.semanticHighlighting.enabled`).

## D19 — Custom requests for structure-drawing clients (2026-11-01, issues #359/#360)

Some clients draw what the server knows rather than edit text with it:
SSL Studio's blocks view needs the parse, and its graph view the resolved
calls. Such a client must not parse SSL itself, or it disagrees with the
server at the edges, which are where malformed code lives. The server
answers them with custom requests:

- **Names** are `ssl/<camelCase>` (`ssl/syntaxTree`, `ssl/callGraph`,
  `ssl/lexicalTokens`, `ssl/workspaceDiagnostics`), so they cannot collide with a future standard
  method.
- **Discovery** is `capabilities.experimental.ssl.<name>`, whose value is
  the version of the result's shape. A change a client could misread
  (a field changing meaning, a kind renamed) raises the version; adding a
  field or a kind does not, so clients ignore what they do not know.
- **Each request is a view of existing machinery** (the parse, the
  workspace index), never a second implementation: it agrees with the
  standard features by construction, and its catalog entry says which one
  it agrees with.
- **Positions are UTF-16**, as for every standard request.

## D18 — Formatter options are for compatibility, not taste; layout changes ship as announced batches (2026-10-14)

The formatter's output is meant to be the one canonical SSL layout. A
stylistic option splits that layout and moves the style debate into
settings files; the projects that went furthest with formatters (gofmt,
Black, Prettier) record options as their main regret.

- **No new stylistic options.** A new formatter option is added only for
  compatibility (a team standardized on space indentation, `indentStyle` /
  `indentSize`) or accessibility (`maxLineLength`, for narrow screens and
  side-by-side diffs). A new layout rule ships default-on.
- **A whole new pass may get an off switch** (such as
  `ssl.format.blankLinesBetweenSections`), so a team can adopt it in its
  own reformatting commit. Such a switch is a server setting; the editor
  extension does not surface it as a style choice.
- **Existing options stay.** Removing one would break consumers' settings
  (D16 applies to the CLI flags). They are not extended.
- **Layout changes ship as a batch, announced.** A release that changes
  formatted output says so under a `Formatting changes` heading in the
  CHANGELOG, with the production-corpus impact (files and lines that
  change). Consumers then reformat in one isolated commit and list it in
  `.git-blame-ignore-revs`, so `git blame` skips it. Layout changes are not
  made in patch releases.
- **The author's intent is preserved where it carries meaning.** The
  formatter never joins a line break or removes a blank line the author
  wrote (fmt.max_line_length, fmt.blank_lines_between_sections), and keeps
  a `;` written on its own line (fmt.semicolon_enforcement). A new rule
  keeps to this.

Rationale: the preview review of the first large layout batch (#324,
#331–#338: 3,642 of 6,228 corpus files change) and the style-guide
research behind it. Uniform output is worth more than any one preference,
and consumers can absorb a reformat when it arrives once, announced.

## D17 — The LSP models STARLIMS 12 as verified by the SSL reference (2026-10-13, issue #261)

The language the LSP models is STARLIMS 12 SSL as verified by the
published SSL reference
([starlims-ssl-reference](https://github.com/mahoskye/starlims-ssl-reference)),
which is written for STARLIMS 11 and verified on STARLIMS 12; its pages
carry `verified_against: [12]`. A catalog entry's `authority` claim —
"compile error", "run-time failure" — is judged against that verified
behavior, not against either version's behavior in the abstract.

Where v11 and v12 are known to differ, a diagnostic reports what fails
on either version (the stricter reading), and the entry's `## Rationale`
names the version that fails. A construct valid on both versions is
never reported. Where a difference is suspected but not confirmed, the
LSP stays silent, for the same reason as D10: absence of knowledge is
silence, never a warning.

There is no version setting. One is added only when a confirmed
difference needs it, and adding it is a new decision. The per-entry
check of existing `authority` fields against this decision is part of
the catalog audit (issue #255).

## D16 — The CLI is a versioned contract; breaks ship in minor releases under `### Breaking` (2026-10-13, issue #262)

`--validate` and `--format` are consumed by programs that gate or score
SSL (a pinned MCP server, agents that must pass `--strict` clean,
evaluation pipelines). The contract they rely on is specified in
feature.cli_contract. It covers flag names and meanings, the JSON field
names, types, and nesting, `valid` semantics, exit codes, the
diagnostic `code` slugs, and which codes can report at error severity
under each profile. Changes to it fall into three classes:

- **Breaking**: removing or renaming a flag or a code; renaming,
  retyping, or removing a JSON field, or reshaping the document;
  changing what `valid` or an exit code means; and a new default-on
  error-severity code, or raising a default-on code to error, because
  either can turn valid code invalid with no change on the consumer's
  side.
- **Behavior change**: a new default-on warning or hint, a profile
  gaining a check, or a severity change below error. A gate that
  requires zero findings feels these, but `valid` does not.
- **Compatible**: added JSON fields, new flags, new opt-in codes,
  message text (never part of the contract, so consumers key off
  `code`), and false-positive fixes.

How releases signal it: the project is pre-1.0, so a **minor** bump is
the breaking bump. Any release with a breaking change is a minor
release, never a patch, and its CHANGELOG section carries a
`### Breaking` subsection that names each break and what a consumer
changes. Behavior changes also require a minor release and are listed
under `### Added` / `### Changed` with the measured corpus delta.
Compatible changes may ship in a patch. Consumers must ignore JSON fields
they do not recognize. That is what lets an added field count as
compatible.

Enforcement: two tests turn the policy into a failing build at the
moment of the change. The set of error-severity codes is pinned in
`cmd/starlims-lsp/testdata/error_codes.txt`, and the JSON field sets are
pinned against the entry's tables (feature.cli_contract A13/A14).
Unknown flags fail loudly (exit 2) instead of being read as file paths,
so a consumer that runs ahead of its pinned binary gets an error rather
than a silently different result.

## D15 — Data-source mode detection tests for SQL-impossible constructs, and defaults to SQL (2026-09-21, issue #249)

Mode detection asks whether a data-source body contains something SQL
**cannot** contain — a colon keyword in statement-leading position, or a
`:=` — rather than whether it resembles SSL. That makes it a one-way
proof instead of a similarity score, which is why it needs no tuning
thresholds. The position requirement is load-bearing: an Oracle-style
bind sits after an operator, so `WHERE s = :default` is not evidence of
the `:DEFAULT` keyword.

When no marker is found the document is SQL. This is deliberate and the
asymmetry is the whole point: a document wrongly called SSL has every
SQL reserved word in it reported as an undeclared variable, while one
wrongly called SQL merely runs fewer checks. Bias toward the quiet
failure.

**Accepted consequence.** An SSL data source whose body carries no colon
keyword and no `:=` — a bare expression or call — reads as SQL. This is
not fixable in kind, because SSL cannot be proven from the *absence* of
markers, and it is bounded: mode detection runs only for documents
already known to be data sources (every call site is gated on
`isDataSourceURI` or `--ds`), so an ordinary `.ssl` script is never
affected. No occurrence was found in a 1,610-document production
corpus. Defaulting such a document to SQL is accepted rather than
worked around.

Signals deliberately **not** added, having been measured against the
same corpus: `.AND.`/`.OR.`/`.NOT.`, `Me:`/`Base:`, `==`, and
`DoProc`/`ExecFunction`/`CreateUdObject` flip nothing. Array-literal
braces must never be used — ODBC escapes (`{fn …}` in 166 files, `{d …}`
in 7) are character-for-character identical to an SSL array literal, so
the signal is SQL-possible and fails the criterion above.

## D14 — SQL conventions are dialect-aware; preserve before canonicalize (2026-08-28, issue #219, PR #225)

Where a SQL canonicalization is safe on one target DBMS but not the
other, the default is to preserve the author's text and offer the
canonical form as opt-in. Concretely: identifier casing defaults to
`preserve` (`ssl.format.sql.identifierCase`) because force-folding
breaks queries on SQL Server case-sensitive collations while Oracle
folds unquoted identifiers anyway; ODBC `{…}` escape interiors are
never identifier-folded and `?…?` placeholders are byte-preserved
whatever their interior (issue #217); and a detected-SQL string with an
unbalanced quote count — a literal continued across concatenation — is
never reformatted at all (issue #216). STARLIMS environments are
specifically Oracle or specifically MSSQL (corpus owner), so
dialect-conditional rewrites are correctness hazards, not style
choices. Companion pruning: the `compact` style was retired as a
deprecated alias for canonicalCompact — an internally inconsistent
layout contract is worse than one fewer style.

## D13 — Info severity is the opt-in advisory tier (2026-08-27, issue #208 discussion, PRs #212/#213)

Info-severity diagnostics are advisory detail — style observations and
idiom notes aimed at assistant/LLM consumers, which can be configured
to run with the tier enabled and write better code — and are dropped by
default (`ssl.diagnostics.infoDiagnostics: false`; `--validate --info`)
so the everyday surface stays errors/warnings/hints. Consequences: an
advisory rule ships as `default_severity: info` with NO dedicated
boolean setting (four short-lived opt-in booleans were consolidated
into the tier before ever releasing); an explicit
`ssl.diagnostics.rules` entry bypasses the gate in both directions, so
per-rule promotion is always available; hints are not gated. The
sorting question for new rules is "actionable or advisory?" — advisory
goes to info.

## D12 — Schema-canonical forms normalize by default (2026-07-23, issues #91/#92)

Where the style-guide schema names one canonical spelling, the formatter
applies it without opt-in: keyword and literal casing (fmt.keyword_case),
built-in function casing (fmt.builtin_function_case — default flipped
from "preserve" to "PascalCase", schema R45), and code-block literal
shape `{|params| expression}` (fmt.code_block_literals, schema R42).
Normalization is bounded by D7: string and comment content is never
touched, and a code block that cannot be normalized safely (nested,
multi-line, malformed) passes through verbatim.

## D11 — The formatter reflows, it does not rewrite (2026-07-23, issue #102)

The formatter changes layout and applies authoritative canonicalizations
(casing, spacing, semicolons) — it never restructures code. Out of scope
by decision, not omission: statement reordering (schema module_structure
R05/R98–R101 — a refactor), documentation-header generation (R88), and
operator substitution (`<>`/`#` → `!=`, schema lints R53/R54 — the
diagnostics' job to flag, the author's to change). Anything that could
alter meaning or authorship intent belongs to diagnostics or refactoring
tools, never to format-on-save. Open questions tracked outside this
decision: code-block literal normalization (issue #91) and the
builtinFunctionCase default (issue #92).

## D10 — `:` member access never warns (2026-07-03, issue #22)

Member access is analyzed only from positive knowledge, and the absence
of knowledge is silence, never a warning. Built-in value types (`string`,
`number`, `date`, `array`, `boolean`, `netobject`) forward unmatched `:`
members to their underlying .NET object at runtime — a legitimate call
surface far too broad to enumerate — so an "unknown member" diagnostic
cannot distinguish a typo from a valid passthrough. Consequences:

- No diagnostic ever fires on the member of a `:` access
  (`sName:SomeRandomDotNetMethod()` is clean under every check; pinned
  by diag.undeclared_variable and diag.direct_procedure_call fences).
- Member hover/definition act only where inference gives real knowledge
  (UDObject shapes — feature.hover A15-A16, feature.definition A14-A15)
  and return truthful null for a shaped receiver's unknown member.
- Any future member completion or diagnostic on typed receivers MUST
  exempt the six passthrough types above.

## D9 — The catalog is normative (2026-07-01)

Every diagnostic, feature contract, and formatter behavior has exactly one
entry under `catalog/`; when code and catalog disagree, one of them has a
bug and the disagreement is resolved explicitly (edit the entry or fix the
code — never both silently). Enforced by `internal/catalog` tests. Origin:
repeated loss of behavior decisions recorded only in PR bodies, and rules
that oscillated because no written target behavior existed (see
diag.comment_termination history).

## D8 — Spec examples are executable (2026-07-01)

`### Flags` / `### Does not flag` fences and `### Before`/`### After` pairs
are run against the real pipeline by `internal/catalog/spec_test.go`;
feature acceptance criteria must be cited by `[spec <id>/A<n>]` tags in Go
tests. Tests exist to cover stated criteria, not to inflate counts.

## D7 — Strings and comments are literal text (2025-11-19, v1.1.0)

No formatter behavior may modify the content of string literals or
comments — spacing, casing, operators, semicolons inside them are the
author's bytes. This binds the line-oriented post-passes too: a line that
begins inside a multi-line string, comment, code block or `:REGION` body is
never edited, separated or capped (issue #255). Two deliberate exceptions:
detected SQL strings (fmt.sql_in_strings), a boundary that was reversed
twice before settling (extension #28 → #50/#51 → #64); and trailing
whitespace at the line ends of a multi-line comment's interior, which
fmt.trim_trailing_whitespace removes because it is invisible and changes
nothing the comment says (string line ends are never trimmed).

## D6 — Quiet-by-default interaction (2026-05-06→14, PRs #10/#13)

Auto-triggered UI (completion popups, signature help) errs on the side of
staying closed: `:` is the only completion trigger, `,`/`.`/`(` never
auto-open, signature help does not re-trigger while it would obscure the
line. A wrong popup that Enter-corrupts code is worse than requiring
Ctrl+Space.

*Note (2026-10-13, issue #255):* D6 governs interactive UI only. It does
not bear on which diagnostics are default-on; that is D5 (as amended) and
D13.

## D5 — Noisy checks are opt-in (pre-v0.4, commit a4df25b)

Checks with inherent false-positive exposure (undeclared variables, unused
variables, SQL parameter mismatch, Hungarian notation) default off and are
enabled explicitly. Default-on is reserved for rules that are wrong in
essentially zero legitimate code (compile errors, syntax-level findings).

**Amended 2026-10-13 (issue #255).** Later decisions refined this, and the
original last sentence no longer describes practice:

- *What default-on means.* A rule ships default-on when its findings are
  real in essentially every case it reports on the production corpus —
  compile errors and run-time failures (error), and likely bugs
  (warning). The bar is the precision of what it reports, measured,
  not "zero legitimate code could ever trigger it".
- *Noisy checks stay opt-in at the core, and the audience decides.* The
  core default stays off for checks with inherent false-positive or
  volume exposure, so each embedder chooses: the VS Code extension turns
  the Hungarian checks on for authors writing new SSL; non-interactive
  consumers enable the undeclared/unused/SQL-parameter trio with
  `--validate --strict` (v0.24.0), because they only see finished code.
- *Advisory findings go to the info tier* (D13) rather than to an opt-in
  boolean per rule.
- *Severity is never the volume lever.* A rule that is too loud is gated
  or split (as `hungarian_notation` / `hungarian_type_mismatch` were),
  never demoted: severity encodes what kind of finding it is (D16 makes
  raising one to error a breaking change).

## D4 — Endpoint scripts get runtime ambients (2026-05-14, PR #23, v0.7.7)

Files matching `ssl.diagnostics.endpointPatterns` or carrying an
`Endpoint:` docblock treat `Request`/`Response` as pre-injected ambients:
never flagged undeclared, not assignable. Pattern for any future
runtime-injected globals.

**Amended 2026-10-13 (issue #260).** The reference now says `Request` and
`Response` can be read in any script — outside an endpoint they do not
raise, though their values do not come from an HTTP caller. They are
therefore never flagged undeclared, in any file. Endpoint classification
(the patterns and the `Endpoint:` marker) still selects the endpoint-only
typed receivers, hover and completion for `Request`/`Response`.

## D3 — Suppression comment grammar (2026-05-01, PR #4, v0.5.0)

`/* @ssl-disable <slug>;` suppresses a rule for the file;
`/* @ssl-disable-next-line <slug>;` for the next line; `*` is the
wildcard slug, and several slugs are comma-separated. Suppression is
honored uniformly by the pipeline, so every diagnostic entry is
`suppressible: true` unless it documents otherwise.

Amended 2026-10-14: the comment ends at its `;` like any SSL comment, so
the form first documented here, `/* @ssl-disable <slug>; */`, left a
stray `*/` after the comment that is itself code (and reported as such).
The rule list may be followed by a reason after `--`, `—` or `:`
(`/* @ssl-disable-next-line sql_injection -- table name is a constant;`),
which matching ignores. Style-guide research recommends that suppressions
say why; a reason is optional so existing comments keep working.

## D2 — Per-rule severity overrides (2026-05-01, PR #4, v0.5.0)

`ssl.diagnostics.rules` maps a code slug to `off | hint | info | warn |
warning | error`; unknown slugs pass through unchanged. Keys and values
match case-insensitively, and an entry with any other value is ignored as
if absent — it neither changes the severity nor exempts the rule from the
info gate (D13). Applied server-side after collection, so every entry is
`severity_overridable: true` unless it documents otherwise.
`default_severity` in each entry is the pre-override severity. (`hint`
and the case-insensitive, ignore-unknown matching: 2026-10-13, issue
#258.)

## D1 — Stable diagnostic code slugs (2026-05-01, PR #3, v0.4.0)

Every diagnostic carries a machine-readable `Code` slug plus
`Source: "ssl-lsp"`. Where `ssl-style-guide.schema.yaml` defines a lints
rule slug, the code reuses it verbatim; parser/lexer findings the schema
does not enumerate get slugs derived from the producing check. Slugs are
namespaceless snake_case and are the shared currency across the LSP, the
VS Code extension's generated settings enum and quick-fixes, and this
catalog's `diag.*` IDs. Renaming a slug is a breaking change for clients.
