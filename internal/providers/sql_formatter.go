// Package providers implements LSP feature providers for SSL.
package providers

import (
	"strings"
)

// SQLFormattingOptions configures SQL formatting.
type SQLFormattingOptions struct {
	Enabled bool   // Enable SQL formatting
	Style   string // "standard", "canonicalCompact", "expanded" ("compact" is a deprecated alias for canonicalCompact)
	// IdentifierCase controls table/column/alias casing in reflowed SQL:
	// "preserve" (default — safe on every dialect, including SQL Server
	// case-sensitive collations, and matches the corpus's uppercase house
	// style), "lower", or "upper". Double-quoted identifiers and ODBC
	// escape interiors are always preserved (issues #217/#219).
	IdentifierCase   string
	KeywordCase      string // "upper", "lower", "preserve"
	IndentSize       int    // Spaces per indent level
	MaxLineLength    int    // Max line length for wrapping
	DetectSQLStrings bool   // Also read SQL in a string no SQL function takes (off by default)
	// TabWidth is the column width of a tab in the SSL indent the SQL
	// sits at — ssl.format.indentSize, set by the SSL formatter, not a
	// user setting of its own. 0 means 4. A tab used to count as one
	// column, so packed lines inside a procedure ran past the limit
	// (issue #327).
	TabWidth int
}

// SQL formatting styles:
// - "standard": Simple clause breaks (FROM, WHERE, JOIN on new lines).
// - "canonicalCompact": Balanced formatting with indented AND/OR and smart column wrapping.
// - "expanded": Each column/condition on its own line.
// "compact" is a deprecated alias for "canonicalCompact" (issue #219),
// kept while the VS Code extension still offers it (issue #257).

// DefaultSQLFormattingOptions returns default SQL formatting options.
// Default follows the official STARLIMS Style Guide.
func DefaultSQLFormattingOptions() SQLFormattingOptions {
	return SQLFormattingOptions{
		Enabled:        true,
		Style:          "canonicalCompact",
		IdentifierCase: "preserve",
		KeywordCase:    "upper",
		IndentSize:     4,
		MaxLineLength:  90,
		// Off: a message that starts with a SQL verb cannot be told from a
		// query by its shape, and reformatting it changes text the user
		// reads. A string a SQL function takes is SQL without guessing.
		DetectSQLStrings: false,
	}
}

// SQLFormatter formats SQL strings.
type SQLFormatter struct {
	opts         SQLFormattingOptions
	indentString string
}

// NewSQLFormatter creates a new SQL formatter.
func NewSQLFormatter(opts SQLFormattingOptions) *SQLFormatter {
	return &SQLFormatter{
		opts:         opts,
		indentString: strings.Repeat(" ", opts.IndentSize),
	}
}

// FormatSQL formats a SQL string.
// indentWidth is the column width of an SSL indent string, a tab counting
// TabWidth columns.
func (f *SQLFormatter) indentWidth(indent string) int {
	tab := f.opts.TabWidth
	if tab <= 0 {
		tab = 4
	}
	w := 0
	for _, r := range indent {
		if r == '\t' {
			w += tab
		} else {
			w++
		}
	}
	return w
}

func (f *SQLFormatter) FormatSQL(sql string, baseIndent string) string {
	baseW := f.indentWidth(baseIndent) // columns, not bytes (issue #327)
	if !f.opts.Enabled {
		return sql
	}

	lexer := NewSQLLexer(sql)
	tokens := lexer.Tokenize()

	// Filter out whitespace tokens for formatting (preserve hints and comments)
	for _, t := range tokens {
		// An unclosed quote or comment swallows the rest of the text,
		// including the newline the multi-line layout adds after it, so
		// every pass grew the string by a line. Leave such SQL as written
		// (issue #256, found by FuzzFormat).
		if t.Unterminated {
			return sql
		}
	}
	nonWSTokens := layoutSQLTokens(tokens)

	if len(nonWSTokens) == 0 {
		return sql
	}
	// A comment's line breaks are layout, as they are in SSL. In a file
	// with CR LF a `--` comment ends on a CR and a block comment holds
	// CR LF, and written back as they are they left both kinds of line
	// ending in a string whose every other break is LF (feature.formatting
	// A10). A quoted literal is a value and keeps its bytes.
	for i, t := range nonWSTokens {
		if t.Type == SQLTokenComment && strings.Contains(t.Text, "\r") {
			nonWSTokens[i].Text = strings.TrimSuffix(strings.ReplaceAll(t.Text, "\r\n", "\n"), "\r")
		}
	}

	// Check if SQL is complex enough to need formatting
	isComplex := f.isComplexSQL(nonWSTokens)

	var result strings.Builder
	currentLineLen := baseW
	isFirstToken := true

	// State tracking
	var currentClause string
	var rootCommand string
	parenDepth := 0
	inSelectColumns := false
	addBlankLineBeforeNextBreak := false
	// A `--` line comment comments out the rest of its line — the next
	// token MUST start a new line or it is swallowed into the comment
	// (issue #218 corpus finding: `-- note` glued to `NOT EXISTS`).
	pendingLineCommentBreak := false
	afterBlockComment := false // a /* */ comment was just written
	sawCode := false           // a non-comment token has been written
	// ODBC escape tracking (issue #217): inside `{...}` the content is
	// ODBC grammar, not schema identifiers — the marker (`fn`, `d`, `ts`,
	// ...) is canonical lowercase, the scalar-function name after `{fn`
	// and any SQL_* token are uppercase, and everything else keeps the
	// author's casing (never identifier-folded).
	odbcDepth := 0
	odbcExpect := "" // "marker" after '{', "fnname" after '{fn'
	// C3 (issue #219): when a parenthesized group broke across lines
	// (multi-line DECODE/CASE/function), the following comma-separated
	// SELECT item starts a fresh continuation line instead of packing
	// after the closing paren — the alias stays with its block, the next
	// column stays findable.
	parenBrokeInside := []bool{}
	groupJustClosedMultiline := false
	// inlineGroups marks paren depths whose predicate group fits on its
	// line, so AND/OR inside it do not break (issue #327).
	inlineGroups := map[int]bool{}
	pendingItemBreak := false

	subqueryParenDepths := make(map[int]bool)
	afterBetween := false // tracks BETWEEN...AND to suppress AND line break
	// Rule D: stack of column positions immediately after each open '('.
	// Used to hang-indent wrapped argument lists / IN lists under their
	// opening paren. Subquery parens (subqueryParenDepths[d]==true) are
	// excluded from hang-indent — the subquery has its own formatting.
	var parenOpenCols []int

	// CASE layout (Gap 6, issue #271): one frame per open CASE, innermost
	// last. Every multi-line CASE lays out the same way in every clause:
	// WHEN/ELSE caseBranchIndent columns past the CASE keyword, END
	// aligned with CASE, a broken THEN value caseBranchIndent past WHEN.
	var caseStack []*sqlCaseFrame
	// Paren depth of the most recent SELECT keyword — the depth at which a
	// comma separates SELECT-list items.
	selectParenDepth := 0

	// OVER() window-spec tracking (Gap 8, issue #122). State is entered at
	// the '(' following OVER — after OVER's own line placement is settled —
	// and layout anchors to the window function's output column (§3.1).
	inOverClause := false
	overParenDepth := 0
	overBreaks := false
	overDidBreak := false
	overFuncCol := 0
	// Output-column bookkeeping for the OVER anchor: parenFuncCols mirrors
	// parenOpenCols with the calling function's start column (-1 when the
	// '(' is not a function call); the pop at ')' remembers the column of
	// the most recently closed call.
	var parenFuncCols []int
	lastClosedCallCol := -1
	lastTokStartCol := baseW
	lineStartCol := baseW

	// DECODE function tracking (Gap 7)
	inDecodeCall := false
	decodeBreaks := false
	decodeParenDepth := 0
	decodeArgCount := 0

	// Block-style parens: INSERT column lists and VALUES lists open on
	// their keyword's line, indent their content one level past the stored
	// closer indent, and close at the stored indent (S34/S35/S37 — issues
	// #93/#118). The value is the closer's extra indent ("" for a plain
	// INSERT at column 0; deeper inside INSERT ALL branches).
	blockParens := make(map[int]string)
	// INSERT ALL branch layout (S37 — issue #118).
	insertAll := false
	// WITHIN GROUP (...) suppression (S51/S52 — issue #119).
	inWithinGroup := false
	withinGroupParenDepth := 0
	// KEEP (DENSE_RANK ...) suppression — same treatment as WITHIN GROUP:
	// the compound stays glued to its aggregate and the paren contents stay
	// inline (issue #132).
	inKeep := false
	keepParenDepth := 0
	// Column where a MERGE UPDATE SET's first assignment starts, for
	// aligning subsequent assignments (S43 — issue #95).
	mergeSetCol := -1
	// Inside a MERGE's `DELETE WHERE` condition, whose AND/OR sit one level
	// past the DELETE (issue #342). The next WHEN branch ends it.
	inMergeDeleteWhere := false

	for i := 0; i < len(nonWSTokens); i++ {
		t := nonWSTokens[i]
		upperText := strings.ToUpper(t.Text)
		if upperText == "WHEN" && parenDepth == 0 && i+1 < len(nonWSTokens) {
			if next := strings.ToUpper(nonWSTokens[i+1].Text); next == "MATCHED" || next == "NOT" {
				inMergeDeleteWhere = false
			}
		}

		prevCommand := ""
		if p := getPrevNonWS(nonWSTokens, i); p != nil {
			prevCommand = strings.ToUpper(p.Text)
		}

		// Track state
		if t.Type == SQLTokenKeyword {
			if rootCommand == "" && SQLCommandKeywords[upperText] {
				rootCommand = upperText
			}
			switch upperText {
			case "SELECT":
				currentClause = "SELECT"
				inSelectColumns = true
				selectParenDepth = parenDepth
			case "UPDATE":
				currentClause = "UPDATE"
			case "INSERT":
				currentClause = "INSERT"
			case "ALL":
				if rootCommand == "INSERT" && prevCommand == "INSERT" {
					insertAll = true
				}
			case "INTO":
				// Each INSERT ALL branch re-enters the column-list context;
				// RETURNING ... INTO keeps its own clause (its INTO stays
				// inline and takes no column-list block).
				if rootCommand == "INSERT" && currentClause != "RETURNING" {
					currentClause = "INSERT"
				}
			case "MERGE":
				currentClause = "MERGE"
			case "FROM":
				inSelectColumns = false
				currentClause = "FROM"
			case "WHERE":
				currentClause = "WHERE"
			case "SET":
				currentClause = "SET"
			case "VALUES":
				currentClause = "VALUES"
			case "ORDER", "GROUP":
				currentClause = upperText
			case "RETURNING":
				currentClause = "RETURNING"
			}
		}

		if t.Text == "(" {
			parenDepth++
		} else if t.Text == ")" {
			delete(inlineGroups, parenDepth)
			parenDepth--
			if parenDepth < 0 {
				parenDepth = 0
			}
		}

		// Track BETWEEN for BETWEEN...AND suppression
		if upperText == "BETWEEN" && t.Type == SQLTokenKeyword {
			afterBetween = true
		}

		// Track WITHIN GROUP (...) — the compound stays glued and its paren
		// contents stay inline (S51/S52, issue #119).
		if upperText == "GROUP" && t.Type == SQLTokenKeyword && prevCommand == "WITHIN" {
			inWithinGroup = true
			withinGroupParenDepth = parenDepth + 1
		}
		if t.Text == ")" && inWithinGroup && parenDepth == withinGroupParenDepth-1 {
			inWithinGroup = false
		}

		// Track KEEP (...) — glued compound, inline contents (issue #132).
		if upperText == "KEEP" && t.Type == SQLTokenKeyword {
			inKeep = true
			keepParenDepth = parenDepth + 1
		}
		if t.Text == ")" && inKeep && parenDepth == keepParenDepth-1 {
			inKeep = false
		}

		// Enter the OVER window-spec state at its '(' (issue #122). Deciding
		// here — not at the OVER token — means currentLineLen already reflects
		// any wrap of OVER itself, and `OVER w` (named window, no paren) never
		// enters the state. The '(' cannot be wrapped away from OVER: the
		// proactive wrapper only breaks keywords/identifiers and after commas.
		// Comment tokens between OVER and '(' are skipped — nonWSTokens
		// retains them, and `OVER /* c */ (` must still enter the state.
		if t.Text == "(" {
			pIdx := i - 1
			for pIdx >= 0 && nonWSTokens[pIdx].Type == SQLTokenComment {
				pIdx--
			}
			if pIdx >= 0 && strings.ToUpper(nonWSTokens[pIdx].Text) == "OVER" &&
				(nonWSTokens[pIdx].Type == SQLTokenKeyword || nonWSTokens[pIdx].Type == SQLTokenFunction) {
				inOverClause = true
				overParenDepth = parenDepth // already incremented for this '('
				overDidBreak = false
				// Anchor: the window function's output column, from the call
				// paren that closed immediately before OVER; fall back to the
				// current line's start column when there was none.
				overFuncCol = lastClosedCallCol
				if overFuncCol < 0 {
					overFuncCol = lineStartCol
				}
				// Long/short decision (S48/S13): break only when the rendered
				// tail from this '(' through the end of the projection would
				// overflow the current line (+1 for the space before '('), and
				// the spec actually holds a clause — `OVER ()` stays inline.
				overBreaks = false
				if f.opts.MaxLineLength > 0 && overSpecHasClause(nonWSTokens, i) {
					end := f.projectionEndIndex(nonWSTokens, i)
					tail := f.projectionRenderLen(nonWSTokens, i, end)
					overBreaks = currentLineLen+1+tail > f.opts.MaxLineLength
				}
			}
		}

		// Track DECODE function (Gap 7). Pair-per-line layout applies only
		// when the call holds more than one search/result mapping (S68);
		// a short DECODE stays inline.
		if upperText == "DECODE" && t.Type == SQLTokenFunction {
			inDecodeCall = true
			decodeParenDepth = parenDepth + 1
			decodeArgCount = 0
			decodeBreaks = decodeCommaCount(nonWSTokens, i) >= 4
		}
		if t.Text == ")" && inDecodeCall && parenDepth == decodeParenDepth-1 {
			inDecodeCall = false
		}

		// Apply casing
		tokenText := f.applyKeywordCasing(t)
		switch {
		case t.Text == "{" && t.Type == SQLTokenPunctuation:
			odbcDepth++
			odbcExpect = "marker"
		case t.Text == "}" && t.Type == SQLTokenPunctuation && odbcDepth > 0:
			odbcDepth--
			odbcExpect = ""
		case odbcDepth > 0 && t.Type != SQLTokenComment:
			switch odbcExpect {
			case "marker":
				tokenText = strings.ToLower(t.Text)
				if tokenText == "fn" {
					odbcExpect = "fnname"
				} else {
					odbcExpect = ""
				}
			case "fnname":
				tokenText = strings.ToUpper(t.Text)
				odbcExpect = ""
			default:
				if t.Type == SQLTokenIdentifier {
					if upper := strings.ToUpper(t.Text); strings.HasPrefix(upper, "SQL_") {
						tokenText = upper
					} else {
						tokenText = t.Text
					}
				}
			}
		}

		// Determine if we need a line break
		needsBreak := false
		extraIndent := ""
		prev := getPrevNonWS(nonWSTokens, i)
		var prevPrevToken *SQLToken
		if i >= 2 {
			prevPrevToken = &nonWSTokens[i-2]
		}

		if !isFirstToken && isComplex {
			prevUpper := ""
			if prev != nil {
				prevUpper = strings.ToUpper(prev.Text)
			}

			style := f.opts.Style
			if style == "" {
				style = "standard"
			}
			// "compact" produced an internally inconsistent half-multiline
			// layout and is retired (issue #219 decision): it is accepted
			// as a deprecated alias for canonicalCompact.
			if style == "compact" {
				style = "canonicalCompact"
			}

			// Break conditions for major clauses
			if SQLBreakBeforeKeywords[upperText] && t.Type == SQLTokenKeyword {
				// Don't break before JOIN if preceded by modifier
				if upperText == "JOIN" && prev != nil && SQLJoinModifiers[prevUpper] {
					needsBreak = false
				} else if upperText == "INTO" && (prevUpper == "INSERT" || prevUpper == "MERGE" || prevUpper == "RETURNING" || currentClause == "RETURNING") {
					// MERGE INTO, INSERT INTO, and RETURNING ... INTO stay on one line
					needsBreak = false
				} else if upperText == "FROM" && prevUpper == "DELETE" {
					// DELETE FROM stays on one line
					needsBreak = false
				} else if upperText == "WHERE" && prevUpper == "DELETE" && rootCommand == "MERGE" {
					// A MERGE's DELETE WHERE is the matched action, not a
					// top-level clause: it stays on the DELETE line (issue #342).
					needsBreak = false
					inMergeDeleteWhere = parenDepth == 0
				} else if upperText == "UPDATE" && prevUpper == "FOR" {
					// FOR UPDATE is a compound clause — stays on one line
					needsBreak = false
				} else if upperText == "GROUP" && prevUpper == "WITHIN" {
					// WITHIN GROUP is a compound clause (issue #119)
					needsBreak = false
				} else if upperText == "ON" && i+1 < len(nonWSTokens) &&
					strings.ToUpper(nonWSTokens[i+1].Text) == "OVERFLOW" {
					// LISTAGG's `ON OVERFLOW` is not a join ON (issue #119)
					needsBreak = false
				} else if inWithinGroup && parenDepth >= withinGroupParenDepth {
					// ORDER BY etc. inside WITHIN GROUP (...) stays inline
					needsBreak = false
				} else if inKeep && parenDepth >= keepParenDepth {
					// ORDER BY inside KEEP (...) stays inline (issue #132)
					needsBreak = false
				} else if inOverClause && parenDepth >= overParenDepth {
					// clauses inside OVER (...) are laid out solely by the
					// dedicated window-spec rule (issue #122)
					needsBreak = false
				} else if upperText == "CASE" {
					// CASE placement is owned by the CASE layout rule below
					// (issue #271): it stays where it is written unless that
					// rule moves it. Proactive wrapping may still break it.
					needsBreak = false
				} else {
					needsBreak = true
					extraIndent = f.keywordIndent(style, upperText, currentClause, rootCommand, parenDepth)
					if insertAll {
						// S37 branch layout (issue #118).
						switch upperText {
						case "WHEN":
							extraIndent = f.indentString
						case "INTO", "VALUES":
							extraIndent = strings.Repeat(f.indentString, 2)
						}
					}
				}
			}

			// Indented keywords (AND, OR) - only for canonicalCompact and expanded styles
			if (style == "canonicalCompact" || style == "expanded") &&
				SQLIndentedKeywords[upperText] && t.Type == SQLTokenKeyword {
				// Suppress line break for AND that is part of BETWEEN...AND
				if upperText == "AND" && afterBetween {
					afterBetween = false
				} else if (upperText == "AND" || upperText == "OR") && inlineGroups[parenDepth] {
					// A parenthesized predicate group that fits on its line
					// stays there (reference §2.3 compound conditions, §2.12
					// MERGE ON; issue #327).
					needsBreak = false
				} else if upperText == "ON" && i+1 < len(nonWSTokens) &&
					strings.ToUpper(nonWSTokens[i+1].Text) == "OVERFLOW" {
					// LISTAGG's `ON OVERFLOW` is not a join ON (issue #119).
					needsBreak = false
				} else if inWithinGroup && parenDepth >= withinGroupParenDepth {
					// contents of WITHIN GROUP (...) stay inline (issue #119)
					needsBreak = false
				} else if inKeep && parenDepth >= keepParenDepth {
					// contents of KEEP (...) stay inline (issue #132)
					needsBreak = false
				} else if inOverClause && parenDepth >= overParenDepth {
					// AND/OR inside OVER (...) — e.g. a CASE predicate in
					// PARTITION BY — stays on its clause line (issue #122)
					needsBreak = false
				} else if insertAll && upperText == "WHEN" {
					// keep the S37 branch indent set by the major-clause
					// chain (issue #118) — WHEN is both a break-before and
					// an indented keyword, and this branch runs second.
					needsBreak = true
				} else {
					needsBreak = true
					extraIndent = f.keywordIndent(style, upperText, currentClause, rootCommand, parenDepth)
					if inMergeDeleteWhere && parenDepth == 0 && (upperText == "AND" || upperText == "OR") {
						extraIndent = strings.Repeat(f.indentString, 2)
					}
					// Inside a non-subquery paren group (a MERGE ON
					// condition list, a parenthesized predicate group),
					// AND/OR align under the first condition after the
					// '(' (S45, issue #95).
					if (upperText == "AND" || upperText == "OR") && parenDepth > 0 &&
						!subqueryParenDepths[parenDepth] && len(parenOpenCols) > 0 {
						spaces := parenOpenCols[len(parenOpenCols)-1] - baseW - len(f.indentString)*parenDepth
						if spaces < 0 {
							spaces = 0
						}
						extraIndent = strings.Repeat(" ", spaces)
					}
				}
			}

			// MERGE sub-statement indentation: UPDATE SET / INSERT / DELETE indented under WHEN
			if rootCommand == "MERGE" && parenDepth == 0 &&
				(style == "canonicalCompact" || style == "expanded") {
				if upperText == "UPDATE" || upperText == "INSERT" || upperText == "DELETE" || upperText == "VALUES" {
					needsBreak = true
					extraIndent = f.indentString
				}
			}

			// SET clause formatting. Plain UPDATE breaks every assignment to
			// its own line (S38); MERGE keeps the first assignment on the
			// UPDATE SET line and aligns the rest under it (S43, issue #95).
			if prev != nil && prevUpper == "SET" && parenDepth == 0 {
				needsBreak = true
				if style == "canonicalCompact" || style == "expanded" {
					extraIndent = f.indentString
					// MERGE's UPDATE SET sits one level in, under its WHEN,
					// so its assignments start one level past that — the
					// same SET-ends-the-line layout as a plain UPDATE.
					if rootCommand == "MERGE" {
						extraIndent = strings.Repeat(f.indentString, 2)
					}
				}
			}
			if prev != nil && prev.Text == "," && currentClause == "SET" && parenDepth == 0 {
				needsBreak = true
				if style == "canonicalCompact" || style == "expanded" {
					extraIndent = f.indentString
					if rootCommand == "MERGE" && mergeSetCol >= 0 {
						spaces := mergeSetCol - baseW
						if spaces < 0 {
							spaces = 0
						}
						extraIndent = strings.Repeat(" ", spaces)
					}
				}
			}

			// VALUES paren and INSERT column-list paren — block style
			// (S34/S35, issue #93): the '(' stays on its keyword's line,
			// the list starts on the next line indented one level, and the
			// ')' closes on its own line at the parent indent.
			// MERGE's INSERT has no table name — its column list follows the
			// keyword — and both lists close one level in, under their WHEN
			// branch (reference §2.12, §7.4; issue #327).
			mergeList := rootCommand == "MERGE" && (style == "canonicalCompact" || style == "expanded") &&
				(prevUpper == "VALUES" || prevUpper == "INSERT")
			if t.Text == "(" && (mergeList || (rootCommand != "MERGE" &&
				(prevUpper == "VALUES" || (currentClause == "INSERT" && prev != nil && prev.Type == SQLTokenIdentifier)))) {
				subqueryParenDepths[parenDepth] = true
				closerIndent := ""
				if insertAll {
					closerIndent = strings.Repeat(f.indentString, 2) // S37: ')' at 8
				} else if mergeList {
					closerIndent = f.indentString
				}
				blockParens[parenDepth] = closerIndent
			}

			// Content of a block paren starts on its own line, one level past
			// the closer's indent.
			if prev != nil && prev.Text == "(" && t.Text != ")" {
				if closerIndent, ok := blockParens[parenDepth]; ok {
					needsBreak = true
					extraIndent = closerIndent
				}
			}

			// Subquery SELECT — parenDepth already provides one level of indent
			if upperText == "SELECT" && prev != nil && prev.Text == "(" {
				needsBreak = true
				subqueryParenDepths[parenDepth] = true
			}

			// Rule C (whole-projection move): at the start of a new projection
			// in SELECT columns, look ahead to the full projection's rendered
			// length. If continuing on the current line would overflow, move
			// the whole projection to its own line — better than splitting
			// the projection later and stranding pieces of it.
			// A projection opening with `(CASE` counts too (issue #271): its
			// '(' has already raised parenDepth, and once CASE stopped
			// breaking onto its own line, a parenthesized CASE item left at
			// the end of a long SELECT line pushed its branches off the right.
			projDepth := parenDepth
			if t.Text == "(" && i+1 < len(nonWSTokens) && nonWSTokens[i+1].Type == SQLTokenKeyword &&
				strings.ToUpper(nonWSTokens[i+1].Text) == "CASE" {
				projDepth--
			}
			// expanded puts each column of a SELECT with several on its own
			// line, one level in (CONFIGURATION 4.2: multi-column SELECT
			// wrap "Always"). The first column leaves the SELECT line, or
			// the DISTINCT, ALL or TOP clause after it. A subquery column
			// keeps its '(' at the end of the line before, as `IN (` does.
			if style == "expanded" && !needsBreak && prev != nil && inSelectColumns && projDepth == 0 &&
				(prev.Text == "," ||
					((prevUpper == "SELECT" || prevUpper == "DISTINCT" || prevUpper == "ALL") &&
						upperText != "DISTINCT" && upperText != "ALL" && upperText != "TOP" ||
						afterSelectTopClause(nonWSTokens, i)) &&
						selectHasSeveralColumns(nonWSTokens, i)) {
				needsBreak = true
				extraIndent = f.indentString
			}
			if !needsBreak && prev != nil && prev.Text == "," &&
				inSelectColumns && projDepth == 0 && f.opts.MaxLineLength > 0 &&
				(style == "canonicalCompact" || style == "expanded" || style == "standard") {
				end := f.projectionEndIndex(nonWSTokens, i)
				projLen := f.projectionRenderLen(nonWSTokens, i, end)
				spaceLen := 0
				if f.shouldAddSpace(prev, &t, prevPrevToken) {
					spaceLen = 1
				}
				if currentLineLen+spaceLen+projLen > f.opts.MaxLineLength {
					needsBreak = true
					// align with SELECT columns (column 7 past the base)
					spaces := 7 - len(f.indentString)*parenDepth
					if spaces < 0 {
						spaces = 0
					}
					extraIndent = strings.Repeat(" ", spaces)
				}
			}

			// Proactive line wrapping — canonicalCompact, expanded, and
			// (issue #219 decision) standard, which previously ignored
			// MaxLineLength entirely and emitted 130+ column predicate
			// lines.
			if !needsBreak && prev != nil && f.opts.MaxLineLength > 0 &&
				(style == "canonicalCompact" || style == "expanded" || style == "standard") {
				spaceLen := 0
				if f.shouldAddSpace(prev, &t, prevPrevToken) {
					spaceLen = 1
				}
				projectedLen := currentLineLen + spaceLen + len(tokenText)

				canBreak := prev.Text == "," ||
					(t.Type == SQLTokenKeyword || t.Type == SQLTokenIdentifier) &&
						prev.Text != "."

				// '||' leads its continuation line (S72, issue #97): break
				// before the operator, never after it. The overflow check
				// looks ahead through the segment this '||' starts —
				// otherwise the overflow surfaces at the AS alias, where
				// breaks are blocked, and the chain never wraps.
				if t.Text == "||" {
					canBreak = true
					segLen := concatSegmentLen(nonWSTokens, i)
					if currentLineLen+spaceLen+segLen > f.opts.MaxLineLength {
						projectedLen = f.opts.MaxLineLength + 1
					}
				}
				if prev.Text == "||" {
					canBreak = false
				}

				// Rule C: never split a projection from its AS alias. Block
				// wrapping immediately before AS, and immediately after AS
				// (the alias identifier must stay attached).
				if t.Type == SQLTokenKeyword && upperText == "AS" {
					canBreak = false
				}
				if prev.Type == SQLTokenKeyword && strings.ToUpper(prev.Text) == "AS" {
					canBreak = false
				}

				if projectedLen > f.opts.MaxLineLength && canBreak && prev.Text != "(" {
					needsBreak = true
					// Rule D: when wrapping inside a non-subquery argument list,
					// hang-indent under the innermost opening '('.
					hangCol := -1
					if len(parenOpenCols) > 0 && !subqueryParenDepths[parenDepth] &&
						style != "standard" {
						// standard breaks-and-indents one fixed level
						// instead of hanging under the open paren —
						// paren-column alignment drifted continuations to
						// ~column 70 (issue #219 decision).
						hangCol = parenOpenCols[len(parenOpenCols)-1]
					}
					if closerIndent, ok := blockParens[parenDepth]; ok {
						extraIndent = closerIndent
					} else if hangCol >= 0 {
						baseLen := baseW
						parenIndentLen := len(f.indentString) * parenDepth
						spaces := hangCol - baseLen - parenIndentLen
						if spaces < 0 {
							spaces = 0
						}
						extraIndent = strings.Repeat(" ", spaces)
					} else if inSelectColumns {
						extraIndent = f.selectColIndent()
					} else {
						extraIndent = f.indentString
					}
				}
			}
		}

		// INSERT ... SELECT and INSERT ALL ... SELECT: the source statement
		// starts at column 0 after a closing ')' (S36/S37, issues #93/#118).
		if !needsBreak && rootCommand == "INSERT" && parenDepth == 0 && prev != nil &&
			prev.Text == ")" && t.Type == SQLTokenKeyword && upperText == "SELECT" {
			needsBreak = true
			extraIndent = ""
		}

		// Chained CTEs (S31, issue #96): after a CTE body closes at depth 0,
		// the next CTE name (following the comma) and the main statement
		// (directly following the ')') each start at column 0.
		if !needsBreak && rootCommand == "WITH" && parenDepth == 0 && prev != nil {
			if prev.Text == "," && prevPrevToken != nil && prevPrevToken.Text == ")" && t.Type == SQLTokenIdentifier {
				needsBreak = true
				extraIndent = ""
			}
			if prev.Text == ")" && t.Type == SQLTokenKeyword && SQLCommandKeywords[upperText] {
				needsBreak = true
				extraIndent = ""
			}
		}

		// SELECT after set operation needs its own line
		if !needsBreak && upperText == "SELECT" && prev != nil {
			pUpper := strings.ToUpper(prev.Text)
			if pUpper == "ALL" || pUpper == "UNION" || pUpper == "INTERSECT" || pUpper == "MINUS" || pUpper == "EXCEPT" {
				needsBreak = true
			}
		}

		// CASE layout (Gap 6, issue #271) — the same shape in every clause
		// (sql-canonical-compact-reference §2.3, §5.1–5.3): WHEN/ELSE
		// caseBranchIndent past CASE, END aligned with CASE, a broken THEN
		// value caseBranchIndent past WHEN. A CASE inside an OVER (...)
		// spec (issue #122), or one that fits inline inside a function's
		// argument list (`SUM(CASE WHEN ... END)`), stays on one line.
		var pushedCase *sqlCaseFrame
		if isComplex && !isFirstToken {
			var top *sqlCaseFrame
			if len(caseStack) > 0 {
				top = caseStack[len(caseStack)-1]
			}
			// colIndent turns an absolute output column into the extra
			// indent the line writer adds after base + paren indentation.
			colIndent := func(col int) string {
				spaces := col - baseW - len(f.indentString)*parenDepth
				if spaces < 0 {
					spaces = 0
				}
				return strings.Repeat(" ", spaces)
			}

			// A THEN value (or an ELSE value) the frame decided to break
			// starts its own line caseBranchIndent past its WHEN/ELSE.
			valueBreak := false
			tokDepth := parenDepth // depth outside this token's own '('
			if t.Text == "(" {
				tokDepth--
			}
			if top != nil && !top.inline && prev != nil && prev.Type == SQLTokenKeyword &&
				t.Type != SQLTokenComment && tokDepth == top.parenDepth {
				switch strings.ToUpper(prev.Text) {
				case "THEN":
					// a THEN that had to wrap already starts its own line;
					// its value stays with it (reference §2.10 form)
					valueBreak = top.breakThen && !top.thenWrapped
				case "ELSE":
					valueBreak = top.breakElse
				}
			}
			if valueBreak {
				needsBreak = true
				extraIndent = colIndent(top.branchCol + caseBranchIndent)
			}

			if t.Type == SQLTokenKeyword {
				switch upperText {
				case "CASE":
					frame := &sqlCaseFrame{parenDepth: parenDepth, endIdx: findSQLCaseEnd(nonWSTokens, i),
						flatCol: baseW + len(f.indentString)*parenDepth, predThen: -1}
					switch {
					case (top != nil && top.inline) || (inOverClause && parenDepth >= overParenDepth):
						frame.inline = true
						needsBreak = false
					case valueBreak:
						// nested CASE as a THEN/ELSE value — placed above
					case inSelectColumns && parenDepth == selectParenDepth && prev != nil && prev.Text == ",":
						// a CASE item in the SELECT list starts its own line
						// at the SELECT-list column
						needsBreak = true
						extraIndent = f.selectColIndent()
					case !needsBreak && parenDepth > 0 && !subqueryParenDepths[parenDepth] &&
						f.caseFitsInline(nonWSTokens, i, frame.endIdx, currentLineLen, prev, prevPrevToken):
						frame.inline = true
					case !needsBreak && f.opts.MaxLineLength > 0:
						// CASE stays where it is written — unless that column
						// is so far right that its WHEN lines cannot fit, or
						// its THEN values only fit when moved, in which case
						// it continues on the next line, like any other wrap.
						caseCol := currentLineLen
						if prev != nil && f.shouldAddSpace(prev, &t, prevPrevToken) {
							caseCol++
						}
						wrapExtra := f.indentString
						if inSelectColumns {
							wrapExtra = f.selectColIndent() // SELECT-list column
						}
						wrapCol := baseW + len(f.indentString)*parenDepth + len(wrapExtra)
						if wrapCol < caseCol &&
							(caseCol+caseBranchIndent+f.caseHeadWidth(nonWSTokens, i, frame.endIdx) > f.opts.MaxLineLength ||
								f.caseBreaksThen(nonWSTokens, i, frame.endIdx, caseCol+caseBranchIndent, frame.flatCol) &&
									!f.caseBreaksThen(nonWSTokens, i, frame.endIdx, wrapCol+caseBranchIndent, frame.flatCol)) {
							needsBreak = true
							extraIndent = wrapExtra
						}
					}
					caseStack = append(caseStack, frame)
					pushedCase = frame
				case "WHEN", "ELSE":
					if top != nil {
						if top.inline {
							needsBreak = false
						} else {
							needsBreak = true
							top.branchCol = top.col + caseBranchIndent
							extraIndent = colIndent(top.branchCol)
							top.predThen = -1
							if upperText == "WHEN" {
								top.predThen = f.whenPredicateInline(nonWSTokens, i, top.branchCol)
							}
							if upperText == "ELSE" {
								top.breakElse = f.caseValueBreaks(nonWSTokens, i, i+1, top.endIdx, top.branchCol, top.flatCol)
							}
						}
					}
				case "END":
					if top != nil {
						if top.inline {
							needsBreak = false
						} else {
							needsBreak = true
							extraIndent = colIndent(top.col)
						}
					}
				case "THEN":
					// A predicate too long for THEN to fit wraps THEN onto
					// its own line at the WHEN column, value following
					// (`WHEN <long predicate>` / `THEN 'value'`).
					if top != nil && !top.inline && parenDepth == top.parenDepth {
						top.thenWrapped = needsBreak
						if needsBreak {
							extraIndent = colIndent(top.branchCol)
						}
					}
				case "AND", "OR":
					// Rule B: AND/OR continuing a WHEN predicate indents one
					// step past the WHEN keyword — unless the whole predicate
					// fits on the WHEN line, where it stays (issue #286).
					if top != nil {
						if top.inline || (top.predThen >= 0 && i < top.predThen) {
							needsBreak = false
						} else if needsBreak && parenDepth == top.parenDepth {
							extraIndent = colIndent(top.branchCol + len(f.indentString))
						}
					}
				}
			}
		}

		// A long LISTAGG projection wraps before WITHIN, keeping the whole
		// `WITHIN GROUP (...) AS alias` tail together on the continuation
		// line at the SELECT-list column (S52, issue #119).
		if upperText == "WITHIN" && t.Type == SQLTokenKeyword && inSelectColumns &&
			f.opts.MaxLineLength > 0 {
			end := f.projectionEndIndex(nonWSTokens, i)
			tailLen := f.projectionRenderLen(nonWSTokens, i, end)
			if currentLineLen+1+tailLen > f.opts.MaxLineLength {
				needsBreak = true
				extraIndent = f.selectColIndent()
			}
		}

		// OVER() window-spec layout (§3.1, issue #122): in a long spec each
		// clause starts its own line one indent level past the window
		// function's column; short specs stay fully inline (S48).
		if inOverClause && overBreaks && parenDepth == overParenDepth &&
			t.Type == SQLTokenKeyword &&
			(upperText == "PARTITION" || upperText == "ORDER" || upperText == "ROWS" || upperText == "RANGE") {
			needsBreak = true
			spaces := overFuncCol + len(f.indentString) - baseW - len(f.indentString)*parenDepth
			if spaces < 0 {
				spaces = 0
			}
			extraIndent = strings.Repeat(" ", spaces)
			overDidBreak = true
		}
		// The spec's ')': `) AS alias` on its own line at the function's
		// column when the spec broke. The state clear is unconditional —
		// a short inline spec must not leave stale state that a later ')'
		// at the same depth would trip over.
		if t.Text == ")" && inOverClause && parenDepth == overParenDepth-1 {
			if overDidBreak {
				needsBreak = true
				spaces := overFuncCol - baseW - len(f.indentString)*parenDepth
				if spaces < 0 {
					spaces = 0
				}
				extraIndent = strings.Repeat(" ", spaces)
			}
			inOverClause = false
			overBreaks = false
			overDidBreak = false
		}

		// DECODE argument alignment (S68, issue #94): the selector stays on
		// the DECODE( line; each search/result pair — and the trailing
		// default — starts its own line aligned under the first argument.
		if inDecodeCall && parenDepth == decodeParenDepth {
			if prev != nil && prev.Text == "," {
				decodeArgCount++
				// Odd comma indices separate pairs (selector | v1,r1 | v2,r2 | default).
				if decodeBreaks && decodeArgCount%2 == 1 {
					needsBreak = true
					extraIndent = ""
					styleNow := f.opts.Style
					if styleNow == "standard" {
						// Fixed one-level indent for standard (issue #219);
						// paren-column alignment stays the canonical look.
						extraIndent = f.indentString
					} else if len(parenOpenCols) > 0 {
						spaces := parenOpenCols[len(parenOpenCols)-1] - baseW - len(f.indentString)*parenDepth
						if spaces < 0 {
							spaces = 0
						}
						extraIndent = strings.Repeat(" ", spaces)
					}
				}
			}
		}

		// Closing paren on its own line for subqueries/VALUES/column blocks
		if t.Text == ")" && subqueryParenDepths[parenDepth+1] {
			needsBreak = true
			if closerIndent, ok := blockParens[parenDepth+1]; ok {
				extraIndent = closerIndent
			}
			delete(subqueryParenDepths, parenDepth+1)
			delete(blockParens, parenDepth+1)
		}

		// Blank line before set operations (sql-canonical-compact-reference §2.8)
		isSetOp := needsBreak && t.Type == SQLTokenKeyword &&
			(upperText == "UNION" || upperText == "INTERSECT" || upperText == "MINUS" || upperText == "EXCEPT")
		if isSetOp {
			addBlankLineBeforeNextBreak = true // blank line after set-op line
		}

		// Preserve SQL comments — write inline with a preceding space
		if t.Type == SQLTokenComment {
			if pendingLineCommentBreak {
				result.WriteString("\n")
				parenIndent := strings.Repeat(f.indentString, parenDepth)
				result.WriteString(baseIndent)
				result.WriteString(parenIndent)
				result.WriteString(extraIndent)
				currentLineLen = baseW + len(parenIndent) + len(extraIndent)
				lineStartCol = currentLineLen
				pendingLineCommentBreak = false
			} else if !isFirstToken {
				result.WriteString(" ")
				currentLineLen++
			}
			result.WriteString(t.Text)
			currentLineLen += len(t.Text)
			isFirstToken = false
			// A line comment ends its line; so does a block comment that
			// leads the statement — a header note above the query, which
			// then starts on its own line (`/* recent */ ⏎ WITH ...`).
			if strings.HasPrefix(t.Text, "--") || !sawCode {
				pendingLineCommentBreak = true
			} else {
				afterBlockComment = true
			}
			continue
		}
		sawCode = true

		// Write output
		if pendingLineCommentBreak {
			needsBreak = true
			pendingLineCommentBreak = false
		}
		// C3: the item after a multi-line group's comma starts fresh,
		// aligned with the SELECT column continuation.
		if pendingItemBreak && prev != nil && prev.Text == "," {
			needsBreak = true
			if extraIndent == "" {
				extraIndent = f.selectColIndent()
			}
			pendingItemBreak = false
		}
		if needsBreak {
			if len(parenBrokeInside) > 0 {
				parenBrokeInside[len(parenBrokeInside)-1] = true
			}
			groupJustClosedMultiline = false
		}
		if needsBreak {
			if isSetOp {
				result.WriteString("\n") // blank line before set operation
			}
			if addBlankLineBeforeNextBreak && !isSetOp {
				result.WriteString("\n") // blank line after set operation
				addBlankLineBeforeNextBreak = false
			}
			result.WriteString("\n")
			parenIndent := strings.Repeat(f.indentString, parenDepth)
			result.WriteString(baseIndent)
			result.WriteString(parenIndent)
			result.WriteString(extraIndent)
			currentLineLen = baseW + len(parenIndent) + len(extraIndent)
			lineStartCol = currentLineLen
		} else if afterBlockComment || (prev != nil && f.shouldAddSpace(prev, &t, prevPrevToken)) {
			// A block comment is separated from the code after it — a
			// leading `/* note */` used to glue to SELECT (issue #327).
			result.WriteString(" ")
			currentLineLen++
		}
		afterBlockComment = false

		if rootCommand == "MERGE" && prev != nil && strings.ToUpper(prev.Text) == "SET" && parenDepth == 0 {
			mergeSetCol = currentLineLen
		}
		// S34: 'INSERT INTO table (' — a space separates the table name from
		// its column-list paren (issue #93); call-style parens stay glued.
		if _, isBlock := blockParens[parenDepth]; !needsBreak && t.Text == "(" && isBlock && prev != nil && prev.Type == SQLTokenIdentifier {
			result.WriteString(" ")
			currentLineLen++
		}
		if groupJustClosedMultiline {
			if t.Text == "," && parenDepth == 0 && inSelectColumns {
				pendingItemBreak = true
				groupJustClosedMultiline = false
			} else if t.Type != SQLTokenKeyword && t.Type != SQLTokenIdentifier && t.Text != ")" {
				// anything other than the alias chain / comma / closer
				// ends the window
				groupJustClosedMultiline = false
			}
		}
		tokStartCol := currentLineLen
		result.WriteString(tokenText)
		currentLineLen += len(tokenText)
		isFirstToken = false

		// Rule D: maintain stack of opening-paren columns for hang-indent.
		// Push the column where contents begin (i.e. currentLineLen after
		// '(' is written) on '(', pop on ')'. parenFuncCols mirrors it with
		// the calling function's start column so the OVER anchor resolves to
		// the outer window function even mid-expression (issue #122).
		if t.Text == "(" {
			// A predicate group — a paren that is not a call, a subquery
			// or a block list — stays on one line when it fits from here.
			if (prev == nil || (prev.Type != SQLTokenFunction && prev.Type != SQLTokenIdentifier)) &&
				!isSQLSubqueryOpen(nonWSTokens, i) {
				if closeIdx := matchingSQLParen(nonWSTokens, i); nonWSTokens[closeIdx].Text == ")" &&
					(f.opts.MaxLineLength == 0 ||
						currentLineLen+f.projectionRenderLen(nonWSTokens, i+1, closeIdx+1) <= f.opts.MaxLineLength) {
					inlineGroups[parenDepth] = true
				}
			}
			parenBrokeInside = append(parenBrokeInside, false)
			parenOpenCols = append(parenOpenCols, currentLineLen)
			funcCol := -1
			if prev != nil && prev.Type == SQLTokenFunction {
				funcCol = lastTokStartCol
			} else if prev != nil && prev.Type == SQLTokenKeyword &&
				strings.ToUpper(prev.Text) == "KEEP" {
				// MAX(x) KEEP (...) is one compound call for anchor purposes:
				// closing KEEP's paren must not clobber the aggregate's column,
				// or a following OVER anchors to the wrong place (issue #132).
				funcCol = lastClosedCallCol
			}
			parenFuncCols = append(parenFuncCols, funcCol)
		} else if t.Text == ")" {
			if len(parenBrokeInside) > 0 {
				broke := parenBrokeInside[len(parenBrokeInside)-1]
				parenBrokeInside = parenBrokeInside[:len(parenBrokeInside)-1]
				if broke {
					groupJustClosedMultiline = true
					if len(parenBrokeInside) > 0 {
						parenBrokeInside[len(parenBrokeInside)-1] = true
					}
				}
			}
			if len(parenOpenCols) > 0 {
				parenOpenCols = parenOpenCols[:len(parenOpenCols)-1]
			}
			if len(parenFuncCols) > 0 {
				lastClosedCallCol = parenFuncCols[len(parenFuncCols)-1]
				parenFuncCols = parenFuncCols[:len(parenFuncCols)-1]
			}
		}
		lastTokStartCol = tokStartCol

		// CASE frames: anchor a new frame to the column CASE was written
		// at; close the innermost frame once its END is written.
		if pushedCase != nil {
			pushedCase.col = tokStartCol
			pushedCase.branchCol = tokStartCol + caseBranchIndent
			if !pushedCase.inline {
				pushedCase.breakThen = f.caseBreaksThen(nonWSTokens, i, pushedCase.endIdx, pushedCase.branchCol, pushedCase.flatCol)
			}
		} else if upperText == "END" && t.Type == SQLTokenKeyword && len(caseStack) > 0 {
			// A CASE laid out over several lines is a multi-line group:
			// the SELECT item after it starts a fresh line (C3, issue
			// #219; reference §2.1), as after a broken paren group.
			if !caseStack[len(caseStack)-1].inline {
				groupJustClosedMultiline = true
			}
			caseStack = caseStack[:len(caseStack)-1]
		}
	}

	return result.String()
}

// caseBranchIndent is how far WHEN/ELSE sit past their CASE keyword, and a
// broken THEN/ELSE value past its WHEN/ELSE (sql-canonical-compact-reference
// layout table: "Indented 4 spaces under CASE; END aligned with CASE").
const caseBranchIndent = 4

// sqlCaseFrame is the layout state of one open CASE expression.
type sqlCaseFrame struct {
	col        int  // output column of the CASE keyword (END aligns here)
	branchCol  int  // output column of the current WHEN/ELSE keyword
	parenDepth int  // paren depth at CASE — its WHEN/THEN/ELSE/END live here
	endIdx     int  // token index of the matching END (len(tokens) if none)
	flatCol    int  // column a subquery's ')' returns to at this depth
	inline     bool // the whole CASE stays on one line
	breakThen  bool // every THEN value starts its own line
	breakElse  bool // the ELSE value starts its own line
	// thenWrapped: the current branch's THEN wrapped onto its own line
	thenWrapped bool
	// predThen is the index of the current WHEN's THEN when its whole
	// predicate fits on the WHEN line, so AND/OR inside it stay inline
	// (issue #286); -1 when the predicate breaks at AND/OR (Rule B).
	predThen int
}

// findSQLCaseEnd returns the index of the END keyword closing the CASE at
// start, or len(tokens) when the CASE is unterminated.
func findSQLCaseEnd(tokens []SQLToken, start int) int {
	depth := 0
	for j := start; j < len(tokens); j++ {
		if tokens[j].Type != SQLTokenKeyword {
			continue
		}
		switch strings.ToUpper(tokens[j].Text) {
		case "CASE":
			depth++
		case "END":
			depth--
			if depth == 0 {
				return j
			}
		}
	}
	return len(tokens)
}

// selectColIndent returns the continuation indent for items in a SELECT list:
// one indent level in expanded style, or column 7 (aligned under "SELECT ") in
// canonicalCompact/standard styles.
func (f *SQLFormatter) selectColIndent() string {
	if f.opts.Style == "expanded" {
		return f.indentString
	}
	return strings.Repeat(" ", 7)
}

// caseFitsInline reports whether the CASE at start, together with the rest
// of the argument list it sits in, fits on the current line — the inline
// form the reference uses for `SUM(CASE WHEN ... THEN 1 ELSE 0 END)`. A CASE
// holding a subquery never stays inline: the subquery breaks regardless.
func (f *SQLFormatter) caseFitsInline(tokens []SQLToken, start, end, lineLen int, prev, prevPrev *SQLToken) bool {
	if f.opts.MaxLineLength < 0 || end >= len(tokens) {
		return false
	}
	for j := start; j <= end; j++ {
		if tokens[j].Type == SQLTokenKeyword && strings.ToUpper(tokens[j].Text) == "SELECT" {
			return false
		}
	}
	if f.opts.MaxLineLength == 0 {
		return true
	}
	// Extend through the ')' closing the enclosing argument list.
	stop := end + 1
	depth := 0
	for ; stop < len(tokens); stop++ {
		if tokens[stop].Text == "(" {
			depth++
		} else if tokens[stop].Text == ")" {
			if depth == 0 {
				stop++
				break
			}
			depth--
		}
	}
	if prev != nil && f.shouldAddSpace(prev, &tokens[start], prevPrev) {
		lineLen++
	}
	return lineLen+f.projectionRenderLen(tokens, start, stop) <= f.opts.MaxLineLength
}

// caseBreaksThen decides, for the CASE at start, whether its THEN values go
// on their own lines. Per the reference's consistency rule a CASE breaks all
// of its THEN values or none: they break when any branch would overflow
// with its value inline, or when any value is itself a CASE (§5.2, §5.3).
func (f *SQLFormatter) caseBreaksThen(tokens []SQLToken, start, end, whenCol, flatCol int) bool {
	nest, paren := 0, 0
	whenIdx, thenIdx := -1, -1
	for j := start + 1; j <= end && j < len(tokens); j++ {
		t := tokens[j]
		upper := strings.ToUpper(t.Text)
		atTop := nest == 0 && paren == 0
		if t.Type == SQLTokenKeyword && atTop && (upper == "WHEN" || upper == "ELSE" || upper == "END") {
			if whenIdx >= 0 && thenIdx >= 0 && f.caseValueBreaks(tokens, whenIdx, thenIdx+1, j, whenCol, flatCol) {
				return true
			}
			whenIdx, thenIdx = -1, -1
			if upper == "WHEN" {
				whenIdx = j
			}
			if upper == "END" {
				break
			}
			continue
		}
		if t.Type == SQLTokenKeyword && atTop && upper == "THEN" && whenIdx >= 0 {
			thenIdx = j
			continue
		}
		switch {
		case t.Text == "(":
			paren++
		case t.Text == ")":
			paren--
		case t.Type == SQLTokenKeyword && upper == "CASE":
			nest++
		case t.Type == SQLTokenKeyword && upper == "END":
			nest--
		}
	}
	return false
}

// caseValueBreaks reports whether the THEN/ELSE value tokens[valStart:valEnd]
// of the branch whose keyword is at kwIdx must start its own line: when the
// value is a CASE, or when the branch's last line would overflow with the
// value inline. That line starts at WHEN/ELSE, at the last AND/OR that
// Rule B breaks the predicate at, or at the ')' closing a subquery in the
// predicate (back at flatCol). A value that opens a subquery stays on the
// THEN/ELSE line — the subquery's '(' opens on its parent line (S-rules:
// flat subqueries) — and only its first line counts.
func (f *SQLFormatter) caseValueBreaks(tokens []SQLToken, kwIdx, valStart, valEnd, kwCol, flatCol int) bool {
	if valEnd > len(tokens) {
		valEnd = len(tokens)
	}
	if valStart >= valEnd {
		return false
	}
	if tokens[valStart].Type == SQLTokenKeyword && strings.ToUpper(tokens[valStart].Text) == "CASE" {
		return true
	}
	if isSQLSubqueryOpen(tokens, valStart) || f.opts.MaxLineLength <= 0 {
		return false
	}
	segStart, segCol := kwIdx, kwCol
	afterBetween := false
	// A predicate that fits on its WHEN line is one segment (issue #286).
	predInline := strings.EqualFold(tokens[kwIdx].Text, "WHEN") && f.whenPredicateInline(tokens, kwIdx, kwCol) >= 0
	for j := kwIdx + 1; j < valStart; j++ {
		if isSQLSubqueryOpen(tokens, j) {
			j = matchingSQLParen(tokens, j)
			segStart, segCol = j, flatCol
			continue
		}
		if tokens[j].Type != SQLTokenKeyword || f.opts.Style == "standard" || predInline {
			continue
		}
		switch strings.ToUpper(tokens[j].Text) {
		case "BETWEEN":
			afterBetween = true
		case "AND":
			if afterBetween {
				afterBetween = false
				continue
			}
			segStart, segCol = j, kwCol+len(f.indentString)
		case "OR":
			segStart, segCol = j, kwCol+len(f.indentString)
		}
	}
	for j := valStart; j < valEnd; j++ {
		if isSQLSubqueryOpen(tokens, j) {
			valEnd = j + 1
			break
		}
	}
	return segCol+f.projectionRenderLen(tokens, segStart, valEnd) > f.opts.MaxLineLength
}

// whenPredicateInline returns the index of the THEN ending the WHEN at
// whenIdx when `WHEN <predicate> THEN`, placed at col, fits within the line
// length, so the predicate keeps its AND/OR inline (issue #286; style guide
// §5.2). It returns -1 — break at AND/OR (Rule B) — when the predicate
// overflows, holds a subquery (placed by the subquery rules), there is no
// line length to fit against, or no THEN follows. A nested CASE inside the
// predicate is measured as written.
func (f *SQLFormatter) whenPredicateInline(tokens []SQLToken, whenIdx, col int) int {
	if f.opts.MaxLineLength < 0 {
		return -1
	}
	nest, paren := 0, 0
	for j := whenIdx + 1; j < len(tokens); j++ {
		t := tokens[j]
		upper := strings.ToUpper(t.Text)
		isKw := t.Type == SQLTokenKeyword
		if isSQLSubqueryOpen(tokens, j) {
			return -1
		}
		if nest == 0 && paren == 0 && isKw {
			switch upper {
			case "THEN":
				if f.opts.MaxLineLength == 0 || col+f.projectionRenderLen(tokens, whenIdx, j+1) <= f.opts.MaxLineLength {
					return j
				}
				return -1
			case "WHEN", "ELSE", "END":
				return -1
			}
		}
		switch {
		case t.Text == "(":
			paren++
		case t.Text == ")":
			paren--
		case isKw && upper == "CASE":
			nest++
		case isKw && upper == "END":
			nest--
		}
	}
	return -1
}

// caseHeadWidth is the widest WHEN line of the CASE at start — WHEN, its
// predicate and THEN, measured from the WHEN column, with the predicate
// split where Rule B breaks it — or the `CASE operand` line of a simple
// CASE. Lines that open or close a subquery are placed by the subquery,
// not by the CASE, and are skipped. It decides whether the CASE can keep
// its written column.
func (f *SQLFormatter) caseHeadWidth(tokens []SQLToken, start, end int) int {
	if end > len(tokens) {
		end = len(tokens)
	}
	widest := 0
	measure := func(from, to, offset int) {
		if from < 0 || from >= to {
			return
		}
		if w := offset + f.projectionRenderLen(tokens, from, to); w > widest {
			widest = w
		}
	}
	nest, paren := 0, 0
	segStart, segOffset := -1, 0
	afterBetween, sawWhen := false, false
	for j := start + 1; j < end; j++ {
		t := tokens[j]
		upper := strings.ToUpper(t.Text)
		isKw := t.Type == SQLTokenKeyword
		if nest == 0 && paren == 0 && isKw && upper == "WHEN" {
			if !sawWhen {
				// simple CASE operand line, measured from the CASE column
				// (a searched CASE measures just the keyword)
				measure(start, j, -caseBranchIndent)
				sawWhen = true
			}
			segStart, segOffset, afterBetween = j, 0, false
			continue
		}
		if segStart >= 0 && nest == 0 && paren == 0 && isKw && upper == "THEN" {
			measure(segStart, j+1, segOffset)
			segStart = -1
			continue
		}
		if segStart >= 0 && isSQLSubqueryOpen(tokens, j) {
			measure(segStart, j+1, segOffset)
			j = matchingSQLParen(tokens, j)
			segStart = -1 // the ')' line belongs to the subquery's column
			continue
		}
		if segStart >= 0 && isKw && f.opts.Style != "standard" {
			switch upper {
			case "BETWEEN":
				afterBetween = true
			case "AND", "OR":
				if upper == "AND" && afterBetween {
					afterBetween = false
				} else {
					measure(segStart, j, segOffset)
					segStart, segOffset = j, len(f.indentString)
				}
			}
		}
		switch {
		case t.Text == "(":
			paren++
		case t.Text == ")":
			paren--
		case isKw && upper == "CASE":
			nest++
		case isKw && upper == "END":
			nest--
		}
	}
	return widest
}

// isSQLSubqueryOpen reports whether tokens[i] is a '(' opening a subquery.
func isSQLSubqueryOpen(tokens []SQLToken, i int) bool {
	return i+1 < len(tokens) && tokens[i].Text == "(" &&
		tokens[i+1].Type == SQLTokenKeyword && strings.ToUpper(tokens[i+1].Text) == "SELECT"
}

// matchingSQLParen returns the index of the ')' closing the '(' at open, or
// len(tokens)-1 when it is unbalanced.
func matchingSQLParen(tokens []SQLToken, open int) int {
	depth := 0
	for j := open; j < len(tokens); j++ {
		switch tokens[j].Text {
		case "(":
			depth++
		case ")":
			depth--
			if depth == 0 {
				return j
			}
		}
	}
	return len(tokens) - 1
}

// projectionEndIndex returns the index (exclusive) of the end of the
// projection starting at start. A projection ends at the next top-level
// (parenDepth == 0 within the lookahead) comma or at FROM/INTO. If neither
// is found, len(tokens) is returned.
func (f *SQLFormatter) projectionEndIndex(tokens []SQLToken, start int) int {
	depth := 0
	for j := start; j < len(tokens); j++ {
		switch tokens[j].Text {
		case "(":
			depth++
			continue
		case ")":
			if depth > 0 {
				depth--
			}
			continue
		case ",":
			if depth == 0 {
				return j
			}
		}
		if depth == 0 && tokens[j].Type == SQLTokenKeyword {
			upper := strings.ToUpper(tokens[j].Text)
			if upper == "FROM" || upper == "INTO" {
				return j
			}
		}
	}
	return len(tokens)
}

// overSpecHasClause reports whether the window spec opened by the '(' at
// start holds a clause keyword (PARTITION/ORDER/ROWS/RANGE) at its top
// level. An empty spec — `COUNT(*) OVER ()` — has none and stays inline
// (issue #122).
func overSpecHasClause(tokens []SQLToken, start int) bool {
	depth := 0
	for j := start; j < len(tokens); j++ {
		switch tokens[j].Text {
		case "(":
			depth++
			continue
		case ")":
			depth--
			if depth == 0 {
				return false
			}
			continue
		}
		if depth == 1 && tokens[j].Type == SQLTokenKeyword {
			switch strings.ToUpper(tokens[j].Text) {
			case "PARTITION", "ORDER", "ROWS", "RANGE":
				return true
			}
		}
	}
	return false
}

// projectionRenderLen estimates the rendered length of tokens[start:end]
// when laid out on a single line, including the spaces shouldAddSpace would
// emit between adjacent tokens.
func (f *SQLFormatter) projectionRenderLen(tokens []SQLToken, start, end int) int {
	total := 0
	for j := start; j < end; j++ {
		text := f.applyKeywordCasing(tokens[j])
		if j > start {
			var pp *SQLToken
			if j >= 2 {
				pp = &tokens[j-2]
			}
			if f.shouldAddSpace(&tokens[j-1], &tokens[j], pp) {
				total++
			}
		}
		total += len(text)
	}
	return total
}

func (f *SQLFormatter) keywordIndent(style, keyword, currentClause, rootCommand string, parenDepth int) string {
	switch style {
	case "canonicalCompact":
		switch keyword {
		case "AND", "OR", "ON", "HAVING", "WHEN", "ELSE":
			if rootCommand == "MERGE" && parenDepth == 0 && (keyword == "ON" || keyword == "WHEN") {
				return ""
			}
			// MERGE ON conditions: AND/OR indented 4 spaces (aligned under first condition)
			if rootCommand == "MERGE" && parenDepth == 0 && (keyword == "AND" || keyword == "OR") {
				return f.indentString // 4 spaces
			}
			return "  "
		}
	case "expanded":
		switch keyword {
		case "AND", "OR", "ON", "WHEN", "ELSE":
			return f.indentString
		case "HAVING":
			if currentClause == "GROUP" {
				return f.indentString
			}
		}
	}

	return ""
}

// isComplexSQL checks if SQL needs multi-line formatting.
func (f *SQLFormatter) isComplexSQL(tokens []SQLToken) bool {
	for _, t := range tokens {
		upper := strings.ToUpper(t.Text)
		if upper == "FROM" || upper == "WHERE" || upper == "JOIN" ||
			upper == "GROUP" || upper == "ORDER" || upper == "UNION" ||
			upper == "VALUES" || upper == "SET" || upper == "MERGE" ||
			upper == "HAVING" || upper == "CASE" || upper == "PIVOT" ||
			upper == "START" || upper == "CONNECT" {
			return true
		}
		if upper == "SELECT" && len(tokens) > 5 {
			return true
		}
	}
	return false
}

// applyKeywordCasing applies keyword casing rules.
func (f *SQLFormatter) applyKeywordCasing(t SQLToken) string {
	// Preserve optimizer hints exactly as-is
	if t.Type == SQLTokenHint {
		return t.Text
	}

	// A name or literal that holds quoted text is never folded.
	if strings.ContainsAny(t.Text, "'\"[?") {
		return t.Text
	}

	// Apply casing to keywords and built-in functions
	if t.Type == SQLTokenKeyword || t.Type == SQLTokenFunction {
		switch f.opts.KeywordCase {
		case "lower":
			return strings.ToLower(t.Text)
		case "preserve":
			return t.Text
		default: // "upper"
			return strings.ToUpper(t.Text)
		}
	}

	// Identifier casing follows ssl.format.sql.identifierCase — default
	// "preserve": force-folding is dialect-conditional (wrong on SQL
	// Server case-sensitive collations) and rewrites the corpus's
	// uppercase house style (issue #219 decision). Double-quoted
	// identifiers (external schema objects) are always preserved.
	if t.Type == SQLTokenIdentifier {
		switch f.opts.IdentifierCase {
		case "lower":
			return strings.ToLower(t.Text)
		case "upper":
			return strings.ToUpper(t.Text)
		default: // "preserve"
			return t.Text
		}
	}

	return t.Text
}

// sqlUnarySignKeywords are keywords that introduce an operand, so a '+' or
// '-' directly after one is a sign, not a binary operator. Value keywords
// such as END and NULL are deliberately absent: `END - 1` is a subtraction.
var sqlUnarySignKeywords = map[string]bool{
	"SELECT": true, "DISTINCT": true, "WHERE": true, "HAVING": true, "ON": true,
	"AND": true, "OR": true, "NOT": true, "BY": true, "BETWEEN": true, "LIKE": true,
	"CASE": true, "WHEN": true, "THEN": true, "ELSE": true, "RETURN": true,
}

// shouldAddSpace checks if a space should be added between tokens.
func (f *SQLFormatter) shouldAddSpace(prev *SQLToken, curr *SQLToken, prevPrev ...*SQLToken) bool {
	if prev == nil {
		return false
	}

	// Keyword followed by ( - add space (e.g., "WHERE ("),
	// UNLESS the keyword is also a known built-in function (e.g., LEFT, RIGHT, REPLACE)
	if prev.Type == SQLTokenKeyword && curr.Text == "(" {
		upper := strings.ToUpper(prev.Text)
		if SQLBuiltinFunctions[upper] {
			return false // Function-like usage: LEFT(x, 3), REPLACE(s, 'a', 'b')
		}
		return true
	}

	// Function followed by ( - NO space (e.g., "COUNT(")
	if prev.Type == SQLTokenFunction && curr.Text == "(" {
		return false
	}

	// No space after ( or { or before ) or }
	if prev.Text == "(" || prev.Text == "{" || curr.Text == ")" || curr.Text == "}" {
		return false
	}

	// Space before { (ODBC escape sequences like {fn IFNULL(...)})
	if curr.Text == "{" {
		return true
	}

	// No space before comma
	if curr.Text == "," {
		return false
	}

	// Space after comma
	if prev.Text == "," {
		return true
	}

	// No space around .
	if prev.Text == "." || curr.Text == "." {
		return false
	}

	// A '-' never touches a following '-': `--` opens a line comment that
	// swallows the rest of the line on the next pass (issue #303, found by
	// FuzzFormat).
	if prev.Text == "-" && strings.HasPrefix(curr.Text, "-") {
		return true
	}

	// A character the lexer has no token for keeps the author's spacing:
	// `@ x` and `@x`, or `a # b` and `a#b`, are not the same SQL.
	if prev.Type == SQLTokenUnknown || curr.Type == SQLTokenUnknown {
		return !curr.Glued
	}

	// Space around operators — but not between unary minus/plus and its operand.
	// Unary context: - or + after ( or , (no space before or after the sign).
	// After = or other operators, keep space before the sign but not after.
	if (curr.Text == "-" || curr.Text == "+") && curr.Type == SQLTokenOperator {
		// No space between ( or , and unary sign
		if prev.Text == "(" || prev.Text == "," {
			return false
		}
	}
	if (prev.Text == "-" || prev.Text == "+") && prev.Type == SQLTokenOperator {
		// No space between unary sign and its operand
		var pp *SQLToken
		if len(prevPrev) > 0 {
			pp = prevPrev[0]
		}
		if pp != nil && (pp.Text == "(" || pp.Text == "," || pp.Text == "=" ||
			pp.Type == SQLTokenOperator) {
			return false
		}
		// A sign after an operand-introducing keyword is unary too:
		// `ELSE -1`, `THEN -1`, `AND -x < y` (issue #271 — `ELSE -1` was
		// rewritten as `ELSE - 1`, reading as a binary minus).
		if pp != nil && pp.Type == SQLTokenKeyword && sqlUnarySignKeywords[strings.ToUpper(pp.Text)] {
			return false
		}
	}
	if prev.Type == SQLTokenOperator || curr.Type == SQLTokenOperator {
		return true
	}

	// Space between atoms (keywords, functions, identifiers, numbers, strings, placeholders, hints)
	isAtom := func(t *SQLToken) bool {
		return t.Type == SQLTokenKeyword ||
			t.Type == SQLTokenFunction ||
			t.Type == SQLTokenIdentifier ||
			t.Type == SQLTokenNumber ||
			t.Type == SQLTokenString ||
			t.Type == SQLTokenPlaceholder ||
			t.Type == SQLTokenHint
	}

	if isAtom(prev) && isAtom(curr) {
		return true
	}

	// Space after ) or an ODBC escape's closing } before an atom —
	// `{fn IFNULL(x, '')}AS alias` glued into `}AS` otherwise (issue #217).
	if (prev.Text == ")" || prev.Text == "}") && isAtom(curr) {
		return true
	}

	return false
}

// Helper to get previous non-whitespace token
func getPrevNonWS(tokens []SQLToken, i int) *SQLToken {
	if i > 0 {
		return &tokens[i-1]
	}
	return nil
}

// closingQuoteFor returns the closing delimiter matching an SSL string's
// opening delimiter: bracket strings open with '[' and close with ']';
// the double- and single-quote styles are symmetric (issue #81).
func closingQuoteFor(open byte) byte {
	if open == '[' {
		return ']'
	}
	return open
}

// formatSQLInString is FormatSQLInString for a string that may be continued.
// openEnded says that more text is joined onto the end of the string at run
// time, so the closing quote must stay on the last character: in
// `"... FROM log_" + sYear` a line break there would split the table name.
func (f *SQLFormatter) formatSQLInString(content string, quoteChar byte, baseIndent string, openEnded bool) string {
	closeChar := closingQuoteFor(quoteChar)
	unchanged := string(quoteChar) + content + string(closeChar)
	if !f.opts.Enabled || len(content) == 0 {
		return unchanged
	}

	formatted := f.FormatSQL(content, baseIndent+f.indentString)

	// SQL that FormatSQL declined to touch (an unclosed quote or comment)
	// stays inline. Wrapping multi-line content in the rule-F newlines
	// anyway grew the string by a line on every pass (issue #303, found
	// by FuzzFormat).
	if formatted == content && hasUnterminatedSQLToken(content) {
		return unchanged
	}

	if !strings.Contains(formatted, "\n") {
		// Unchanged single-line content stays inline. A rewrite always
		// takes the rule-F multi-line form (issue #219 decision): the old
		// path emitted changed-but-single-line output inline, silently
		// padding the string's runtime value with no layout gain.
		if formatted == content {
			return unchanged
		}
		formatted = strings.TrimSpace(formatted)
	}

	var result strings.Builder
	result.WriteByte(quoteChar)
	result.WriteString("\n")
	result.WriteString(baseIndent)
	result.WriteString(f.indentString)
	result.WriteString(formatted)
	// A statement that stops inside a name (`FROM log_`, `FROM dbo.`) is
	// finished by a later statement, so it is open-ended too.
	if !openEnded && !strings.HasSuffix(formatted, "_") && !strings.HasSuffix(formatted, ".") && !strings.HasSuffix(formatted, "@") {
		result.WriteString("\n")
		result.WriteString(baseIndent)
	}
	result.WriteByte(closeChar)
	return result.String()
}

// IsSQLString checks if a string content appears to be a complete SQL statement.
// It uses structural validation to distinguish SQL from English sentences.
func IsSQLString(content string) bool {
	if len(content) == 0 {
		return false
	}

	// Tokenize the content
	lexer := NewSQLLexer(content)
	tokens := lexer.Tokenize()

	if hasNonSQLPunctuation(tokens) {
		return false
	}

	// Filter out whitespace tokens
	var nonWSTokens []SQLToken
	for _, t := range tokens {
		if t.Type != SQLTokenWhitespace {
			nonWSTokens = append(nonWSTokens, t)
		}
	}

	return isSQLStatementTokens(nonWSTokens)
}

// isSQLStatementTokens applies the command-keyword and structure validation
// of IsSQLString to a pre-filtered token list.
func isSQLStatementTokens(tokens []SQLToken) bool {
	// A leading comment or hint (`/* recent */ SELECT ...`) does not hide
	// the command keyword behind it (issue #327).
	for len(tokens) > 0 && (tokens[0].Type == SQLTokenComment || tokens[0].Type == SQLTokenHint) {
		tokens = tokens[1:]
	}
	if len(tokens) == 0 {
		return false
	}

	firstUpper := strings.ToUpper(tokens[0].Text)
	if !SQLCommandKeywords[firstUpper] {
		return false
	}

	// English sentences produce runs of consecutive bare words; SQL never
	// does — the longest legal identifier sequence is `table alias` (two).
	// "Select the samples from the rack and update the status column…"
	// contains such a run and must never be treated as SQL (issue #82).
	if hasBareIdentifierRun(tokens, 3) {
		return false
	}

	return validateSQLStructure(firstUpper, tokens)
}

// hasBareIdentifierRun reports whether the tokens contain a run of at least
// n consecutive identifier tokens with nothing between them. Comments and
// hints are transparent (they neither extend nor break a run).
func hasBareIdentifierRun(tokens []SQLToken, n int) bool {
	run := 0
	for _, t := range tokens {
		switch t.Type {
		case SQLTokenComment, SQLTokenHint:
			continue
		case SQLTokenIdentifier:
			run++
			if run >= n {
				return true
			}
		default:
			run = 0
		}
	}
	return false
}

// isSQLNameToken reports whether a token can serve as a table or column
// name. Builtin-function names count: SQL permits columns named FORMAT,
// STR, etc., and the lexer types those as SQLTokenFunction even in name
// position (`set FORMAT = …` — issue #154's UpdateDocTypes shape must
// classify as SQL). The English-prose guards stay identifier-only: prose
// words never lex as functions, so widening them would gain nothing.
func isSQLNameToken(t SQLToken) bool {
	// A double-quoted or bracketed span is a quoted identifier in SQL
	// (`FROM "Orders"`, `FROM [Orders]`);
	// only single quotes make a literal (issue #327).
	// So is a keyword that is also an everyday name: `SET Level = 2`,
	// `FROM Sequence s` (sqlNameKeywords).
	return t.Type == SQLTokenIdentifier || t.Type == SQLTokenFunction ||
		t.Type == SQLTokenKeyword && sqlNameKeywords[strings.ToUpper(t.Text)] ||
		(t.Type == SQLTokenString && (strings.HasPrefix(t.Text, `"`) || strings.HasPrefix(t.Text, "[")))
}

// validateTargetAfter checks that the token following keyword kw looks like
// a table reference: an identifier (dotted qualification allowed), followed
// by at most one alias identifier, then a keyword, punctuation, or the end
// of the statement. A third bare identifier means English prose, not SQL
// ("from the archive folder…").
func validateTargetAfter(tokens []SQLToken, kw string) bool {
	idx := -1
	for i, t := range tokens {
		if strings.ToUpper(t.Text) == kw {
			idx = i
			break
		}
	}
	if idx < 0 || idx+1 >= len(tokens) {
		return false
	}

	i := idx + 1
	// Subquery or parenthesized target is fine.
	if tokens[i].Text == "(" {
		return true
	}
	if !isSQLNameToken(tokens[i]) {
		return false
	}
	i++
	// Dotted qualification: schema.table
	for i+1 < len(tokens) && tokens[i].Text == "." && isSQLNameToken(tokens[i+1]) {
		i += 2
	}
	// Optional alias.
	if i < len(tokens) && tokens[i].Type == SQLTokenIdentifier {
		i++
	}
	// Whatever follows must not be yet another bare identifier.
	if i < len(tokens) && tokens[i].Type == SQLTokenIdentifier {
		return false
	}
	return true
}

// validateSetClause checks that the first SET keyword is followed by an
// assignment shape: `ident = …` (dotted qualification allowed) or a
// parenthesized column tuple. "set a reminder so that it does not expire"
// has no `=` after its bare words and is rejected (issue #82).
func validateSetClause(tokens []SQLToken) bool {
	idx := -1
	for i, t := range tokens {
		if strings.ToUpper(t.Text) == "SET" {
			idx = i
			break
		}
	}
	if idx < 0 || idx+1 >= len(tokens) {
		return false
	}

	i := idx + 1
	if tokens[i].Text == "(" {
		return true
	}
	if !isSQLNameToken(tokens[i]) {
		return false
	}
	i++
	for i+1 < len(tokens) && tokens[i].Text == "." && isSQLNameToken(tokens[i+1]) {
		i += 2
	}
	return i < len(tokens) && tokens[i].Text == "="
}

// validateSQLStructure validates that tokens form a complete SQL statement.
func validateSQLStructure(command string, tokens []SQLToken) bool {
	switch command {
	case "SELECT":
		return validateSelectStatement(tokens)
	case "INSERT":
		return containsKeyword(tokens, "INTO") && validateTargetAfter(tokens, "INTO")
	case "UPDATE":
		return containsKeyword(tokens, "SET") && validateSetClause(tokens)
	case "DELETE":
		return containsKeyword(tokens, "FROM") && validateTargetAfter(tokens, "FROM")
	case "MERGE":
		return containsKeyword(tokens, "INTO") && validateTargetAfter(tokens, "INTO")
	case "WITH":
		// CTE - must contain a DML statement
		return containsKeyword(tokens, "SELECT") ||
			containsKeyword(tokens, "INSERT") ||
			containsKeyword(tokens, "UPDATE") ||
			containsKeyword(tokens, "DELETE")
	case "CREATE", "ALTER", "DROP":
		return containsDDLObject(tokens)
	case "TRUNCATE":
		return containsKeyword(tokens, "TABLE")
	case "EXEC", "EXECUTE", "CALL":
		// Must have content after the keyword
		return len(tokens) > 1
	case "GRANT", "REVOKE":
		// Must have content after the keyword
		return len(tokens) > 1
	default:
		return false
	}
}

// validateSelectStatement checks if tokens form a valid SELECT statement.
func validateSelectStatement(tokens []SQLToken) bool {
	// Find SELECT and FROM positions
	selectIdx := -1
	fromIdx := -1

	for i, t := range tokens {
		upper := strings.ToUpper(t.Text)
		if upper == "SELECT" && selectIdx == -1 {
			selectIdx = i
		} else if upper == "FROM" && fromIdx == -1 {
			fromIdx = i
		}
	}

	// If there's a FROM, there must be at least one token between SELECT and
	// FROM, the list must have SELECT-list shape, and the FROM target must
	// look like a table reference (issue #82).
	if fromIdx > 0 {
		if fromIdx <= selectIdx+1 {
			return false
		}
		// A SELECT list is `*`, a single expression, or comma-separated
		// expressions. Two bare identifiers in a row ("the samples") are
		// English, not a column list — except an alias directly after a
		// closing paren (`COUNT(*) cnt`).
		prevWasIdentifier := false
		for i := selectIdx + 1; i < fromIdx; i++ {
			t := tokens[i]
			if t.Type == SQLTokenComment || t.Type == SQLTokenHint {
				continue
			}
			isBareIdent := t.Type == SQLTokenIdentifier
			if isBareIdent && prevWasIdentifier {
				return false
			}
			prevWasIdentifier = isBareIdent
		}
		return validateTargetAfter(tokens, "FROM")
	}

	// SELECT without FROM is valid if there's a valid expression after SELECT
	// Examples: SELECT 1, SELECT GETDATE(), SELECT *, SELECT @variable
	if selectIdx >= 0 && len(tokens) > selectIdx+1 {
		nextToken := tokens[selectIdx+1]
		// Valid expressions: numbers, strings, functions, *, identifiers, placeholders
		validTypes := nextToken.Type == SQLTokenNumber ||
			nextToken.Type == SQLTokenString ||
			nextToken.Type == SQLTokenFunction ||
			nextToken.Type == SQLTokenIdentifier ||
			nextToken.Type == SQLTokenPlaceholder ||
			nextToken.Text == "*"
		return validTypes
	}

	return false
}

// containsKeyword checks if tokens contain a specific keyword.
func containsKeyword(tokens []SQLToken, keyword string) bool {
	for _, t := range tokens {
		if strings.ToUpper(t.Text) == keyword {
			return true
		}
	}
	return false
}

// containsDDLObject checks if tokens contain a DDL object type.
func containsDDLObject(tokens []SQLToken) bool {
	for _, t := range tokens {
		if SQLDDLObjects[strings.ToUpper(t.Text)] {
			return true
		}
	}
	return false
}

// concatSegmentLen returns the rendered length of the '||' segment starting
// at tokens[start] (which is a '||'): the operator and everything through the
// token before the next same-depth '||', comma, or clause keyword (issue #97).
func concatSegmentLen(tokens []SQLToken, start int) int {
	length := 0
	depth := 0
	for j := start; j < len(tokens); j++ {
		t := tokens[j]
		switch t.Text {
		case "(":
			depth++
		case ")":
			depth--
			if depth < 0 {
				return length
			}
		}
		if j > start && depth == 0 {
			if t.Text == "||" || t.Text == "," {
				return length
			}
			if t.Type == SQLTokenKeyword && SQLBreakBeforeKeywords[strings.ToUpper(t.Text)] {
				return length
			}
		}
		if j > start {
			length++ // separating space (approximation)
		}
		length += len(t.Text)
	}
	return length
}

// decodeCommaCount counts the top-level commas of the DECODE call whose
// function token sits at tokens[start].
func decodeCommaCount(tokens []SQLToken, start int) int {
	depth := 0
	commas := 0
	for j := start + 1; j < len(tokens); j++ {
		switch tokens[j].Text {
		case "(":
			depth++
		case ")":
			depth--
			if depth == 0 {
				return commas
			}
		case ",":
			if depth == 1 {
				commas++
			}
		}
	}
	return commas
}

// IsReformattableSQLString is the formatter's candidacy gate: the content
// must look like SQL (IsSQLString) AND be safe to reflow. A string whose
// content holds an unbalanced number of single quotes ends (or begins)
// inside an open SQL character literal that is continued across SSL string
// concatenation — `"… where d = {d '" + sDate + "'}"` — and any respacing
// there rewrites literal content (broken ODBC date escapes, IN/LIKE
// patterns gaining whitespace). Such fragments are byte-preserved
// (issue #216, fmt.sql_in_strings).
//
// A content carrying an unterminated `/*` is refused for the same
// reason. The reflow treats the opener as starting a block comment that
// never ends, swallows the remaining lines into it, and emits a trailing
// blank line — which the next pass indents and the pass after that
// re-blanks, so the file grows by one line on *every* format. That
// breaks the idempotence contract (feature.formatting A6) without bound.
// Measured over 298 production files, every non-idempotent case was this
// shape (issue #249).
func IsReformattableSQLString(content string) bool {
	if strings.Count(content, "'")%2 == 1 {
		return false
	}
	if hasUnterminatedSQLBlockComment(content) {
		return false
	}
	return IsSQLString(content)
}

// hasUnterminatedSQLToken reports whether the SQL lexer finds an unclosed
// quote, quoted identifier or block comment in content — the shape
// FormatSQL returns unchanged.
func hasUnterminatedSQLToken(content string) bool {
	for _, t := range NewSQLLexer(content).Tokenize() {
		if t.Unterminated {
			return true
		}
	}
	return false
}

// hasUnterminatedSQLBlockComment reports whether content leaves a `/*`
// open at the end. Openers inside a single-quoted SQL literal do not
// count — callers reach here only with balanced quotes, so literal
// tracking is reliable. Depth is counted rather than matched once,
// because T-SQL nests block comments.
func hasUnterminatedSQLBlockComment(content string) bool {
	depth := 0
	inLiteral := false
	for i := 0; i < len(content); i++ {
		c := content[i]
		if inLiteral {
			// '' is an escaped quote inside a literal, not a close.
			if c == '\'' {
				if i+1 < len(content) && content[i+1] == '\'' {
					i++
					continue
				}
				inLiteral = false
			}
			continue
		}
		switch {
		case depth == 0 && c == '\'':
			inLiteral = true
		case c == '/' && i+1 < len(content) && content[i+1] == '*':
			depth++
			i++
		case c == '*' && i+1 < len(content) && content[i+1] == '/' && depth > 0:
			depth--
			i++
		}
	}
	return depth > 0
}

// selectHasSeveralColumns reports whether the SELECT list that starts at
// tokens[i] has a comma of its own before its FROM, or before the end of
// its parenthesis: whether it lists more than one column.
// afterSelectTopClause reports whether tokens[i] is the first select-list item
// immediately following a `SELECT [DISTINCT|ALL] TOP <n|(expr)> [PERCENT] [WITH TIES]`
// prefix.
func afterSelectTopClause(tokens []SQLToken, i int) bool {
	if i < 2 {
		return false
	}
	upper := strings.ToUpper(tokens[i].Text)
	if upper == "PERCENT" || upper == "WITH" || upper == "TIES" {
		return false
	}
	j := i - 1
	if j >= 1 && strings.EqualFold(tokens[j].Text, "TIES") && strings.EqualFold(tokens[j-1].Text, "WITH") {
		j -= 2
	}
	if j >= 0 && strings.EqualFold(tokens[j].Text, "PERCENT") {
		j--
	}
	if j < 1 {
		return false
	}
	if tokens[j].Text == ")" {
		depth := 1
		for j--; j >= 0 && depth > 0; j-- {
			switch tokens[j].Text {
			case ")":
				depth++
			case "(":
				depth--
			}
		}
		if depth != 0 || j < 0 {
			return false
		}
	} else {
		j--
	}
	if j < 1 || !strings.EqualFold(tokens[j].Text, "TOP") {
		return false
	}
	prev := strings.ToUpper(tokens[j-1].Text)
	return prev == "SELECT" || prev == "DISTINCT" || prev == "ALL"
}

func selectHasSeveralColumns(tokens []SQLToken, i int) bool {
	depth := 0
	for ; i < len(tokens); i++ {
		switch t := tokens[i]; {
		case t.Text == "(":
			depth++
		case t.Text == ")":
			if depth == 0 {
				return false
			}
			depth--
		case depth == 0 && t.Text == ",":
			return true
		case depth == 0 && t.Type == SQLTokenKeyword && strings.EqualFold(t.Text, "FROM"):
			return false
		}
	}
	return false
}
