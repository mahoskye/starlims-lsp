// Package providers implements LSP feature providers for SSL.
package providers

import (
	"regexp"
	"strings"
	"sync/atomic"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
)

// FormattingOptions configures document formatting.
type FormattingOptions struct {
	IndentStyle            string // "tab" or "space"
	IndentSize             int    // spaces per indent level (when using spaces)
	MaxLineLength          int    // max line length (0 = unlimited)
	OperatorSpacing        bool   // space around operators
	CommaSpacing           bool   // space after commas
	SemicolonEnforcement   bool   // ensure statements end with semicolon
	BlankLinesBetweenProcs int    // blank lines between procedures
	// BlankLineBetweenBlocks inserts a blank line between sibling control-flow
	// blocks (:IF / :WHILE / :FOR / :BEGINCASE / :TRY) at the same indent so
	// they read as distinct units rather than one wall of code. The blank line
	// is inserted between the closing keyword of the previous block and the
	// opening keyword of the next block. Default true.
	BlankLineBetweenBlocks bool
	// BlankLinesBetweenSections inserts one blank line at the boundaries
	// between logical sections of a body: after the declarations, around a
	// control block, before a section comment and before the final
	// :RETURN (style guide blank_line_between_sections).
	BlankLinesBetweenSections bool
	// TrimTrailingWhitespace removes trailing space/tab characters from
	// every formatted line. Default true.
	TrimTrailingWhitespace bool
	// MaxConsecutiveBlankLines collapses runs of blank lines longer than
	// this threshold. 0 disables the cap.
	MaxConsecutiveBlankLines int
	// BuiltinFunctionCase controls casing of built-in function names.
	// "PascalCase" (default — the style guide's exact documented casing is
	// authoritative, issue #92) rewrites each call site to the canonical
	// inventory casing; "preserve" keeps the user's casing.
	BuiltinFunctionCase string
	SQL                 SQLFormattingOptions
	// DataSource says the text is an SSL data source, whose builder takes
	// the first `:PARAMETERS` in capitals: a lowercase one that would so
	// give it a list it refuses keeps its case (takesTheBuilder).
	DataSource bool
	// builderLines and lineShift place a range in its data source's
	// builder list (formatState).
	builderLines [2]int
	lineShift    int
	// alignCap overrides alignCap's half-the-limit default; range
	// formatting sets it from the configured limit before narrowing it.
	alignCap int
	// start is the block structure the text is already inside of; range
	// formatting sets it from the code above the range.
	start blockDepth
	// inRange says the text is a range of a document, which cannot show
	// what a variable is used for. queries then holds the places of the
	// strings the whole document shows to be queries (sqlStringsByUse),
	// lines counted from the range's first.
	inRange        bool
	queries        map[stringPlace]bool
	declaredDotted map[string]bool
}

// blockDepth is where a statement sits in the block structure, as the token
// formatter tracks it.
type blockDepth struct {
	indent          int
	inProcedure     bool
	inErrorHandler  bool // Tracks :ERROR scope-based handler for indent
	errorBodyIndent int  // indent level of the :ERROR / :RESUME body
}

// DefaultFormattingOptions returns default formatting options.
func DefaultFormattingOptions() FormattingOptions {
	return FormattingOptions{
		IndentStyle:               "tab",
		IndentSize:                4,
		MaxLineLength:             90,
		OperatorSpacing:           true,
		CommaSpacing:              true,
		SemicolonEnforcement:      true,
		BlankLinesBetweenProcs:    1,
		BlankLineBetweenBlocks:    true,
		BlankLinesBetweenSections: true,
		TrimTrailingWhitespace:    true,
		MaxConsecutiveBlankLines:  2,
		BuiltinFunctionCase:       "PascalCase",
		SQL:                       DefaultSQLFormattingOptions(),
	}
}

// TextEdit represents a text edit to apply to a document.
type TextEdit struct {
	Range   Range
	NewText string
}

// ByteOrderMark is the UTF-8 byte-order mark a file on disk may start
// with. Editors take it off before the server sees the text; the command
// line reads the file as it is.
const ByteOrderMark = "\uFEFF"

// lfLineEndings returns text with every CR LF written as LF, but for those
// inside a string literal or a region body. There the line break is part
// of a value the script works with, and the formatter never changes a
// value (D11); in a comment and between tokens it is layout, and layout is
// LF (feature.formatting A10).
func lfLineEndings(text string) string {
	if !strings.Contains(text, "\r\n") {
		return text
	}
	runes := []rune(text)
	value := make([]bool, len(runes))
	markValueRunes(text, 0, value)
	var b strings.Builder
	b.Grow(len(text))
	for i, r := range runes {
		if r == '\r' && !value[i] && i+1 < len(runes) && runes[i+1] == '\n' {
			continue
		}
		b.WriteRune(r)
	}
	return b.String()
}

// markValueRunes marks the runes of text, which starts at rune base of the
// document, that lie in a string literal or a region body. A code block is
// one token to the lexer, so its inside is read again for the strings in
// it.
func markValueRunes(text string, base int, value []bool) {
	markValueRunesDepth(text, base, value, 0)
}

func markValueRunesDepth(text string, base int, value []bool, depth int) {
	if depth >= maxNestedCodeBlockDepth {
		return
	}
	for _, t := range readInlineBodies(joinStrandedClosers(lexer.NewLexer(text).Tokenize())) {
		switch t.Type {
		case lexer.TokenString, lexer.TokenRegionBody:
			for i := t.Offset; i < t.Offset+t.RuneLen() && base+i < len(value); i++ {
				value[base+i] = true
			}
		case lexer.TokenCodeBlock:
			if inner := []rune(t.Text); len(inner) > 1 {
				markValueRunesDepth(string(inner[1:]), base+t.Offset+1, value, depth+1)
			}
		}
	}
}

// leadingBOMPrefix returns the byte length through the last BOM in a leading
// run of BOMs and whitespace (feature.diagnostics_pipeline A46), or 0 if no
// BOM appears before the first non-whitespace rune.
func leadingBOMPrefix(text string) int {
	lastEnd := 0
	for i := 0; i < len(text); {
		r, size := utf8.DecodeRuneInString(text[i:])
		switch {
		case r == '\uFEFF':
			lastEnd = i + size
		case unicode.IsSpace(r):
		default:
			return lastEnd
		}
		i += size
	}
	return lastEnd
}

// HasUnterminatedString reports whether text lexes with an unterminated string
// literal (in which case the formatter must leave the document untouched).
func HasUnterminatedString(text string) bool {
	return hasUnterminatedString(formatLex(lfLineEndings(text)))
}

func trimBOMPrefixTrailingSpaces(prefix string) string {
	if !strings.Contains(prefix, "\n") {
		return prefix
	}
	parts := strings.Split(prefix, "\n")
	for i := 0; i < len(parts)-1; i++ {
		parts[i] = strings.TrimRight(parts[i], " \t")
	}
	return strings.Join(parts, "\n")
}

// FormatDocument formats an entire SSL document.
func FormatDocument(text string, opts FormattingOptions) []TextEdit {
	// A byte-order mark is an encoding marker, not text to lay out: the
	// rest is formatted as if the mark were not there and the mark is
	// written back before it. Every mark in the leading whitespace-only run
	// stays intact (feature.diagnostics_pipeline A46).
	if cut := leadingBOMPrefix(text); cut > 0 {
		prefix := text[:cut]
		rest := text[cut:]
		edits := FormatDocument(rest, opts)
		prefixLines := strings.Count(prefix, "\n")
		prefixTail := prefix
		if nl := strings.LastIndexByte(prefix, '\n'); nl >= 0 {
			prefixTail = prefix[nl+1:]
		}
		tailRunes := utf8.RuneCountInString(prefixTail)
		cleanPrefix := lfLineEndings(prefix)
		if opts.TrimTrailingWhitespace {
			cleanPrefix = trimBOMPrefixTrailingSpaces(cleanPrefix)
		}
		for i := range edits {
			edits[i].NewText = cleanPrefix + edits[i].NewText
			if edits[i].Range.End.Line == 0 {
				edits[i].Range.End.Character += tailRunes
			}
			edits[i].Range.End.Line += prefixLines
		}
		return edits
	}
	// The edit below replaces the document as it was sent: taking a CR
	// away moves no line and shortens no last line, so the range holds.
	text = lfLineEndings(text)
	tokens := formatLex(text)

	// A document ending in an unterminated string cannot be formatted
	// safely: the string has swallowed the rest of the file and each pass
	// appended another semicolon (issue #87). Per feature.formatting, when
	// the formatter cannot proceed it leaves the text unchanged.
	if hasUnterminatedString(tokens) {
		return nil
	}

	formatted, ok := formatToFixedPoint(text, tokens, opts)
	if !ok {
		return nil
	}

	// Return a single edit replacing the entire document. Its end is the
	// last line's length in runes, the unit every provider position
	// counts in (issue #307).
	lines := strings.Split(text, "\n")
	endLine := len(lines) - 1
	endChar := 0
	if endLine >= 0 {
		endChar = utf8.RuneCountInString(lines[endLine])
	}

	return []TextEdit{
		{
			Range: Range{
				Start: Position{Line: 0, Character: 0},
				End:   Position{Line: endLine, Character: endChar},
			},
			NewText: formatted,
		},
	}
}

// maxFormatPasses bounds formatToFixedPoint. Most input is stable after
// one pass. Bracket alignment can take a few more: once the line wrapper
// breaks a line, the next pass aligns the following line to a bracket on
// the new one, and nested brackets settle one level per pass (four passes
// on the production corpus at most).
const maxFormatPasses = 5

// formatToFixedPoint formats until the output formats to itself, so the
// result always satisfies feature.formatting A6 (formatting it again
// changes nothing). When no fixed point is reached within maxFormatPasses
// — malformed input the formatter keeps rewriting, such as a code block
// whose string never closes (issue #311) — it reports false and the
// caller leaves the text unchanged, as for an unterminated string.
//
// text is what tokens were lexed from (formatLex). When the first pass
// gives it back, the text is its own fixed point: the next pass would
// format the same tokens with the same options. Formatting a formatted
// file, as on every save, so takes one pass, not two.
func formatToFixedPoint(text string, tokens []lexer.Token, opts FormattingOptions) (string, bool) {
	wholeFormatPasses.Add(1)
	formatted := applyPostFormatPasses(formatTokens(tokens, opts), opts)
	if formatted == text {
		return formatted, true
	}
	for pass := 1; pass < maxFormatPasses; pass++ {
		again := formatLex(formatted)
		if hasUnterminatedString(again) {
			return "", false
		}
		wholeFormatPasses.Add(1)
		next := applyPostFormatPasses(formatTokens(again, opts), opts)
		if next == formatted {
			return formatted, true
		}
		formatted = next
	}
	return "", false
}

// wholeFormatPasses counts the passes formatToFixedPoint makes, for the
// test that a formatted text takes one.
var wholeFormatPasses atomic.Int64

// formatTokensToFixedPoint is formatToFixedPoint for range formatting,
// which runs the token formatter without the whole-document post passes
// (feature.formatting).
func formatTokensToFixedPoint(tokens []lexer.Token, opts FormattingOptions) (string, bool) {
	formatted := formatTokens(tokens, opts)
	// The places of the document's queries are those of the text as it
	// was sent. The first pass has laid them out; in its output they are
	// strings like any other and stay as they are.
	opts.queries = nil
	for pass := 1; pass < maxFormatPasses; pass++ {
		again := formatLex(formatted)
		if hasUnterminatedString(again) {
			return "", false
		}
		next := formatTokens(again, opts)
		if next == formatted {
			return formatted, true
		}
		formatted = next
	}
	return "", false
}

// FormatDocumentRange formats the whole lines from startLine to endLine of
// an SSL document (0-based), widened to the statements they cut through.
// endChar is where the client's selection ends on endLine.
func FormatDocumentRange(text string, startLine, endLine, endChar int, opts FormattingOptions) []TextEdit {
	// Preserve every byte-order mark in a leading whitespace-only run just as
	// FormatDocument does (feature.diagnostics_pipeline A46).
	if cut := leadingBOMPrefix(text); cut > 0 {
		prefix := text[:cut]
		rest := text[cut:]
		prefixLines := strings.Count(prefix, "\n")
		if endLine < prefixLines || rest == "" {
			return nil
		}
		adjStart := startLine - prefixLines
		if adjStart < 0 {
			adjStart = 0
		}
		edits := FormatDocumentRange(rest, adjStart, endLine-prefixLines, endChar, opts)
		prefixTail := prefix
		if nl := strings.LastIndexByte(prefix, '\n'); nl >= 0 {
			prefixTail = prefix[nl+1:]
		}
		tailRunes := utf8.RuneCountInString(prefixTail)
		for i := range edits {
			if edits[i].Range.Start.Line == 0 {
				edits[i].Range.Start.Character += tailRunes
			}
			edits[i].Range.Start.Line += prefixLines
			if edits[i].Range.End.Line == 0 {
				edits[i].Range.End.Character += tailRunes
			}
			edits[i].Range.End.Line += prefixLines
		}
		return edits
	}
	// The edit's end is counted on the line as the client has it, so the
	// CR of a CR LF there is replaced with the rest of the line.
	sentLines := strings.Split(text, "\n")
	text = lfLineEndings(text)
	lines := strings.Split(text, "\n")

	// Validate and clamp range
	if startLine < 0 {
		startLine = 0
	}
	if endLine >= len(lines) {
		endLine = len(lines) - 1
	}
	if startLine > endLine {
		return nil
	}

	// A range boundary must never cut through a multi-line token: lexed on
	// its own, a line from the middle of a comment or string reads as code,
	// and formatting it (spacing, a forced ';') rewrites the literal — a ';'
	// even ends the comment early and turns the rest of it into code (issue
	// #258). Lex the whole document and widen the range to cover every
	// token that crosses either boundary.
	docTokens := formatLex(text)
	if hasUnterminatedString(docTokens) {
		return nil // issue #87 — see FormatDocument
	}
	startLine, endLine = widenRangeToStatements(docTokens, startLine, endLine)

	// Expand range to include complete lines for proper formatting
	// This ensures we format complete statements
	if endLine < len(sentLines) {
		endChar = utf8.RuneCountInString(sentLines[endLine])
	}

	// Extract the text in range
	var rangeLines []string
	for i := startLine; i <= endLine && i < len(lines); i++ {
		rangeLines = append(rangeLines, lines[i])
	}
	rangeText := strings.Join(rangeLines, "\n")

	// Lines inside a multi-line token (string, comment, code block, region
	// body) are literal text: they neither set nor take the base indent,
	// or re-indenting would change a string's value (issue #325, A13).
	docMask := literalInteriorMask(docTokens, len(lines), nil)
	// So are lines left as written because they do not parse (issue #351).
	for l, v := range planUnparsed(docTokens).verbatimLines(docTokens, len(lines)) {
		docMask[l] = docMask[l] || v
	}
	markCloserLines(docTokens, docMask)
	firstCodeLine := -1
	for i, line := range rangeLines {
		if !docMask[startLine+i] && strings.TrimSpace(line) != "" {
			firstCodeLine = startLine + i
			break
		}
	}
	// The range is laid out from the depth it has in the document, so a
	// `:ENDIF` in it steps back out of a block opened above it. The base
	// indent is only what the first line has beyond that depth.
	var baseIndent, depthIndent string
	var start blockDepth
	var levels int
	if firstCodeLine >= 0 {
		at, depth, place := depthAtLines(docTokens, startLine+1, firstCodeLine+1, endLine+1)
		indent := leadingIndentString(lines[firstCodeLine])
		// Code pasted into a block arrives flush left, or short of the
		// block's body. A first line indented less than its block's body
		// is laid out as that body: one level in from the line that opens
		// the block. A first line indented as much, or more, keeps its
		// place (A16).
		//
		// A file written flush left stays flush left: a range must not
		// leave one line indented among lines that are not. So where the
		// block's nearest other statement is itself indented less than the
		// body, the line goes level with that statement; and where the
		// block has no other statement and its opening line is not
		// indented in from the block around it, the line keeps its place.
		if place.opener > 0 {
			width := func(line int) int { return visualWidth(leadingIndentString(lines[line-1]), opts) }
			body := leadingIndentString(lines[place.opener-1]) + strings.Repeat(oneIndentLevel(opts), place.levels)
			switch {
			case place.levels == 0:
				// A closing line goes level with the line it pairs with.
			case place.sibling > 0:
				if width(place.sibling) < visualWidth(body, opts) {
					body = leadingIndentString(lines[place.sibling-1])
				}
			case place.outer > 0 && width(place.opener) <= width(place.outer):
				body = ""
			}
			if visualWidth(indent, opts) < visualWidth(body, opts) {
				indent = body
			}
		}
		baseIndent, depthIndent, levels = splitIndent(indent, depth, opts)
		// A first line that is still indented less than its depth (the
		// block above it is too) keeps its place, and the lines after it
		// are laid out from there.
		start = at
		start.indent -= depth - levels
		start.errorBodyIndent -= depth - levels
	}
	// The one line widening cannot anchor: the document's first code line
	// led by a binary operator or a comma. The formatter gives it a continuation
	// level of its own, which the base indent already holds (issue #325,
	// found by FuzzFormatRangeStable).
	if first := firstSignificant(docTokens); first != nil && first.Line-1 == startLine &&
		(isContinuationOperator(*first) || first.Text == ",") {
		baseIndent = strings.TrimSuffix(baseIndent, oneIndentLevel(opts))
	}

	// Remove the base indentation for formatting
	dedentedLines := make([]string, len(rangeLines))
	for i, line := range rangeLines {
		if docMask[startLine+i] {
			dedentedLines[i] = line
		} else {
			dedentedLines[i] = removeIndent(line, baseIndent)
		}
	}
	dedentedText := strings.Join(dedentedLines, "\n")

	// Format the dedented text. The range is whole lines, so it is lexed
	// with its line break, as the full document is: a token that runs to
	// end of input (an unclosed code block or comment) then carries the
	// same newline it does there (issue #325).
	toLex := dedentedText
	if !strings.HasSuffix(toLex, "\n") {
		toLex += "\n"
	}
	tokens := formatLex(toLex)
	if hasUnterminatedString(tokens) {
		return nil // issue #87 — see FormatDocument
	}
	// Like a full format, a range converges or is declined: an input whose
	// formatting never settles (each pass appends another ';' after a code
	// block left open at end of input) is left unchanged (issue #325).
	// The range is formatted dedented, so every width decision the token
	// formatter makes would measure from column 0 and pack lines wider than
	// a full format does. Narrow both budgets by the base indent the lines
	// get back, in columns — the unit both the SSL fit test and the SQL
	// engine count indentation in (issues #325, #327).
	rangeOpts := opts
	rangeOpts.start = start
	// What a variable is used for is read from the whole document.
	rangeOpts.inRange = true
	rangeOpts.declaredDotted = declaredDottedOf(docTokens)
	if opts.DataSource {
		rangeOpts.builderLines, rangeOpts.lineShift = builderListLines(text), startLine
	}
	if byUse := sqlStringsByUse(docTokens); len(byUse) > 0 {
		rangeOpts.queries = map[stringPlace]bool{}
		places := stringPlaces(docTokens)
		for i := range byUse {
			if place := places[i]; place.line >= startLine && place.line <= endLine {
				rangeOpts.queries[stringPlace{place.line - startLine, place.nth}] = true
			}
		}
	}
	// The alignment cap follows the configured limit, not the narrowed
	// one, so a range aligns exactly where a full format does.
	rangeOpts.alignCap = alignCap(opts)
	baseWidth := visualWidth(baseIndent, opts)
	if rangeOpts.MaxLineLength > 0 {
		rangeOpts.MaxLineLength = max(1, rangeOpts.MaxLineLength-baseWidth)
	}
	if rangeOpts.SQL.MaxLineLength > 0 {
		rangeOpts.SQL.MaxLineLength = max(1, rangeOpts.SQL.MaxLineLength-baseWidth)
	}
	formatted, ok := formatTokensToFixedPoint(tokens, rangeOpts)
	if !ok {
		return nil
	}

	// Re-apply the base indentation to each line
	formattedLines := strings.Split(formatted, "\n")
	outMask := verbatimInteriorMask(toLex, formatted)
	outTokens := formatLex(formatted)
	for l, v := range planUnparsed(outTokens).verbatimLines(outTokens, len(formattedLines)) {
		outMask[l] = outMask[l] || v
	}
	markCloserLines(outTokens, outMask)
	// The levels the first line had are written back as it wrote them. A
	// line that steps out of its block takes fewer; a continuation line as
	// many as its statement, for the spaces after those are alignment.
	starts := statementStartLines(outTokens, len(formattedLines))
	lineLevels := 0
	reindentedLines := make([]string, 0, len(formattedLines))
	for i, line := range formattedLines {
		if outMask[i] {
			reindentedLines = append(reindentedLines, line)
		} else if strings.TrimSpace(line) == "" {
			reindentedLines = append(reindentedLines, "")
		} else {
			if n := indentLevels(line, levels, opts); starts[i] || n < lineLevels {
				lineLevels = n
			}
			own := depthIndent
			if lineLevels < levels {
				own = indentPrefix(depthIndent, lineLevels*opts.IndentSize, opts)
			}
			line = line[lineLevels*len(oneIndentLevel(opts)):]
			reindentedLines = append(reindentedLines, baseIndent+own+line)
		}
	}

	// Remove trailing empty line if the original didn't have one
	if len(reindentedLines) > 0 && reindentedLines[len(reindentedLines)-1] == "" {
		if !strings.HasSuffix(rangeText, "\n") {
			reindentedLines = reindentedLines[:len(reindentedLines)-1]
		}
	}

	reindentedText := strings.Join(reindentedLines, "\n")
	// The wrap pass sees the range's line break too, so a token running to
	// end of input is multi-line here as in the document, and freezes its
	// line the same way (issue #325, found by FuzzFormatRangeStable).
	reindentedText = strings.TrimSuffix(wrapLongLines(reindentedText+"\n", opts), "\n")

	return []TextEdit{
		{
			Range: Range{
				Start: Position{Line: startLine, Character: 0},
				End:   Position{Line: endLine, Character: endChar},
			},
			NewText: reindentedText,
		},
	}
}

// markCloserLines marks, in mask, the line of each :ENDREGION or
// :ENDINLINECODE that follows its body on a line of its own: what stands
// before it on that line is the body's, which GetRegion and GetInlineCode
// return, so a range neither takes it away nor adds the range's indent.
func markCloserLines(tokens []lexer.Token, mask []bool) {
	for i := 1; i < len(tokens); i++ {
		if tokens[i-1].Type == lexer.TokenRegionBody && strings.Contains(tokens[i-1].Text, "\n") && tokens[i].Line-1 < len(mask) {
			mask[tokens[i].Line-1] = true
		}
	}
}

// firstSignificant returns the first token that is neither whitespace nor
// a comment, or nil.
func firstSignificant(tokens []lexer.Token) *lexer.Token {
	for i, t := range tokens {
		if t.Type == lexer.TokenEOF {
			return nil
		}
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			return &tokens[i]
		}
	}
	return nil
}

// verbatimInteriorMask marks the lines of output that are interior lines of
// a multi-line literal token (string, comment, code block, region body)
// the formatter passed through unchanged from input. Those lines are
// literal text and must not take the range's base indent; the interior of
// a token the formatter rewrote — reflowed SQL, laid out at the range's
// local depth — still does.
func verbatimInteriorMask(input, output string) []bool {
	kept := map[string]bool{}
	for _, t := range formatLex(input) {
		if isLiteralToken(t) {
			kept[t.Text] = true
		}
	}
	return literalInteriorMask(formatLex(output), strings.Count(output, "\n")+1, kept)
}

// literalInteriorMask marks the 0-based lines that begin inside a
// multi-line literal token — every line after the token's first that holds
// some of its text (a region body's closing newline leaves the
// :ENDREGION line outside it). With only non-nil, only tokens whose text
// is in only count.
func literalInteriorMask(tokens []lexer.Token, nLines int, only map[string]bool) []bool {
	mask := make([]bool, nLines)
	for _, t := range tokens {
		if !isLiteralToken(t) || (only != nil && !only[t.Text]) {
			continue
		}
		first := t.Line - 1
		last := first + strings.Count(strings.TrimSuffix(t.Text, "\n"), "\n")
		for l := first + 1; l <= last && l < nLines; l++ {
			mask[l] = true
		}
	}
	return mask
}

func isLiteralToken(t lexer.Token) bool {
	for _, typ := range literalTokenTypes {
		if t.Type == typ {
			return true
		}
	}
	return false
}

// labelWord reports whether t may be a word of a :LABEL's text: a name,
// or a word the lexer reads as a value keyword (`nil`, `.t.`).
func labelWord(t lexer.Token) bool {
	return t.Type == lexer.TokenIdentifier || t.Type == lexer.TokenKeyword && !strings.HasPrefix(t.Text, ":")
}

// widenRangeToStatements grows the 0-based line range [startLine, endLine]
// to whole statements, alternating with widenRangeToTokens until neither
// moves a boundary. Formatted on its own, a line from the middle of a
// statement reads as a statement: the line before a continuation gets a
// ';', an operator-led line loses its continuation anchor, and a leading
// `:Member` lexes as a keyword (issue #325, feature.formatting A2).
func widenRangeToStatements(tokens []lexer.Token, startLine, endLine int) (int, int) {
	cont, prev := statementContinuations(tokens)
	for changed := true; changed; {
		changed = false
		startLine, endLine = widenRangeToTokens(tokens, startLine, endLine)
		for {
			p, ok := prev[startLine]
			if !ok || !cont[startLine] {
				break
			}
			startLine, changed = p, true
		}
		// The first code line after the range continues it: take it in.
		next := -1
		for l := range cont {
			if l > endLine && (next < 0 || l < next) {
				next = l
			}
		}
		if next >= 0 && cont[next] {
			endLine, changed = next, true
		}
	}
	return startLine, endLine
}

// statementContinuations reports, for each 0-based line whose first token
// starts a line, whether that line continues the statement of the code
// before it (cont), and the line on which the preceding token ends (prev).
// The decision mirrors formatTokens: a line led by a binary operator or a
// member-access ':', inside a delimiter its statement has open, or after code ending in
// ':=', ',' or a binary operator always continues; otherwise a line led by
// any colon keyword but :TO/:STEP starts a statement;
// otherwise the line continues unless the last code token before it is
// ';' or is one the formatter terminates there (needsSemicolonAtLineEnd,
// which looks past comments to the next code token). Standalone comments
// sit on lines of their own and get the same decision, so widening walks
// through them; the semicolon decision ignores them, as formatTokens'
// lookahead does.
func statementContinuations(tokens []lexer.Token) (cont map[int]bool, prev map[int]int) {
	cont, prev = map[int]bool{}, map[int]int{}
	unparsed := planUnparsed(tokens)
	var last, lastCode lexer.Token
	lastCodeIdx := -1
	haveLast, haveCode := false, false
	lastEnd := -1    // 0-based line on which `last` ends
	codeWsIdx := -1  // first newline whitespace token after lastCode
	depth := 0       // open ( { [ delimiters
	inLabel := false // between `:LABEL` and the end of its text, as in formatTokens
	for i, t := range tokens {
		if t.Type == lexer.TokenEOF {
			break
		}
		if t.Type == lexer.TokenWhitespace {
			if haveCode && codeWsIdx < 0 && strings.Contains(t.Text, "\n") {
				codeWsIdx = i
			}
			continue
		}
		line := t.Line - 1
		if haveLast && t.Type == lexer.TokenComment && isEndOfLineComment(t, last) {
			continue // rides its code line, as in formatTokens
		}
		if line > lastEnd && haveLast {
			prev[line] = lastEnd
			// A line led by a keyword starts a statement or clause; only
			// :TO / :STEP continue one (a mid-:FOR header).
			kw := t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") &&
				!isLabelKeywordMashed(t.Text)
			if kw {
				switch strings.ToUpper(strings.TrimPrefix(t.Text, ":")) {
				case "TO", "STEP":
					kw = false
				}
			}
			switch {
			case inLabel && (labelWord(t) || t.Text == ";"):
				// The label's text goes on (`:LABEL A⏎B;`), and Branch()
				// matches it as written (the SSL runner: "Bad label
				// content in ILGenerator" once `A;` was cut off).
				cont[line] = true
			case depth > 0 || isContinuationOperator(t) || isMemberAccessColon(t) || t.Text == ",":
				cont[line] = true
			case haveCode && (lastCode.Text == ":=" || lastCode.Text == "," ||
				isContinuationOperator(lastCode) || (awaitsOperand(lastCode) && !kw)):
				// The code before ends mid-expression: writeIndentIfNeeded
				// indents this line as a continuation, keyword or not.
				cont[line] = true
			case kw && unparsed.joined[i]:
				// The keyword's line stays in the statement of the unparsed
				// code before it (issues #351, #355).
				cont[line] = true
			case kw || !haveCode:
				cont[line] = false
			default:
				ended := lastCode.Text == ";" ||
					(codeWsIdx >= 0 && !unparsed.noTerminator[lastCodeIdx] &&
						needsSemicolonAtLineEnd(lastCode, tokens, codeWsIdx))
				cont[line] = !ended
			}
		} else if line > lastEnd {
			cont[line] = false
		}
		switch {
		case isOpenParen(t):
			depth++
		case isCloseParen(t) && depth > 0:
			depth--
		case t.Text == ";":
			// A ';' ends the statement and with it every bracket the
			// statement left open, as in formatTokens (issue #375).
			depth = 0
		}
		last, haveLast = t, true
		lastEnd = line + strings.Count(strings.TrimSuffix(t.Text, "\n"), "\n")
		if t.Type != lexer.TokenComment {
			lastCode, haveCode = t, true
			lastCodeIdx = i
			codeWsIdx = -1
			inLabel = t.Type == lexer.TokenKeyword && (strings.EqualFold(t.Text, ":LABEL") || isLabelKeywordMashed(t.Text)) ||
				inLabel && labelWord(t)
		}
	}
	return cont, prev
}

// widenRangeToTokens grows the 0-based line range [startLine, endLine] until
// no multi-line token (string, comment, code block, region body) straddles
// either boundary.
func widenRangeToTokens(tokens []lexer.Token, startLine, endLine int) (int, int) {
	for changed := true; changed; {
		changed = false
		for _, t := range tokens {
			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenEOF ||
				!strings.Contains(t.Text, "\n") {
				continue
			}
			// A token ending in a newline (one that runs to end of input
			// takes the final line break) does not occupy the next line.
			first := t.Line - 1
			last := first + strings.Count(strings.TrimSuffix(t.Text, "\n"), "\n")
			if t.Type == lexer.TokenRegionBody {
				// The `:ENDREGION` line goes with the body: its
				// indentation is the body's last text.
				last = first + strings.Count(t.Text, "\n")
			}
			if last < startLine || first > endLine {
				continue
			}
			if first < startLine {
				startLine, changed = first, true
			}
			if last > endLine {
				endLine, changed = last, true
			}
		}
	}
	return startLine, endLine
}

// splitIndent splits a line's indentation into the base before its block
// structure and the part that stands for the structure, with the number of
// levels that part holds: depth, or fewer when the line is indented less
// than that. Widths are measured in columns, so tabs and spaces may mix
// (issue #98).
func splitIndent(indent string, depth int, opts FormattingOptions) (base, depthIndent string, levels int) {
	size := max(1, opts.IndentSize)
	width := visualWidth(indent, opts)
	if width < depth*size {
		levels = min(depth, (width+size/2)/size)
		if width != levels*size {
			indent = strings.Repeat(oneIndentLevel(opts), levels)
		}
		return "", indent, levels
	}
	base = indentPrefix(indent, width-depth*size, opts)
	return base, indent[len(base):], depth
}

// indentPrefix returns the longest prefix of an indentation that is at most
// width columns wide.
func indentPrefix(indent string, width int, opts FormattingOptions) string {
	end := 0
	for end < len(indent) && visualWidth(indent[:end+1], opts) <= width {
		end++
	}
	return indent[:end]
}

// indentLevels counts the indentation levels a line starts with, up to most.
func indentLevels(line string, most int, opts FormattingOptions) int {
	unit := oneIndentLevel(opts)
	n := 0
	for n < most && unit != "" && strings.HasPrefix(line, unit) {
		line = line[len(unit):]
		n++
	}
	return n
}

// statementStartLines marks the 0-based lines whose first token begins a
// statement or is a comment. The others continue the statement above.
func statementStartLines(tokens []lexer.Token, nLines int) []bool {
	starts := make([]bool, nLines)
	line, afterEnd := 0, true
	for _, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenEOF {
			continue
		}
		if t.Line > line && t.Line <= nLines {
			starts[t.Line-1] = afterEnd || t.Type == lexer.TokenComment
		}
		line = t.Line + strings.Count(t.Text, "\n")
		if t.Type != lexer.TokenComment {
			afterEnd = t.Text == ";"
		}
	}
	return starts
}

// removeIndent removes the specified indentation prefix from a line.
func removeIndent(line, indent string) string {
	if strings.HasPrefix(line, indent) {
		return line[len(indent):]
	}
	return line
}

type formatState struct {
	builder *strings.Builder
	opts    FormattingOptions
	blockDepth
	lineStart             bool
	prevToken             lexer.Token
	lastNonWSToken        lexer.Token
	beforeLastNonWS       lexer.Token // the code token before lastNonWSToken
	prevKeyword           string
	afterEndProc          bool
	afterEndRegion        bool
	currentLineLen        int
	lastLineIndent        int // indent level of the last non-continuation line
	parenDepth            int
	continuationIndent    int // Additional indent for continuation lines inside parens
	inSQLFunction         bool
	sqlFunctionParenDepth int
	sqlArgCount           int
	sqlFormatter          *SQLFormatter
	pendingComment        *lexer.Token // End-of-line comment to write before newline
	inLabel               bool         // between `:LABEL` and the end of its name
	inBlockHead           bool         // between :REGION, :BEGININLINECODE or their closer and its `;`
	builderLines          [2]int       // first and last document line (from 1) of a data source's builder list; zero for none
	lineShift             int          // document lines above the formatted text (a range)
	// orphanColon is true while the last code token is a `:` punctuation
	// token with no member-access receiver before it. The space
	// after such a colon is kept: `: a` -> `:a` would re-lex as a keyword
	// on the next pass (issue #256, found by FuzzFormat).
	orphanColon bool
	// tokens and tokenIndex expose the token stream and the position of
	// the token being formatted to helpers called without them.
	tokens     []lexer.Token
	tokenIndex int
	// lastNonWSIndex is lastNonWSToken's index in tokens.
	lastNonWSIndex int
	// unparsed says where semicolon enforcement stays out of code the
	// parser cannot accept, and which of it is written verbatim (issue
	// #351).
	unparsed              unparsedPlan
	pendingStatementBreak bool
	// commentBlockStart is the builder offset where the current run of
	// standalone comment lines began, or -1 when the output does not
	// currently end in such a run. A blank line or any non-comment content
	// breaks the run. Used by normalizeProcBoundary (issue #33) to place
	// procedure-separating blank lines above an attached doc comment.
	commentBlockStart int
	// stmtIndentWidth is the visual width of the indent written for the
	// current statement's first line.
	stmtIndentWidth int
	// declPending is true from a declaration keyword (:DECLARE,
	// :PARAMETERS, :PUBLIC) that began its line until the next token, which
	// is the list's first item when it shares that line.
	declPending bool
	// declListAlign is the column, counted from the statement's indent, of
	// the first item of the declaration list being written; its hanging
	// lines align there (wrapped_list_alignment). 0 when not in such a list.
	declListAlign int
	// linePrefix is the indentation written at the start of the current
	// output line (tabs and spaces).
	linePrefix string
	// lineIndent is the indentation the output line being written starts
	// with: linePrefix, or after a token that spans lines and is written
	// as it stands, the white space its last line starts with. Columns on
	// the line are counted from it.
	lineIndent string
	// delims holds a frame per open ( { [ for bracket alignment: a
	// continuation line inside a bracket whose first item shares the
	// bracket's line aligns with that item.
	delims []delimFrame
	// upperNextIdent: the next identifier is a :FOR keyword read off a
	// glued member-access colon (forHeaderGluedKeyword).
	upperNextIdent bool
	// sqlByUse holds the indices of the strings that are queries by what
	// the code does with them (sqlStringsByUse).
	sqlByUse map[int]bool
}

// delimFrame is one open delimiter in the formatter's output.
type delimFrame struct {
	prefix string // indentation of the line the delimiter's statement or bracket line starts with
	// alignFrom is the indentation of the output line the delimiter stands
	// on. It is prefix but after a string that spans lines, whose last
	// line starts where the string's text puts it.
	alignFrom string
	align     int  // columns past alignFrom where its first item sits; -1 when none
	pending   bool // the first item has not been written yet
}

func newFormatState(opts FormattingOptions) *formatState {
	return &formatState{
		builder:           &strings.Builder{},
		opts:              opts,
		blockDepth:        opts.start,
		lineStart:         true,
		sqlFormatter:      NewSQLFormatter(sqlOptsFor(opts)),
		commentBlockStart: -1,
	}
}

// trailingCodeWidth is the width of the code that must stay on the line
// after tokens[i]: everything up to the first point the line wrapper may
// break — after a comma (the comma stays), or before a binary operator
// (fmt.max_line_length). So `");` counts, while further arguments, which
// wrap to the next line, do not. Comments are left out: the wrapper makes
// room for an end-of-line comment itself.
func trailingCodeWidth(tokens []lexer.Token, i int) int {
	w := 0
	for j := i + 1; j < len(tokens); j++ {
		t := tokens[j]
		if t.Type == lexer.TokenEOF || (t.Type == lexer.TokenWhitespace && strings.Contains(t.Text, "\n")) {
			break
		}
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if isContinuationOperator(t) {
			break
		}
		w += len(t.Text)
		if t.Text == "," {
			break
		}
	}
	return w
}

// forHeaderGluedKeyword reports whether the member-access colon at
// tokens[i] is really a :FOR header keyword glued to its operand: inside a
// :FOR header, a colon directly followed by STEP (after :TO) or TO (before
// :TO) that is in turn followed by an operand on the same line.
func (s *formatState) forHeaderGluedKeyword(tokens []lexer.Token, i int) bool {
	if i+1 >= len(tokens) || tokens[i+1].Type != lexer.TokenIdentifier {
		return false
	}
	if !forKeywordDueAt(tokens, i-1, tokens[i+1].Text) {
		return false
	}
	next := nextSignificantOnLine(tokens, i+1)
	if next == nil {
		return false
	}
	if next.Type == lexer.TokenKeyword && strings.HasPrefix(next.Text, ":") {
		return false
	}
	switch next.Text {
	case ";", "(", ")", ",", ":", "[", "]":
		return false
	}
	return true
}

// forKeywordDueAt mirrors lexer.forKeywordDue: reports whether word ("TO" or
// "STEP") at or right after tokens[k] is still due in the enclosing :FOR head.
func forKeywordDueAt(tokens []lexer.Token, k int, word string) bool {
	upper := strings.ToUpper(word)
	if upper != "TO" && upper != "STEP" {
		return false
	}
	to, step := false, false
	for ; k >= 0 && k < len(tokens) && tokens[k].Text != ";"; k-- {
		t := tokens[k]
		if t.Type != lexer.TokenKeyword {
			continue
		}
		switch strings.ToUpper(t.Text) {
		case ":TO":
			if upper == "TO" {
				return false
			}
			to = true
		case ":STEP":
			if upper == "STEP" {
				return false
			}
			step = true
		case ":FOR":
			if upper == "TO" {
				return !to
			}
			return to && !step
		}
	}
	return false
}

// nextSignificantOnLine returns the first code token after tokens[i] on
// the same line, or nil.
func nextSignificantOnLine(tokens []lexer.Token, i int) *lexer.Token {
	for j := i + 1; j < len(tokens); j++ {
		t := tokens[j]
		if t.Type == lexer.TokenEOF || (t.Type == lexer.TokenWhitespace && strings.Contains(t.Text, "\n")) {
			return nil
		}
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			return &tokens[j]
		}
	}
	return nil
}

// keywordInExpression reports whether the keyword being formatted follows
// an opening delimiter, a comma or an operator — an operand position, not
// the start of a statement.
func (s *formatState) keywordInExpression() bool {
	last := s.lastNonWSToken
	return isOpenParen(last) || last.Text == "," || last.Text == ":=" || isOperator(last)
}

// sqlOptsFor returns the SQL engine options for an SSL format: the SQL
// engine measures the SSL indent it sits at with the SSL tab width.
func sqlOptsFor(opts FormattingOptions) SQLFormattingOptions {
	sql := opts.SQL
	sql.TabWidth = opts.IndentSize
	return sql
}

func (s *formatState) updateForKeyword(token lexer.Token) {
	if token.Type != lexer.TokenKeyword {
		return
	}

	normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))

	// Handle block end keywords - dedent before.
	// If we're in an :ERROR handler, the scope-based handler ends too,
	// so we need an extra dedent to close it.
	// Only the block end that closes the block holding the :ERROR —
	// reached at the handler body's own depth — ends the handler; a closer
	// of a block nested in the handler body does not (issue #326).
	// :ENDFOR is not SSL (endfor_invalid reports it), but the validator
	// pairs it with its :FOR; indenting it as a closer keeps the rest of
	// the file at its depth instead of one level too deep (issue #326).
	if constants.IsBlockEndKeyword(normalized) || normalized == "ENDFOR" {
		if s.inErrorHandler && s.indent == s.errorBodyIndent {
			s.indent--
			s.inErrorHandler = false
		}
		s.indent--
		if s.indent < 0 {
			s.indent = 0
		}
	}

	// Handle middle keywords (ELSE, CASE, CATCH, etc.) - dedent before
	// They will re-indent in finalizeToken if they're in BlockStartKeywords
	// Note: EXITCASE is NOT in BlockMiddleKeywords — it stays at content level
	// like a break statement, causing no indent change at all.
	if constants.IsBlockMiddleKeyword(normalized) {
		s.indent--
		if s.indent < 0 {
			s.indent = 0
		}
	}

	switch normalized {
	case "PROCEDURE":
		// Any top-level unit boundary — :ENDPROC; or :ENDREGION; followed by
		// :PROCEDURE or :REGION — is normalized; mixed pairs used to be
		// left unseparated (issue #255; schema blank_lines.before_procedure
		// and before_region are both 1).
		// A top-level :PROCEDURE after any other code — script-level
		// statements, a class header — is a unit boundary too (schema
		// blank_lines.before_procedure: 1, issue #326); at the start of
		// the file normalizeProcBoundary finds nothing above and adds no
		// line.
		if s.afterEndProc || s.afterEndRegion || (!s.inProcedure && s.indent == 0) {
			s.normalizeProcBoundary()
		}
		s.inProcedure = true
		s.afterEndProc = false
		s.afterEndRegion = false
	case "ENDPROC":
		s.inProcedure = false
		s.afterEndProc = true
	case "REGION":
		// Likewise a top-level :REGION (schema blank_lines.before_region).
		if s.afterEndRegion || s.afterEndProc || (!s.inProcedure && s.indent == 0) {
			s.normalizeProcBoundary()
		}
		s.afterEndRegion = false
		s.afterEndProc = false
	case "ENDREGION":
		s.afterEndRegion = true
	case "ERROR":
		// :ERROR is scope-based (no explicit closer). Indent its body —
		// unless it sits inside an expression (`LimsString(:ERROR)`),
		// which is not a handler marker (unexpected_token reports it;
		// issue #328).
		if s.keywordInExpression() {
			break
		}
		s.inErrorHandler = true
		s.afterEndProc = false
		s.afterEndRegion = false
	case "RESUME":
		// :RESUME is a middle keyword within :ERROR — dedent before, indent after.
		if s.inErrorHandler {
			s.indent--
			if s.indent < 0 {
				s.indent = 0
			}
		}
		s.afterEndProc = false
		s.afterEndRegion = false
	default:
		s.afterEndProc = false
		s.afterEndRegion = false
	}
}

// normalizeProcBoundary rewrites the blank-line run between the previous
// :ENDPROC;/:ENDREGION; and the upcoming :PROCEDURE/:REGION keyword so that
// exactly BlankLinesBetweenProcs blank lines separate them (issue #33). The
// count is normalized, not additive: blank lines surviving from the source
// are replaced, never stacked on. When a standalone comment block is attached
// to the upcoming keyword (no blank line between the comments and the
// keyword), the blank lines are placed above the comment block so
// documentation stays with the procedure it documents. A setting of 0
// disables normalization entirely.
func (s *formatState) normalizeProcBoundary() {
	n := s.opts.BlankLinesBetweenProcs
	if n <= 0 {
		return
	}

	// A glued boundary with no separator (":ENDPROC:PROCEDURE") becomes a
	// line end here, so it takes the semicolon a source newline would have
	// given it — otherwise the next pass adds it (issue #256, found by
	// FuzzFormat).
	if !s.pendingStatementBreak && !s.lineStart && s.terminates(s.tokens, s.tokenIndex-1) {
		// Drop the separator space already written (`:ENDPROC :PROCEDURE`).
		built := strings.TrimRight(s.builder.String(), " \t")
		s.builder.Reset()
		s.builder.WriteString(built)
		s.builder.WriteString(";")
		if s.commentBlockStart > len(built) {
			s.commentBlockStart = len(built)
		}
	}

	// Complete a pending statement line (e.g. mashed ":ENDPROC;:PROCEDURE")
	// so the boundary sits after a finished line.
	if s.pendingStatementBreak {
		if s.pendingComment != nil {
			s.builder.WriteString("  ")
			s.builder.WriteString(s.pendingComment.Text)
			s.pendingComment = nil
		}
		s.builder.WriteString("\n")
		s.pendingStatementBreak = false
	}

	built := s.builder.String()
	insertPos := len(built)
	if s.commentBlockStart >= 0 && s.commentBlockStart <= insertPos {
		insertPos = s.commentBlockStart
	}
	head, tail := built[:insertPos], built[insertPos:]
	trimmed := strings.TrimRight(head, "\n")
	if trimmed == "" {
		return
	}

	rebuilt := trimmed + "\n" + strings.Repeat("\n", n) + tail
	if rebuilt != built {
		s.builder.Reset()
		s.builder.WriteString(rebuilt)
		if s.commentBlockStart >= 0 {
			s.commentBlockStart += len(rebuilt) - len(built)
		}
	}
	if strings.HasSuffix(rebuilt, "\n") {
		s.lineStart = true
		s.currentLineLen = 0
		// As after a source newline: an unclosed delimiter continues
		// (issue #256, found by FuzzFormat).
		if s.parenDepth > 0 {
			s.continuationIndent = 1
		} else {
			s.continuationIndent = 0
		}
	}
}

// closeStatementDelims forgets every bracket still open at a statement's
// ';'. The ';' ends the statement whether or not its brackets balance, so
// the lines after it are other statements and keep their own indentation;
// without this one bracket left open pushed the rest of the file in under
// it (issue #375). A ';' inside a string, comment or code block is part of
// that token and never reaches here.
func (s *formatState) closeStatementDelims() {
	s.parenDepth = 0
	s.delims = s.delims[:0]
	s.inSQLFunction = false
	s.sqlFunctionParenDepth = 0
}

func (s *formatState) updateParenDepth(token lexer.Token) {
	if isOpenParen(token) {
		s.parenDepth++
		return
	}
	if isCloseParen(token) {
		s.parenDepth--
		if s.parenDepth < 0 {
			s.parenDepth = 0
		}
	}
}

func (s *formatState) writeIndentIfNeeded(token lexer.Token) {
	// Standalone comments are indented like statements at the enclosing
	// block depth (issue #36); only the first line of a multi-line comment
	// is indented — its interior lines are part of the token text and stay
	// verbatim.
	if s.lineStart && s.prevToken.Type == lexer.TokenRegionBody {
		// The indentation before `:ENDREGION` is the body's (the SSL
		// runner's GetRegion returns it), so it is written as it stands:
		// the lexer leaves it in the body token.
		s.lineStart = false
	}
	if s.lineStart && token.Type != lexer.TokenWhitespace {
		// Issues #86/#89: every expression continuation — inside an open
		// delimiter, starting with a binary operator, or following a line
		// that ended in ':=' or a binary operator — sits exactly one level
		// past the line that opened the statement (lexical, not block
		// depth: an :IF has already incremented s.indent for its body, but
		// its condition's continuation belongs one past the :IF line).
		// A trailing comma also continues the statement — declaration
		// lists (`:DECLARE a, b, ⏎ c;`) have no delimiters, so without
		// this the wrap engine's +1 fragment flattened to block indent on
		// the second pass and oscillated (issue #218).
		isContinuation := s.continuationIndent > 0 ||
			isContinuationOperator(token) ||
			token.Text == "," || // a comma-led line continues its list (issue #326)
			(isMemberAccessColon(token) && s.colonHasReceiver()) ||
			s.lastNonWSToken.Text == ":=" ||
			s.lastNonWSToken.Text == "," ||
			isContinuationOperator(s.lastNonWSToken) ||
			(awaitsOperand(s.lastNonWSToken) && token.Type != lexer.TokenKeyword)
		s.declPending = false
		for k := range s.delims {
			s.delims[k].pending = false // an item on a later line aligns nothing
		}
		// Inside a bracket whose first item shares its line, a
		// continuation line aligns with that item; a closing delimiter
		// leading the line returns to the opening line's indentation
		// (brackets show their structure by alignment).
		// A bracket that ends its line hangs: its items sit one level past
		// the line it opened on (fmt.indent_style).
		if n := len(s.delims); isContinuation && n > 0 {
			top := s.delims[n-1]
			switch {
			case isCloseParen(token):
				s.writeLinePrefix(top.prefix)
			case top.align >= 0:
				s.writeLinePrefix(top.alignFrom + strings.Repeat(" ", top.align))
			default:
				s.writeLinePrefix(hangFrom(top.prefix, s.opts))
			}
			return
		}
		if isContinuation && s.declListAlign > 0 {
			// A hanging line of a wrapped declaration list aligns with the
			// list's first item: the statement's indent, then spaces
			// (style guide wrapped_list_alignment, ssl-style-guide#120).
			s.writeLinePrefix(indentString(s.lastLineIndent, s.opts) + strings.Repeat(" ", s.declListAlign))
			return
		}
		var totalIndent int
		if isContinuation {
			totalIndent = s.lastLineIndent + 1
			// A closing paren/bracket leading the line aligns with the
			// statement line instead.
			if isCloseParen(token) {
				totalIndent--
			}
		} else {
			totalIndent = s.indent
			s.lastLineIndent = totalIndent
			s.declListAlign = 0
		}
		s.currentLineLen = writeIndentLen(s.builder, totalIndent, s.opts)
		s.linePrefix = indentString(totalIndent, s.opts)
		s.lineIndent = s.linePrefix
		if !isContinuation {
			s.stmtIndentWidth = s.currentLineLen
		}
		s.lineStart = false
	}
}

// writeLinePrefix writes an explicit indentation string at the start of a
// line and records it.
func (s *formatState) writeLinePrefix(prefix string) {
	s.builder.WriteString(prefix)
	s.currentLineLen = visualWidth(prefix, s.opts)
	s.linePrefix = prefix
	s.lineIndent = prefix
	s.lineStart = false
}

// writeAsWritten writes a token's text unchanged and counts the columns it
// takes. After text that spans lines the output stands on the text's last
// line, so the column is that line's width and its indentation the white
// space it starts with: a bracket opened further along that line aligns
// its items with the first one there (fmt.indent_style). Counting the
// whole token as one line put the column past the alignment cap, or the
// items to the right of the one they belong under.
func (s *formatState) writeAsWritten(text string) {
	s.builder.WriteString(text)
	idx := strings.LastIndex(text, "\n")
	if idx < 0 {
		s.currentLineLen += len(text)
		return
	}
	s.currentLineLen = visualWidth(text[idx+1:], s.opts)
	s.lineIndent = leadingIndentString(text[idx+1:])
}

// noteDelimStart records where an open delimiter's first item sits, called
// for each written token before it is written.
func (s *formatState) noteDelimStart(token lexer.Token) {
	n := len(s.delims)
	if n == 0 || !s.delims[n-1].pending || token.Type == lexer.TokenComment {
		return
	}
	s.delims[n-1].pending = false
	if off := s.currentLineLen - visualWidth(s.delims[n-1].alignFrom, s.opts); !isCloseParen(token) && off >= 0 && off <= alignCap(s.opts) {
		s.delims[n-1].align = off
	}
}

// alignCap is the deepest a bracket's first item may sit past its line's
// indentation and still be aligned to: half the line limit. Deeper, the
// bracket hangs instead, or nested expressions march off to the right.
func alignCap(opts FormattingOptions) int {
	if opts.alignCap > 0 {
		return opts.alignCap
	}
	if opts.MaxLineLength > 0 {
		return opts.MaxLineLength / 2
	}
	return 45
}

// hangFrom is the indentation one level past prefix. After alignment
// spaces it steps in by spaces, so a tab never follows a space.
func hangFrom(prefix string, opts FormattingOptions) string {
	if strings.ContainsRune(prefix, ' ') {
		return prefix + strings.Repeat(" ", opts.IndentSize)
	}
	return prefix + indentString(1, opts)
}

// indentString returns the indentation for level in the configured style.
func indentString(level int, opts FormattingOptions) string {
	if level <= 0 {
		return ""
	}
	if opts.IndentStyle == "space" {
		return strings.Repeat(" ", opts.IndentSize*level)
	}
	return strings.Repeat("\t", level)
}

// noteDeclListStart records where a declaration list's first item sits,
// called for each written token before it is written. Only an item on the
// keyword's own line fixes the column; a list that starts on the next line
// (`:DECLARE ⏎ a, b;`) has nothing to align with and keeps the ordinary
// one-level continuation indent.
func (s *formatState) noteDeclListStart(token lexer.Token) {
	if !s.declPending {
		return
	}
	s.declPending = false
	if token.Type != lexer.TokenComment {
		s.declListAlign = s.currentLineLen - s.stmtIndentWidth
	}
}

// declListKeywords open a comma-separated declaration list whose wrapped
// lines align under the first item (wrapped_list_alignment).
var declListKeywords = map[string]bool{
	"DECLARE": true, "PARAMETERS": true, "PUBLIC": true,
}

// isDeclListKeyword reports whether tok is a colon-prefixed declaration-list
// keyword.
func isDeclListKeyword(tok lexer.Token) bool {
	return tok.Type == lexer.TokenKeyword && strings.HasPrefix(tok.Text, ":") &&
		declListKeywords[strings.ToUpper(strings.TrimPrefix(tok.Text, ":"))]
}

func (s *formatState) flushPendingStatementBreak(token lexer.Token) {
	if !s.pendingStatementBreak || token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment {
		return
	}
	// An empty statement — a stray ';' after a ';' — stays on its
	// statement's line (`:IF .T.;;`); breaking before each one turned a
	// typo into lines holding a lone ';' (issue #326).
	if token.Text == ";" && s.lastNonWSToken.Text == ";" {
		return
	}
	// `:REGION R;:ENDREGION;` has an empty body; a line break between
	// would be its body (GetRegion returns a tab where it returned "",
	// the SSL runner). So has `:BEGININLINECODE I;:ENDINLINECODE;`, the
	// name on a line of its own too.
	if i := s.tokenIndex; i >= 2 && (strings.EqualFold(token.Text, ":ENDREGION") || strings.EqualFold(token.Text, ":ENDINLINECODE")) && s.tokens[i-1].Text == ";" {
		for j := i - 2; j >= 0 && s.tokens[j].Text != ";"; j-- {
			if strings.EqualFold(s.tokens[j].Text, ":REGION") || strings.EqualFold(s.tokens[j].Text, ":BEGININLINECODE") {
				s.pendingStatementBreak = false
				return
			}
		}
	}

	if s.pendingComment != nil {
		s.builder.WriteString("  ")
		s.builder.WriteString(s.pendingComment.Text)
		s.pendingComment = nil
	}

	s.builder.WriteString("\n")
	s.lineStart = true
	s.currentLineLen = 0
	s.pendingStatementBreak = false
	// Mirror the source-newline path: the next pass sees a real newline
	// here and indents an unclosed delimiter's continuation (issue #256,
	// found by FuzzFormat).
	if s.parenDepth > 0 {
		s.continuationIndent = 1
	} else {
		s.continuationIndent = 0
	}
}

func (s *formatState) handleWhitespace(token lexer.Token, tokens []lexer.Token, index int) bool {
	if token.Type != lexer.TokenWhitespace {
		return false
	}

	// The name of a `:LABEL` is the text after the colon as written,
	// spaces and tabs included, and Branch() matches it exactly: the SSL
	// runner fails `Branch("LABEL  SKIP")` once `:LABEL  SKIP;` is written
	// with one space ("Bad label content"). Line breaks in it, and space
	// before its `;`, are kept too: `:LABEL⏎SKIP;` indented no longer
	// matched its Branch(), and `:LABEL SKIP ;`, which fails to compile,
	// ran once the space was dropped.
	if index+1 < len(tokens) && (s.inLabel && !(tokens[index+1].Type == lexer.TokenKeyword && strings.HasPrefix(tokens[index+1].Text, ":")) ||
		s.inBlockHead && tokens[index+1].Type == lexer.TokenComment) {
		s.builder.WriteString(token.Text)
		if nl := strings.LastIndex(token.Text, "\n"); nl >= 0 {
			s.currentLineLen = len(token.Text) - nl - 1
		} else {
			s.currentLineLen += len(token.Text)
		}
		s.prevToken = token
		return true
	}

	if s.pendingStatementBreak && !strings.Contains(token.Text, "\n") {
		s.prevToken = token
		return true
	}

	// A split SQL-string assignment rejoins (fmt.sql_in_strings, issue
	// #140): a single line break between ':=' and a detected SQL string, or
	// between that string and its terminating ';', is treated as a plain
	// space so the statement converges on the canonical layout (inline when
	// it fits, rule F when it doesn't) instead of preserving whatever split
	// the source happened to have. Blank-line runs and lines carrying an
	// end-of-line comment are left alone.
	if strings.Count(token.Text, "\n") == 1 && s.pendingComment == nil &&
		s.shouldJoinSQLStringBreak(tokens, index) {
		token.Text = " "
	}

	if strings.Contains(token.Text, "\n") {
		if s.terminates(tokens, index) {
			s.builder.WriteString(";")
			s.currentLineLen++
		}

		// Write any pending end-of-line comment before the newline
		if s.pendingComment != nil {
			s.builder.WriteString("  ") // Two spaces before comment
			s.builder.WriteString(s.pendingComment.Text)
			s.pendingComment = nil
		}

		// Source blank-line runs are preserved as written (issue #37); when
		// ssl.format.maxConsecutiveBlankLines is > 0, the post-format pass
		// caps them afterwards.
		newlineCount := strings.Count(token.Text, "\n")
		for j := 0; j < newlineCount; j++ {
			s.builder.WriteString("\n")
		}
		if newlineCount >= 2 {
			// A blank line detaches any preceding standalone comment run.
			s.commentBlockStart = -1
		}
		s.lineStart = true
		s.currentLineLen = 0
		s.pendingStatementBreak = false

		// Set continuation indent for lines inside parentheses.
		// Schema specifies continuation_indent: 1 (fixed, not proportional to depth).
		if s.parenDepth > 0 {
			s.continuationIndent = 1
		} else {
			s.continuationIndent = 0
		}
	} else if !s.lineStart {
		// Unary operators attach to their operand (fmt.operator_spacing):
		// a source space after `!`, a unary sign or a prefix `++`/`--`,
		// or before a postfix `++`/`--`, is dropped (issue #326).
		if next := findNextNonWS(tokens, index); next != nil && s.attachesUnary(*next) {
			s.prevToken = token
			return true
		}
		// Suppress space before ( in function calls: "MyFunc (" -> "MyFunc("
		if s.lastNonWSToken.Type == lexer.TokenIdentifier {
			if next := findNextNonWS(tokens, index); next != nil && next.Text == "(" {
				s.prevToken = token
				return true
			}
		}
		// Suppress space around : in member access: "obj : prop" -> "obj:prop"
		// (colon as TokenPunctuation is member access; := is TokenOperator, :IF is TokenKeyword)
		// Keep the space when the next token starts with `=`: `: =` glued
		// re-lexes as `:=` (issue #256, found by FuzzFormat).
		if isMemberAccessColon(s.lastNonWSToken) && !s.orphanColon {
			if next := findNextNonWS(tokens, index); next == nil ||
				(!strings.HasPrefix(next.Text, "=") && !s.colonSpaceRelexesAsKeyword(*next)) {
				s.prevToken = token
				return true
			}
		}
		// Also suppress before : when preceded by a member-access receiver (chained access)
		if s.colonHasReceiver() {
			if next := findNextNonWS(tokens, index); next != nil && next.Text == ":" && next.Type == lexer.TokenPunctuation {
				s.prevToken = token
				return true
			}
		}
		// Suppress space after opening delimiters: "( x" -> "(x", "{ x" -> "{x"
		if isOpenParen(s.lastNonWSToken) {
			s.prevToken = token
			return true
		}
		// Suppress space before closing delimiters: "x )" -> "x)", "x }" -> "x}"
		if next := findNextNonWS(tokens, index); next != nil && isCloseParen(*next) {
			s.prevToken = token
			return true
		}
		// Suppress trailing space at end of input: the EOF semicolon
		// insertion (issue #38) would otherwise land after it ("x ;"), and
		// the next pass collapses that to "x;" — not idempotent (A6).
		if next := findNextNonWS(tokens, index); next == nil || next.Type == lexer.TokenEOF {
			s.prevToken = token
			return true
		}
		// Suppress space before semicolons: "x ;" -> "x;"
		if next := findNextNonWS(tokens, index); next != nil && next.Text == ";" {
			s.prevToken = token
			return true
		}
		// Suppress space before commas when comma spacing is managed:
		// "x ," -> "x," (issue #35)
		if s.opts.CommaSpacing {
			if next := findNextNonWS(tokens, index); next != nil && next.Text == "," {
				s.prevToken = token
				return true
			}
		}
		// Suppress space before a same-line single-line comment: the
		// pending-EOL-comment flush writes the canonical two-space
		// separator itself, so source whitespace here compounded into a
		// third space on the next pass (issue #218).
		if next := findNextNonWS(tokens, index); next != nil &&
			next.Type == lexer.TokenComment && isSingleLineComment(next.Text) {
			s.prevToken = token
			return true
		}
		s.builder.WriteString(" ")
		s.currentLineLen++
	}

	s.prevToken = token
	return true
}

// gluedBefore reports whether a colon keyword follows code on its line
// with no space between them.
func (s *formatState) gluedBefore(kw lexer.Token) bool {
	p := s.prevToken
	// A region's body is GetRegion's value up to its `:ENDREGION`: a space
	// written between, after the body or after an empty one's `;`, would
	// be body text (the SSL runner).
	if p.Type == lexer.TokenRegionBody || p.Text == ";" && (strings.EqualFold(kw.Text, ":ENDREGION") || strings.EqualFold(kw.Text, ":ENDINLINECODE")) {
		return false
	}
	return !s.lineStart && !s.lineHasOnlyIndent() && p.Type != 0 &&
		p.Type != lexer.TokenWhitespace && !isOpenParen(p) && p.Line == kw.Line
}

// gluedAfter reports whether the colon keyword at tokens[i] is directly
// followed by an operand on its line — anything but whitespace, ';', a
// closing delimiter or a comma.
func gluedAfter(tokens []lexer.Token, i int) bool {
	if i+1 >= len(tokens) {
		return false
	}
	n := tokens[i+1]
	// A dot after the keyword is part of the directive to SSL (`:IF.T.`,
	// diag.glued_logical_operator): a space there would make code that
	// runs of code that fails.
	return n.Type != lexer.TokenWhitespace && n.Type != lexer.TokenEOF &&
		n.Type != lexer.TokenComment && n.Text != ";" && n.Text != "," && !isCloseParen(n) &&
		!strings.HasPrefix(n.Text, ".")
}

// attachesUnary reports whether the source space between the last code
// token and next separates a unary operator from its operand, so it is
// dropped. The space stays wherever gluing would re-lex as a different
// token (`! =` -> `!=`, `- -5` -> `--5`).
func (s *formatState) attachesUnary(next lexer.Token) bool {
	if !s.opts.OperatorSpacing || next.Type == lexer.TokenComment || next.Type == lexer.TokenEOF {
		return false
	}
	last, before := s.lastNonWSToken, s.beforeLastNonWS
	operandEnd := func(t lexer.Token) bool {
		return t.Type == lexer.TokenIdentifier || t.Text == ")" || t.Text == "]"
	}
	beforeIdx := previousSignificantTokenIndex(s.tokens, s.lastNonWSIndex-1)
	switch {
	case (next.Text == "++" || next.Text == "--") && (operandEnd(last) || endsDottedOperandAt(s.tokens, s.lastNonWSIndex)):
		return true // postfix: `nA ++` -> `nA++`, `a.v2 ++` -> `a.v2++`
	case last.Type == lexer.TokenOperator && last.Text == "!":
		return !strings.HasPrefix(next.Text, "=")
	case (last.Text == "-" || last.Text == "+") && before.Type != 0 &&
		before.Line == last.Line && isUnaryContext(before, false) &&
		!isPostfixIncDecAt(s.tokens, beforeIdx) &&
		// A value keyword (NIL, .T.) is an operand: the sign after it is binary.
		!(before.Type == lexer.TokenKeyword && !strings.HasPrefix(before.Text, ":")):
		return !strings.ContainsAny(next.Text[:1], "+-=")
	case (last.Text == "++" || last.Text == "--") && !(operandEnd(before) || endsDottedOperandAt(s.tokens, beforeIdx)):
		return !strings.ContainsAny(next.Text[:1], "+-=") // prefix: `++ nA`
	}
	return false
}

// shouldJoinSQLStringBreak reports whether a newline whitespace token sits at
// one of the two seams of a split SQL-string assignment (issue #140):
// directly after ':=' with a string read as SQL next, or directly after
// that string with its ';' next. What is read as SQL is what
// writeTokenWithSQLFormatting reads as SQL (readsAsSQL).
func (s *formatState) shouldJoinSQLStringBreak(tokens []lexer.Token, index int) bool {
	next := index + 1
	for next < len(tokens) && tokens[next].Type == lexer.TokenWhitespace {
		next++
	}
	if next >= len(tokens) {
		return false
	}
	if s.lastNonWSToken.Type == lexer.TokenOperator && s.lastNonWSToken.Text == ":=" &&
		tokens[next].Type == lexer.TokenString {
		return s.readsAsSQL(next)
	}
	if s.lastNonWSToken.Type == lexer.TokenString &&
		tokens[next].Type == lexer.TokenPunctuation && tokens[next].Text == ";" {
		return s.readsAsSQL(s.lastNonWSIndex)
	}
	return false
}

// colonHasReceiver reports whether a `:` punctuation token written next
// follows something that can end a member-access receiver (an identifier,
// `)` or `]`) — the lexer's own test for member access versus a keyword.
// Without a receiver, removing the space after the colon (`: a` -> `:a`)
// or giving it continuation indent makes the next pass lex a keyword
// instead, and the two passes disagree (issue #256, found by FuzzFormat).
// endsDottedOperandAt reports whether tokens[i] ends a dotted variable name
// (`a.b`, `a.v2`, `a.sub_1`) — either a dot-prefixed piece or an adjacent
// integer TokenNumber immediately after one.
func endsDottedOperandAt(tokens []lexer.Token, i int) bool {
	if i < 0 || i >= len(tokens) {
		return false
	}
	t := tokens[i]
	if isDottedNamePiece(t) {
		return true
	}
	return i > 0 && t.Type == lexer.TokenNumber && !strings.ContainsAny(t.Text, ".eE") &&
		tokens[i-1].Offset+tokens[i-1].RuneLen() == t.Offset &&
		isDottedNamePiece(tokens[i-1])
}

// isPostfixIncDecAt reports whether tokens[idx] is a postfix `++` or `--`
// (immediately following an operand token, including dotted names like `a.b`,
// `a.v2`), so a following `+`/`-` is binary rather than unary.
func isPostfixIncDecAt(tokens []lexer.Token, idx int) bool {
	if idx < 0 || idx >= len(tokens) {
		return false
	}
	t := tokens[idx]
	if t.Text != "++" && t.Text != "--" {
		return false
	}
	bi := previousSignificantTokenIndex(tokens, idx-1)
	if bi < 0 {
		return false
	}
	b := tokens[bi]
	return b.Type == lexer.TokenIdentifier || b.Text == ")" || b.Text == "]" || endsDottedOperandAt(tokens, bi)
}

// colonSpaceRelexesAsKeyword reports whether dropping the space between a
// member-access `:` and next would cause the lexer to re-lex `:next` as a
// TokenKeyword on the next pass (`o : LABEL`, `:FOR i := 1 :TO a.v2 : Step`,
// `:FOR i := a.v2 : To :TO 5`, or a keyword member after a newline colon).
func (s *formatState) colonSpaceRelexesAsKeyword(next lexer.Token) bool {
	if next.Type != lexer.TokenIdentifier {
		return false
	}
	if strings.HasPrefix(next.Text, "LABEL") {
		return true
	}
	if forKeywordDueAt(s.tokens, s.lastNonWSIndex-1, next.Text) {
		return true
	}
	if s.beforeLastNonWS.Line != s.lastNonWSToken.Line || s.beforeLastNonWS.Type == lexer.TokenComment {
		upper := strings.ToUpper(next.Text)
		return constants.IsKeyword(upper) || upper == "ENDFOR" || strings.HasPrefix(upper, "LABEL")
	}
	return false
}

func (s *formatState) colonHasReceiver() bool {
	t := s.lastNonWSToken
	if t.Type == lexer.TokenIdentifier ||
		(t.Type == lexer.TokenPunctuation && (t.Text == ")" || t.Text == "]")) ||
		isDottedNamePiece(t) {
		return true
	}
	return t.Type == lexer.TokenNumber && !strings.ContainsAny(t.Text, ".eE") &&
		s.lastNonWSIndex > 0 && s.lastNonWSIndex < len(s.tokens) &&
		s.tokens[s.lastNonWSIndex-1].Offset+s.tokens[s.lastNonWSIndex-1].RuneLen() == t.Offset &&
		isDottedNamePiece(s.tokens[s.lastNonWSIndex-1])
}

// lineHasOnlyIndent reports whether the output line being built holds
// nothing but indentation so far.
func (s *formatState) lineHasOnlyIndent() bool {
	built := s.builder.String()
	tail := built[strings.LastIndex(built, "\n")+1:]
	return strings.TrimLeft(tail, " \t") == ""
}

// findNextNonWS returns the next non-whitespace token starting from startIdx+1, or nil.
func findNextNonWS(tokens []lexer.Token, startIdx int) *lexer.Token {
	for i := startIdx + 1; i < len(tokens); i++ {
		if tokens[i].Type != lexer.TokenWhitespace {
			return &tokens[i]
		}
	}
	return nil
}

func (s *formatState) writeOperatorOrComma(token lexer.Token, tokens []lexer.Token, index int) bool {
	if gluedLogicalOperator(tokens, index) || exponentSign(tokens, index) {
		// SSL reads no operator here (diag.glued_logical_operator, and the
		// sign of `1e-6`): a space on either side would change the code.
		// The text is kept as written; the source whitespace after it, if
		// any, is the whitespace handler's.
		s.builder.WriteString(token.Text)
		s.currentLineLen += len(token.Text)
		return true
	}
	if s.opts.OperatorSpacing && isOperator(token) {
		// Detect unary minus/plus: no space between operator and operand
		// when preceded by another operator, open paren, comma, assignment, or at line start
		// (except after postfix ++/--, which ends an operand).
		if (token.Text == "-" || token.Text == "+") && isUnaryContext(s.lastNonWSToken, s.lineStart) && !isPostfixIncDecAt(tokens, s.lastNonWSIndex) {
			s.builder.WriteString(token.Text)
			s.currentLineLen += len(token.Text)
			return true
		}
		// Issue #88: an operator directly after another operator (glued
		// input like `:=.not.` or `**=` lexed as `**` `=`) already has the
		// previous operator's trailing space — adding a leading one printed
		// a double space.
		// A comment ends the line's content, so an operator glued to one
		// gets no leading space here. The same token reached on the next
		// pass has source whitespace before it and goes through the
		// whitespace handler, which emits indentation instead — the two
		// paths must agree or the forms oscillate between passes, the
		// same failure issue #218 fixed for commas. The shape that hits
		// this is an orphan `*/` after a comment SSL already terminated
		// at its `;` (`/* note;*/`), which lexes as `*` then `/`
		// (issue #249).
		// A comma glued to the operator (`,#`) already wrote its trailing
		// space under CommaSpacing, for the same reason (issue #256, found
		// by FuzzFormat).
		gluedComma := s.opts.CommaSpacing && s.prevToken.Text == ","
		// Nor after a member-access colon (`:#`): the whitespace handler
		// drops the space after `:`, so adding one here oscillated.
		// Nor does an operator that opens a line after a statement break
		// (`;#` splits to two lines): only indentation precedes it.
		if !s.lineStart && !s.lineHasOnlyIndent() && s.prevToken.Type != lexer.TokenWhitespace &&
			s.prevToken.Type != lexer.TokenOperator && !gluedComma &&
			s.prevToken.Type != lexer.TokenComment && !isOpenParen(s.prevToken) &&
			!(isMemberAccessColon(s.prevToken) && !s.orphanColon) {
			s.builder.WriteString(" ")
			s.currentLineLen++
		}
		opText := canonicalDotOperator(token.Text)
		s.builder.WriteString(opText)
		s.currentLineLen += len(opText)
		if index+1 < len(tokens) {
			next := tokens[index+1]
			// No space before a comma either when the whitespace handler
			// would drop it (issue #256, found by FuzzFormat).
			// The invalid `===` / `!==` lex as `==`/`!=` then `=`; spacing
			// them apart turns invalid_operator_sequence's one operator
			// into two and adds an unexpected_token error, so a glued pair
			// stays glued (issue #326).
			gluedStrictEquals := (token.Text == "==" || token.Text == "!=") && next.Text == "="
			if next.Type != lexer.TokenWhitespace && !isCloseParen(next) && next.Text != ";" &&
				!(s.opts.CommaSpacing && next.Text == ",") && !trailingComment(tokens, index+1) &&
				next.Type != lexer.TokenEOF && !gluedStrictEquals {
				s.builder.WriteString(" ")
				s.currentLineLen++
			}
		}
		return true
	}

	if s.opts.CommaSpacing && token.Text == "," {
		s.builder.WriteString(",")
		s.currentLineLen++
		// Skipped parameters: adjacent commas get no space (e.g., DoProc("P", {a,,b}))
		if index+1 < len(tokens) && tokens[index+1].Text == "," {
			return true
		}
		if index+1 < len(tokens) {
			// No space before closing delimiters or ';' — the whitespace
			// handler suppresses these when source whitespace exists, so
			// the no-whitespace path must agree or the two forms oscillate
			// between passes (`,,)` <-> `,, )`, issue #218).
			// Nor before a same-line comment: the pending-EOL-comment flush
			// writes the canonical two-space separator itself, so a space
			// here became a third one that the next pass dropped (issue #258).
			next := tokens[index+1]
			if next.Type != lexer.TokenWhitespace && next.Type != lexer.TokenEOF &&
				next.Text != "," && !isCloseParen(next) && next.Text != ";" && !trailingComment(tokens, index+1) {
				s.builder.WriteString(" ")
				s.currentLineLen++
			}
		}
		return true
	}

	return false
}

// updateSQLFunctionState tracks whether the formatter is inside a known SQL
// function call and which argument position it is at. Must run for every
// token (including commas — issue #82: it used to run only for tokens the
// operator/comma writer didn't handle, so sqlArgCount never advanced).
// A like-named method of an object (`oLog:SQLExecute(…)`) is the object's
// own, and its argument is text (DECISIONS.md D10).
func (s *formatState) updateSQLFunctionState(tokens []lexer.Token, i int) {
	token := tokens[i]
	if token.Type == lexer.TokenIdentifier && !isMemberName(tokens, i) {
		upper := strings.ToUpper(token.Text)
		if SQLFunctions[upper] {
			s.inSQLFunction = true
			s.sqlFunctionParenDepth = s.parenDepth + 1
			s.sqlArgCount = 0
		}
	}

	if !s.inSQLFunction {
		return
	}
	switch {
	case token.Text == ")" && s.parenDepth < s.sqlFunctionParenDepth:
		// The call's own closing paren (parenDepth is already decremented).
		// Nested closers land at >= sqlFunctionParenDepth and must not end
		// the call early.
		s.inSQLFunction = false
		s.sqlFunctionParenDepth = 0
	case token.Text == "," && s.parenDepth == s.sqlFunctionParenDepth:
		s.sqlArgCount++
	}
}

// joinsTextTo reports whether the string being written is the left side of a
// concatenation that puts the next text directly after its last character.
// With `+` a string that already ends in whitespace separates the two; `-`
// trims trailing spaces first, so there the end is always open.
func (s *formatState) joinsTextTo(content string) bool {
	switch s.joinedWith(s.tokenIndex) {
	case "+":
		// A string whose last line is a `--` comment hides what is
		// joined after it: a line break before the quote would end the
		// comment and run that text (the SSL runner: 4 before, 0 after).
		return content == strings.TrimRightFunc(content, unicode.IsSpace) || endsInLineComment(content)
	case "-":
		return true
	}
	return false
}

// endsInLineComment reports whether SQL text ends inside a `--` comment,
// which runs to the line's end, its trailing white space included.
func endsInLineComment(content string) bool {
	tokens := NewSQLLexer(content).Tokenize()
	last := len(tokens) - 1
	return last >= 0 && tokens[last].Type == SQLTokenComment && strings.HasPrefix(tokens[last].Text, "--") &&
		!strings.ContainsAny(tokens[last].Text, "\r\n")
}

// joinedWith returns the operator that joins more text onto the string at
// tokens[i], `+` or `-`, or "".
func (s *formatState) joinedWith(i int) string {
	next := nextSignificantTokenIndex(s.tokens, i+1)
	if next < 0 || s.tokens[next].Type != lexer.TokenOperator {
		return ""
	}
	if op := s.tokens[next].Text; op == "+" || op == "-" {
		return op
	}
	return ""
}

// readsAsSQL reports whether the string at tokens[i] is laid out as SQL
// (fmt.sql_in_strings): it is the SQL argument of a SQL function, where the
// code says what it is, or detection is on and it has the shape of a
// statement. Either way it must be SQL that is safe to lay out again.
func (s *formatState) readsAsSQL(i int) bool {
	text := s.tokens[i].Text
	if len(text) < 2 {
		return false
	}
	content := text[1 : len(text)-1]
	switch {
	case s.inSQLFunction:
		// Only argument 0 of a SQL function is the SQL string; later
		// arguments (friendly names, LSearch default values) must never
		// be reformatted even when they look like SQL (issue #82).
		return s.sqlArgCount == 0 && IsReformattableSQLString(content)
	case s.sqlByUse[i]:
		// The value of a variable that is only ever a SQL function's SQL
		// argument: the code says what it is here too (A21).
		return IsReformattableSQLString(content)
	case s.opts.SQL.DetectSQLStrings:
		// Outside a SQL function the shape of the text is all there is to
		// go on, and a message can start with a SQL verb: the whole
		// statement has to read as one (feature.formatting A20).
		return IsReformattableSQLString(content) && HasSQLStatementShape(content, s.joinedWith(i) != "")
	}
	return false
}

func (s *formatState) writeTokenWithSQLFormatting(token lexer.Token) bool {
	if token.Type != lexer.TokenString {
		return false
	}

	content := token.Text
	if len(content) < 2 {
		s.builder.WriteString(token.Text)
		s.currentLineLen += len(token.Text)
		return true
	}

	quoteChar := content[0]
	innerContent := content[1 : len(content)-1]

	// A string is SQL where a SQL function takes it, or where detection
	// is asked for and the text has the shape of a statement. Being the
	// first argument of a SQL function is not enough on its own: the
	// argument could be an error message.
	if !s.readsAsSQL(s.tokenIndex) {
		return false
	}

	// Issue #64: don't reformat SQL that's already single-line and would
	// fit on the current line. Reformatting a short query like
	// `sX := "SELECT * FROM DUAL";` into a 5-line block breaks the
	// surrounding SSL syntax and is undesirable when the original already
	// fits. Only reflow when wrapping is genuinely necessary.
	if !strings.ContainsRune(innerContent, '\n') {
		// The code that follows on the line (`");`, further arguments)
		// counts too: a string that ends right at the limit used to stay
		// inline, and the line wrapper then broke the statement after
		// ':=' instead of the SQL being reflowed (issue #327).
		fits := s.opts.MaxLineLength <= 0 ||
			s.currentLineLen+len(token.Text)+trailingCodeWidth(s.tokens, s.tokenIndex) <= s.opts.MaxLineLength
		if fits {
			return false
		}
	}

	baseIndent := strings.Repeat("\t", s.indent)
	if s.opts.IndentStyle == "space" {
		baseIndent = strings.Repeat(" ", s.opts.IndentSize*s.indent)
	}

	formattedSQL := s.sqlFormatter.formatSQLInString(innerContent, quoteChar, baseIndent, s.joinsTextTo(innerContent))
	s.builder.WriteString(formattedSQL)
	// Rule E: after a multi-line SQL string, currentLineLen must reflect only
	// the *last* physical line of the output (typically just the closing
	// quote at baseIndent). Otherwise the next token's wrap logic sees a
	// huge length and forces a newline between the closing '"' and a
	// trailing ',' / remaining call args.
	// It is measured in columns, a tab as indentSize, like the indent
	// writeIndentLen counts; counting bytes made a range format, which
	// narrows its budget by its base indent in columns, disagree with a
	// full format on the next string's fit (issue #325 follow-up, found
	// by FuzzFormatRangeStable).
	if idx := strings.LastIndex(formattedSQL, "\n"); idx >= 0 {
		s.currentLineLen = visualWidth(formattedSQL[idx+1:], s.opts)
		s.linePrefix = leadingIndentString(formattedSQL[idx+1:])
		s.lineIndent = s.linePrefix
	} else {
		s.currentLineLen += len(formattedSQL)
	}
	return true
}

// indentAfterKeyword raises the depth for the body a keyword opens.
func (s *formatState) indentAfterKeyword(token lexer.Token) {
	if token.Type != lexer.TokenKeyword {
		return
	}
	s.prevKeyword = strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
	if constants.IsBlockStartKeyword(s.prevKeyword) {
		s.indent++
	}
	// :ERROR and :RESUME are scope-based — indent body after them
	if (s.prevKeyword == "ERROR" || s.prevKeyword == "RESUME") && !s.keywordInExpression() {
		s.indent++
		s.errorBodyIndent = s.indent
	}
}

// rangePlace is what a document shows about where the first statement of
// a range belongs. Lines are 1-based, 0 when there is none.
type rangePlace struct {
	// opener is the line above the range that opens the block the
	// statement stands in (`:IF`, `:ELSE`, `:PROCEDURE`), and levels how
	// many levels in from it the statement is written. For a statement
	// that closes or divides a block (`:ENDIF`, `:ELSE`) it is the line of
	// that block it pairs with, and levels is 0.
	opener, levels int
	// sibling is the nearest other statement of the same block outside the
	// range: the one above it, or else the one below.
	sibling int
	// outer is the line that opens the block the opener stands in.
	outer int
}

// depthAtLines replays the block structure of a document's tokens and
// returns where the code stands before the 1-based line start, the depth
// the first statement on line first or later is written at, and where the
// lines outside start..end show that statement to belong.
func depthAtLines(tokens []lexer.Token, start, first, end int) (at blockDepth, firstIndent int, place rangePlace) {
	type head struct{ line, depth int }
	s := newFormatState(FormattingOptions{})
	s.tokens = tokens
	started, found := false, false
	var heads []head
	for i, token := range tokens {
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment && (found || token.Line < first) {
			continue
		}
		if !started && token.Line >= start {
			at, started = s.blockDepth, true
		}
		before := s.indent
		s.tokenIndex = i
		s.updateForKeyword(token)
		if !found && token.Line >= first {
			found, firstIndent = true, s.indent
			steppedOut := s.indent < before
			for k := len(heads) - 1; k >= 0; k-- {
				if heads[k].depth < firstIndent || steppedOut && heads[k].depth == firstIndent {
					place.opener, place.levels = heads[k].line, firstIndent-heads[k].depth
					for o := k - 1; o >= 0; o-- {
						if heads[o].depth < heads[k].depth {
							place.outer = heads[o].line
							break
						}
					}
					break
				}
				if heads[k].depth == firstIndent && place.sibling == 0 {
					place.sibling = heads[k].line
				}
			}
			if place.opener == 0 || steppedOut {
				place.sibling = 0
			}
			if place.opener == 0 || steppedOut || place.sibling > 0 {
				return at, firstIndent, place
			}
		}
		// The first token of a line, after a `;` or at the top, starts a
		// statement there.
		if last := s.lastNonWSToken; token.Line > last.Line && (last.Text == ";" || last.Text == "") {
			switch {
			case token.Line < start:
				heads = append(heads, head{token.Line, s.indent})
			case found && token.Line > end && s.indent < firstIndent:
				return at, firstIndent, place // the block ends with no other statement
			case found && token.Line > end && s.indent == firstIndent:
				place.sibling = token.Line
				return at, firstIndent, place
			}
		}
		s.indentAfterKeyword(token)
		s.lastNonWSToken = token
	}
	if !started {
		at = s.blockDepth
	}
	if !found {
		firstIndent = s.indent
	}
	return at, firstIndent, place
}

func (s *formatState) finalizeToken(token lexer.Token) {
	s.indentAfterKeyword(token)

	if token.Text == ";" {
		s.pendingStatementBreak = true
		s.prevKeyword = ""
		s.declListAlign = 0
		s.closeStatementDelims()
	}

	switch {
	case isOpenParen(token):
		s.delims = append(s.delims, delimFrame{prefix: s.linePrefix, alignFrom: s.lineIndent, align: -1, pending: true})
	case isCloseParen(token) && len(s.delims) > 0:
		s.delims = s.delims[:len(s.delims)-1]
	}

	// A declaration keyword that began its line opens an alignable list.
	if isDeclListKeyword(token) && s.currentLineLen-len(token.Text) == s.stmtIndentWidth {
		s.declPending = true
	}

	// A statement following a standalone comment on the same source line
	// moves to its own line — code must not hide behind a comment
	// (one_statement_per_line, issue #101). End-of-line comments never
	// reach finalizeToken (they ride the pendingComment path).
	if token.Type == lexer.TokenComment {
		s.pendingStatementBreak = true
	}

	// Any non-comment content ends the current standalone-comment block.
	if token.Type != lexer.TokenComment {
		s.commentBlockStart = -1
	}

	// A mashed label (`:LABELRETRY  LOOP;`) is one too: its text goes on
	// verbatim until its terminating `;` (or a new colon keyword if `;` is missing).
	s.inLabel = token.Type == lexer.TokenKeyword && (strings.EqualFold(token.Text, ":LABEL") || isLabelKeywordMashed(token.Text)) ||
		s.inLabel && !(token.Type == lexer.TokenPunctuation && token.Text == ";") && !(token.Type == lexer.TokenKeyword && strings.HasPrefix(token.Text, ":"))
	s.inBlockHead = token.Type == lexer.TokenKeyword && (strings.EqualFold(token.Text, ":REGION") || strings.EqualFold(token.Text, ":ENDREGION") ||
		strings.EqualFold(token.Text, ":BEGININLINECODE") || strings.EqualFold(token.Text, ":ENDINLINECODE")) ||
		s.inBlockHead && token.Type == lexer.TokenIdentifier
	s.orphanColon = isMemberAccessColon(token) && !s.colonHasReceiver()
	s.prevToken = token
	s.beforeLastNonWS = s.lastNonWSToken
	s.lastNonWSToken = token
	s.lastNonWSIndex = s.tokenIndex
}

// codeAfterOnLine reports whether code follows tokens[i] on its line: a
// comment with none after it is at its line's end already.
func codeAfterOnLine(tokens []lexer.Token, i int) bool {
	for j := i + 1; j < len(tokens); j++ {
		switch t := tokens[j]; {
		case t.Type == lexer.TokenWhitespace && strings.Contains(t.Text, "\n"), t.Type == lexer.TokenEOF:
			return false
		case t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment:
			return true
		}
	}
	return false
}

// builderListLines is the first and last line, counted from 1, of the list
// an SSL data source's builder reads after :PARAMETERS; zero for none.
func builderListLines(text string) [2]int {
	b := sslBuilderParameters(text)
	if b.at < 0 || len(b.items) == 0 {
		return [2]int{}
	}
	return [2]int{strings.Count(text[:b.at], "\n") + 1, strings.Count(text[:b.items[len(b.items)-1][1]], "\n") + 1}
}

// terminates reports whether the formatter ends the line at tokens[wsIndex]
// with a ';': semicolon enforcement is on, the line's code ends a
// statement (needsSemicolonAtLineEnd), and that code is not a line the
// parser cannot accept (issue #351).
func (s *formatState) terminates(tokens []lexer.Token, wsIndex int) bool {
	return s.opts.SemicolonEnforcement && !s.unparsed.noTerminator[s.lastNonWSIndex] &&
		needsSemicolonAtLineEnd(s.lastNonWSToken, tokens, wsIndex)
}

// formatTokens formats tokens according to options.
func formatTokens(tokens []lexer.Token, opts FormattingOptions) string {
	state := newFormatState(opts)

	state.tokens = tokens
	state.unparsed = planUnparsedWith(tokens, opts.declaredDotted)
	if !opts.inRange {
		state.sqlByUse = sqlStringsByUse(tokens)
	} else if len(opts.queries) > 0 {
		state.sqlByUse = map[int]bool{}
		for i, place := range stringPlaces(tokens) {
			state.sqlByUse[i] = opts.queries[place]
		}
	}
	keepCase := map[int]bool{}
	if opts.DataSource {
		text := tokensText(tokens)
		state.builderLines, state.lineShift = opts.builderLines, opts.lineShift
		if !opts.inRange {
			state.builderLines = builderListLines(text)
		}
		for i, t := range tokens {
			if t.Type == lexer.TokenKeyword && t.Text != ":PARAMETERS" && strings.EqualFold(t.Text, ":PARAMETERS") && takesTheBuilder(text, tokens, tokenToRange(t).Start) {
				keepCase[i] = true
			}
		}
	}
	skipThrough := -1
	for i, token := range tokens {
		if i <= skipThrough {
			continue
		}
		state.tokenIndex = i
		// A leading byte-order mark is an encoding marker the lexer keeps
		// as zero-width whitespace; write it back untouched (issue #255).
		if i == 0 && token.Type == lexer.TokenWhitespace && token.Text == "\uFEFF" {
			state.builder.WriteString(token.Text)
			continue
		}
		if token.Type == lexer.TokenEOF {
			// A final statement with no trailing newline still gets its
			// semicolon (issue #38) — mirror the newline-triggered check.
			if !state.lineStart && state.terminates(tokens, i-1) {
				state.builder.WriteString(";")
			}
			break
		}

		// Check if this is an end-of-line comment (comment on same line as code)
		// A comment inside a :LABEL statement is written where it stands:
		// moved to the line end it takes the label's `;` with it, and
		// `:LABEL  L1 ;` no longer compiles (Branch() matches the text up
		// to the `;`).
		// So is one before the `;` of a :REGION, :BEGININLINECODE or
		// their closer: moved after it, the comment became the body's
		// first text, and GetRegion or GetInlineCode returned it (the SSL
		// runner).
		// So is one in the list a data source's builder reads as text:
		// moved out of a bracket to the line end, its `;` cut the list
		// there (RunDS: [10, "A"], then "No default value for one or more
		// parameters").
		if token.Type == lexer.TokenComment && (state.inLabel || state.inBlockHead ||
			token.Line+state.lineShift >= state.builderLines[0] && token.Line+state.lineShift <= state.builderLines[1] && codeAfterOnLine(tokens, i)) {
			// In the builder's list, the comment is set off by one space
			// from the code before it, whether or not one stood there: a
			// comma's space came and went on alternate passes, and the
			// format never settled.
			if out := state.builder.String(); !state.inLabel && !state.inBlockHead && out != "" && !strings.ContainsRune(" \t\n(", rune(out[len(out)-1])) {
				state.builder.WriteByte(' ')
				state.currentLineLen++
			}
			state.builder.WriteString(token.Text)
			state.currentLineLen += len(token.Text)
			state.prevToken = token
			continue
		}
		if token.Type == lexer.TokenComment {
			if isEndOfLineComment(token, state.lastNonWSToken) {
				// Store this comment to be written before the next newline.
				// A line can carry several consecutive EOL comments
				// (`x := 1; /*old value; /*explanation;`) — merge rather
				// than clobber, or the earlier comment is silently deleted
				// (issue #215).
				commentCopy := token
				if state.pendingComment != nil {
					commentCopy.Text = state.pendingComment.Text + "  " + token.Text
				}
				state.pendingComment = &commentCopy
				// The comment moves to the line end, and where it stood it
				// separated the code on either side as a space does. With
				// code right after it, lay that out as after a space: glued,
				// `A/*;B` became one name (issue #256, found by FuzzFormat)
				// and `a - /*c;-b` became `a--b`, a decrement.
				if i+1 < len(tokens) && tokens[i+1].Type != lexer.TokenWhitespace {
					state.handleWhitespace(lexer.Token{Type: lexer.TokenWhitespace, Text: " ", Line: token.Line, Column: token.Column}, tokens, i)
				}
				continue
			}
			// A multi-line comment starting on the same line as a pending
			// end-of-line comment is written now, so flush the pending one
			// first: deferring it put it after the later comment, swapping
			// their order (issue #256, found by FuzzFormat).
			if state.pendingComment != nil {
				state.builder.WriteString("  ")
				state.builder.WriteString(state.pendingComment.Text)
				state.pendingComment = nil
			}
			// A standalone comment at line start opens (or continues) a
			// comment block; remember where it began for issue #33.
			if state.lineStart && state.commentBlockStart < 0 {
				state.commentBlockStart = state.builder.Len()
			}
		}

		// Region bodies are opaque payload (issue #164): pass through
		// verbatim — no reindent, no semicolon enforcement, no SQL reflow.
		// The token carries its own leading newline from the header line.
		if token.Type == lexer.TokenRegionBody {
			if state.pendingComment != nil {
				state.builder.WriteString("  ")
				state.builder.WriteString(state.pendingComment.Text)
				state.pendingComment = nil
			}
			state.pendingStatementBreak = false
			state.builder.WriteString(token.Text)
			if idx := strings.LastIndex(token.Text, "\n"); idx >= 0 {
				state.currentLineLen = len(token.Text) - idx - 1
			} else {
				state.currentLineLen += len(token.Text)
			}
			state.lineStart = strings.HasSuffix(token.Text, "\n")
			state.prevToken = token
			state.lastNonWSToken = token
			state.lastNonWSIndex = i
			continue
		}

		if end, ok := state.unparsed.verbatim[i]; ok {
			state.writeVerbatim(tokens, i, end)
			skipThrough = end
			continue
		}

		state.updateForKeyword(token)
		// The statement break is flushed before this token's own delimiter
		// depth is counted, as a source newline would be.
		state.flushPendingStatementBreak(token)
		state.updateParenDepth(token)
		state.writeIndentIfNeeded(token)
		if state.handleWhitespace(token, tokens, i) {
			continue
		}

		// Inside a :LABEL's text (everything after :LABEL until ';' or a new
		// colon keyword), emit every token verbatim so Branch("LABEL ...") exact
		// matching is never broken by operator spacing, dot-operator casing,
		// receiver casing, or SQL formatting.
		if state.inLabel && !(token.Type == lexer.TokenPunctuation && token.Text == ";") &&
			!(token.Type == lexer.TokenKeyword && strings.HasPrefix(token.Text, ":")) {
			state.writeAsWritten(token.Text)
			state.finalizeToken(token)
			continue
		}

		state.noteDeclListStart(token)
		state.noteDelimStart(token)
		state.updateSQLFunctionState(tokens, i)
		tokenWritten := state.writeOperatorOrComma(token, tokens, i)
		if !tokenWritten {
			tokenWritten = state.writeTokenWithSQLFormatting(token)
		}
		if !tokenWritten {
			// A joined `:LABELName` is written verbatim. It stores the label
			// text `LABELName`, which Branch() matches exactly; `:LABEL Name`
			// would store `LABEL Name` and send every Branch("LABELName") to a
			// label that no longer exists (reference keywords/LABEL.md).
			// So is a label's text: `:LABEL retry nil;` stores `LABEL
			// retry nil`, and NIL there sent its Branch() nowhere.
			if token.Type == lexer.TokenKeyword && (isLabelKeywordMashed(token.Text) || state.inLabel && labelWord(token)) {
				state.builder.WriteString(token.Text)
				state.currentLineLen += len(token.Text)
			} else if token.Type == lexer.TokenKeyword && strings.HasPrefix(token.Text, ".") {
				// Dot-wrapped literals (.T., .F., .AND., .OR., .NOT.) — uppercase but no colon
				normalized := strings.ToUpper(token.Text)
				state.builder.WriteString(normalized)
				state.currentLineLen += len(normalized)
			} else if keepCase[i] {
				state.builder.WriteString(token.Text)
				state.currentLineLen += len(token.Text)
			} else if token.Type == lexer.TokenKeyword && !strings.HasPrefix(token.Text, ":") {
				// Bare keyword (e.g. NIL) — uppercase, no colon added
				normalized := strings.ToUpper(token.Text)
				state.builder.WriteString(normalized)
				state.currentLineLen += len(normalized)
			} else if token.Type == lexer.TokenKeyword {
				// Colon-prefixed keyword: :if -> :IF, :endIf -> :ENDIF.
				// A keyword glued to the code around it is spaced apart
				// (`1:TO 5`, `:STEP-1`, `:IF(j > 1)`; schema
				// spaces.before_step_keyword, issue #326).
				known := constants.IsKeyword(strings.ToUpper(strings.TrimPrefix(token.Text, ":")))
				if known && state.gluedBefore(token) {
					state.builder.WriteString(" ")
					state.currentLineLen++
				}
				normalized := ":" + strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
				state.builder.WriteString(normalized)
				state.currentLineLen += len(normalized)
				if known && gluedAfter(tokens, i) {
					state.builder.WriteString(" ")
					state.currentLineLen++
				}
			} else if isMemberAccessColon(token) && state.forHeaderGluedKeyword(tokens, i) {
				// `:TO Len(aRows):STEP 2` — glued to a closing paren, the
				// colon lexes as member access, but in a :FOR header a
				// `STEP`/`TO` followed by an operand can only be the
				// keyword (a property would end the expression). Space it
				// apart so it reads as the keyword (schema
				// spaces.before_step_keyword; step_spacing).
				state.builder.WriteString(" :")
				state.currentLineLen += 2
				state.upperNextIdent = true
			} else if canonical, ok := canonicalReceiver(token, tokens, i); ok {
				// Me/Base as member-access receivers take their canonical
				// casing (issue #90, schema R41).
				state.builder.WriteString(canonical)
				state.currentLineLen += len(canonical)
			} else if token.Type == lexer.TokenCodeBlock {
				// Code-block literals canonicalize to `{|params| expr}`
				// (schema R42, issue #91).
				state.writeAsWritten(normalizeCodeBlockLiteral(token.Text, opts))
			} else if state.upperNextIdent && token.Type == lexer.TokenIdentifier {
				state.builder.WriteString(strings.ToUpper(token.Text))
				state.currentLineLen += len(token.Text)
				state.upperNextIdent = false
			} else if token.Type == lexer.TokenOperator && !gluedLogicalOperator(tokens, i) {
				// Dot logical operators (.AND./.OR./.NOT.) normalize casing
				// unconditionally (fmt.keyword_case), even with OperatorSpacing off.
				state.writeAsWritten(canonicalDotOperator(token.Text))
			} else {
				state.writeAsWritten(token.Text)
			}
		}

		state.finalizeToken(token)
	}

	// Write any remaining pending comment at end of file
	if state.pendingComment != nil {
		state.builder.WriteString("  ")
		state.builder.WriteString(state.pendingComment.Text)
	}

	formatted := state.builder.String()

	// Trim trailing whitespace from each line — but only when the option is
	// on (issue #39): with trimTrailingWhitespace disabled, line-end
	// whitespace (in practice, inside multi-line comment content) survives.
	if opts.TrimTrailingWhitespace {
		formatted = trimTrailingWhitespacePerLine(formatted)
	}

	if len(formatted) > 0 && !strings.HasSuffix(formatted, "\n") {
		formatted += "\n"
	}

	return formatted
}

// trailingComment reports whether tokens[idx] is a single-line comment that
// ends its line (only a newline or end of input follows). Glued to the
// token before it, such a comment rides the end-of-line path, whose flush
// writes the canonical two-space separator itself — a space written there
// as well became three, then two on the next pass (issue #256, found by
// FuzzFormat; the whitespace-handler side is issue #218). A comment with
// code after it on the line still needs the space, for that code.
func trailingComment(tokens []lexer.Token, idx int) bool {
	if idx >= len(tokens) || tokens[idx].Type != lexer.TokenComment || !isSingleLineComment(tokens[idx].Text) {
		return false
	}
	if idx+1 >= len(tokens) {
		return true
	}
	after := tokens[idx+1]
	if after.Type == lexer.TokenWhitespace && strings.Contains(after.Text, "\n") {
		return true
	}
	next := findNextNonWS(tokens, idx)
	return next == nil || next.Type == lexer.TokenEOF
}

// isEndOfLineComment checks if a comment token is an end-of-line comment
// (a comment on the same line as code, following code).
func isEndOfLineComment(comment lexer.Token, lastNonWSToken lexer.Token) bool {
	// If no code was written yet, this is not an end-of-line comment
	if lastNonWSToken.Type == 0 {
		return false
	}

	// If the comment is on the same line as the last non-whitespace token, it's an end-of-line comment
	if comment.Line == lastNonWSToken.Line {
		// Also check that the comment doesn't contain newlines (is single-line)
		if isSingleLineComment(comment.Text) {
			return true
		}
	}

	return false
}

// isSingleLineComment reports whether a comment's text spans one line. An
// unterminated comment runs to end of input and so carries the file's
// final newline (`/*` then EOF, once the formatter has added the newline);
// that trailing newline does not make it multi-line, or a same-line
// unterminated comment flipped between end-of-line and standalone layout
// across passes (issue #256, found by FuzzFormat).
func isSingleLineComment(text string) bool {
	return !strings.Contains(strings.TrimRight(text, "\r\n"), "\n")
}

// writeIndentLen writes indentation and returns the visual length.
func writeIndentLen(b *strings.Builder, level int, opts FormattingOptions) int {
	if level <= 0 {
		return 0
	}

	if opts.IndentStyle == "space" {
		spaces := strings.Repeat(" ", opts.IndentSize*level)
		b.WriteString(spaces)
		return opts.IndentSize * level
	}
	tabs := strings.Repeat("\t", level)
	b.WriteString(tabs)
	// Assume tab width equals IndentSize for length calculation
	return opts.IndentSize * level
}

// needsSemicolonAtLineEnd checks if a semicolon should be added at the end of a line.
func needsSemicolonAtLineEnd(lastToken lexer.Token, tokens []lexer.Token, wsIndex int) bool {
	// Don't add semicolon at the very start
	if lastToken.Type == 0 {
		return false
	}

	// Already have a semicolon
	if lastToken.Text == ";" {
		return false
	}

	// Never append a semicolon to raw region-body text (issue #164).
	if lastToken.Type == lexer.TokenRegionBody {
		return false
	}

	// Don't add after opening delimiters (incomplete expression)
	if isOpenParen(lastToken) {
		return false
	}

	// Don't add after operators (incomplete expression) — except postfix
	// increment/decrement, which end a complete statement (issue #99).
	if lastToken.Type == lexer.TokenOperator && lastToken.Text != "++" && lastToken.Text != "--" {
		return false
	}
	// A prefix `++`/`--` (`nTotal + --` with its operand on the next line)
	// ends nothing: a `;` after it made code that runs fail ("Expected
	// expression, found ;" in the SSL runner).
	if lastToken.Text == "++" || lastToken.Text == "--" {
		if li := previousSignificantTokenIndex(tokens, wsIndex-1); li >= 0 && tokens[li].Text == lastToken.Text {
			bi := previousSignificantTokenIndex(tokens, li-1)
			if bi < 0 || !(tokens[bi].Type == lexer.TokenIdentifier || tokens[bi].Text == ")" || tokens[bi].Text == "]") {
				if !endsDottedOperandAt(tokens, bi) {
					return false
				}
			}
		}
	}
	if lastToken.Text == ":=" {
		return false
	}

	// Don't add after comma (in parameter list)
	if lastToken.Text == "," {
		return false
	}

	// Don't add after keywords that don't end statements. :TO/:STEP are
	// mid-:FOR continuations; the declaration keywords take an operand
	// list that legitimately starts on the next line (`:PARAMETERS ⏎
	// name1, name2;`, corpus-observed) — a forced semicolon truncates the
	// statement and orphans the list (issue #216 review residual).
	if lastToken.Type == lexer.TokenKeyword {
		keyword := strings.ToUpper(strings.TrimPrefix(lastToken.Text, ":"))
		nonStatementEndingKeywords := map[string]bool{
			"TO":         true,
			"STEP":       true,
			"PARAMETERS": true,
			"DECLARE":    true,
			"PUBLIC":     true,
			"DEFAULT":    true,
			"INCLUDE":    true,
			"INHERIT":    true,
		}
		if nonStatementEndingKeywords[keyword] {
			return false
		}

		// :BEGINCASE takes no operand, so it is a complete statement on its
		// own and ends with a semicolon regardless of what follows. Without
		// this it is the one block opener that never gets one: the token
		// after it is always :CASE or :OTHERWISE, both continuation
		// keywords, so the lookahead below returns false. Every sibling
		// opener (:IF, :TRY, :WHILE, :PROCEDURE) already gets a semicolon
		// because nothing continues it.
		// Its own `;` on a later line (`:BEGINCASE ⏎ ;`) still ends it: a
		// second one is an empty statement before the first :CASE, which
		// does not compile ("Expected :, found ;" in the SSL runner).
		if keyword == "BEGINCASE" {
			next := findNextSignificant(tokens, wsIndex)
			return next == nil || next.Text != ";"
		}

		// A keyword that takes an operand, ending its line, has that
		// operand on the next line (`:IF ⏎ bReady;`, `:RETURN ⏎ nValue;`).
		// The compiler reads the next line as the operand, so a forced ';'
		// would turn `:IF` into a compile error and `:RETURN` into a bare
		// return — the same truncation issue #216 fixed for the
		// declaration keywords (issue #255). A keyword on the next line
		// means the operand really is absent, and the lookahead below
		// still terminates the statement.
		if operandKeywords[keyword] {
			if next := findNextSignificant(tokens, wsIndex); next != nil && (next.Type != lexer.TokenKeyword || isValueKeyword(*next)) {
				return false
			}
		}
	}

	// Look at the next non-whitespace token to decide
	for j := wsIndex + 1; j < len(tokens); j++ {
		nextTok := tokens[j]
		if nextTok.Type == lexer.TokenEOF {
			// End of file - add semicolon if we have statement content
			return isStatementContent(lastToken)
		}
		if nextTok.Type == lexer.TokenWhitespace {
			continue
		}
		if nextTok.Type == lexer.TokenComment {
			continue
		}

		// Check if next token is a keyword that starts a new statement
		if nextTok.Type == lexer.TokenKeyword {
			keyword := strings.ToUpper(strings.TrimPrefix(nextTok.Text, ":"))

			// Only :TO / :STEP continue a statement (a :FOR header split
			// across lines). The middle keywords :ELSE, :CATCH, :FINALLY,
			// :CASE and :OTHERWISE begin a clause of their own, so the
			// statement before them ends here; treating them as
			// continuations left it unterminated, a compile error the
			// formatter kept (issue #326).
			if keyword == "TO" || keyword == "STEP" {
				return false
			}

			// It's a statement-starting keyword, need semicolon
			return isStatementContent(lastToken)
		}

		// If next is identifier, we have an assignment/call starting - need semicolon
		if nextTok.Type == lexer.TokenIdentifier {
			return isStatementContent(lastToken)
		}

		// Other cases - no semicolon needed
		return false
	}

	return false
}

// operandKeywords take an operand that may legitimately start on the next
// line. The declaration keywords are handled separately (no ';' at all).
var operandKeywords = map[string]bool{
	"IF": true, "WHILE": true, "CASE": true, "FOR": true, "RETURN": true,
	"PROCEDURE": true, "CLASS": true, "LABEL": true, "REGION": true,
	"BEGININLINECODE": true,
}

// awaitsOperand reports whether tok is an operand-taking keyword that ended
// its line without its operand, so the next line (when it does not itself
// start with a keyword) is that operand — a continuation, not a statement.
func awaitsOperand(tok lexer.Token) bool {
	if tok.Type != lexer.TokenKeyword || !strings.HasPrefix(tok.Text, ":") {
		return false
	}
	k := strings.ToUpper(strings.TrimPrefix(tok.Text, ":"))
	return operandKeywords[k] || declarationOperandKeywords[k]
}

// declarationOperandKeywords take an operand list that may start on the
// next line (`:PARAMETERS ⏎ sA, sB;`); that list is a continuation, one
// level deep throughout, rather than its first line sitting at the
// keyword's depth and the rest one deeper (issue #326). Their ';' handling
// is needsSemicolonAtLineEnd's.
var declarationOperandKeywords = map[string]bool{
	"PARAMETERS": true, "DECLARE": true, "PUBLIC": true, "DEFAULT": true,
	"INCLUDE": true, "INHERIT": true,
}

// findNextSignificant returns the next token after startIdx that is neither
// whitespace nor a comment, or nil.
func findNextSignificant(tokens []lexer.Token, startIdx int) *lexer.Token {
	for i := startIdx + 1; i < len(tokens); i++ {
		if tokens[i].Type != lexer.TokenWhitespace && tokens[i].Type != lexer.TokenComment {
			return &tokens[i]
		}
	}
	return nil
}

// isStatementContent checks if a token is valid statement content that should end with semicolon.
func isStatementContent(token lexer.Token) bool {
	// Identifiers, numbers, strings, closing parens are valid statement endings
	if token.Type == lexer.TokenIdentifier {
		return true
	}
	if token.Type == lexer.TokenNumber {
		return true
	}
	if token.Type == lexer.TokenString || token.Type == lexer.TokenCodeBlock {
		return true
	}
	if isCloseParen(token) {
		return true
	}
	// Postfix increment/decrement end a statement (issue #99).
	if token.Text == "++" || token.Text == "--" {
		return true
	}
	// Keywords that end statements
	if token.Type == lexer.TokenKeyword {
		return true
	}
	return false
}

// isUnaryContext returns true if the previous token context indicates that
// a - or + is unary (sign) rather than binary (subtraction/addition).
func isUnaryContext(lastNonWS lexer.Token, lineStart bool) bool {
	if lineStart || lastNonWS.Type == 0 {
		return true
	}
	// After operators, assignment, open parens, commas, keywords — it's unary
	if lastNonWS.Type == lexer.TokenOperator {
		return true
	}
	if isOpenParen(lastNonWS) || lastNonWS.Text == "," {
		return true
	}
	if lastNonWS.Text == ":=" {
		return true
	}
	// A joined `:LABELName` ends with its label name, an operand, so an
	// operator after it is not awaiting one (issue #256, found by
	// FuzzFormat).
	if lastNonWS.Type == lexer.TokenKeyword && isLabelKeywordMashed(lastNonWS.Text) {
		return false
	}
	if lastNonWS.Type == lexer.TokenKeyword {
		return true
	}
	return false
}

// isOperator checks if a token is an operator that needs spacing.
// Increment (++) and decrement (--) are excluded — they attach to their operand.
func isOperator(token lexer.Token) bool {
	if token.Type == lexer.TokenOperator {
		// Exclude unary operators — no spaces around these
		if token.Text == "++" || token.Text == "--" || token.Text == "!" {
			return false
		}
		return true
	}
	// Assignment operator
	if token.Text == ":=" {
		return true
	}
	switch token.Text {
	case "=", "<>", "!=", "<", ">", "<=", ">=", "+", "-", "*", "/":
		return true
	}
	return false
}

// isOpenParen checks if token is an opening delimiter.
// isLabelKeywordMashed detects :LABELName (mashed form without space).
func isLabelKeywordMashed(text string) bool {
	if !strings.HasPrefix(text, ":") {
		return false
	}
	trimmed := text[1:]
	return len(trimmed) > len("LABEL") && strings.HasPrefix(strings.ToUpper(trimmed), "LABEL")
}

func isOpenParen(token lexer.Token) bool {
	return token.Text == "(" || token.Text == "[" || token.Text == "{"
}

// isCloseParen checks if token is a closing delimiter.
func isCloseParen(token lexer.Token) bool {
	return token.Text == ")" || token.Text == "]" || token.Text == "}"
}

// applyPostFormatPasses runs whole-document post-processing on the formatter
// output. These are line-oriented passes that don't need token information,
// so they're easier to express here than inside the token-stream formatter.
func applyPostFormatPasses(text string, opts FormattingOptions) string {
	text = wrapLongLines(text, opts)
	if opts.BuiltinFunctionCase == "PascalCase" {
		text = canonicalizeBuiltinCasing(text)
	}
	if opts.TrimTrailingWhitespace {
		text = trimTrailingWhitespacePerLine(text)
	}
	if opts.BlankLineBetweenBlocks {
		text = blankLineBetweenSiblingBlocks(text)
	}
	if opts.BlankLinesBetweenSections {
		text = blankLinesBetweenSections(text)
	}
	if opts.MaxConsecutiveBlankLines > 0 {
		text = capConsecutiveBlankLines(text, opts.MaxConsecutiveBlankLines)
	}
	return text
}

// Section-boundary keyword sets (blankLinesBetweenSections).
var (
	sectionDecls = map[string]bool{"PARAMETERS": true, "DEFAULT": true, "DECLARE": true, "PUBLIC": true, "INCLUDE": true}
	// sectionBodyStarts open a body: the line after one never gets a blank.
	sectionBodyStarts = map[string]bool{
		"IF": true, "WHILE": true, "FOR": true, "BEGINCASE": true, "TRY": true, "ELSE": true, "CASE": true,
		"OTHERWISE": true, "CATCH": true, "FINALLY": true, "PROCEDURE": true, "REGION": true,
		"BEGININLINECODE": true, "ERROR": true, "RESUME": true, "CLASS": true,
	}
	// sectionBodyEnds close a body or branch: no blank before one.
	sectionBodyEnds = map[string]bool{
		"ENDIF": true, "ENDWHILE": true, "NEXT": true, "ENDCASE": true, "ENDTRY": true, "ENDPROC": true,
		"ENDREGION": true, "ENDINLINECODE": true, "ELSE": true, "CASE": true, "OTHERWISE": true,
		"CATCH": true, "FINALLY": true, "EXITCASE": true, "RESUME": true, "ENDFOR": true,
	}
)

// blankLinesBetweenSections inserts one blank line at each boundary between
// logical sections of a body (style guide blank_line_between_sections):
// after the declarations, before a control block that follows code and
// after its closer, before a standalone comment that follows code, and
// before a procedure's final :RETURN. Nothing is inserted at the start or
// end of a body, where a blank line already exists, or inside a
// multi-line literal; continuation lines are part of their statement.
func blankLinesBetweenSections(text string) string {
	lines := strings.Split(text, "\n")
	mask := literalLineMask(text, literalTokenTypes...)
	tokens := formatLex(text)
	cont, _ := statementContinuations(tokens)

	type item struct {
		line    int
		comment bool
		kw      string
		indent  string
	}
	first := map[int]lexer.Token{}
	for _, t := range tokens {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenEOF {
			continue
		}
		if _, ok := first[t.Line-1]; !ok {
			first[t.Line-1] = t
		}
	}
	var items []item
	for l := range lines {
		t, ok := first[l]
		if !ok || mask[l] || cont[l] {
			continue
		}
		it := item{line: l, comment: t.Type == lexer.TokenComment, indent: leadingIndentString(lines[l])}
		if t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") && !isLabelKeywordMashed(t.Text) {
			it.kw = strings.ToUpper(strings.TrimPrefix(t.Text, ":"))
		}
		items = append(items, it)
	}
	nextCode := func(k int) *item {
		for m := k + 1; m < len(items); m++ {
			if !items[m].comment {
				return &items[m]
			}
		}
		return nil
	}

	insert := map[int]bool{}
	for k := 1; k < len(items); k++ {
		p, j := items[k-1], items[k]
		if p.indent != j.indent || sectionBodyStarts[p.kw] || sectionBodyEnds[j.kw] {
			continue
		}
		gap := false
		for l := p.line + 1; l < j.line; l++ {
			if !mask[l] && strings.TrimSpace(lines[l]) == "" {
				gap = true
				break
			}
		}
		if gap {
			continue
		}
		nc := nextCode(k)
		ncDecl := nc != nil && sectionDecls[nc.kw]
		switch {
		case sectionDecls[p.kw] && !sectionDecls[j.kw] && !(j.comment && ncDecl):
			insert[j.line] = true // after the declarations
		case !p.comment && innerBlockOpeners[j.kw]:
			insert[j.line] = true // before a control block
		case innerBlockClosers[p.kw]:
			insert[j.line] = true // after a control block
		case j.comment && !p.comment && !(sectionDecls[p.kw] && ncDecl):
			insert[j.line] = true // before a section comment
		case j.kw == "RETURN" && !p.comment && (nextCode(k) == nil || nextCode(k).kw == "ENDPROC"):
			insert[j.line] = true // before the final :RETURN
		}
	}
	if len(insert) == 0 {
		return text
	}
	out := make([]string, 0, len(lines)+len(insert))
	for l, line := range lines {
		if insert[l] {
			out = append(out, "")
		}
		out = append(out, line)
	}
	return strings.Join(out, "\n")
}

// innerBlockOpeners and innerBlockClosers cover the control-flow constructs
// that need vertical separation. :PROCEDURE/:REGION are excluded — they're
// handled by BlankLinesBetweenProcs in the streaming formatter.
var innerBlockOpeners = map[string]bool{
	"IF":        true,
	"WHILE":     true,
	"FOR":       true,
	"BEGINCASE": true,
	"TRY":       true,
}

var innerBlockClosers = map[string]bool{
	"ENDIF":    true,
	"ENDWHILE": true,
	"NEXT":     true,
	"ENDCASE":  true,
	"ENDTRY":   true,
}

// blankLineBetweenSiblingBlocks inserts a blank line between adjacent
// control-flow blocks at the same indent, so that two `:IF / :ENDIF` siblings
// read as separate units. A blank line is inserted only when the previous
// non-blank line is the closer of an inner block and the current non-blank
// line is the opener of another inner block at the *same* leading indent, and
// no blank line already separates them.
func blankLineBetweenSiblingBlocks(text string) string {
	lines := strings.Split(text, "\n")
	mask := literalLineMask(text, literalTokenTypes...)
	out := make([]string, 0, len(lines)+8)

	prevContent := ""
	prevContentIdx := -1 // index in `out` where the previous non-blank line was written
	blankSinceLastContent := true

	for i, line := range lines {
		// A line inside a multi-line string, comment, code block or region
		// body is literal text (D7): it is neither a closer nor an opener,
		// and nothing is inserted before it (issue #255).
		if mask[i] {
			out = append(out, line)
			prevContent = ""
			prevContentIdx = -1
			blankSinceLastContent = false
			continue
		}
		if strings.TrimSpace(line) == "" {
			out = append(out, line)
			blankSinceLastContent = true
			continue
		}

		if prevContentIdx >= 0 && !blankSinceLastContent {
			if leadingIndentString(prevContent) == leadingIndentString(line) {
				prevKey := firstKeyword(prevContent)
				currKey := firstKeyword(line)
				if innerBlockClosers[prevKey] && innerBlockOpeners[currKey] {
					out = append(out, "")
				}
			}
		}

		out = append(out, line)
		prevContent = line
		prevContentIdx = len(out) - 1
		blankSinceLastContent = false
	}

	return strings.Join(out, "\n")
}

// leadingIndentString returns the leading whitespace of a line.
func leadingIndentString(line string) string {
	for i := 0; i < len(line); i++ {
		c := line[i]
		if c != ' ' && c != '\t' {
			return line[:i]
		}
	}
	return line
}

// firstKeyword returns the uppercase keyword that starts the line (without the
// leading colon), or "" if the line doesn't start with a colon-prefixed
// keyword. Trailing characters (parameters, semicolons) are ignored.
func firstKeyword(line string) string {
	trimmed := strings.TrimLeft(line, " \t")
	if !strings.HasPrefix(trimmed, ":") {
		return ""
	}
	rest := trimmed[1:]
	end := 0
	for end < len(rest) {
		c := rest[end]
		isAlpha := (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
		if !isAlpha {
			break
		}
		end++
	}
	if end == 0 {
		return ""
	}
	return strings.ToUpper(rest[:end])
}

// literalLineMask lexes text and reports, per line index, whether that line
// begins inside a multi-line token of one of the given types — i.e. the
// line is a continuation of that token's content rather than a line of
// code. The line-oriented post-passes use it so they never edit literal
// text (D7, issue #255): a line inside a multi-line string or comment is
// not a block closer/opener and its blank lines are not blank-line runs.
func literalLineMask(text string, types ...lexer.TokenType) []bool {
	want := make(map[lexer.TokenType]bool, len(types))
	for _, t := range types {
		want[t] = true
	}
	// The lexer counts offsets in runes; record which rune offsets of
	// newlines fall inside a wanted token.
	inside := make(map[int]bool)
	for _, tok := range formatLex(text) {
		if !want[tok.Type] {
			continue
		}
		j := 0
		for _, r := range tok.Text {
			if r == '\n' {
				inside[tok.Offset+j] = true
			}
			j++
		}
	}
	mask := make([]bool, strings.Count(text, "\n")+1)
	line := 0
	for i, r := range []rune(text) {
		if r == '\n' {
			line++
			mask[line] = inside[i]
		}
	}
	return mask
}

// literalTokenTypes are the tokens whose content is the author's literal
// bytes: strings, code blocks, :REGION bodies, and comments.
var literalTokenTypes = []lexer.TokenType{
	lexer.TokenString, lexer.TokenCodeBlock, lexer.TokenRegionBody, lexer.TokenComment,
}

// trimTrailingWhitespacePerLine removes trailing space/tab characters from
// every line. Final newline (if any) is preserved.
func trimTrailingWhitespacePerLine(text string) string {
	// String literals are user content (feature.formatting A3): a
	// line-end that falls inside a multi-line string token must keep its
	// trailing whitespace — trimming there rewrites string bytes (issue
	// #216 review residual: 343 corpus files). Comment interiors are
	// deliberately trimmed (the D7 exception for line-end whitespace).
	mask := literalLineMask(text, lexer.TokenString, lexer.TokenCodeBlock, lexer.TokenRegionBody)
	inLabel := labelLineEnds(text)
	lines := strings.Split(text, "\n")
	for i := range lines {
		// Line i's end is inside a literal exactly when line i+1 starts
		// inside it; the last line always ends outside.
		if i+1 < len(lines) && mask[i+1] || inLabel[i] {
			continue
		}
		lines[i] = strings.TrimRight(lines[i], " \t")
	}
	return strings.Join(lines, "\n")
}

// labelLineEnds marks the lines (0-based) whose end stands inside a
// :LABEL's text, which goes on to the next line (`:LABEL A ⏎B;`): Branch()
// matches the text as written, the space before the line break too (the
// SSL runner: "Bad label content in ILGenerator" once it was trimmed).
func labelLineEnds(text string) map[int]bool {
	if !labelKeyword.MatchString(text) {
		return nil
	}
	ends := map[int]bool{}
	tokens := formatLex(text)
	for i, t := range tokens {
		if t.Type != lexer.TokenKeyword || !strings.EqualFold(t.Text, ":LABEL") && !isLabelKeywordMashed(t.Text) {
			continue
		}
		for j := i + 1; j < len(tokens) && tokens[j].Type != lexer.TokenEOF; j++ {
			if tokens[j].Text == ";" && tokens[j].Type == lexer.TokenPunctuation {
				for l := t.Line - 1; l < tokens[j].Line-1; l++ {
					ends[l] = true
				}
				break
			}
		}
	}
	return ends
}

var labelKeyword = regexp.MustCompile(`(?i):LABEL`)

// capConsecutiveBlankLines collapses runs of N+1 or more blank lines (whitespace
// only) into exactly `max` blank lines. Lines that contain non-whitespace text
// are unaffected.
func capConsecutiveBlankLines(text string, max int) string {
	lines := strings.Split(text, "\n")
	mask := literalLineMask(text, literalTokenTypes...)
	out := make([]string, 0, len(lines))
	blankRun := 0
	for i, line := range lines {
		// Blank lines inside a multi-line string, comment, code block or
		// region body are literal content, never a run to cap (issue #255).
		if mask[i] {
			blankRun = 0
			out = append(out, line)
			continue
		}
		if strings.TrimSpace(line) == "" {
			blankRun++
			if blankRun <= max {
				out = append(out, line)
			}
			continue
		}
		blankRun = 0
		out = append(out, line)
	}
	return strings.Join(out, "\n")
}

// canonicalizeBuiltinCasing rewrites built-in function call sites to their
// canonical PascalCase form. A "call site" is an identifier followed by `(`,
// optionally with intervening spaces/tabs. We only rewrite identifiers whose
// lowercased form matches a published built-in; user-defined functions and
// identifiers used as arguments are left alone. The pass re-lexes the
// formatted text so string literals and comments are literal text and never
// rewritten (issue #34).
func canonicalizeBuiltinCasing(text string) string {
	tokens := formatLex(text)
	// Code the parser cannot accept keeps its casing (issue #351).
	verbatimEnd := -1
	verbatim := planUnparsed(tokens).verbatim
	inLabel := false
	var b strings.Builder
	b.Grow(len(text))
	for i, tok := range tokens {
		if tok.Type == lexer.TokenEOF {
			break
		}
		if end, ok := verbatim[i]; ok {
			verbatimEnd = end
		}
		switch {
		case tok.Type == lexer.TokenKeyword && (strings.EqualFold(tok.Text, ":LABEL") || isLabelKeywordMashed(tok.Text)):
			inLabel = true
		case inLabel && ((tok.Type == lexer.TokenPunctuation && tok.Text == ";") || (tok.Type == lexer.TokenKeyword && strings.HasPrefix(tok.Text, ":"))):
			inLabel = false
		}
		if !inLabel && tok.Type == lexer.TokenIdentifier && i > verbatimEnd && isCallSite(tokens, i) && !isMemberName(tokens, i) {
			if sig, ok := constants.GetFunctionSignature(tok.Text); ok {
				b.WriteString(sig.Name)
				continue
			}
		}
		b.WriteString(tok.Text)
	}
	return b.String()
}

// isMemberName reports whether the identifier at index i is the member of a
// `:` access (`oVar:upper(...)`). A member is not a built-in function call,
// and the members of built-in value types are case-sensitive native .NET
// members at runtime, so their casing is never rewritten (issue #255).
func isMemberName(tokens []lexer.Token, i int) bool {
	for j := i - 1; j >= 0; j-- {
		t := tokens[j]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		return t.Type == lexer.TokenPunctuation && t.Text == ":"
	}
	return false
}

// isCallSite reports whether the identifier at index i is immediately
// followed by `(`, allowing only same-line spaces/tabs in between.
func isCallSite(tokens []lexer.Token, i int) bool {
	for j := i + 1; j < len(tokens); j++ {
		t := tokens[j]
		if t.Type == lexer.TokenWhitespace {
			if strings.ContainsAny(t.Text, "\n\r") {
				return false
			}
			continue
		}
		return t.Text == "("
	}
	return false
}

// isMemberAccessColon reports whether a token at line start is the
// member-access `:` continuing a call chain from the previous line
// (`txt:ToString()` then `:Replace(...)`); the lexer only emits the
// punctuation colon there when the previous significant token ends a
// receiver, so a statement never begins with one.
func isMemberAccessColon(token lexer.Token) bool {
	return token.Type == lexer.TokenPunctuation && token.Text == ":"
}

// isContinuationOperator reports whether a token at line start continues the
// previous expression: the binary operators the wrapper breaks before
// (fmt.max_line_length). Statements never begin with these (issue #86).
func isContinuationOperator(token lexer.Token) bool {
	if token.Type != lexer.TokenOperator {
		return false
	}
	switch strings.ToUpper(token.Text) {
	case ".AND.", ".OR.", ".NOT.",
		"+", "-", "*", "/", "%", "^", "**",
		"+=", "-=", "*=", "/=", "%=", "^=",
		"$":
		return true
	}
	return false
}

// hasUnterminatedString reports whether the token stream ends in a string
// literal missing its closing delimiter — only the final string token can be
// unterminated, since an unclosed string consumes to end of file (issue #87).
// The lexer's own Unterminated flag is authoritative: checking the last
// character missed a nested bracket string such as `[[a]`, which ends in
// `]` without being closed, and the formatter then wrote its `;` inside
// the string (issue #258).
func hasUnterminatedString(tokens []lexer.Token) bool {
	for i := len(tokens) - 1; i >= 0; i-- {
		t := tokens[i]
		if t.Type == lexer.TokenEOF || t.Type == lexer.TokenWhitespace {
			continue
		}
		return t.Type == lexer.TokenString && t.Unterminated
	}
	return false
}

// canonicalDotOperator uppercases the dot-wrapped logical operators
// (.and. -> .AND.), which lex as TokenOperator and so never reached the
// keyword-casing branch (issue #90, schema R38). Other operators are
// returned unchanged.
func canonicalDotOperator(text string) string {
	switch strings.ToUpper(text) {
	case ".AND.", ".OR.", ".NOT.":
		return strings.ToUpper(text)
	}
	return text
}

// canonicalReceiver returns the canonical casing for the special receivers
// Me and Base when the identifier is immediately followed by a member-access
// ':' (issue #90). Ordinary identifiers — including variables that merely
// share the name — are only rewritten in receiver position, where the names
// are reserved.
func canonicalReceiver(token lexer.Token, tokens []lexer.Token, i int) (string, bool) {
	if token.Type != lexer.TokenIdentifier {
		return "", false
	}
	var canonical string
	switch strings.ToLower(token.Text) {
	case "me":
		canonical = "Me"
	case "base":
		canonical = "Base"
	default:
		return "", false
	}
	next := findNextNonWS(tokens, i)
	if next == nil || next.Type != lexer.TokenPunctuation || next.Text != ":" {
		return "", false
	}
	return canonical, true
}
