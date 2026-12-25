// Package providers implements LSP feature providers for SSL.
package providers

import (
	"bytes"
	"fmt"
	"regexp"
	"slices"
	"strings"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
)

// checkDataSourceSQLSemicolons flags semicolons that sit outside comments
// and string literals in the SQL body of a SQL-mode data source
// (diag.datasource_sql_semicolon, issue #154). Semicolons inside SQL
// comments and quoted literals are content with no syntactic significance
// (style-guide schema
// module_structure.data_source_modules.sql_data_source.comments) and never
// flag — the SQL lexer already consumes them as part of the comment or
// string token. A bare `;` outside both is worth a warning: the body is
// sent to the database as a single command, and the schema does not define
// `;` statement separators for data-source bodies, so their behavior is
// platform-dependent at best.
//
// lineOffset shifts diagnostic positions down by the number of document
// lines that precede body — the directive header in the hybrid
// header-then-SQL shape; pass 0 when body is the whole document.
func checkDataSourceSQLSemicolons(body string, lineOffset int) []Diagnostic {
	var diagnostics []Diagnostic
	for _, tok := range NewSQLLexer(body).Tokenize() {
		if tok.Type != SQLTokenPunctuation || tok.Text != ";" {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			// Error, not warning: STARLIMS does not tolerate this. The
			// body runs as a single SQL command and the server refuses
			// the document outright with "Invalid SQL statement: remove
			// any misplaced semicolons(;)" — confirmed against a live
			// server, which is why the earlier "may fail on some
			// database platforms" hedge was wrong (issue #249).
			Severity: SeverityError,
			Range: Range{
				Start: Position{Line: lineOffset + tok.Line - 1, Character: tok.Column - 1},
				End:   Position{Line: lineOffset + tok.Line - 1, Character: tok.Column},
			},
			Message: "Misplaced semicolon in a SQL data-source body. The body runs as a single SQL command, so ';' statement separators are not part of the format - STARLIMS rejects the document with \"Invalid SQL statement: remove any misplaced semicolons(;)\". Delete it.",
			Code:    CodeDatasourceSQLSemicolon,
		})
	}
	return diagnostics
}

// builderSpaces and builderWord are the SQL data source builder's white
// space and word characters (the SSL runner's builder).
const (
	builderSpaces = `[\t-\r \x{85}\x{a0}\x{1680}\x{180e}\x{2000}-\x{200a}\x{2028}\x{2029}\x{202f}\x{205f}\x{3000}]*`
	builderWord   = `[\p{L}\p{N}\p{M}_]+`
)

// builderLifts are the directives in the order the builder takes them
// out: the first `:NAME := value;` of each, the value one word (any text
// up to the `;` for :INVARIANTDATECOLUMNS).
var builderLifts = []*regexp.Regexp{
	regexp.MustCompile(`:DSN` + builderSpaces + `:=` + builderSpaces + builderWord + builderSpaces + `;`),
	regexp.MustCompile(`:TABLENAME` + builderSpaces + `:=` + builderSpaces + builderWord + builderSpaces + `;`),
	regexp.MustCompile(`:INVARIANTDATECOLUMNS` + builderSpaces + `:=` + builderSpaces + `[^;]*` + builderSpaces + `;`),
	regexp.MustCompile(`:NULLASBLANK` + builderSpaces + `:=` + builderSpaces + builderWord + builderSpaces + `;`),
}

// directiveWord finds a directive's name, in any case, after its colon and
// any spaces or tabs (`: DSN`, which the builder leaves in the SQL).
var directiveWord = regexp.MustCompile(`(?i)^:[ \t]*(DSN|TABLENAME|NULLASBLANK|INVARIANTDATECOLUMNS)\b`)

// bodyDirectives reads a SQL data source as the builder does: it takes
// out the comments (`--` to the line's end, `/* */` but not `/*+ */`),
// then for each directive the first `:NAME := value;` anywhere, strings
// included, and every copy of it written the same. A directive it leaves
// in the SQL from the byte offset from on, outside strings, is reported:
// it goes to the database, which fails (the SSL runner: `near ":DSN":
// syntax error`). skip holds the (line, character) of every `;` the
// builder took out with a directive.
func bodyDirectives(text string, from int) (diagnostics []Diagnostic, skip map[Position]bool) {
	skip = map[Position]bool{}
	// The text without its comments, and where each byte of it stands.
	var kept []byte
	var at []int
	for i := 0; i < len(text); i++ {
		switch {
		case text[i] == '\'':
			// A string, `''` inside it a quote: kept whole.
			j := i + 1
			for j < len(text) && (text[j] != '\'' || j+1 < len(text) && text[j+1] == '\'') {
				if text[j] == '\'' {
					j++ // the second quote of `''`
				}
				j++
			}
			for k := i; k <= j && k < len(text); k++ {
				kept, at = append(kept, text[k]), append(at, k)
			}
			i = j
			continue
		case strings.HasPrefix(text[i:], "--"):
			end := strings.IndexByte(text[i:], '\n')
			if end < 0 {
				i = len(text)
			} else {
				i += end
			}
			continue
		case strings.HasPrefix(text[i:], "/*") && i+2 < len(text) && text[i+2] != '+':
			if end := strings.Index(text[i+3:], "*/"); end >= 0 {
				i += end + 4
				continue
			}
		}
		kept, at = append(kept, text[i]), append(at, i)
	}
	removed := make([]bool, len(kept))
	body := from
	for n, lift := range builderLifts {
		// Each takes its directive out of what those before it left
		// (`:INVARIANTDATECOLUMNS := a⏎:DSN := DATABASE;` keeps no `;`).
		var left []byte
		var leftAt, index []int
		for j, b := range kept {
			if !removed[j] {
				left, leftAt, index = append(left, b), append(leftAt, at[j]), append(index, j)
			}
		}
		m := lift.FindIndex(left)
		if m == nil {
			continue
		}
		taken := string(left[m[0]:m[1]])
		for from := 0; ; {
			k := strings.Index(string(left[from:]), taken)
			if k < 0 {
				break
			}
			for j := from + k; j < from+k+len(taken); j++ {
				removed[index[j]] = true
			}
			if n == 2 && leftAt[from+k] >= body {
				diagnostics = append(diagnostics, quotedDateColumns(text, left[from+k:from+k+len(taken)], leftAt[from+k:from+k+len(taken)])...)
			}
			skip[builderPosition(text, leftAt[from+k+len(taken)-1])] = true
			from += k + len(taken)
		}
	}
	quoted := false
	for i := 0; i < len(kept); i++ {
		if kept[i] == '\'' {
			quoted = !quoted
			continue
		}
		// A `/*+ */` comment the builder keeps is a comment to the
		// database too.
		if !quoted && strings.HasPrefix(string(kept[i:min(i+2, len(kept))]), "/*") {
			if end := strings.Index(string(kept[i+2:]), "*/"); end >= 0 {
				i += end + 3
				continue
			}
		}
		if quoted || kept[i] != ':' || removed[i] || at[i] < from {
			continue
		}
		m := directiveWord.FindSubmatchIndex(kept[i:])
		if m == nil {
			continue
		}
		name := string(kept[i+m[2] : i+m[3]])
		message := fmt.Sprintf("The data source builder takes ':%s' out of the SQL only when it is the first written ':%s := value;', with a value of one word and its ';'; this one goes to the database with the SQL, which fails", strings.ToUpper(name), strings.ToUpper(name))
		if name != strings.ToUpper(name) {
			message = fmt.Sprintf("The data source builder reads ':%s' only in capitals; written ':%s', it goes to the database with the SQL, which fails", strings.ToUpper(name), name)
		}
		if m[2] > 1 {
			message = fmt.Sprintf("The data source builder reads ':%s' only with its name against the colon; written with a space between, it goes to the database with the SQL, which fails", strings.ToUpper(name))
		}
		// Its `;`, on its line or a later one (`:DSN := a b⏎;`), is this
		// finding's, not a misplaced one's.
		if semi := bytes.IndexByte(kept[i:], ';'); semi >= 0 {
			skip[builderPosition(text, at[i+semi])] = true
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    Range{Start: builderPosition(text, at[i]), End: builderPosition(text, at[i+m[1]-1]+1)},
			Message:  message,
			Code:     CodeBuilderDirectiveLeftInSQL,
		})
	}
	return diagnostics, skip
}

// directiveLine reports whether line (0-based) of text starts with a
// builder directive's name.
func directiveLine(text string, line int) bool {
	for k := 0; k < line; k++ {
		nl := strings.IndexByte(text, '\n')
		if nl < 0 {
			return false
		}
		text = text[nl+1:]
	}
	return directiveWord.MatchString(strings.TrimLeft(text, " \t"))
}

// quotedDateColumns reports the quoted names of an :INVARIANTDATECOLUMNS
// the builder lifts from the SQL (invariant_date_columns_quoted, as the
// header's rule does): kept is its text, at where each byte stands in text.
func quotedDateColumns(text string, kept []byte, at []int) []Diagnostic {
	var out []Diagnostic
	value := bytes.Index(kept, []byte(":=")) + 2
	for i := value; i < len(kept); i++ {
		q := kept[i]
		if q != '\'' && q != '"' {
			continue
		}
		end := bytes.IndexByte(kept[i+1:], q)
		if end < 0 {
			break
		}
		d := Diagnostic{
			Severity: SeverityWarning,
			Range:    Range{Start: builderPosition(text, at[i]), End: builderPosition(text, at[i+1+end]+1)},
			Message:  "':INVARIANTDATECOLUMNS' takes bare column names; the quotes are kept as part of the name, so it matches no column",
			Code:     CodeInvariantDateColumnsQuoted,
		}
		if q == '\'' {
			d.Severity = SeverityError
			d.Message = "':INVARIANTDATECOLUMNS' takes bare column names; a single quote breaks the code the builder writes from them, and the data source fails when it runs"
		}
		out = append(out, d)
		i += end + 1
	}
	return out
}

// dataSourceParameterNames extracts the declared parameter names from the
// first :PARAMETERS statement in a data-source header. Only depth-zero
// identifiers in name position count: inline := defaults may themselves
// contain identifiers, commas, and nested delimiters (`p1 := Foo(1, 2)`,
// `p2 := {1,2}`), which the delimiter tracking skips past.
func dataSourceParameterNames(header string) []string {
	tokens := lexer.NewLexer(header).Tokenize()
	i := 0
	for ; i < len(tokens); i++ {
		if tokens[i].Type == lexer.TokenKeyword && strings.EqualFold(tokens[i].Text, ":PARAMETERS") {
			break
		}
	}
	if i == len(tokens) {
		return nil
	}

	var names []string
	depth := 0
	expectName := true
	for i++; i < len(tokens); i++ {
		t := tokens[i]
		switch t.Type {
		case lexer.TokenPunctuation:
			switch t.Text {
			case "(", "{", "[":
				depth++
			case ")", "}", "]":
				if depth > 0 {
					depth--
				}
			case ",":
				if depth == 0 {
					expectName = true
				}
			case ";":
				if depth == 0 {
					return names
				}
			}
		case lexer.TokenIdentifier:
			if depth == 0 && expectName {
				names = append(names, t.Text)
				expectName = false
			}
		}
	}
	return names
}

// repeatedParameters returns, for each `:PARAMETERS` statement of a SQL
// data source's header after the first, the indices of its keyword and of
// its last token (its `;`, or where the header ends without one).
func repeatedParameters(tokens []lexer.Token) [][2]int {
	var out [][2]int
	seen := false
	for i := 0; i < len(tokens); i++ {
		if tokens[i].Type != lexer.TokenKeyword || !strings.EqualFold(tokens[i].Text, ":PARAMETERS") {
			continue
		}
		if !seen {
			seen = true
			continue
		}
		end := i
		for j := i + 1; j < len(tokens) && tokens[j].Type != lexer.TokenEOF; j++ {
			end = j
			if tokens[j].Type == lexer.TokenPunctuation && tokens[j].Text == ";" {
				break
			}
		}
		out = append(out, [2]int{i, end})
		i = end
	}
	return out
}

// checkDataSourceRepeatedParameters reports every `:PARAMETERS` statement
// of a SQL data source after the first
// (diag.datasource_repeated_parameters). The data source is built from
// the first; a later one declares nothing and stays in the text that is
// sent to the database.
func checkDataSourceRepeatedParameters(header string) []Diagnostic {
	tokens := lexer.NewLexer(header).Tokenize()
	var diagnostics []Diagnostic
	for _, span := range repeatedParameters(tokens) {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(tokens[span[0]]),
			Message:  "A second ':PARAMETERS' statement in a SQL data source. Only the first is read; this one declares nothing and is sent to the database as SQL. Put every parameter in the first statement.",
			Code:     CodeDatasourceRepeatedParameters,
		})
	}
	return diagnostics
}

// blankRepeatedParameters blanks every `:PARAMETERS` statement of header
// after the first, so that what follows a symbol finds no declaration in
// it. Every character keeps its place.
func blankRepeatedParameters(header string) string {
	tokens := lexer.NewLexer(header).Tokenize()
	spans := repeatedParameters(tokens)
	if len(spans) == 0 {
		return header
	}
	// Token.Offset counts runes, whereas header/out are UTF-8 byte slices.
	runeByte := make([]int, 0, len(header)+1)
	for byteOff := range header {
		runeByte = append(runeByte, byteOff)
	}
	runeByte = append(runeByte, len(header))
	out := []byte(header)
	for _, span := range spans {
		from, last := tokens[span[0]], tokens[span[1]]
		startRune := from.Offset
		endRune := last.Offset + last.RuneLen()
		if startRune < 0 || endRune > len(runeByte)-1 || startRune >= endRune {
			continue
		}
		startByte, endByte := runeByte[startRune], runeByte[endRune]
		copy(out[startByte:endByte], blankText(header[startByte:endByte]))
	}
	return string(out)
}

// DataSourceEntryParameters returns the names and the 1-based line of the
// :PARAMETERS statement of a SQL-mode data source, and whether content is
// one. Its header is not SSL to be read statement by statement: a SQL
// comment above it (`/* ... */` has no `;`, so the SSL lexer runs it on
// to the end of the :PARAMETERS line) and the builder directives before
// it are part of the documented order, and reading them as SSL lost the
// parameters (feature.hover A14, feature.cross_file_resolution A15). The
// line is -1 when the data source declares none.
func DataSourceEntryParameters(content string) (names []string, line int, sqlMode bool) {
	header, body := SplitDataSourceHeader(content)
	if !IsSQLModeDataSourceSplit(content, header, body) {
		return nil, -1, false
	}
	for _, t := range lexer.NewLexer(header).Tokenize() {
		if t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":PARAMETERS") {
			return dataSourceParameterNames(header), t.Line, true
		}
	}
	return nil, -1, true
}

// checkDataSourceUndeclaredPlaceholders flags @name placeholders in a
// SQL-mode data-source body that have no matching :PARAMETERS declaration
// (diag.datasource_undeclared_placeholder; style-guide schema
// module_structure.data_source_modules.lint_rules): an unmatched
// placeholder is not substituted and fails when the query executes.
// Matching is case-insensitive, per the schema's body_parameters note that
// names match the declarations. Never flagged:
//
//   - @name inside string literals or SQL comments — content, not
//     placeholders (the SQL lexer consumes them as part of those tokens);
//   - @@name — a database system function, not a placeholder;
//   - any placeholder when the body contains a DECLARE keyword: a body
//     that declares its own SQL variables is scripted SQL, where @name
//     may be a local variable, so the check bows out entirely rather
//     than risk false positives.
//
// declared holds the :PARAMETERS names (nil when the document has no
// header); lineOffset shifts positions as in
// checkDataSourceSQLSemicolons.
func checkDataSourceUndeclaredPlaceholders(body string, declared []string, lineOffset int) []Diagnostic {
	placeholders, localVariables := dataSourcePlaceholders(body)
	if localVariables {
		return nil
	}

	var diagnostics []Diagnostic
	for _, ph := range placeholders {
		t, name := ph.at, ph.name
		known := false
		for _, d := range declared {
			if strings.EqualFold(d, name.Text) {
				known = true
				break
			}
		}
		if known {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range: Range{
				Start: Position{Line: lineOffset + t.Line - 1, Character: t.Column - 1},
				End:   Position{Line: lineOffset + name.Line - 1, Character: name.Column - 1 + utf8.RuneCountInString(name.Text)},
			},
			Message: fmt.Sprintf("SQL data-source placeholder '@%s' has no matching :PARAMETERS declaration — it is not substituted and fails when the query executes.", name.Text),
			Code:    CodeDatasourceUndeclaredPlaceholder,
		})
	}
	return diagnostics
}

// dataSourcePlaceholder is one `@name` in the SQL of a data source.
type dataSourcePlaceholder struct {
	at, name SQLToken
}

// dataSourcePlaceholders lists the `@name` placeholders in the body of a
// SQL-mode data source, in source order: an `@` with a name right after
// it, outside a string and a comment. `@@name` is a system function, not a
// placeholder. localVariables reports a DECLARE in the body: its `@name`s
// may be the SQL's own variables.
func dataSourcePlaceholders(body string) (placeholders []dataSourcePlaceholder, localVariables bool) {
	var tokens []SQLToken
	for _, t := range NewSQLLexer(body).Tokenize() {
		if t.Type == SQLTokenWhitespace {
			continue
		}
		if t.Type == SQLTokenIdentifier && strings.EqualFold(t.Text, "DECLARE") {
			localVariables = true
		}
		tokens = append(tokens, t)
	}

	adjacent := func(a, b SQLToken) bool {
		return a.Line == b.Line && a.Column+utf8.RuneCountInString(a.Text) == b.Column
	}
	isAt := func(t SQLToken) bool {
		return t.Type == SQLTokenUnknown && t.Text == "@"
	}

	for i, t := range tokens {
		if !isAt(t) || i+1 >= len(tokens) {
			continue
		}
		name := tokens[i+1]
		if name.Type != SQLTokenIdentifier && name.Type != SQLTokenFunction && name.Type != SQLTokenKeyword {
			continue
		}
		if !adjacent(t, name) {
			continue
		}
		// @@name is a system function, not a placeholder.
		if i > 0 && isAt(tokens[i-1]) && adjacent(tokens[i-1], t) {
			continue
		}
		placeholders = append(placeholders, dataSourcePlaceholder{at: t, name: name})
	}
	return placeholders, localVariables
}

// DataSourceSQLCompletion answers completion at a 1-based line and rune
// column of a data source. inSQL is false when the place is not in the SQL
// of a SQL-mode data source, and completion there is SSL's.
//
// In the SQL nothing of SSL is offered: a keyword, a function or a snippet
// of SSL is not SQL, and the server holds no SQL words, tables or columns
// to offer in their place. The one thing of the file that stands in the
// SQL is a parameter, as `@name`: directly after such an `@`, and anywhere
// in the name that follows it, items are the parameters the header
// declares, and replace is the name written there so far (empty after a
// bare `@`). An `@` in a string or a comment is text, and `@@name` is a
// system function (dataSourcePlaceholders).
//
// The SQL starts on the first line below the header that holds anything
// but a line starting with `:`. Such a line is a header statement, or one
// being typed, wherever it stands: no SQL starts with a colon, and the
// keyword after it completes as it does in the header.
func DataSourceSQLCompletion(content string, line, column int) (items []CompletionItem, replace Range, inSQL bool) {
	header, body := SplitDataSourceHeader(content)
	if !IsSQLModeDataSourceSplit(content, header, body) {
		return nil, Range{}, false
	}
	// Handle single-line header+SQL (`:PARAMETERS nLab := 1; SELECT ...`):
	// SplitDataSourceHeader already pads body line 1 with `tail` spaces, so
	// columns at or before `tail` lie in the SSL header and columns past `tail`
	// already match body's 1-based column coordinates.
	tail := headerTailWidth(header)
	bodyLine := line - strings.Count(header, "\n")
	if bodyLine == 1 && tail > 0 && column <= tail {
		return nil, Range{}, false
	}
	lines := strings.Split(body, "\n")
	if bodyLine < 1 || bodyLine > len(lines) {
		return nil, Range{}, false
	}
	startsStatement := func(text string) bool { return strings.HasPrefix(strings.TrimSpace(text), ":") }
	first := 0
	for first < len(lines) && (strings.TrimSpace(lines[first]) == "" || startsStatement(lines[first])) {
		first++
	}
	if bodyLine <= first || startsStatement(lines[bodyLine-1]) {
		return nil, Range{}, false
	}

	var tokens []SQLToken
	for _, t := range NewSQLLexer(body).Tokenize() {
		if t.Type != SQLTokenWhitespace {
			tokens = append(tokens, t)
		}
	}
	isAt := func(t SQLToken) bool { return t.Type == SQLTokenUnknown && t.Text == "@" }
	follows := func(a, b SQLToken) bool {
		return a.Line == b.Line && a.Column+utf8.RuneCountInString(a.Text) == b.Column
	}
	for i, t := range tokens {
		if !isAt(t) || t.Line != bodyLine {
			continue
		}
		// `@@name` is a system function: neither `@` starts a placeholder.
		if i > 0 && isAt(tokens[i-1]) && follows(tokens[i-1], t) {
			continue
		}
		start, end := t.Column+1, t.Column+1
		if i+1 < len(tokens) && follows(t, tokens[i+1]) {
			switch next := tokens[i+1]; {
			case isAt(next):
				continue
			case next.Type == SQLTokenIdentifier || next.Type == SQLTokenFunction || next.Type == SQLTokenKeyword:
				end += utf8.RuneCountInString(next.Text)
			}
		}
		if column < start || column > end {
			continue
		}
		seen := map[string]bool{}
		for _, name := range dataSourceParameterNames(header) {
			if key := strings.ToLower(name); !seen[key] {
				seen[key] = true
				items = append(items, CompletionItem{
					Label:            name,
					Kind:             CompletionKindVariable,
					Detail:           "Data source parameter",
					Documentation:    "Declared by `:PARAMETERS` in this data source.",
					InsertText:       name,
					InsertTextFormat: InsertTextFormatPlainText,
				})
			}
		}
		return items, Range{
			Start: Position{Line: line - 1, Character: start - 1},
			End:   Position{Line: line - 1, Character: end - 1},
		}, true
	}
	return nil, Range{}, true
}

// DataSourceSymbolText returns the text of a SQL-mode data source as the
// features that follow a symbol read it: hover, definition, references and
// rename. The header keeps its statements, with its comments as
// SplitDataSourceHeader leaves them; of the SQL only the names of the
// `@name` placeholders stay, and everything else is blank. Read as SSL,
// that is the :PARAMETERS declarations and their uses and nothing more: a
// comment hides none of them, and a column or a SQL word spelled like a
// parameter is not one. Neither is the bare value of a builder directive
// (`:TABLENAME := nLab;` names a table), which is blank too. Every line keeps its length in characters, so a
// position in the result is the same position in content. ok is false,
// and the text is content, when content is not a SQL-mode data source.
// Callers must already know the document is a data-source file.
func DataSourceSymbolText(content string) (text string, ok bool) {
	header, body := SplitDataSourceHeader(content)
	if !IsSQLModeDataSourceSplit(content, header, body) {
		return content, false
	}
	lines := strings.SplitAfter(body, "\n")
	blank := make([][]rune, len(lines))
	for i, line := range lines {
		runes := []rune(line)
		for j, r := range runes {
			if r != '\n' && r != '\r' {
				runes[j] = ' '
			}
		}
		blank[i] = runes
	}
	placeholders, _ := dataSourcePlaceholders(body)
	for _, ph := range placeholders {
		line, from := ph.name.Line-1, ph.name.Column-1
		if line < 0 || line >= len(blank) {
			continue
		}
		for j, r := range []rune(ph.name.Text) {
			if from+j >= 0 && from+j < len(blank[line]) {
				blank[line][from+j] = r
			}
		}
	}
	// The body's first line starts with the place of the header's last
	// one, when the header ends in the middle of a line.
	if shared := headerTailWidth(header); shared <= len(blank[0]) {
		blank[0] = blank[0][shared:]
	}
	var out strings.Builder
	out.WriteString(blankDirectiveValues(blankRepeatedParameters(header)))
	for _, runes := range blank {
		out.WriteString(string(runes))
	}
	return out.String(), true
}

// DataSourcePlaceholderColumn returns the column the features that follow a
// symbol read a cursor from, given at a 1-based line and column of a
// SQL-mode data source: content is its text and view the text
// DataSourceSymbolText made of it. On the `@` of a placeholder that is the
// first letter of its name, since the `@` is part of the placeholder and
// the view keeps the name alone; anywhere else it is column itself. An `@`
// that starts no placeholder (`@@ROWCOUNT`, one in a string or a comment)
// has no name after it in the view.
func DataSourcePlaceholderColumn(content, view string, line, column int) int {
	stored, kept := lineRunes(content, line), lineRunes(view, line)
	i := column - 1
	if i < 0 || i+1 >= len(stored) || i+1 >= len(kept) {
		return column
	}
	if stored[i] == '@' && kept[i] == ' ' && isIdentifierRune(kept[i+1]) {
		return column + 1
	}
	return column
}

// lineRunes returns the characters of the 1-based line of text, without
// its line break.
func lineRunes(text string, line int) []rune {
	for ; line > 1; line-- {
		next := strings.IndexByte(text, '\n')
		if next < 0 {
			return nil
		}
		text = text[next+1:]
	}
	if end := strings.IndexByte(text, '\n'); end >= 0 {
		text = text[:end]
	}
	return []rune(text)
}

// blankDirectiveValues blanks the bare words in the value of each builder
// directive of a data source header (`:DSN := LIMS;`,
// `:INVARIANTDATECOLUMNS := LOGDATE, DUEDATE;`). Every line keeps its
// length in characters.
func blankDirectiveValues(header string) string {
	lines := strings.SplitAfter(header, "\n")
	var runes [][]rune
	tokens := lexer.NewLexer(header).Tokenize()
	for i := 0; i+1 < len(tokens); i++ {
		tok := tokens[i]
		if tok.Type != lexer.TokenKeyword {
			continue
		}
		name := strings.ToUpper(strings.TrimPrefix(tok.Text, ":"))
		if !dataSourceHeaderKeywords[name] || name == "PARAMETERS" {
			continue
		}
		for i++; i < len(tokens); i++ {
			value := tokens[i]
			if value.Type == lexer.TokenPunctuation && value.Text == ";" || value.Type == lexer.TokenKeyword {
				break
			}
			if value.Type != lexer.TokenIdentifier || value.Line < 1 || value.Line > len(lines) {
				continue
			}
			if runes == nil {
				runes = make([][]rune, len(lines))
				for k, line := range lines {
					runes[k] = []rune(line)
				}
			}
			line := runes[value.Line-1]
			for j := value.Column - 1; j < value.Column-1+utf8.RuneCountInString(value.Text) && j < len(line); j++ {
				if j >= 0 {
					line[j] = ' '
				}
			}
		}
		if i < len(tokens) && tokens[i].Type == lexer.TokenKeyword {
			i-- // a directive with no `;`: the next statement is read in turn
		}
	}
	if runes == nil {
		return header
	}
	var out strings.Builder
	for _, line := range runes {
		out.WriteString(string(line))
	}
	return out.String()
}

// DataSourceNameTaken reports whether name is already a name of a
// SQL-mode data source: one of its :PARAMETERS, or an `@name` in its SQL,
// declared or not. A parameter renamed to it would become one with it.
// SSL identifiers and SQL variable names ignore case.
func DataSourceNameTaken(content, name string) bool {
	header, body := SplitDataSourceHeader(content)
	for _, declared := range dataSourceParameterNames(header) {
		if strings.EqualFold(declared, name) {
			return true
		}
	}
	placeholders, _ := dataSourcePlaceholders(body)
	for _, ph := range placeholders {
		if strings.EqualFold(ph.name.Text, name) {
			return true
		}
	}
	return false
}

// checkDataSourceQuestionPlaceholders reports a `?name?` marker in the
// body of a SQL-mode data source (issue #260). There, parameters are
// referenced as `@name`; the `?name?` substitution belongs to SQLExecute
// in SSL code and does not happen in a SQL-mode body.
func checkDataSourceQuestionPlaceholders(body string, lineOffset int) []Diagnostic {
	var diagnostics []Diagnostic
	for _, t := range NewSQLLexer(body).Tokenize() {
		if t.Type != SQLTokenPlaceholder || len(t.Text) < 3 || !strings.HasPrefix(t.Text, "?") || !strings.HasSuffix(t.Text, "?") {
			continue
		}
		// A directive's line is the builder's: lifted, or left in the SQL
		// and reported as such (bodyDirectives).
		if directiveLine(body, t.Line-1) {
			continue
		}
		name := t.Text[1 : len(t.Text)-1]
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range: Range{
				Start: Position{Line: lineOffset + t.Line - 1, Character: t.Column - 1},
				End:   Position{Line: lineOffset + t.Line - 1, Character: t.Column - 1 + utf8.RuneCountInString(t.Text)},
			},
			Message: fmt.Sprintf("A SQL data source references parameters as '@%s'; the '?%s?' marker is SQLExecute's and is not substituted here", name, name),
			Code:    CodeDatasourceSQLQuestionPlaceholder,
		})
	}
	return diagnostics
}

// checkDataSourceColonPlaceholders reports `:name` in the body of a SQL-mode
// data source where name is one of its :PARAMETERS (issue #410): the builder
// reads `@name` alone, whatever the database, so the marker gets no value.
// Any other `:name` is the database's own.
func checkDataSourceColonPlaceholders(body string, parameters []string, lineOffset int) []Diagnostic {
	if len(parameters) == 0 {
		return nil
	}
	declared := make(map[string]bool, len(parameters))
	for _, name := range parameters {
		declared[strings.ToLower(name)] = true
	}
	adjacent := func(a, b SQLToken) bool {
		return a.Line == b.Line && a.Column+utf8.RuneCountInString(a.Text) == b.Column
	}
	var diagnostics []Diagnostic
	tokens := NewSQLLexer(body).Tokenize()
	quoted := otherQuotedText(body)
	value := false // the last thing before the colon is a value
	for i := 0; i+1 < len(tokens); i++ {
		afterValue := value
		if t := tokens[i]; t.Type != SQLTokenWhitespace && t.Type != SQLTokenComment {
			value = t.Type == SQLTokenString || t.Type == SQLTokenNumber || t.Text == ")" || t.Text == "]"
		}
		colon, name := tokens[i], tokens[i+1]
		if colon.Type != SQLTokenUnknown || colon.Text != ":" || !declared[strings.ToLower(name.Text)] || !adjacent(colon, name) {
			continue
		}
		// `a::sA`, `x:sA` and `1:sA` go on from what stands before the
		// colon, and `:sA.x` is a row's column.
		if i > 0 && adjacent(tokens[i-1], colon) && !startsAfter(tokens[i-1]) &&
			!(awaitsValue[strings.ToUpper(tokens[i-1].Text)] && (i < 2 || !strings.Contains(".:@", tokens[i-2].Text))) {
			continue
		}
		if i+2 < len(tokens) && adjacent(name, tokens[i+2]) && strings.ContainsAny(tokens[i+2].Text[:1], ".$#") {
			continue
		}
		// After a value a colon parts it from the next one, as in
		// `JSON_OBJECT('k' :sA)`.
		if afterValue || quoted(colon.Line, colon.Column) {
			continue
		}
		if directiveLine(body, colon.Line-1) {
			continue
		}
		line := lineOffset + colon.Line - 1
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range: Range{
				Start: Position{Line: line, Character: colon.Column - 1},
				End:   Position{Line: line, Character: colon.Column + utf8.RuneCountInString(name.Text)},
			},
			Message: fmt.Sprintf("A SQL data source references parameters as '@%s', whatever the database; ':%s' is not substituted", name.Text, name.Text),
			Code:    CodeDatasourceSQLColonPlaceholder,
		})
	}
	return diagnostics
}

// quotedText matches the SQL quotes of any database, and comments. The
// opening of a dollar quote stands alone: RE2 cannot ask for the same tag.
var quotedText = regexp.MustCompile("--[^\\n]*|(?s:/\\*.*?\\*/)|\\b[eE]'(?s:\\\\.|''|[^'\\\\])*'|'(?:''|[^'])*'|\"[^\"]*\"|`[^`]*`|\\$(?:[A-Za-z_]\\w*)?\\$")

// otherQuotedText returns whether a line and column of body lie in text
// quoted in a way the SQL lexer does not read: MySQL's `name`, PostgreSQL's
// $tag$...$tag$ and E'it\'s'.
func otherQuotedText(body string) func(line, column int) bool {
	type span struct{ startLine, startColumn, endLine, endColumn int }
	var spans []span
	line, column, last := 1, 1, 0
	for at := 0; ; {
		m := quotedText.FindStringIndex(body[at:])
		if m == nil {
			break
		}
		start, end := at+m[0], at+m[1]
		at = end
		switch body[start] {
		case '`', 'e', 'E':
		case '$':
			tag := body[start:end]
			length := strings.Index(body[end:], tag)
			if length < 0 {
				continue
			}
			end += length + len(tag)
			at = end
		default:
			continue
		}
		s := span{}
		s.startLine, s.startColumn = positionAfter(line, column, body[last:start])
		s.endLine, s.endColumn = positionAfter(s.startLine, s.startColumn, body[start:end])
		line, column, last = s.endLine, s.endColumn, end
		spans = append(spans, s)
	}
	before := func(line, column, otherLine, otherColumn int) bool {
		return line < otherLine || line == otherLine && column < otherColumn
	}
	return func(line, column int) bool {
		return slices.ContainsFunc(spans, func(s span) bool {
			return !before(line, column, s.startLine, s.startColumn) && before(line, column, s.endLine, s.endColumn)
		})
	}
}

// startsAfter reports whether a value can start right after t: white
// space, a comment, an operator, a comma or an opening parenthesis.
func startsAfter(t SQLToken) bool {
	switch t.Type {
	case SQLTokenWhitespace, SQLTokenComment, SQLTokenHint, SQLTokenOperator:
		return true
	}
	return slices.Contains([]string{"(", ",", "&", "|", "^", "~"}, t.Text)
}

// awaitsValue are the keywords a value follows that no database takes as a
// plain name, so `LIKE:sA` cannot be a path into a column. TOP, LIMIT and
// OFFSET are names in some.
var awaitsValue = map[string]bool{
	"SELECT": true, "DISTINCT": true, "WHERE": true, "HAVING": true, "ON": true, "BY": true,
	"AND": true, "OR": true, "NOT": true, "IN": true, "LIKE": true, "BETWEEN": true,
	"CASE": true, "WHEN": true, "THEN": true, "ELSE": true,
}

// colonPlaceholderFix writes `@` for the colon of the marker d reports,
// parted from a keyword it is glued to: `LIKE@sA` is one name to SQL Server.
func colonPlaceholderFix(d Diagnostic, lines []string) CodeAction {
	line := []rune(lines[d.Range.Start.Line])
	name := string(line[d.Range.Start.Character+1 : d.Range.End.Character])
	at := "@"
	if before := d.Range.Start.Character - 1; before >= 0 && unicode.IsLetter(line[before]) {
		at = " @"
	}
	colon := Range{Start: d.Range.Start, End: Position{Line: d.Range.Start.Line, Character: d.Range.Start.Character + 1}}
	return quickFix(d, fmt.Sprintf("Replace ':%s' with '@%s'", name, name), []TextEdit{{Range: colon, NewText: at}})
}

// checkDataSourceBodySQLContent runs the SQL-content checks that read only
// SQL text on the body of a SQL-mode data source (issue #294): the
// info-tier advisories (comma join, legacy outer join, inconsistent alias,
// dialect mix, SELECT *), unicode_literal_prefix and unjustified_collate.
// The same checks run on SQL embedded in SSL strings; the ones about SSL
// concatenation or ?name? markers do not apply to a SQL body. A SQL-mode
// body runs as one command, so it is one statement; findings are ranged on
// its first word. A SQL comment before that word justifies a COLLATE.
// Every finding is info severity, so the pipeline's info gate decides
// whether it is shown.
func checkDataSourceBodySQLContent(body string, lineOffset int) []Diagnostic {
	all := NewSQLLexer(body).Tokenize()
	sqlToks := significantSQLTokens(all)
	if len(sqlToks) == 0 {
		return nil
	}
	first := sqlToks[0]
	anchor := lexer.Token{Type: lexer.TokenString, Text: first.Text, Line: lineOffset + first.Line, Column: first.Column}

	var diagnostics []Diagnostic
	add := func(tok lexer.Token, code, message string) {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityInfo,
			Range:    tokenToRange(tok),
			Message:  strings.Replace(message, "embedded SQL", "this SQL data source", 1),
			Code:     code,
		})
	}
	checkCommaJoin(anchor, sqlToks, add)
	checkLegacyOuterJoin(anchor, sqlToks, add)
	checkInconsistentAlias(anchor, sqlToks, add)
	checkDialectMix(anchor, sqlToks, add)
	checkSelectStar(anchor, sqlToks, add)

	if hasUnicodeLiteralPrefix(all) {
		add(anchor, CodeUnicodeLiteralPrefix,
			"Unicode literal prefix N'...' in embedded SQL - drop the prefix unless the target column genuinely requires it")
	}
	if hasSQLWord(all, "COLLATE") {
		justified := false
		for _, t := range all {
			if t.Type == SQLTokenComment {
				justified = true
				break
			}
			if t.Type != SQLTokenWhitespace {
				break
			}
		}
		if !justified {
			add(anchor, CodeUnjustifiedCollate,
				"COLLATE in embedded SQL without a justification comment - document why the forced collation is needed in a SQL comment directly above the statement")
		}
	}
	return diagnostics
}
