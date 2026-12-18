// Package providers implements LSP feature providers for SSL.
package providers

import (
	"fmt"
	"strings"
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
			Source:  "ssl-lsp",
			Code:    CodeDatasourceSQLSemicolon,
		})
	}
	return diagnostics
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
			Source:  "ssl-lsp",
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
	var out strings.Builder
	out.WriteString(blankDirectiveValues(header))
	for _, runes := range blank {
		out.WriteString(string(runes))
	}
	return out.String(), true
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
		name := t.Text[1 : len(t.Text)-1]
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range: Range{
				Start: Position{Line: lineOffset + t.Line - 1, Character: t.Column - 1},
				End:   Position{Line: lineOffset + t.Line - 1, Character: t.Column - 1 + utf8.RuneCountInString(t.Text)},
			},
			Message: fmt.Sprintf("A SQL data source references parameters as '@%s'; the '?%s?' marker is SQLExecute's and is not substituted here", name, name),
			Source:  "ssl-lsp",
			Code:    CodeDatasourceSQLQuestionPlaceholder,
		})
	}
	return diagnostics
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
			Source:   "ssl-lsp",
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
