package providers

import (
	"fmt"
	"strings"
	"unicode"

	"starlims-lsp/internal/lexer"
)

// Parameter-list and builder-directive rules from the reference's
// data-sources guide and :PARAMETERS page (issue #260).

// checkParameterListAndDirectives runs empty_parameters in every file and
// the directive-value checks in data sources.
func checkParameterListAndDirectives(tokens []lexer.Token, isDataSource bool) []Diagnostic {
	diagnostics := checkEmptyParameters(tokens)
	if isDataSource {
		diagnostics = append(diagnostics, checkDataSourceDirectiveValues(tokens)...)
	}
	return diagnostics
}

// builderDirective is a builder directive (`:DSN`, `:TABLENAME`,
// `:NULLASBLANK`, `:INVARIANTDATECOLUMNS`, written in capitals) as the
// SQL data source builder reads it.
type builderDirective struct {
	name   string
	at     int           // the keyword's index
	assign bool          // `:=` follows the keyword
	values []lexer.Token // what stands after the `:=` (or the keyword), white space and comments left out
	value  string        // that text, as written, trimmed
	text   string        // the statement through its `;`, comments taken out
}

// readBuilderDirective reads the directive at tokens[i]; ok false when it
// is none, or has no `;` before another statement or the end
// (missing_semicolon's).
func readBuilderDirective(tokens []lexer.Token, i int) (d builderDirective, ok bool) {
	t := tokens[i]
	d.name, d.at = strings.TrimPrefix(t.Text, ":"), i
	if t.Type != lexer.TokenKeyword || d.name != "DSN" && d.name != "TABLENAME" && d.name != "NULLASBLANK" && d.name != "INVARIANTDATECOLUMNS" {
		return d, false
	}
	var text, value strings.Builder
	text.WriteString(t.Text)
	for j := i + 1; j < len(tokens); j++ {
		u := tokens[j]
		switch {
		case u.Type == lexer.TokenComment:
			// The builder takes comments out before it reads.
			continue
		case u.Type == lexer.TokenPunctuation && u.Text == ";":
			text.WriteString(";")
			d.value, d.text = strings.TrimSpace(value.String()), text.String()
			return d, true
		case strings.HasPrefix(u.Text, ":") && u.Text != ":=" && (u.Text != ":" || j+1 < len(tokens) && tokens[j+1].Type == lexer.TokenIdentifier):
			// `:DSN` after a directive with no `;` (lexed as a keyword,
			// or as ':' and a name); a ':' alone (`: =`) is part of it.
			return d, false
		case u.Type == lexer.TokenEOF:
			return d, false
		}
		text.WriteString(u.Text)
		if u.Type == lexer.TokenWhitespace {
			value.WriteString(u.Text)
			continue
		}
		if u.Text == ":=" && !d.assign && len(d.values) == 0 {
			d.assign = true
			value.Reset()
			continue
		}
		d.values = append(d.values, u)
		value.WriteString(u.Text)
	}
	return d, false
}

// lifted reports whether the builder takes the directive out of the SQL
// where it is the first of its name: `:NAME := word;`, the word of
// letters, digits and '_' in any script; :INVARIANTDATECOLUMNS takes any
// text up to the ';' (the SSL runner's builder).
func (d builderDirective) lifted() bool {
	if !d.assign {
		return false
	}
	if d.name == "INVARIANTDATECOLUMNS" {
		return true
	}
	return d.value != "" && !strings.ContainsFunc(d.value, func(r rune) bool {
		return r != '_' && !unicode.IsLetter(r) && !unicode.IsDigit(r) && !unicode.IsMark(r)
	})
}

// builderParametersAt is the offset of the first `:PARAMETERS` of tokens
// the builder reads, everything before which it drops; -1 when none.
func builderParametersAt(tokens []lexer.Token) int {
	for _, t := range tokens {
		if t.Type == lexer.TokenKeyword && t.Text == ":PARAMETERS" {
			return t.Offset
		}
	}
	return -1
}

// checkDirectivesLeftInSQL reports, in a SQL data source's header, a
// builder directive the builder leaves in the SQL. It takes out the
// first `:NAME := word;` of each name, and every copy of it written the
// same, and drops all that stands before the :PARAMETERS; any other goes
// to the database with the SQL, which fails (the SSL runner: `near
// ":NULLASBLANK": syntax error`): one whose value is not one word, one
// with no `:=`, and a second of a name.
func checkDirectivesLeftInSQL(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	params := builderParametersAt(tokens)
	first := map[string]string{} // the text the builder takes out, by name
	var read []builderDirective
	for i := range tokens {
		if d, ok := readBuilderDirective(tokens, i); ok {
			read = append(read, d)
			if _, seen := first[d.name]; !seen && d.lifted() {
				first[d.name] = d.text
			}
		}
	}
	for _, d := range read {
		taken, seen := first[d.name]
		if seen && d.text == taken || params >= 0 && tokens[d.at].Offset < params {
			continue
		}
		r := tokenToRange(tokens[d.at])
		message := fmt.Sprintf("The data source builder takes only the first ':%s' out of the SQL; this one goes to the database with the SQL, which fails", d.name)
		switch {
		case !d.assign:
			if len(d.values) > 0 {
				r.End = tokenToRange(d.values[len(d.values)-1]).End
			}
			message = fmt.Sprintf("The data source builder takes ':%s' out of the SQL only when written ':%s := value;'; this line goes to the database with the SQL, which fails", d.name, d.name)
		case !d.lifted():
			if len(d.values) > 0 {
				r = tokenToRange(d.values[0])
				r.End = tokenToRange(d.values[len(d.values)-1]).End
			}
			message = fmt.Sprintf("The data source builder takes ':%s' out of the SQL only when its value is one word of letters, digits and '_'; this line goes to the database with the SQL, which fails", d.name)
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    r,
			Message:  message,
			Code:     CodeBuilderDirectiveLeftInSQL,
		})
	}
	return diagnostics
}

// checkEmptyParameters reports a `:PARAMETERS;` statement with no names
// (issue #260). The reference says a parameter list must contain at least
// one name; a script or data source that takes no parameters leaves the
// line out.
func checkEmptyParameters(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword ||
			!strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "PARAMETERS") {
			continue
		}
		next := nextSignificantTokenIndex(tokens, i+1)
		if next >= 0 && (tokens[next].Type != lexer.TokenPunctuation || tokens[next].Text != ";") {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  "':PARAMETERS' must name at least one parameter; leave the line out when there are none",
			Code:     CodeEmptyParameters,
		})
	}
	return diagnostics
}

// checkDataSourceDirectiveValues reports builder-directive values the data
// source builder silently ignores (issue #260, reference
// guides/data-sources.md): `:NULLASBLANK` takes only the words true or
// false (an SSL literal such as .F. is ignored, so null-to-blank stays on),
// and `:INVARIANTDATECOLUMNS` takes bare column names (a quoted name keeps
// its quotes and matches no column).
func checkDataSourceDirectiveValues(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}
		directive := strings.TrimPrefix(token.Text, ":")
		if directive != "NULLASBLANK" && directive != "INVARIANTDATECOLUMNS" {
			continue
		}
		assign := nextSignificantTokenIndex(tokens, i+1)
		if assign < 0 || tokens[assign].Text != ":=" {
			continue
		}
		var values []lexer.Token
		for j := assign + 1; j < len(tokens); j++ {
			t := tokens[j]
			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
				continue
			}
			if t.Type == lexer.TokenPunctuation && t.Text == ";" {
				break
			}
			values = append(values, t)
		}
		if len(values) == 0 {
			continue
		}
		switch directive {
		case "NULLASBLANK":
			if len(values) == 1 && (strings.EqualFold(values[0].Text, "true") || strings.EqualFold(values[0].Text, "false")) {
				continue
			}
			// The builder lifts one word, and reads true and y as on,
			// any other word as off; it drops what stands before the
			// :PARAMETERS. Anything else stays in the SQL, which is
			// builder_directive_left_in_sql's, the one finding there
			// (the SSL runner).
			message := "':NULLASBLANK' takes the word true or false; any other value is ignored and null-to-blank stays on"
			if d, ok := readBuilderDirective(tokens, i); ok && d.lifted() {
				state := "off"
				if strings.EqualFold(d.value, "y") {
					state = "on"
				}
				message = fmt.Sprintf("':NULLASBLANK' takes the word true or false; the builder reads '%s' as %s", d.value, state)
			}
			r := tokenToRange(values[0])
			r.End = tokenToRange(values[len(values)-1]).End
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityWarning,
				Range:    r,
				Message:  message,
				Code:     CodeNullAsBlankValue,
			})
		case "INVARIANTDATECOLUMNS":
			for _, v := range values {
				if v.Type != lexer.TokenString {
					continue
				}
				d := Diagnostic{
					Severity: SeverityWarning,
					Range:    tokenToRange(v),
					Message:  "':INVARIANTDATECOLUMNS' takes bare column names; the quotes are kept as part of the name, so it matches no column",
					Code:     CodeInvariantDateColumnsQuoted,
				}
				// A single quote ends the string the builder writes the
				// names into, a name's own among them (the SSL runner:
				// "Expected ,, found a"; "Unterminated string" for
				// "it's").
				if strings.Contains(v.Text, "'") {
					d.Severity = SeverityError
					d.Message = "':INVARIANTDATECOLUMNS' takes bare column names; a single quote breaks the code the builder writes from them, and the data source fails when it runs"
				}
				diagnostics = append(diagnostics, d)
			}
		}
	}
	return diagnostics
}
