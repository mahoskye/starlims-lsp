package providers

import "strings"

// sqlJoinedOperators are the operators the SQL lexer reads as separate
// characters. A space inside one is a syntax error or another operator.
var sqlJoinedOperators = map[string]bool{
	"=>": true, "->": true, "->>": true, "**": true, "<<": true, ">>": true,
	"!<": true, "!>": true, "^=": true, "~=": true, ":=": true,
	"+=": true, "-=": true, "*=": true, "/=": true, "%=": true, "&=": true, "|=": true,
	"=*": true, // T-SQL legacy right outer join
}

// sqlAliasFollowers are the keywords that can follow a column or table
// alias. After `AS <word>` one of them (or `,`, `)`, `;`, the end) shows
// that the word is a name; `AS SELECT ...` and `AS BEGIN ...` are not.
var sqlAliasFollowers = map[string]bool{
	"FROM": true, "INTO": true, "WHERE": true, "ON": true, "USING": true,
	"JOIN": true, "INNER": true, "LEFT": true, "RIGHT": true, "FULL": true, "CROSS": true, "NATURAL": true,
	"GROUP": true, "HAVING": true, "ORDER": true,
	"UNION": true, "INTERSECT": true, "EXCEPT": true, "MINUS": true,
}

// layoutSQLTokens prepares lexed SQL for layout. It drops whitespace and
// joins what the author wrote without a space and SQL reads as one thing:
// names holding `#`, `$` or `@`, text the lexer has no token for, literals
// with a prefix or suffix (`X'1F'`, `0x1F`, `10d`), and operators of several
// characters. Layout only ever adds or removes space between the tokens it
// is given, so whatever is one token here keeps its spelling.
//
// Words from the keyword list that stand where only a name can (`t.Key`,
// `AS Level`), or are used as one (`SELECT Count, Level`), become
// identifiers, which keep the author's casing.
func layoutSQLTokens(tokens []SQLToken) []SQLToken {
	var out []SQLToken
	var last SQLToken // the last token read, before joining
	glued := false
	for i, t := range tokens {
		if t.Type == SQLTokenWhitespace {
			glued = false
			continue
		}
		t.Glued = glued
		// In `x:=1` the `:` starts an operator; it does not belong to `x`.
		startsOperator := i+1 < len(tokens) && sqlJoinedOperators[t.Text+tokens[i+1].Text]
		if glued && len(out) > 0 {
			prev := &out[len(out)-1]
			switch {
			case sqlJoinedOperators[prev.Text+t.Text]:
				prev.Text += t.Text
				prev.Type = SQLTokenOperator
				last = t
				continue
			case !startsOperator && joinsSQLWord(last, t):
				prev.Text += t.Text
				if prev.Type != SQLTokenNumber || t.Type == SQLTokenUnknown {
					prev.Type = joinedSQLType(prev.Type, t.Type)
				}
				last = t
				continue
			case last.Text == "." && t.Type == SQLTokenNumber && !prev.Glued:
				// `.5` with nothing before the point is a number.
				prev.Text += t.Text
				prev.Type = SQLTokenNumber
				last = t
				continue
			}
		}
		out = append(out, t)
		last = t
		glued = true
	}
	markSQLNames(out)
	markSQLNameWords(out)
	return out
}

// joinsSQLWord reports whether b, written directly after a, continues the
// same name or literal.
func joinsSQLWord(a, b SQLToken) bool {
	word := func(t SQLToken) bool {
		switch t.Type {
		case SQLTokenKeyword, SQLTokenFunction, SQLTokenIdentifier, SQLTokenNumber, SQLTokenString, SQLTokenPlaceholder:
			return true
		}
		return false
	}
	switch {
	case a.Type == SQLTokenUnknown:
		return b.Type == SQLTokenUnknown || word(b)
	case b.Type == SQLTokenUnknown:
		return word(a)
	case a.Type == SQLTokenNumber:
		return b.Type == SQLTokenIdentifier // `10d`; `1AND` is two words
	case b.Type == SQLTokenString && a.Type == SQLTokenIdentifier:
		// `a[1]`, and a literal's type prefix: `X'1F'`, `B'01'`, `E'a'`.
		return b.Text[0] == '[' ||
			b.Text[0] == '\'' && len(a.Text) == 1 && strings.Contains("XxBbEe", a.Text)
	}
	return false
}

func joinedSQLType(a, b SQLTokenType) SQLTokenType {
	if a == SQLTokenUnknown && b == SQLTokenUnknown {
		return SQLTokenUnknown
	}
	return SQLTokenIdentifier
}

// markSQLNames turns keywords and function names into identifiers where the
// grammar only allows a name: either side of a `.`, and after AS when what
// follows ends an alias.
func markSQLNames(tokens []SQLToken) {
	isWord := func(i int) bool {
		return i >= 0 && i < len(tokens) &&
			(tokens[i].Type == SQLTokenKeyword || tokens[i].Type == SQLTokenFunction)
	}
	var typeParens []bool // per open paren: holds call arguments, so AS names a type
	for i := range tokens {
		switch tokens[i].Text {
		case "(":
			call := i > 0 && (tokens[i-1].Type == SQLTokenFunction || tokens[i-1].Type == SQLTokenIdentifier ||
				tokens[i-1].Type == SQLTokenKeyword && SQLBuiltinFunctions[strings.ToUpper(tokens[i-1].Text)])
			query := i+1 < len(tokens) && SQLCommandKeywords[strings.ToUpper(tokens[i+1].Text)]
			typeParens = append(typeParens, call && !query)
		case ")":
			if len(typeParens) > 0 {
				typeParens = typeParens[:len(typeParens)-1]
			}
		case ".":
			// `seq.NEXTVAL` is the one keyword that belongs after a point.
			if isWord(i + 1) {
				if name := strings.ToUpper(tokens[i+1].Text); name != "NEXTVAL" && name != "CURRVAL" {
					tokens[i+1].Type = SQLTokenIdentifier
				}
			}
			if tokens[i].Glued && isWord(i-1) {
				tokens[i-1].Type = SQLTokenIdentifier
			}
		}
		if !isWord(i) || i == 0 || !strings.EqualFold(tokens[i-1].Text, "AS") || tokens[i-1].Type != SQLTokenKeyword ||
			len(typeParens) > 0 && typeParens[len(typeParens)-1] {
			continue
		}
		if i+1 == len(tokens) {
			tokens[i].Type = SQLTokenIdentifier
			continue
		}
		next := tokens[i+1]
		if next.Text == "," || next.Text == ")" || next.Text == ";" ||
			next.Type == SQLTokenKeyword && sqlAliasFollowers[strings.ToUpper(next.Text)] {
			tokens[i].Type = SQLTokenIdentifier
		}
	}
}

// hasNonSQLPunctuation reports punctuation no SQL statement holds, which
// tells prose and other query languages from SQL: a name with a `?` written
// against it ("Delete from cart?"), a `.` that names nothing ("Select item.
// - first"), and a brace opened on a variable (SPARQL's `{?v`).
func hasNonSQLPunctuation(tokens []SQLToken) bool {
	for i, t := range tokens {
		if i+1 >= len(tokens) {
			break
		}
		next := i + 1
		if t.Type == SQLTokenIdentifier && tokens[next].Type == SQLTokenPlaceholder && tokens[next].Text == "?" {
			return true
		}
		if t.Type != SQLTokenPunctuation || t.Text != "." && t.Text != "{" {
			continue
		}
		for next < len(tokens) && tokens[next].Type == SQLTokenWhitespace {
			next++
		}
		if next == len(tokens) {
			break
		}
		if t.Text == "{" && tokens[next].Type == SQLTokenPlaceholder && tokens[next].Text == "?" {
			return true
		}
		if t.Text == "." && tokens[next].Type == SQLTokenOperator && tokens[next].Text != "*" {
			return true
		}
	}
	return false
}
