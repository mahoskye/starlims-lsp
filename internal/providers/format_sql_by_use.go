package providers

import (
	"strings"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
)

// sqlStringsByUse returns the indices of the string literals that are
// queries by what the code does with them: the one value of a variable
// whose only use is to be the SQL argument of a SQL function.
//
//	sSQL := "select ...";
//	aRows := SQLExecute(sSQL);
//
// The string is laid out as it is where the function takes it directly.
// Everything here errs on the side of leaving a string alone, because a
// string that is not only a query may be text somebody reads (formatting
// A17). The variable must
//
//   - be declared with :DECLARE in the procedure (or, outside any, at the
//     top of the script) and be no parameter and not :PUBLIC;
//   - be assigned once there, by a statement that is `name := "literal";`
//     and nothing more;
//   - stand nowhere else in that procedure but as the whole first argument
//     of a SQL function called by its name;
//   - be named in no other procedure of the file that does not declare it
//     itself, and in no other string, code block or region body of the
//     file (`?sSQL?`, `{|| sSQL}`): a procedure reads the variables of the
//     one that called it.
func sqlStringsByUse(tokens []lexer.Token) map[int]bool {
	type variable struct {
		declared, barred  bool
		assigned, queries int
		literal           int
	}
	type scope map[string]*variable
	public := map[string]bool{}
	var texts []int // strings, code blocks and region bodies: text that can name a variable

	top := scope{}
	scopes := []scope{top}
	cur := top
	get := func(name string) *variable {
		key := strings.ToUpper(name)
		if cur[key] == nil {
			cur[key] = &variable{}
		}
		return cur[key]
	}

	var stmt []int // the code tokens of the statement being read
	flush := func() {
		defer func() { stmt = stmt[:0] }()
		if len(stmt) == 0 {
			return
		}
		is := func(k int, typ lexer.TokenType) bool { return k >= 0 && k < len(stmt) && tokens[stmt[k]].Type == typ }
		text := func(k int) string {
			if k < 0 || k >= len(stmt) {
				return ""
			}
			return tokens[stmt[k]].Text
		}
		first := 0
		if head := tokens[stmt[0]]; head.Type == lexer.TokenKeyword {
			switch strings.ToUpper(strings.TrimPrefix(head.Text, ":")) {
			case "DECLARE":
				plain := true
				for k := 1; k < len(stmt); k++ {
					plain = plain && (is(k, lexer.TokenIdentifier) || text(k) == ",")
				}
				for k := 1; k < len(stmt); k++ {
					if is(k, lexer.TokenIdentifier) {
						v := get(text(k))
						v.declared = true
						v.barred = v.barred || !plain
					}
				}
				return
			case "PUBLIC":
				for k := 1; k < len(stmt); k++ {
					if is(k, lexer.TokenIdentifier) {
						public[strings.ToUpper(text(k))] = true
					}
				}
			}
			// Any other keyword's statement holds its names as uses:
			// `:PARAMETERS sSQL;`, `:RETURN sSQL;`, `:IF Empty(sSQL);`.
			first = 1
		} else if len(stmt) == 3 && is(0, lexer.TokenIdentifier) && text(1) == ":=" && is(2, lexer.TokenString) {
			v := get(text(0))
			v.assigned++
			v.literal = stmt[2]
			return
		}
		for k := first; k < len(stmt); k++ {
			if !is(k, lexer.TokenIdentifier) {
				continue
			}
			// The whole first argument of a SQL function that is called
			// by its name, not as a member of an object.
			query := text(k-1) == "(" && is(k-2, lexer.TokenIdentifier) && SQLFunctions[strings.ToUpper(text(k-2))] &&
				!(k >= 3 && isMemberAccessColon(tokens[stmt[k-3]])) && (text(k+1) == "," || text(k+1) == ")")
			if v := get(text(k)); query {
				v.queries++
			} else {
				v.barred = true
			}
		}
	}

	for i, t := range tokens {
		switch t.Type {
		case lexer.TokenWhitespace, lexer.TokenComment, lexer.TokenEOF:
			continue
		case lexer.TokenString, lexer.TokenCodeBlock, lexer.TokenRegionBody:
			texts = append(texts, i)
		case lexer.TokenKeyword:
			switch strings.ToUpper(strings.TrimPrefix(t.Text, ":")) {
			case "PROCEDURE":
				flush()
				cur = scope{}
				scopes = append(scopes, cur)
			case "ENDPROC":
				flush()
				stmt = append(stmt, i)
				flush()
				cur = top
				continue
			}
		}
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			flush()
			continue
		}
		stmt = append(stmt, i)
	}
	flush()

	var found map[int]bool
	for _, sc := range scopes {
	next:
		for name, v := range sc {
			if !v.declared || v.barred || v.assigned != 1 || v.queries == 0 || public[name] {
				continue
			}
			for _, other := range scopes {
				if o := other[name]; o != nil && !o.declared && (o.barred || o.assigned > 0 || o.queries > 0) {
					continue next
				}
			}
			for _, i := range texts {
				if i != v.literal && namesWord(tokens[i].Text, name) {
					continue next
				}
			}
			if found == nil {
				found = map[int]bool{}
			}
			found[v.literal] = true
		}
	}
	return found
}

// namesWord reports whether text holds name as a whole word, in any
// letter case.
func namesWord(text, name string) bool {
	upper := strings.ToUpper(text)
	wordRune := func(r rune) bool { return r == '_' || unicode.IsLetter(r) || unicode.IsDigit(r) }
	for from := 0; ; {
		at := strings.Index(upper[from:], name)
		if at < 0 {
			return false
		}
		at += from
		before, _ := utf8.DecodeLastRuneInString(upper[:at])
		after, _ := utf8.DecodeRuneInString(upper[at+len(name):])
		if (at == 0 || !wordRune(before)) && (at+len(name) == len(upper) || !wordRune(after)) {
			return true
		}
		from = at + len(name)
	}
}

// stringPlace is where a string literal starts: its 0-based line and its
// place among the strings that start on that line.
type stringPlace struct{ line, nth int }

// stringPlaces returns the place of every string token, by its index.
func stringPlaces(tokens []lexer.Token) map[int]stringPlace {
	places := map[int]stringPlace{}
	line, nth := -1, 0
	for i, t := range tokens {
		if t.Type != lexer.TokenString {
			continue
		}
		if t.Line-1 != line {
			line, nth = t.Line-1, 0
		}
		places[i] = stringPlace{line, nth}
		nth++
	}
	return places
}
