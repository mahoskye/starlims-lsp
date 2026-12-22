package providers

import (
	"strings"
	"unicode"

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

	// Read once for every candidate: the names a procedure uses without
	// declaring them, and the words each text holds. Looking through every
	// procedure and every text again for each variable was quadratic in
	// the file.
	borrowed := map[string]bool{}
	for _, sc := range scopes {
		for name, o := range sc {
			if !o.declared && (o.barred || o.assigned > 0 || o.queries > 0) {
				borrowed[name] = true
			}
		}
	}
	var named map[string][]int // upper-cased word -> the texts it stands in
	namedElsewhere := func(name string, literal int) bool {
		if named == nil {
			named = map[string][]int{}
			for _, i := range texts {
				for _, word := range textWords(tokens[i].Text) {
					if at := named[word]; len(at) == 0 || at[len(at)-1] != i {
						named[word] = append(at, i)
					}
				}
			}
		}
		for _, i := range named[name] {
			if i != literal {
				return true
			}
		}
		return false
	}

	var found map[int]bool
	var strNames *StringNames
	for _, sc := range scopes {
		for name, v := range sc {
			if !v.declared || v.barred || v.assigned != 1 || v.queries == 0 || public[name] ||
				borrowed[name] || namedElsewhere(name, v.literal) {
				continue
			}
			// A name built from pieces (`GetByName("s" + "SQL")`) may be
			// this one, as rename reads it. Read the file's strings once.
			if strNames == nil {
				sn := StringNamesOf(tokens)
				strNames = &sn
			}
			if strNames.MayName(strings.ToLower(name)) {
				continue
			}
			if found == nil {
				found = map[int]bool{}
			}
			found[v.literal] = true
		}
	}
	return found
}

// textWords returns the words of text, upper-cased: its longest runs of
// letters, digits and '_'. A name stands in a text when it is one of them.
func textWords(text string) []string {
	upper := strings.ToUpper(text)
	wordRune := func(r rune) bool { return r == '_' || unicode.IsLetter(r) || unicode.IsDigit(r) }
	var words []string
	start := -1
	for at, r := range upper {
		switch {
		case wordRune(r) && start < 0:
			start = at
		case !wordRune(r) && start >= 0:
			words = append(words, upper[start:at])
			start = -1
		}
	}
	if start >= 0 {
		words = append(words, upper[start:])
	}
	return words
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
