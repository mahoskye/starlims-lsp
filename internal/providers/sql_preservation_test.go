package providers

import (
	"fmt"
	"strings"
	"unicode"
)

// sqlReading is what layout must not change about a piece of SQL: every
// character outside whitespace, in order and ignoring the case of words,
// and for each neighboring pair whether the author separated it. It is
// deliberately not built on SQLLexer, which is the code under test.
type sqlReading struct {
	char      rune
	spaced    bool // whitespace before it
	inLiteral bool // part of quoted text
}

func readSQL(sql string) []sqlReading {
	var out []sqlReading
	var closer rune
	spaced := false
	for _, r := range sql {
		if closer != 0 {
			out = append(out, sqlReading{r, false, true})
			if r == closer {
				closer = 0
			}
			continue
		}
		if unicode.IsSpace(r) {
			spaced = true
			continue
		}
		out = append(out, sqlReading{unicode.ToLower(r), spaced, false})
		spaced = false
		switch r {
		case '\'', '"':
			closer = r
		case '[':
			closer = ']'
		}
	}
	return out
}

// sqlReadingChange describes the first difference in how two texts read, ""
// when there is none. Space may be added or removed only where it cannot
// join two words, split one, or split an operator.
func sqlReadingChange(before, after string) string {
	a, b := readSQL(before), readSQL(after)
	isWord := func(r rune) bool {
		return unicode.IsLetter(r) || unicode.IsDigit(r) || strings.ContainsRune("_#$@", r)
	}
	operators := map[string]bool{"<=": true, ">=": true, "<>": true, "!=": true, "||": true, "--": true,
		"=>": true, "->": true, "**": true, "<<": true, ">>": true, "!<": true, "!>": true, "^=": true, ":=": true,
		"+=": true, "-=": true, "*=": true, "/=": true, "%=": true}
	for i := range a {
		if i >= len(b) || a[i].char != b[i].char {
			return fmt.Sprintf("text changed at character %d", i)
		}
		if i == 0 || a[i].inLiteral || a[i].spaced == b[i].spaced {
			continue
		}
		words := isWord(a[i-1].char) && isWord(a[i].char)
		// A digit may be parted from the keyword after it: `1AND`.
		if words && !a[i].spaced && unicode.IsDigit(a[i-1].char) {
			var word strings.Builder
			for _, c := range a[i:] {
				if !unicode.IsLetter(c.char) || c.spaced && word.Len() > 0 {
					break
				}
				word.WriteRune(unicode.ToUpper(c.char))
			}
			words = !SQLKeywords[word.String()]
		}
		if pair := string(a[i-1].char) + string(a[i].char); words || operators[pair] {
			var near strings.Builder
			for _, c := range a[max(0, i-12):min(len(a), i+12)] {
				near.WriteRune(c.char)
			}
			return fmt.Sprintf("spacing inside %q changed (near %q)", pair, near.String())
		}
	}
	if len(b) > len(a) {
		return "text added at the end"
	}
	return ""
}
