package providers

import (
	"strings"
	"unicode/utf8"
)

// builderList is the data source's own :PARAMETERS as the SSL data
// source builder reads it: from the file's text, not its statements (the
// SSL runner's data_source_builder, from the compiler's source).
type builderList struct {
	at    int      // byte offset of the :PARAMETERS taken; -1 for none
	items [][2]int // each item's byte span, up to its ',' or ';'
	// fail is the builder's refusal of the list, "" for none, about the
	// text at failAt; a missing default is left to the items.
	fail   string
	failAt int
}

// builderSpace is the white space the builder takes after :PARAMETERS
// and trims from an item (.NET's).
func builderSpace(r rune) bool {
	switch {
	case r >= 0x09 && r <= 0x0d, r == 0x20, r == 0x85, r == 0xa0, r == 0x1680, r == 0x180e,
		r >= 0x2000 && r <= 0x200a, r == 0x2028, r == 0x2029, r == 0x202f, r == 0x205f, r == 0x3000:
		return true
	}
	return false
}

// sslBuilderParameters reads text as the builder does: the first
// `:PARAMETERS`, in capitals and followed by white space, outside a quoted
// span ('…' or "…", over lines), a bracket span ([…]) and a comment up to
// its first ';' — a quote that a :REGION body opens pairs with the next
// one wherever it is. Its list runs to the first ';' outside quotes and
// brackets, a comment's ';' and quotes and brackets among them, and splits
// at every ',' there.
func sslBuilderParameters(text string) builderList {
	b := builderList{at: -1}
	for i := 0; i < len(text); i++ {
		switch c := text[i]; {
		case c == '\'' || c == '"':
			if j := strings.IndexByte(text[i+1:], c); j >= 0 {
				i += j + 1
			}
		case c == '[':
			if j := strings.IndexAny(text[i+1:], "[]"); j >= 0 && text[i+1+j] == ']' {
				i += j + 1
			}
		case strings.HasPrefix(text[i:], "/*"):
			if j := strings.IndexByte(text[i+2:], ';'); j >= 0 {
				i += j + 2
			}
		case strings.HasPrefix(text[i:], ":PARAMETERS"):
			rest := text[i+len(":PARAMETERS"):]
			if strings.HasPrefix(rest, ";") {
				b.at, b.fail, b.failAt = i, "an empty list", i
				return b
			}
			if r, _ := utf8.DecodeRuneInString(rest); rest != "" && builderSpace(r) {
				b.at = i
				b.readList(text, i+len(":PARAMETERS"))
				return b
			}
		}
	}
	return b
}

// readList reads the list from start, as _parse_parameters does.
func (b *builderList) readList(text string, start int) {
	var quote byte // the character that closes the quoted span, 0 for none
	braces, parens, from := 0, 0, start
	opened := -1 // where the open quote or bracket began
	for i := start; i < len(text); i++ {
		c := text[i]
		switch {
		case c == '"' || c == '\'' || c == '[' || c == ']':
			switch {
			case quote != 0:
				if c == quote {
					quote = 0
				}
			case c == ']':
				b.fail, b.failAt = "a ']' that closes nothing", i
				return
			case c == '[':
				quote, opened = ']', i
			default:
				quote, opened = c, i
			}
		case quote != 0:
		case c == '{' || c == '(':
			if braces == 0 && parens == 0 {
				opened = i
			}
			if c == '{' {
				braces++
			} else {
				parens++
			}
		case c == '}' || c == ')':
			if c == '}' {
				braces--
			} else {
				parens--
			}
			if braces < 0 || parens < 0 {
				b.fail, b.failAt = "a '"+string(c)+"' that closes nothing", i
				return
			}
		case (c == ',' || c == ';') && braces == 0 && parens == 0:
			if strings.TrimFunc(text[from:i], builderSpace) == "" {
				b.fail, b.failAt = "an empty item", i
				return
			}
			b.items = append(b.items, [2]int{from, i})
			from = i + 1
			if c == ';' {
				return
			}
		}
	}
	switch {
	case quote != 0 || braces != 0 || parens != 0:
		b.fail, b.failAt = "a quote or bracket that is never closed", opened
	default:
		b.fail, b.failAt = "no ';' to end it", b.at
	}
}

// builderPosition is the position of the byte offset at in text.
func builderPosition(text string, at int) Position {
	line := strings.Count(text[:at], "\n")
	return Position{Line: line, Character: utf8.RuneCountInString(text[strings.LastIndexByte(text[:at], '\n')+1 : at])}
}

// builderRange is the range of text[from:to] with its white space trimmed.
func builderRange(text string, from, to int) Range {
	item := text[from:to]
	from += len(item) - len(strings.TrimLeftFunc(item, builderSpace))
	to -= len(item) - len(strings.TrimRightFunc(item, builderSpace))
	return Range{Start: builderPosition(text, from), End: builderPosition(text, max(from, to))}
}
