package providers

import (
	"slices"
	"sync"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// lastLex holds the text lexText read last and its tokens. A request at
// the caret (highlight, definition, references, rename) is answered by
// several readers of the same text, and each lexed it again: up to eight
// times for one rename.
var lastLex struct {
	sync.Mutex
	text   string
	tokens []lexer.Token
	roles  []parser.IdentifierRole // worked out when first asked for
	runs   int                     // times the lexer ran, for the test that keeps this so
	ruled  int                     // times the roles were worked out, for the same test
}

// lexText returns the lexer's tokens for text, lexing it only when it is
// not the text read last. Each caller gets its own copy of the tokens.
func lexText(text string) []lexer.Token {
	return slices.Clone(lexShared(text))
}

// LexShared returns the lexer's read-only token slice for text, reusing the
// cached slice when text matches the last lexed document. Callers must not
// mutate the returned slice.
func LexShared(text string) []lexer.Token {
	return lexShared(text)
}

// lexShared is lexText for a caller that only reads the tokens: it gets
// the memo's own, with no copy (14 MB at 20,000 lines).
func lexShared(text string) []lexer.Token {
	lastLex.Lock()
	if lastLex.tokens != nil && lastLex.text == text {
		tokens := lastLex.tokens
		lastLex.Unlock()
		return tokens
	}
	lastLex.runs++
	lastLex.Unlock()

	tokens := lexer.NewLexer(text).Tokenize()
	lastLex.Lock()
	lastLex.text, lastLex.tokens, lastLex.roles = text, tokens, nil
	lastLex.Unlock()
	return tokens
}

// lexRoles returns the identifier roles of lexShared(text)'s tokens. A
// request at the caret asks the role of its word up to seven times, and
// each classified the whole file again. Callers only read them.
func lexRoles(text string) ([]lexer.Token, []parser.IdentifierRole) {
	tokens := lexShared(text)
	lastLex.Lock()
	defer lastLex.Unlock()
	if lastLex.text == text && lastLex.roles != nil {
		return tokens, lastLex.roles
	}
	lastLex.ruled++
	roles := parser.IdentifierRoles(tokens)
	if lastLex.text == text {
		lastLex.roles = roles
	}
	return tokens, roles
}

// occMemo keeps the occurrences of the last texts asked about. A rename
// asks about the same file several times (its refusal check, the reads
// it leaves, whether it passes code on), between asking about the files
// it includes, and each scanned the file again. Callers only read them.
var occMemo struct {
	sync.Mutex
	entries [4]struct {
		text   string
		tokens []lexer.Token
		all    []occurrence
	}
	next int
}

// occurrencesShared returns lexShared(text)'s tokens and the occurrences
// scanOccurrencesWith finds in them, from occMemo when it can.
func occurrencesShared(text string) ([]lexer.Token, []occurrence) {
	occMemo.Lock()
	for _, e := range occMemo.entries {
		if e.all != nil && e.text == text {
			occMemo.Unlock()
			return e.tokens, e.all
		}
	}
	occMemo.Unlock()
	tokens, roles := lexRoles(text)
	all := scanOccurrencesWith(tokens, roles)
	if all == nil {
		all = []occurrence{}
	}
	occMemo.Lock()
	e := &occMemo.entries[occMemo.next]
	e.text, e.tokens, e.all = text, tokens, all
	occMemo.next = (occMemo.next + 1) % len(occMemo.entries)
	occMemo.Unlock()
	return tokens, all
}
