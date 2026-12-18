package providers

import (
	"strings"

	"starlims-lsp/internal/lexer"
)

// formatLex lexes text for the formatter: the lexer's tokens, with a call
// chain's member read as one where the lexer took its name for a keyword.
func formatLex(text string) []lexer.Token {
	return readChainMembers(lexer.NewLexer(text).Tokenize())
}

// readChainMembers rereads the keyword tokens that are members of a call
// chain. After a receiver the lexer reads `:Word` as member access, on a
// later line too, but for a word that is an SSL keyword: there the text can
// be a statement that lost its ';' before the keyword (`nA := nB` then
// `:ENDIF;`) or a chain that goes on with a member of that name (`oRandom`
// then `:Next(10)`), and the lexer takes the keyword so the lost ';' is
// reported. Formatting on that reading put a ';' before the member and
// wrote it as the keyword: one statement that ran became two that do not
// (`nPick := oRandom;` and `:NEXT (10);`).
//
// So the formatter reads the keyword only where the code after the word can
// belong to that keyword's statement, and the member where it cannot: where
// what follows on the line only ever follows a value (chainMemberFollows).
// A member becomes the two tokens the lexer gives for one written directly
// after its receiver, and everything downstream treats it as it treats
// `:Replace(...)` on a continuation line.
func readChainMembers(tokens []lexer.Token) []lexer.Token {
	var out []lexer.Token
	var before lexer.Token // the last code token, as it is read
	member := -1           // index of the last token read as a member
	for i, t := range tokens {
		// A `:Word` written directly after a member is the next one, as
		// it is directly after any name.
		if isColonWord(t) && (member == i-1 && i > 0 || isChainMember(tokens, i, before)) {
			if out == nil {
				out = append(make([]lexer.Token, 0, len(tokens)+1), tokens[:i]...)
			}
			name := lexer.Token{Type: lexer.TokenIdentifier, Text: t.Text[1:], Line: t.Line, Column: t.Column + 1, Offset: t.Offset + 1}
			out = append(out, lexer.Token{Type: lexer.TokenPunctuation, Text: ":", Line: t.Line, Column: t.Column, Offset: t.Offset}, name)
			before, member = name, i
			continue
		}
		if out != nil {
			out = append(out, t)
		}
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			before = t
		}
	}
	if out == nil {
		return tokens
	}
	return out
}

// isColonWord reports whether t is a keyword token written `:Word`.
func isColonWord(t lexer.Token) bool {
	return t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") && len(t.Text) > 1
}

// isChainMember reports whether the `:Word` at tokens[i], which follows
// the code token before, is a member of the chain before ends.
func isChainMember(tokens []lexer.Token, i int, before lexer.Token) bool {
	if !endsChainReceiver(before) {
		return false
	}
	word := strings.ToUpper(tokens[i].Text[1:])
	// A :REGION line is followed by a body the lexer has already read as
	// raw text, and a :LABEL form holds its label's text: both stay the
	// lexer's.
	if strings.HasSuffix(word, "REGION") || strings.HasPrefix(word, "LABEL") {
		return false
	}
	// `:Error:Message`: the lexer reads the second word as a keyword as
	// well, since it follows one. A word that is no keyword's is a member
	// name, and so is the one it is written after.
	if i+1 < len(tokens) && isColonWord(tokens[i+1]) && !isKeywordName(tokens[i+1].Text[1:]) {
		return true
	}
	next := nextSignificantOnLine(tokens, i)
	if next == nil {
		return false
	}
	return chainMemberFollows(*next, !takesOperand(word))
}

// endsChainReceiver mirrors the lexer's test for what a member-access
// colon may follow: a name, a closing `)` or `]`, or NIL.
func endsChainReceiver(t lexer.Token) bool {
	return t.Type == lexer.TokenIdentifier || (t.Type == lexer.TokenPunctuation && (t.Text == ")" || t.Text == "]")) ||
		(t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, "NIL"))
}

// takesOperand reports whether a keyword's statement holds more than the
// keyword: an expression, a list of names, or a :FOR header's bounds.
func takesOperand(word string) bool {
	return operandKeywords[word] || declarationOperandKeywords[word] || word == "TO" || word == "STEP"
}

// chainMemberFollows reports whether next, the code after a `:Word` on its
// line, can only follow a member and never a keyword. A further `:`, an
// assignment, a comma and a closing delimiter follow a value; no keyword's
// statement goes on with one. An opening `(` and an operator follow a
// keyword that takes an operand (`:RETURN (nA);`, `:RETURN -1;`) but not
// one that stands alone (`:NEXT`, `:ENDIF`, `:ELSE`), so after those they
// make the word a member too; a binary operator, which starts no operand,
// does after any keyword. A `;`, the end of the line and the start of an
// operand leave the keyword: `nA := nB` then `:ENDIF;` is a lost ';', which
// fmt.semicolon_enforcement repairs.
func chainMemberFollows(next lexer.Token, standsAlone bool) bool {
	switch {
	case isMemberAccessColon(next), next.Text == ":=", next.Text == ",", isCloseParen(next):
		return true
	case next.Text == "(":
		return standsAlone
	case next.Type == lexer.TokenOperator:
		return standsAlone || !startsOperand(next)
	}
	return false
}

// startsOperand reports whether an operator can stand before its operand:
// a sign, a negation, or a prefix increment or decrement.
func startsOperand(op lexer.Token) bool {
	switch strings.ToUpper(op.Text) {
	case "+", "-", "!", ".NOT.", "++", "--":
		return true
	}
	return false
}
