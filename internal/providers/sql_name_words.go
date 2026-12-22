package providers

import "strings"

// A word of the keyword or function list can be the name of a column, an
// alias or a table: Count, Year, Level, Key, Date. Keyword casing is for
// the word used as a keyword. Used as a name it is an identifier, and
// follows ssl.format.sql.identifierCase, which by default keeps the casing
// it was written in. SQL is not parsed here, so the use is read from where
// the word stands; where that does not show a name, the word stays what
// the list says it is.

// sqlNameKeywords are the keywords that are also everyday column names.
// The words that carry a statement's structure (SELECT, FROM, JOIN, CASE,
// END ...) are not among them: no column is named so in practice, and
// layout depends on them.
var sqlNameKeywords = map[string]bool{
	"KEY": true, "DATE": true, "LEVEL": true, "NUMBER": true, "FIRST": true, "LAST": true, "NEXT": true,
	"START": true, "ROW": true, "ROWS": true, "RANGE": true, "LIMIT": true, "OFFSET": true, "PERCENT": true, "TIES": true,
	"SEQUENCE": true, "PARTITION": true, "INTERVAL": true, "PRIOR": true,
}

// sqlOperandStarts are the keywords an operand follows.
var sqlOperandStarts = map[string]bool{
	"SELECT": true, "DISTINCT": true, "WHERE": true, "AND": true, "OR": true, "NOT": true, "ON": true, "BY": true,
	"HAVING": true, "CASE": true, "WHEN": true, "THEN": true, "ELSE": true, "SET": true, "BETWEEN": true,
	"LIKE": true, "RETURNING": true,
}

// sqlTableStarts are the keywords a table name follows.
var sqlTableStarts = map[string]bool{"FROM": true, "JOIN": true, "INTO": true, "UPDATE": true}

// sqlOperandEnds are the keywords that can follow an operand.
var sqlOperandEnds = map[string]bool{
	"FROM": true, "AS": true, "AND": true, "OR": true, "IS": true, "IN": true, "NOT": true, "LIKE": true,
	"BETWEEN": true, "ASC": true, "DESC": true, "THEN": true, "ELSE": true, "END": true, "WHEN": true,
	"WHERE": true, "GROUP": true, "ORDER": true, "HAVING": true, "UNION": true, "INTERSECT": true,
	"EXCEPT": true, "MINUS": true, "ON": true, "INNER": true, "LEFT": true, "RIGHT": true, "FULL": true,
	"CROSS": true, "JOIN": true, "NATURAL": true, "NULLS": true, "FETCH": true, "OFFSET": true, "LIMIT": true,
	"FOR": true, "INTO": true, "SET": true, "VALUES": true, "USING": true, "COLLATE": true, "CONNECT": true,
	"START": true, "ROWS": true, "RANGE": true,
}

// sqlDateParts are the function names that are also the name of a part of
// a date: `YEAR(d)`, and `DATEADD(YEAR, 1, d)`, `INTERVAL '1' YEAR`.
var sqlDateParts = map[string]bool{
	"YEAR": true, "MONTH": true, "DAY": true, "HOUR": true, "MINUTE": true, "SECOND": true,
}

// sqlKeywordArgumentFunctions are the functions whose first argument is a
// date part or a type, not a value: `DATEADD(DAY, 1, d)`, `CONVERT(DATE, d)`.
var sqlKeywordArgumentFunctions = map[string]bool{
	"DATEADD": true, "DATEDIFF": true, "DATEDIFF_BIG": true, "DATEPART": true, "DATENAME": true,
	"DATETRUNC": true, "DATE_TRUNC": true, "DATE_PART": true, "EXTRACT": true,
	"TIMESTAMPADD": true, "TIMESTAMPDIFF": true, "CONVERT": true, "TRY_CONVERT": true,
}

// sqlDefinitionWords start a statement that names types, where `d DATE,`
// is a column and its type and not a value and its alias.
var sqlDefinitionWords = map[string]bool{"CREATE": true, "ALTER": true, "DECLARE": true}

// markSQLNameWords turns the keywords and function names that are used as
// a name into identifiers.
func markSQLNameWords(tokens []SQLToken) {
	upper := func(i int) string {
		if i < 0 || i >= len(tokens) {
			return ""
		}
		return strings.ToUpper(tokens[i].Text)
	}
	keyword := func(i int, words map[string]bool) bool {
		return i >= 0 && i < len(tokens) && tokens[i].Type == SQLTokenKeyword && words[upper(i)]
	}
	// LEVEL is a pseudo-column of a hierarchical query, and types are
	// named in a definition.
	hierarchical, definition := false, false
	for i, t := range tokens {
		hierarchical = hierarchical || t.Type == SQLTokenKeyword && upper(i) == "CONNECT"
		definition = definition || sqlDefinitionWords[upper(i)]
	}
	endsOperand := func(i int) bool {
		if i >= len(tokens) {
			return true
		}
		switch t := tokens[i]; {
		case t.Text == "," || t.Text == ")" || t.Text == ";":
			return true
		case t.Type == SQLTokenOperator:
			return true
		}
		return keyword(i, sqlOperandEnds)
	}
	startsOperand := func(i int) bool {
		if i < 0 {
			return false
		}
		switch t := tokens[i]; {
		case t.Text == "," || t.Text == "(":
			return true
		case t.Type == SQLTokenOperator:
			return true
		}
		return keyword(i, sqlOperandStarts)
	}

	for i := range tokens {
		word := upper(i)
		if upper(i+1) == "(" {
			continue // a call, or a keyword with its list: `COUNT(`, `KEY (`
		}
		// The first argument of DATEADD and the like is a keyword.
		if upper(i-1) == "(" && sqlKeywordArgumentFunctions[upper(i-2)] {
			continue
		}
		switch tokens[i].Type {
		case SQLTokenFunction:
			// A function is called. Written without `(` the word is a
			// name, but for the functions that take none, and the uses
			// that are keywords.
			switch {
			case sqlBareFunctions[word], word == "CONNECT_BY_ROOT":
				continue
			case word == "DENSE_RANK" && (upper(i+1) == "FIRST" || upper(i+1) == "LAST"):
				continue // KEEP (DENSE_RANK FIRST ORDER BY ...)
			case sqlDateParts[word] && (upper(i-2) == "INTERVAL" || upper(i-1) == "TO" || upper(i+1) == "TO"):
				continue // INTERVAL '1' YEAR, INTERVAL '1-2' YEAR TO MONTH
			}
			tokens[i].Type = SQLTokenIdentifier
		case SQLTokenKeyword:
			if !sqlNameKeywords[word] || word == "LEVEL" && hierarchical {
				continue
			}
			// A window frame: OVER (ROWS BETWEEN ...).
			if (word == "ROWS" || word == "RANGE") && upper(i-1) == "(" && upper(i+1) == "BETWEEN" {
				continue
			}
			named := i+1 < len(tokens) && tokens[i+1].Type == SQLTokenIdentifier
			switch {
			case startsOperand(i-1) && endsOperand(i+1):
				// A whole operand: `SELECT Level,`, `AND Key = 1`.
			case keyword(i-1, sqlTableStarts) && (endsOperand(i+1) || named):
				// A table, with or without an alias: `FROM Sequence s`.
			case !definition && i > 0 && (tokens[i-1].Type == SQLTokenIdentifier || tokens[i-1].Text == ")") &&
				(upper(i+1) == "," || keyword(i+1, map[string]bool{"FROM": true})):
				// An alias written without AS: `MAX(lvl) Level,`.
			default:
				continue
			}
			tokens[i].Type = SQLTokenIdentifier
		}
	}
}
