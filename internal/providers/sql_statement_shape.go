package providers

import (
	"strings"
	"unicode"
)

// HasSQLStatementShape reports whether content is laid out as a SQL
// statement is, clause by clause: `SELECT list FROM table`, `INSERT INTO
// table`, `UPDATE table SET column =`, `DELETE FROM table`, and after
// those only what the statement can go on with. It is the test for a
// string that no SQL function takes (ssl.format.sql.detectSQLStrings): a
// message that starts with a SQL verb passes IsSQLString when its words
// happen to fall like a statement's ("Select Sample, Test, Result from the
// grid and click Export"), and was laid out as SQL. Here `and` cannot
// follow a table, a condition holds a comparison, and so on, which
// sentences do not keep up.
//
// A statement may stop anywhere after its opening clause, since strings
// are joined into statements at run time (`"... where custid = " + nCust`).
// continued says the string is the left side of such a join; only then may
// it end in a `.` (`"... from dbo." + sTable`), which otherwise ends a
// sentence.
//
// The text inside parentheses is not read: a subquery or an argument list
// counts as one operand. Outside them the statement also holds none of
// the words of sqlNeverNames.
func HasSQLStatementShape(content string, continued bool) bool {
	p := newSQLShape(layoutSQLTokens(NewSQLLexer(content).Tokenize()))
	if p.end() {
		return false
	}
	if last := p.toks[len(p.toks)-1]; !continued && last.Text == "." && last.Type == SQLTokenPunctuation {
		return false
	}
	for _, t := range p.toks {
		if t.Type == SQLTokenIdentifier && sqlNeverNames[strings.ToLower(t.Text)] {
			return false
		}
	}
	for {
		if !p.statement() {
			return false
		}
		// What a statement's reader leaves unread it does not judge: the
		// body of a MERGE or of DDL, and what follows a closing
		// parenthesis nothing opened, where the string ends a statement
		// begun in another.
		for !p.end() && !p.is(";") {
			p.pos++
		}
		p.pos++
		if p.end() {
			return true
		}
	}
}

// sqlNeverNames are words a sentence is full of and no table, column or
// alias is called. "Select one from the list" has every clause a query
// needs: only `the` says it is none.
var sqlNeverNames = map[string]bool{
	"the": true, "this": true, "that": true, "these": true, "those": true,
	"your": true, "our": true, "their": true, "its": true, "my": true,
}

// sqlTokenGroup is a parenthesized group or an ODBC escape, read as one
// operand.
const sqlTokenGroup SQLTokenType = -1

// sqlShape reads the top level of a statement.
type sqlShape struct {
	toks []SQLToken
	pos  int
	// refs holds, in upper case, the names and aliases of the tables read.
	refs []string
}

// newSQLShape drops comments and folds every group into one token. A group
// that is never closed runs to the end, as in `"... in (" + sList + ")"`.
func newSQLShape(tokens []SQLToken) *sqlShape {
	closer := map[string]string{"(": ")", "{": "}"}
	p := &sqlShape{}
	for i := 0; i < len(tokens); i++ {
		t := tokens[i]
		if t.Type == SQLTokenComment || t.Type == SQLTokenHint {
			continue
		}
		if end, ok := closer[t.Text]; ok && t.Type == SQLTokenPunctuation {
			depth := 1
			for i++; i < len(tokens) && depth > 0; i++ {
				switch {
				case tokens[i].Type != SQLTokenPunctuation:
				case tokens[i].Text == t.Text:
					depth++
				case tokens[i].Text == end:
					depth--
				}
			}
			i--
			t.Type = sqlTokenGroup
		}
		p.toks = append(p.toks, t)
	}
	return p
}

func (p *sqlShape) end() bool { return p.pos >= len(p.toks) }

// at returns the token i places ahead, or a zero token past the end.
func (p *sqlShape) at(i int) SQLToken {
	if p.pos+i < len(p.toks) && p.pos+i >= 0 {
		return p.toks[p.pos+i]
	}
	return SQLToken{Type: SQLTokenWhitespace}
}

// is reports whether the current token is the punctuation text.
func (p *sqlShape) is(text string) bool {
	t := p.at(0)
	return t.Type == SQLTokenPunctuation && t.Text == text
}

func (p *sqlShape) group() bool { return p.at(0).Type == sqlTokenGroup }

// word reports whether the current token is one of the given words,
// written as a word: SQL's own (FROM, SET) or one of a dialect (EXEC).
func (p *sqlShape) word(words ...string) bool { return isSQLWord(p.at(0), words...) }

func isSQLWord(t SQLToken, words ...string) bool {
	if t.Type != SQLTokenKeyword && t.Type != SQLTokenFunction && t.Type != SQLTokenIdentifier {
		return false
	}
	for _, w := range words {
		if strings.EqualFold(t.Text, w) {
			return true
		}
	}
	return false
}

// isBareSQLWord reports whether t is a plain word that is no keyword: all
// letters, as most words of a sentence are. A name such as `sample_id`,
// `emp#` or `@id` is not one, and nothing is concluded from it.
func isBareSQLWord(t SQLToken) bool {
	if t.Type != SQLTokenIdentifier || t.Text == "" {
		return false
	}
	for _, r := range t.Text {
		if !unicode.IsLetter(r) {
			return false
		}
	}
	return true
}

// isSQLObjectName reports whether t can name a table, a procedure or a
// column: a word that is no keyword, or a quoted name.
func isSQLObjectName(t SQLToken) bool {
	return t.Type == SQLTokenIdentifier || t.Type == SQLTokenFunction ||
		(t.Type == SQLTokenString && (strings.HasPrefix(t.Text, `"`) || strings.HasPrefix(t.Text, "[")))
}

func (p *sqlShape) statement() bool {
	switch {
	case p.word("SELECT"):
		return p.selectStatement()
	case p.word("INSERT"):
		return p.insertStatement()
	case p.word("UPDATE"):
		return p.updateStatement()
	case p.word("DELETE"):
		return p.deleteStatement()
	case p.word("MERGE"):
		return p.mergeStatement()
	case p.word("WITH"):
		return p.withStatement()
	case p.word("CREATE", "ALTER", "DROP"):
		return p.ddlStatement()
	case p.word("TRUNCATE"):
		p.pos++
		if !p.word("TABLE") {
			return false
		}
		p.pos++
		return p.name() && (p.statementEnd() || p.word("DROP", "REUSE", "CASCADE", "RESTART", "CONTINUE"))
	case p.word("EXEC", "EXECUTE"):
		return p.execStatement()
	case p.word("CALL"):
		p.pos++
		if !p.name() || !p.group() {
			return false
		}
		p.pos++
		return p.statementEnd()
	case p.word("GRANT"):
		return p.grantStatement("TO")
	case p.word("REVOKE"):
		return p.grantStatement("FROM")
	}
	return false
}

// statementEnd reports whether the statement can be over here.
func (p *sqlShape) statementEnd() bool { return p.end() || p.is(";") || p.is(")") }

// name reads `name`, `owner.name`, `db..name`; the string may stop after a
// `.`. The last part is kept in refs.
func (p *sqlShape) name() bool {
	if !isSQLObjectName(p.at(0)) {
		return false
	}
	last := p.at(0)
	p.pos++
	for p.is(".") {
		p.pos++
		for p.is(".") {
			p.pos++
		}
		if p.end() {
			break
		}
		if !isSQLObjectName(p.at(0)) {
			return false
		}
		last = p.at(0)
		p.pos++
	}
	p.refs = append(p.refs, strings.ToUpper(last.Text))
	return true
}

// sqlListStops are the keywords that stand in no list of expressions
// outside parentheses and CASE: a select list, GROUP BY, ORDER BY. They are
// also the words that join the parts of a sentence.
var sqlListStops = map[string]bool{
	"AND": true, "OR": true, "NOT": true, "TO": true, "BY": true, "OF": true, "FOR": true, "ON": true,
	"WITH": true, "IN": true, "IS": true, "LIKE": true, "BETWEEN": true, "SET": true, "WHERE": true,
	"WHEN": true, "THEN": true, "ELSE": true, "ONLY": true, "USING": true, "VALUES": true,
	"ORDER": true, "HAVING": true, "JOIN": true,
}

// list reads a list of expressions up to (not including) index until.
// Two plain words never stand side by side in one, and the words of
// sqlListStops only inside CASE ... END.
func (p *sqlShape) list(until int) bool {
	inCase, prevBare := 0, false
	for ; p.pos < until; p.pos++ {
		t := p.at(0)
		bare := isBareSQLWord(t)
		if bare && prevBare {
			return false
		}
		prevBare = bare
		if t.Type != SQLTokenKeyword {
			continue
		}
		switch u := strings.ToUpper(t.Text); {
		case u == "CASE":
			inCase++
		case u == "END" && inCase > 0:
			inCase--
		case inCase == 0 && sqlListStops[u]:
			return false
		}
	}
	return true
}

// find returns the index of the first of the keywords from the current
// token on, before the statement's `;`, or -1.
func (p *sqlShape) find(words ...string) int {
	for i := p.pos; i < len(p.toks); i++ {
		t := p.toks[i]
		if t.Type == SQLTokenPunctuation && t.Text == ";" {
			break
		}
		if t.Type == SQLTokenKeyword && isSQLWord(t, words...) {
			return i
		}
	}
	return -1
}

func (p *sqlShape) selectStatement() bool {
	p.pos++
	from := p.find("FROM")
	if from < 0 {
		return p.selectWithoutFrom()
	}
	if from == p.pos || !p.list(from) {
		return false
	}
	p.pos = from + 1
	return p.tables() && p.tail()
}

// sqlBareFunctions are the functions written without parentheses.
var sqlBareFunctions = map[string]bool{
	"SYSDATE": true, "SYSTIMESTAMP": true, "CURRENT_DATE": true, "CURRENT_TIME": true, "ROWNUM": true, "ROWID": true,
}

// sqlValueKeywords are the keywords an expression with no table holds.
var sqlValueKeywords = map[string]bool{
	"AS": true, "NULL": true, "CASE": true, "WHEN": true, "THEN": true, "ELSE": true, "END": true,
	"AND": true, "OR": true, "NOT": true, "IS": true, "IN": true, "LIKE": true, "BETWEEN": true,
	"DISTINCT": true, "TOP": true, "NEXTVAL": true, "CURRVAL": true, "EXISTS": true,
}

// selectWithoutFrom reads `SELECT 1`, `SELECT GETDATE()`, `SELECT @@ROWCOUNT`,
// `SELECT seq.NEXTVAL`: values, calls and variables. A plain word needs a
// table to come from, so "Select a sample first" is none.
func (p *sqlShape) selectWithoutFrom() bool {
	start := p.pos
	for ; !p.end() && !p.is(";"); p.pos++ {
		t := p.at(0)
		called := p.at(1).Type == sqlTokenGroup
		dotted := p.at(1).Text == "." || p.at(-1).Text == "."
		alias := isSQLWord(p.at(-1), "AS") && p.at(-1).Type == SQLTokenKeyword
		switch {
		case isBareSQLWord(t) && !called && !dotted && !alias:
			return false
		case t.Type == SQLTokenFunction && !called && !alias && !sqlBareFunctions[strings.ToUpper(t.Text)]:
			return false
		case t.Type == SQLTokenKeyword && !sqlValueKeywords[strings.ToUpper(t.Text)]:
			return false
		}
	}
	return p.pos > start
}

// table reads one table reference: a name or a subquery, a table hint, and
// an alias.
func (p *sqlShape) table() bool {
	switch {
	case p.group():
		p.pos++
	case p.name():
		if p.group() { // a table function's arguments
			p.pos++
		}
	default:
		return false
	}
	p.tableHint()
	if p.word("AS") {
		p.pos++
	}
	if p.at(0).Type == SQLTokenIdentifier {
		p.refs = append(p.refs, strings.ToUpper(p.at(0).Text))
		p.pos++
	}
	p.tableHint()
	return true
}

func (p *sqlShape) tableHint() {
	if p.word("WITH") && p.at(1).Type == sqlTokenGroup {
		p.pos += 2
	}
}

// tables reads the references of a FROM clause and their joins.
func (p *sqlShape) tables() bool {
	if !p.table() {
		return false
	}
	for {
		switch {
		case p.is(","):
			p.pos++
			if p.end() {
				return true
			}
			if !p.table() {
				return false
			}
		case p.at(0).Type == SQLTokenKeyword && p.word("JOIN", "INNER", "LEFT", "RIGHT", "FULL", "CROSS", "NATURAL", "OUTER"):
			for p.word("INNER", "LEFT", "RIGHT", "FULL", "CROSS", "NATURAL", "OUTER") {
				p.pos++
			}
			if p.end() {
				return true
			}
			if !p.word("JOIN", "APPLY") {
				return false
			}
			p.pos++
			if p.end() {
				return true
			}
			if !p.table() {
				return false
			}
			switch {
			case p.word("ON"):
				p.pos++
				if !p.conditions() {
					return false
				}
			case p.word("USING") && p.at(1).Type == sqlTokenGroup:
				p.pos += 2
			}
		default:
			return true
		}
	}
}

// sqlClauseStarts are the keywords that end a condition or a list and
// begin the next clause.
var sqlClauseStarts = map[string]bool{
	"WHERE": true, "GROUP": true, "ORDER": true, "HAVING": true,
	"UNION": true, "INTERSECT": true, "EXCEPT": true, "MINUS": true,
	"JOIN": true, "INNER": true, "LEFT": true, "RIGHT": true, "FULL": true, "CROSS": true, "NATURAL": true,
	"FOR": true, "LIMIT": true, "OFFSET": true, "FETCH": true, "START": true, "CONNECT": true,
	"RETURNING": true, "WHEN": true,
}

// clauseStart reports whether the current token begins a clause. LEFT and
// RIGHT are functions when called.
func (p *sqlShape) clauseStart(inCase int) bool {
	t := p.at(0)
	if t.Type == SQLTokenPunctuation && (t.Text == ";" || t.Text == ")") {
		return true
	}
	if t.Type != SQLTokenKeyword && !isSQLWord(t, "OPTION") {
		return false
	}
	u := strings.ToUpper(t.Text)
	if u == "WHEN" && inCase > 0 || (u == "LEFT" || u == "RIGHT") && p.at(1).Type == sqlTokenGroup {
		return false
	}
	return sqlClauseStarts[u] || u == "OPTION" && p.at(1).Type == sqlTokenGroup
}

// sqlComparisons are the operators a condition compares with.
var sqlComparisons = map[string]bool{
	"=": true, "<>": true, "!=": true, "<": true, ">": true, "<=": true, ">=": true,
	"^=": true, "~=": true, "=*": true, "*=": true, "!<": true, "!>": true,
}

// conditions reads conditions joined by AND and OR up to the next clause.
// Each holds a comparison (an operator, IN, LIKE, IS, BETWEEN, EXISTS) or
// is a group or a call on its own; "and press OK" is none. The last may be
// cut short where the string ends, after its operator or before its first
// word.
func (p *sqlShape) conditions() bool {
	for {
		start, compares, inCase, between, prevBare := p.pos, false, 0, false, false
		for ; !p.end() && !p.clauseStart(inCase); p.pos++ {
			t := p.at(0)
			bare := isBareSQLWord(t)
			if bare && prevBare {
				return false
			}
			prevBare = bare
			if t.Type == SQLTokenOperator && sqlComparisons[t.Text] {
				compares = true
			}
			if t.Type != SQLTokenKeyword {
				continue
			}
			next := p.at(1)
			u := strings.ToUpper(t.Text)
			if inCase == 0 && !between && (u == "AND" || u == "OR") {
				break
			}
			switch u {
			case "CASE":
				inCase++
			case "END":
				if inCase > 0 {
					inCase--
				}
			case "AND":
				between = false
			case "BETWEEN":
				compares, between = true, true
			case "LIKE":
				compares = true
			case "IN":
				if p.pos+1 < len(p.toks) && next.Type != sqlTokenGroup && next.Type != SQLTokenPlaceholder {
					return false
				}
				compares = true
			case "EXISTS":
				if p.pos+1 < len(p.toks) && next.Type != sqlTokenGroup {
					return false
				}
				compares = true
			case "IS":
				if p.pos+1 < len(p.toks) && !isSQLWord(next, "NOT", "NULL", "TRUE", "FALSE", "UNKNOWN", "DISTINCT") {
					return false
				}
				compares = true
			}
		}
		if !compares && !p.operandAlone(start, p.pos) {
			return false
		}
		if !p.word("AND", "OR") || p.at(0).Type != SQLTokenKeyword {
			return true
		}
		p.pos++
	}
}

// operandAlone reports whether the tokens from start to end are a
// condition with no comparison of its own: a group (`(a = 1 OR b = 2)`),
// a call (`CONTAINS(descr, ?sWord?)`), either after NOT, or nothing where
// the string ends.
func (p *sqlShape) operandAlone(start, end int) bool {
	if start == end {
		return end == len(p.toks)
	}
	i := start
	for i < end && isSQLWord(p.toks[i], "NOT") {
		i++
	}
	for i+1 < end && isSQLObjectName(p.toks[i]) && p.toks[i+1].Text == "." {
		i += 2
	}
	if i < end && isSQLObjectName(p.toks[i]) && i+1 < end {
		i++
	}
	return i == end-1 && p.toks[i].Type == sqlTokenGroup
}

// tail reads the clauses after the tables.
func (p *sqlShape) tail() bool {
	for {
		switch {
		case p.statementEnd():
			return true
		case p.word("WHERE", "HAVING"):
			p.pos++
			if !p.conditions() {
				return false
			}
		case p.word("GROUP", "ORDER"):
			p.pos++
			if p.word("SIBLINGS") {
				p.pos++
			}
			if !p.word("BY") {
				return false
			}
			p.pos++
			if !p.listToClause() {
				return false
			}
		case p.word("START") && isSQLWord(p.at(1), "WITH"), p.word("CONNECT") && isSQLWord(p.at(1), "BY"):
			p.pos += 2
			if p.word("NOCYCLE") {
				p.pos++
			}
			if !p.conditions() {
				return false
			}
		case p.word("UNION", "INTERSECT", "EXCEPT", "MINUS"):
			p.pos++
			if p.word("ALL", "DISTINCT") {
				p.pos++
			}
			switch {
			case p.end():
				return true
			case p.group():
				p.pos++
			case p.word("SELECT"):
				return p.selectStatement()
			default:
				return false
			}
		case p.word("FOR"):
			if !isSQLWord(p.at(1), "UPDATE", "XML", "JSON", "READ", "BROWSE", "SHARE") {
				return false
			}
			return p.rest()
		case p.word("LIMIT", "OFFSET"):
			if n := p.at(1); n.Type != SQLTokenNumber && n.Type != SQLTokenPlaceholder && !strings.HasPrefix(n.Text, "@") {
				return false
			}
			return p.rest()
		case p.word("FETCH"):
			if !isSQLWord(p.at(1), "FIRST", "NEXT") {
				return false
			}
			return p.rest()
		case p.word("OPTION") && p.at(1).Type == sqlTokenGroup, p.word("RETURNING"):
			return p.rest()
		default:
			return false
		}
	}
}

// listToClause reads a GROUP BY or ORDER BY list.
func (p *sqlShape) listToClause() bool {
	until := p.pos
	for inCase := 0; until < len(p.toks); until++ {
		save := p.pos
		p.pos = until
		stop := p.clauseStart(inCase)
		if p.word("CASE") {
			inCase++
		} else if p.word("END") && inCase > 0 {
			inCase--
		}
		p.pos = save
		if stop {
			break
		}
	}
	return p.list(until)
}

// rest reads to the end of the statement a clause this does not take
// apart, where still no two plain words stand side by side.
func (p *sqlShape) rest() bool {
	prevBare := false
	for ; !p.end() && !p.is(";"); p.pos++ {
		bare := isBareSQLWord(p.at(0))
		if bare && prevBare {
			return false
		}
		prevBare = bare
	}
	return true
}

func (p *sqlShape) insertStatement() bool {
	p.pos++
	if !p.word("INTO") {
		return false
	}
	p.pos++
	if !p.name() {
		return false
	}
	if p.group() { // the column list
		p.pos++
	}
	switch {
	case p.statementEnd():
		return true
	case p.word("VALUES"):
		p.pos++
		for !p.end() {
			if !p.group() {
				return false
			}
			p.pos++
			if !p.is(",") {
				break
			}
			p.pos++
		}
		return p.statementEnd() || p.word("RETURNING") && p.rest()
	case p.word("SELECT"):
		return p.selectStatement()
	case p.word("WITH"):
		return p.withStatement()
	case p.word("DEFAULT"):
		p.pos++
		return p.word("VALUES")
	case p.word("EXEC", "EXECUTE"):
		return p.execStatement()
	case p.word("OUTPUT"):
		return p.rest()
	}
	return false
}

func (p *sqlShape) updateStatement() bool {
	p.pos++
	if p.word("TOP") && p.at(1).Type == sqlTokenGroup {
		p.pos += 2
	}
	if !p.table() || !p.word("SET") {
		return false
	}
	p.pos++
	// Each assignment is `column = value`; the last may be cut short.
	for {
		start, assigns, prevBare := p.pos, false, false
		for ; !p.end() && !p.is(",") && !p.statementEnd() && !(p.at(0).Type == SQLTokenKeyword && p.word("WHERE", "FROM", "RETURNING")) && !p.word("OUTPUT"); p.pos++ {
			t := p.at(0)
			bare := isBareSQLWord(t)
			if bare && prevBare {
				return false
			}
			prevBare = bare
			if t.Type == SQLTokenOperator && strings.HasSuffix(t.Text, "=") && p.pos > start {
				assigns = true
			}
		}
		if !assigns && !(p.end() && p.pos == start) {
			return false
		}
		if !p.is(",") {
			break
		}
		p.pos++
	}
	if p.word("FROM") {
		p.pos++
		if !p.tables() {
			return false
		}
	}
	if p.word("OUTPUT") {
		return p.rest()
	}
	return p.tail()
}

func (p *sqlShape) deleteStatement() bool {
	p.pos++
	// T-SQL: DELETE o FROM orders o ... names one of the tables that follow.
	target := ""
	if !p.word("FROM") {
		if p.at(0).Type != SQLTokenIdentifier {
			return false
		}
		target = strings.ToUpper(p.at(0).Text)
		p.pos++
		if !p.word("FROM") {
			return false
		}
	}
	p.pos++
	p.refs = nil
	if !p.tables() {
		return false
	}
	if target != "" {
		named := false
		for _, r := range p.refs {
			named = named || r == target
		}
		if !named {
			return false
		}
	}
	return p.tail()
}

func (p *sqlShape) mergeStatement() bool {
	p.pos++
	if p.word("INTO") {
		p.pos++
	}
	return p.table() && p.word("USING")
}

func (p *sqlShape) withStatement() bool {
	p.pos++
	if p.word("RECURSIVE") {
		p.pos++
	}
	for {
		if p.at(0).Type != SQLTokenIdentifier {
			return false
		}
		p.pos++
		if p.group() { // the column list
			p.pos++
		}
		if !p.word("AS") {
			return false
		}
		p.pos++
		if p.word("NOT") {
			p.pos++
		}
		if p.word("MATERIALIZED") {
			p.pos++
		}
		if !p.group() {
			return false
		}
		p.pos++
		if !p.is(",") {
			break
		}
		p.pos++
	}
	if p.end() {
		return true
	}
	return p.word("SELECT", "INSERT", "UPDATE", "DELETE", "MERGE") && p.statement()
}

func (p *sqlShape) ddlStatement() bool {
	verb := strings.ToUpper(p.at(0).Text)
	p.pos++
	for p.word("OR", "REPLACE", "UNIQUE", "CLUSTERED", "NONCLUSTERED", "TEMPORARY", "TEMP", "GLOBAL", "MATERIALIZED", "PUBLIC", "BITMAP", "FORCE") {
		p.pos++
	}
	object := strings.ToUpper(p.at(0).Text)
	if !SQLDDLObjects[object] || p.at(0).Type == SQLTokenString {
		return false
	}
	p.pos++
	if p.word("IF") {
		p.pos++
		if p.word("NOT") {
			p.pos++
		}
		if !p.word("EXISTS") {
			return false
		}
		p.pos++
	}
	if !p.name() {
		return false
	}
	switch {
	case p.statementEnd():
		return true
	case verb == "DROP":
		return p.is(",") || p.word("PURGE", "CASCADE", "RESTRICT", "ON")
	case verb == "CREATE" && (object == "TABLE" || object == "VIEW"):
		return p.group() || p.word("AS")
	case verb == "CREATE" && object == "INDEX":
		return p.word("ON")
	case verb == "ALTER" && object == "TABLE":
		return p.word("ADD", "DROP", "MODIFY", "ALTER", "RENAME", "ENABLE", "DISABLE", "CHECK", "NOCHECK", "SET", "REBUILD", "MOVE", "WITH")
	}
	// A procedure, function, trigger, schema or database: its body is not
	// read.
	return !isBareSQLWord(p.at(0)) || p.at(1).Type != SQLTokenIdentifier
}

func (p *sqlShape) execStatement() bool {
	p.pos++
	if strings.HasPrefix(p.at(0).Text, "@") && p.at(1).Text == "=" { // @result = procedure
		p.pos += 2
	}
	switch {
	case p.group(), p.at(0).Type == SQLTokenString, strings.HasPrefix(p.at(0).Text, "@"):
		return true // a statement built at run time
	case !p.name():
		return false
	}
	// Arguments are values and variables, never plain words.
	for ; !p.end() && !p.is(";"); p.pos++ {
		t := p.at(0)
		switch {
		case isSQLWord(t, "NULL", "DEFAULT", "OUTPUT", "OUT", "WITH", "RECOMPILE"):
		case isBareSQLWord(t), t.Type == SQLTokenKeyword, t.Type == SQLTokenFunction && p.at(1).Type != sqlTokenGroup:
			return false
		}
	}
	return true
}

// grantStatement reads `GRANT privileges [ON object] TO name` and `REVOKE
// privileges [ON object] FROM name`.
func (p *sqlShape) grantStatement(before string) bool {
	p.pos++
	at := p.find(before)
	if at <= p.pos {
		return false
	}
	for prevBare := false; p.pos < at; p.pos++ {
		bare := isBareSQLWord(p.at(0))
		if bare && prevBare {
			return false
		}
		prevBare = bare
	}
	p.pos++
	for {
		if !p.name() {
			return false
		}
		if !p.is(",") {
			break
		}
		p.pos++
	}
	return p.statementEnd() || p.word("WITH", "CASCADE")
}
