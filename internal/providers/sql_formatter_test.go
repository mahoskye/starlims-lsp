package providers

import (
	"strings"
	"testing"
)

// runSQLLayoutCases formats each input with DefaultSQLFormattingOptions
// (canonicalCompact, upper) and requires exact equality with the expected
// layout. Expected strings are captured from actual formatter output after
// the sql-canonical-compact-reference conformance review (issues #93-#97).
func runSQLLayoutCases(t *testing.T, cases []struct{ name, input, want string }) {
	t.Helper()
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			got := f.FormatSQL(tc.input, "")
			if got != tc.want {
				t.Errorf("layout mismatch (%s):\n--- got ---\n%s\n--- want ---\n%s", tc.name, got, tc.want)
			}
		})
	}
}

func TestSQLLexer_SimpleSelect(t *testing.T) {
	input := "SELECT id, name FROM users WHERE id = 1"
	lexer := NewSQLLexer(input)
	tokens := lexer.Tokenize()

	// Filter out whitespace for counting
	nonWS := filterNonWSSQL(tokens)

	if len(nonWS) != 10 {
		t.Errorf("expected 10 non-WS tokens, got %d", len(nonWS))
		for _, tok := range nonWS {
			t.Logf("Token: %v %q", tok.Type, tok.Text)
		}
	}

	// Check first token is SELECT keyword
	if nonWS[0].Type != SQLTokenKeyword || strings.ToUpper(nonWS[0].Text) != "SELECT" {
		t.Errorf("expected SELECT keyword, got %v %q", nonWS[0].Type, nonWS[0].Text)
	}
}

func TestSQLLexer_SSLParameter(t *testing.T) {
	input := "SELECT * FROM users WHERE id = ?userId?"
	lexer := NewSQLLexer(input)
	tokens := lexer.Tokenize()

	// Find placeholder token
	var placeholder *SQLToken
	for i := range tokens {
		if tokens[i].Type == SQLTokenPlaceholder {
			placeholder = &tokens[i]
			break
		}
	}

	if placeholder == nil {
		t.Fatal("expected to find placeholder token")
	}

	if placeholder.Text != "?userId?" {
		t.Errorf("expected ?userId?, got %q", placeholder.Text)
	}
}

func TestSQLFormatter_SimpleSelect(t *testing.T) {
	sql := "SELECT id, name FROM users WHERE id = 1"

	opts := DefaultSQLFormattingOptions()
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Should contain newlines due to complexity
	if !strings.Contains(formatted, "\n") {
		t.Error("expected formatted SQL to contain newlines")
	}

	// Keywords should be uppercase
	if !strings.Contains(formatted, "SELECT") {
		t.Error("expected SELECT to be uppercase")
	}
	if !strings.Contains(formatted, "FROM") {
		t.Error("expected FROM to be uppercase")
	}
	if !strings.Contains(formatted, "WHERE") {
		t.Error("expected WHERE to be uppercase")
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_KeywordCasingLower(t *testing.T) {
	sql := "SELECT id FROM users"

	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "lower"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	if !strings.Contains(formatted, "select") {
		t.Error("expected select to be lowercase")
	}
	if !strings.Contains(formatted, "from") {
		t.Error("expected from to be lowercase")
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_KeywordCasingPreserve(t *testing.T) {
	sql := "Select id From users"

	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "preserve"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	if !strings.Contains(formatted, "Select") {
		t.Error("expected Select to be preserved")
	}
	if !strings.Contains(formatted, "From") {
		t.Error("expected From to be preserved")
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_WhereClause_Standard(t *testing.T) {
	sql := "SELECT * FROM users WHERE status = 'active' AND role = 'admin'"

	opts := DefaultSQLFormattingOptions()
	opts.Style = "standard"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// In standard style, AND should stay on the same line as WHERE
	if !strings.Contains(formatted, "WHERE status = 'active' AND role = 'admin'") {
		t.Error("in standard style, AND should stay on same line as WHERE")
	}

	t.Logf("Formatted SQL (standard):\n%s", formatted)
}

func TestSQLFormatter_WhereClause_CanonicalCompact(t *testing.T) {
	sql := "SELECT * FROM users WHERE status = 'active' AND role = 'admin'"

	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// In canonicalCompact style, AND should be on its own line with indentation
	lines := strings.Split(formatted, "\n")
	foundAND := false
	for _, line := range lines {
		if strings.Contains(line, "AND") {
			foundAND = true
			// Should have some indentation before AND
			trimmed := strings.TrimLeft(line, " \t")
			if len(trimmed) == len(line) {
				t.Error("expected AND to be indented in canonicalCompact style")
			}
		}
	}

	if !foundAND {
		t.Error("expected to find AND in output")
	}

	t.Logf("Formatted SQL (canonicalCompact):\n%s", formatted)
}

func TestSQLFormatter_CanonicalCompactUsesTwoSpaceClauseIndent(t *testing.T) {
	sql := "SELECT * FROM users WHERE status = 'active' AND role = 'admin' GROUP BY role HAVING COUNT(*) > 1"

	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	if !strings.Contains(formatted, "\n  AND role = 'admin'") {
		t.Fatalf("expected canonicalCompact AND indentation to be two spaces, got:\n%s", formatted)
	}
	if !strings.Contains(formatted, "\n  HAVING COUNT(*) > 1") {
		t.Fatalf("expected canonicalCompact HAVING indentation to be two spaces, got:\n%s", formatted)
	}
}

func TestSQLFormatter_JoinClause(t *testing.T) {
	sql := "SELECT u.name, o.total FROM users u INNER JOIN orders o ON u.id = o.user_id"

	opts := DefaultSQLFormattingOptions()
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// FROM should be on its own line
	if !strings.Contains(formatted, "\nFROM") {
		t.Error("expected FROM on new line")
	}

	// INNER JOIN should NOT have break between INNER and JOIN
	if strings.Contains(formatted, "INNER\nJOIN") {
		t.Error("INNER and JOIN should not be separated by newline")
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_CanonicalCompactJoinOnIndent(t *testing.T) {
	sql := "SELECT u.name, o.total FROM users u INNER JOIN orders o ON u.id = o.user_id AND o.active = 1"

	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	if !strings.Contains(formatted, "\n  ON u.id = o.user_id") {
		t.Fatalf("expected canonicalCompact ON indentation to be two spaces, got:\n%s", formatted)
	}
	if !strings.Contains(formatted, "\n  AND o.active = 1") {
		t.Fatalf("expected canonicalCompact join AND indentation to be two spaces, got:\n%s", formatted)
	}
}

func TestSQLFormatter_InsertStatement(t *testing.T) {
	sql := "INSERT INTO users (id, name, email) VALUES (1, 'John', 'john@example.com')"

	opts := DefaultSQLFormattingOptions()
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// VALUES should be on its own line
	if !strings.Contains(formatted, "\nVALUES") {
		t.Error("expected VALUES on new line")
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_UpdateStatement(t *testing.T) {
	sql := "UPDATE users SET name = 'Jane', email = 'jane@example.com' WHERE id = 1"

	opts := DefaultSQLFormattingOptions()
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// WHERE should be on its own line
	if !strings.Contains(formatted, "\nWHERE") {
		t.Error("expected WHERE on new line")
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_SimpleQuery_NoBreaks(t *testing.T) {
	// A simple query that shouldn't need multi-line formatting
	sql := "SELECT 1"

	opts := DefaultSQLFormattingOptions()
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Should not contain newlines for simple query
	if strings.Contains(formatted, "\n") {
		t.Error("simple query should not contain newlines")
	}

	expected := "SELECT 1"
	if formatted != expected {
		t.Errorf("expected %q, got %q", expected, formatted)
	}
}

func TestSQLFormatter_Disabled(t *testing.T) {
	sql := "SELECT id FROM users"

	opts := DefaultSQLFormattingOptions()
	opts.Enabled = false
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Should return unchanged when disabled
	if formatted != sql {
		t.Errorf("expected unchanged SQL when disabled, got %q", formatted)
	}
}

func filterNonWSSQL(tokens []SQLToken) []SQLToken {
	var result []SQLToken
	for _, t := range tokens {
		if t.Type != SQLTokenWhitespace {
			result = append(result, t)
		}
	}
	return result
}

// ============================================================================
// SQL Function Casing Tests
// ============================================================================

func TestSQLLexer_RecognizesFunctions(t *testing.T) {
	input := "SELECT COUNT(*) FROM users"
	lexer := NewSQLLexer(input)
	tokens := lexer.Tokenize()

	// Find COUNT token
	var countToken *SQLToken
	for i := range tokens {
		if strings.ToUpper(tokens[i].Text) == "COUNT" {
			countToken = &tokens[i]
			break
		}
	}

	if countToken == nil {
		t.Fatal("expected to find COUNT token")
	}

	if countToken.Type != SQLTokenFunction {
		t.Errorf("expected COUNT to be SQLTokenFunction, got %v", countToken.Type)
	}
}

func TestSQLFormatter_FunctionCasingUpper(t *testing.T) {
	sql := "SELECT count(*), sum(amount), avg(price) FROM orders"

	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "upper" // default
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Functions should be uppercase
	if !strings.Contains(formatted, "COUNT(") {
		t.Errorf("expected COUNT to be uppercase, got: %s", formatted)
	}
	if !strings.Contains(formatted, "SUM(") {
		t.Errorf("expected SUM to be uppercase, got: %s", formatted)
	}
	if !strings.Contains(formatted, "AVG(") {
		t.Errorf("expected AVG to be uppercase, got: %s", formatted)
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_FunctionCasingLower(t *testing.T) {
	sql := "SELECT COUNT(*), SUM(amount) FROM orders"

	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "lower"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Functions should be lowercase
	if !strings.Contains(formatted, "count(") {
		t.Errorf("expected count to be lowercase, got: %s", formatted)
	}
	if !strings.Contains(formatted, "sum(") {
		t.Errorf("expected sum to be lowercase, got: %s", formatted)
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_FunctionCasingPreserve(t *testing.T) {
	sql := "SELECT Count(*), Sum(amount) FROM orders"

	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "preserve"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Functions should preserve original casing
	if !strings.Contains(formatted, "Count(") {
		t.Errorf("expected Count to be preserved, got: %s", formatted)
	}
	if !strings.Contains(formatted, "Sum(") {
		t.Errorf("expected Sum to be preserved, got: %s", formatted)
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_FunctionNoSpaceBeforeParen(t *testing.T) {
	sql := "SELECT COUNT(*) FROM users"

	opts := DefaultSQLFormattingOptions()
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Functions should NOT have space before parenthesis
	if strings.Contains(formatted, "COUNT (") {
		t.Errorf("expected no space between COUNT and (, got: %s", formatted)
	}
	if !strings.Contains(formatted, "COUNT(") {
		t.Errorf("expected COUNT( without space, got: %s", formatted)
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_VariousFunctions(t *testing.T) {
	sql := "SELECT MAX(id), MIN(id), COALESCE(name, 'N/A'), UPPER(status) FROM users"

	opts := DefaultSQLFormattingOptions()
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// All functions should be uppercase
	functions := []string{"MAX(", "MIN(", "COALESCE(", "UPPER("}
	for _, fn := range functions {
		if !strings.Contains(formatted, fn) {
			t.Errorf("expected %s to be present and uppercase, got: %s", fn, formatted)
		}
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_DateFunctions(t *testing.T) {
	sql := "SELECT GETDATE(), DATEADD(day, 1, created_at), YEAR(created_at) FROM orders"

	opts := DefaultSQLFormattingOptions()
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Date functions should be uppercase
	functions := []string{"GETDATE(", "DATEADD(", "YEAR("}
	for _, fn := range functions {
		if !strings.Contains(formatted, fn) {
			t.Errorf("expected %s to be present and uppercase, got: %s", fn, formatted)
		}
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

func TestSQLFormatter_MixedKeywordsAndFunctions(t *testing.T) {
	sql := "select count(*) from users where status = 'active' group by role having count(*) > 1"

	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "upper"
	formatter := NewSQLFormatter(opts)

	formatted := formatter.FormatSQL(sql, "")

	// Keywords should be uppercase
	if !strings.Contains(formatted, "SELECT") {
		t.Error("expected SELECT to be uppercase")
	}
	if !strings.Contains(formatted, "FROM") {
		t.Error("expected FROM to be uppercase")
	}
	if !strings.Contains(formatted, "WHERE") {
		t.Error("expected WHERE to be uppercase")
	}
	if !strings.Contains(formatted, "GROUP") {
		t.Error("expected GROUP to be uppercase")
	}
	if !strings.Contains(formatted, "HAVING") {
		t.Error("expected HAVING to be uppercase")
	}

	// Function should also be uppercase
	if !strings.Contains(formatted, "COUNT(") {
		t.Error("expected COUNT to be uppercase")
	}

	t.Logf("Formatted SQL:\n%s", formatted)
}

// ============================================================================
// SQL String Detection Tests
// ============================================================================

func TestIsSQLString_ValidSelectStatements(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  bool
	}{
		// Valid SELECT statements
		{"SELECT with FROM", "SELECT * FROM users", true},
		{"SELECT with columns and FROM", "SELECT id, name FROM users", true},
		{"SELECT with WHERE", "SELECT * FROM users WHERE id = 1", true},
		{"SELECT 1", "SELECT 1", true},
		{"SELECT expression", "SELECT GETDATE()", true},
		{"SELECT star only", "SELECT *", true},
		{"SELECT variable", "SELECT ?userId?", true},
		{"SELECT lowercase", "select * from users", true},
		{"SELECT mixed case", "Select * From Users", true},
		{"SELECT with JOIN", "SELECT u.name FROM users u INNER JOIN orders o ON u.id = o.user_id", true},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := IsSQLString(tt.input)
			if got != tt.want {
				t.Errorf("IsSQLString(%q) = %v, want %v", tt.input, got, tt.want)
			}
		})
	}
}

func TestIsSQLString_InvalidSelectStatements(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  bool
	}{
		// Invalid SELECT - nothing between SELECT and FROM
		{"SELECT FROM without columns", "SELECT FROM users", false},
		// SELECT without anything after
		{"SELECT alone", "SELECT", false},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := IsSQLString(tt.input)
			if got != tt.want {
				t.Errorf("IsSQLString(%q) = %v, want %v", tt.input, got, tt.want)
			}
		})
	}
}

func TestIsSQLString_ValidDMLStatements(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  bool
	}{
		// INSERT
		{"INSERT INTO", "INSERT INTO users VALUES (1)", true},
		{"INSERT with columns", "INSERT INTO users (id, name) VALUES (1, 'John')", true},
		// UPDATE
		{"UPDATE with SET", "UPDATE users SET name = 'Jane'", true},
		{"UPDATE with WHERE", "UPDATE users SET name = 'Jane' WHERE id = 1", true},
		// DELETE
		{"DELETE FROM", "DELETE FROM users", true},
		{"DELETE with WHERE", "DELETE FROM users WHERE id = 1", true},
		// MERGE
		{"MERGE INTO", "MERGE INTO target USING source ON condition", true},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := IsSQLString(tt.input)
			if got != tt.want {
				t.Errorf("IsSQLString(%q) = %v, want %v", tt.input, got, tt.want)
			}
		})
	}
}

func TestIsSQLString_InvalidDMLStatements(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  bool
	}{
		// Invalid INSERT - no INTO
		{"INSERT without INTO", "Insert the record", false},
		// Invalid UPDATE - no SET
		{"UPDATE without SET", "Update your settings", false},
		// Invalid DELETE - no FROM
		{"DELETE without FROM", "Delete this item", false},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := IsSQLString(tt.input)
			if got != tt.want {
				t.Errorf("IsSQLString(%q) = %v, want %v", tt.input, got, tt.want)
			}
		})
	}
}

func TestIsSQLString_ValidDDLStatements(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  bool
	}{
		// CREATE
		{"CREATE TABLE", "CREATE TABLE users (id INT)", true},
		{"CREATE VIEW", "CREATE VIEW active_users AS SELECT * FROM users", true},
		{"CREATE INDEX", "CREATE INDEX idx_users ON users(name)", true},
		{"CREATE PROCEDURE", "CREATE PROCEDURE sp_GetUsers AS SELECT * FROM users", true},
		// ALTER
		{"ALTER TABLE", "ALTER TABLE users ADD email VARCHAR(255)", true},
		// DROP
		{"DROP TABLE", "DROP TABLE users", true},
		{"DROP INDEX", "DROP INDEX idx_users", true},
		// TRUNCATE
		{"TRUNCATE TABLE", "TRUNCATE TABLE users", true},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := IsSQLString(tt.input)
			if got != tt.want {
				t.Errorf("IsSQLString(%q) = %v, want %v", tt.input, got, tt.want)
			}
		})
	}
}

func TestIsSQLString_InvalidDDLStatements(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  bool
	}{
		// Invalid CREATE - no DDL object
		{"CREATE without object", "Create a new report", false},
		// Invalid DROP - no DDL object
		{"DROP without object", "Drop the ball", false},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := IsSQLString(tt.input)
			if got != tt.want {
				t.Errorf("IsSQLString(%q) = %v, want %v", tt.input, got, tt.want)
			}
		})
	}
}

func TestIsSQLString_ValidOtherStatements(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  bool
	}{
		// WITH (CTE)
		{"WITH CTE", "WITH cte AS (SELECT * FROM users) SELECT * FROM cte", true},
		// EXEC/EXECUTE
		{"EXEC procedure", "EXEC sp_GetUsers", true},
		{"EXECUTE procedure", "EXECUTE sp_GetUsers @id = 1", true},
		// CALL
		{"CALL procedure", "CALL sp_GetUsers()", true},
		// GRANT/REVOKE
		{"GRANT", "GRANT SELECT ON users TO public", true},
		{"REVOKE", "REVOKE SELECT ON users FROM public", true},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := IsSQLString(tt.input)
			if got != tt.want {
				t.Errorf("IsSQLString(%q) = %v, want %v", tt.input, got, tt.want)
			}
		})
	}
}

func TestIsSQLString_NotSQL(t *testing.T) {
	tests := []struct {
		name  string
		input string
		want  bool
	}{
		// Regular English sentences
		{"Hello world", "Hello world", false},
		{"English sentence", "This is a regular sentence", false},
		// SQL fragments (not complete statements)
		{"WHERE clause only", "WHERE id = 1", false},
		{"FROM clause only", "FROM users", false},
		{"ORDER BY only", "ORDER BY name", false},
		// Empty
		{"Empty string", "", false},
		// Other non-SQL
		{"JSON", "{\"key\": \"value\"}", false},
		{"Path", "/path/to/file", false},
	}

	for _, tt := range tests {
		t.Run(tt.name, func(t *testing.T) {
			got := IsSQLString(tt.input)
			if got != tt.want {
				t.Errorf("IsSQLString(%q) = %v, want %v", tt.input, got, tt.want)
			}
		})
	}
}

// --- Tests for sql-canonical-compact-reference coverage ---

func TestSQLFormatter_OracleFunctionCasing(t *testing.T) {
	// sql-canonical-compact-reference: Oracle functions must be uppercased
	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "upper"
	f := NewSQLFormatter(opts)

	tests := []struct {
		input    string
		expected string
	}{
		{"to_date('2025-01-01', 'YYYY-MM-DD')", "TO_DATE('2025-01-01', 'YYYY-MM-DD')"},
		{"nvl(col, 0)", "NVL(col, 0)"},
		{"nvl2(col, 'yes', 'no')", "NVL2(col, 'yes', 'no')"},
		{"decode(status, 'A', 'Active')", "DECODE(status, 'A', 'Active')"},
		{"to_char(sysdate, 'YYYY-MM-DD')", "TO_CHAR(SYSDATE, 'YYYY-MM-DD')"},
		{"trunc(sysdate)", "TRUNC(SYSDATE)"},
		{"coalesce(a, b, c)", "COALESCE(a, b, c)"},
	}

	for _, tt := range tests {
		result := f.FormatSQL(tt.input, "")
		trimmed := strings.TrimSpace(result)
		if trimmed != tt.expected {
			t.Errorf("FormatSQL(%q) =\n  %q\nwant:\n  %q", tt.input, trimmed, tt.expected)
		}
	}
}

func TestSQLFormatter_WindowFunctionCasing(t *testing.T) {
	// sql-canonical-compact-reference section 3: Window/analytic functions must be uppercased
	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "upper"
	f := NewSQLFormatter(opts)

	inputs := []struct {
		input string
		funcs []string // functions that must appear uppercased
	}{
		{"row_number() over (partition by col)", []string{"ROW_NUMBER", "OVER", "PARTITION"}},
		{"lag(col, 1) over (order by col)", []string{"LAG", "OVER", "ORDER"}},
		{"lead(col, 1) over (order by col)", []string{"LEAD", "OVER"}},
		{"first_value(col) over (order by col)", []string{"FIRST_VALUE", "OVER"}},
		{"last_value(col) over (order by col)", []string{"LAST_VALUE", "OVER"}},
		{"listagg(col, ',') within group (order by col)", []string{"LISTAGG"}},
	}

	for _, tt := range inputs {
		result := f.FormatSQL(tt.input, "")
		for _, fn := range tt.funcs {
			if !strings.Contains(result, fn) {
				t.Errorf("FormatSQL(%q): expected %q in result:\n%s", tt.input, fn, result)
			}
		}
	}
}

func TestSQLFormatter_DDLKeywordCasing(t *testing.T) {
	// sql-canonical-compact-reference section 6: DDL keywords
	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "upper"
	f := NewSQLFormatter(opts)

	input := "create table orders (ordno varchar2(20) not null, constraint pk_orders primary key (ordno))"
	result := f.FormatSQL(input, "")

	for _, kw := range []string{"CREATE", "TABLE", "NOT", "NULL", "CONSTRAINT", "PRIMARY", "KEY"} {
		if !strings.Contains(result, kw) {
			t.Errorf("expected %q to be uppercased in result: %s", kw, result)
		}
	}
}

func TestSQLFormatter_OracleSpecificBreaks(t *testing.T) {
	// sql-canonical-compact-reference section 4: Oracle constructs get line breaks
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	// PIVOT should get its own line
	input := "SELECT * FROM sales PIVOT (SUM(amount) FOR quarter IN ('Q1', 'Q2'))"
	result := f.FormatSQL(input, "")
	if !strings.Contains(result, "\nPIVOT") {
		t.Errorf("expected PIVOT on its own line, got:\n%s", result)
	}

	// START WITH / CONNECT BY should get line breaks
	input2 := "SELECT empno, mgr FROM emp START WITH mgr IS NULL CONNECT BY PRIOR empno = mgr"
	result2 := f.FormatSQL(input2, "")
	if !strings.Contains(result2, "\nSTART") {
		t.Errorf("expected START WITH on its own line, got:\n%s", result2)
	}
	if !strings.Contains(result2, "\nCONNECT") {
		t.Errorf("expected CONNECT BY on its own line, got:\n%s", result2)
	}
}

// sql-canonical-compact-reference §2.8: set operators sit on their own line,
// surrounded by blank lines, with the next SELECT starting at column 0.
func TestSQLFormatter_SetOperations(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{
		{
			name:  "union all",
			input: "SELECT a FROM t1 UNION ALL SELECT a FROM t2",
			want: "SELECT a\n" +
				"FROM t1\n" +
				"\n" +
				"UNION ALL\n" +
				"\n" +
				"SELECT a\n" +
				"FROM t2",
		},
		{
			name:  "minus",
			input: "SELECT a FROM t1 MINUS SELECT a FROM t2",
			want: "SELECT a\n" +
				"FROM t1\n" +
				"\n" +
				"MINUS\n" +
				"\n" +
				"SELECT a\n" +
				"FROM t2",
		},
	})
}

// ==================== Missing Test Coverage ====================

// --- CASE/WHEN/ELSE indentation ---

func TestSQLFormatter_CaseWhenElseIndentation(t *testing.T) {
	// sql-canonical-compact-reference §5.1-5.2: CASE in SELECT list gets
	// WHEN/ELSE at col 11 (7 for SELECT column alignment + 4 for CASE indent)
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT CASE WHEN status = 1 THEN 'Active' WHEN status = 2 THEN 'Inactive' ELSE 'Unknown' END AS label FROM orders"
	result := f.FormatSQL(input, "")

	// WHEN/ELSE should be at col 11 inside SELECT CASE
	for _, line := range strings.Split(result, "\n") {
		trimmed := strings.TrimLeft(line, " ")
		if strings.HasPrefix(trimmed, "WHEN") || strings.HasPrefix(trimmed, "ELSE") {
			indent := len(line) - len(trimmed)
			if indent != 11 {
				t.Errorf("expected WHEN/ELSE at col 11, got %d: %q", indent, line)
			}
		}
	}
	t.Logf("Formatted:\n%s", result)
}

// --- UPDATE SET formatting ---

func TestSQLFormatter_UpdateSetFormatting(t *testing.T) {
	// sql-canonical-compact-reference §2.10: SET on same line as UPDATE,
	// column assignments indented
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "UPDATE ordtask SET status = 'Logged', moddate = GETDATE() WHERE ordno = ?sOrdNo?"
	result := f.FormatSQL(input, "")

	// SET should break after it, not before (it stays on UPDATE line)
	if strings.Contains(result, "\nSET") {
		t.Errorf("SET should stay on same line as UPDATE in canonicalCompact, got:\n%s", result)
	}
	// WHERE should be on its own line
	if !strings.Contains(result, "\nWHERE") {
		t.Errorf("expected WHERE on its own line, got:\n%s", result)
	}
}

// --- Subquery indentation ---

func TestSQLFormatter_SubqueryIndentation(t *testing.T) {
	// sql-canonical-compact-reference §1.28: subquery starts on a new line
	// after '(', body indented one level (4 spaces), ')' on its own line.
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "IN subquery single-level indent",
		input: "SELECT name FROM users WHERE id IN (SELECT user_id FROM orders WHERE status = 'Active')",
		want: "SELECT name\n" +
			"FROM users\n" +
			"WHERE id IN (\n" +
			"    SELECT user_id\n" +
			"    FROM orders\n" +
			"    WHERE status = 'Active'\n" +
			")",
	}})
}

// --- HAVING indentation ---

func TestSQLFormatter_HavingIndentation(t *testing.T) {
	// sql-canonical-compact-reference §1.21: HAVING indented 2 spaces under GROUP BY
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT status, COUNT(*) as cnt FROM orders GROUP BY status HAVING COUNT(*) > 5"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "\n  HAVING") {
		t.Errorf("expected HAVING indented 2 spaces under GROUP BY, got:\n%s", result)
	}
}

// --- Join ON indentation with multiple conditions ---

func TestSQLFormatter_JoinOnMultipleConditions(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT a.id, b.name FROM table1 a INNER JOIN table2 b ON a.id = b.id AND a.type = b.type WHERE a.status = 1"
	result := f.FormatSQL(input, "")

	// ON should be indented 2 spaces
	if !strings.Contains(result, "\n  ON") {
		t.Errorf("expected ON indented 2 spaces under JOIN, got:\n%s", result)
	}
	// AND inside ON should also be indented
	if !strings.Contains(result, "\n  AND") {
		t.Errorf("expected AND indented 2 spaces, got:\n%s", result)
	}
}

// --- SQL keyword and identifier casing ---

func TestSQLFormatter_IdentifierCase(t *testing.T) {
	// ssl.format.sql.identifierCase (issue #219 decision): default
	// "preserve" — force-folding is dialect-conditional (SQL Server CS
	// collations) and rewrites the corpus's uppercase house style;
	// "lower" and "upper" remain as explicit opt-ins.
	input := "SELECT OrderNo, TestCode FROM OrdTask WHERE Status = 1"

	cases := []struct {
		mode string
		want []string
	}{
		{"", []string{"OrderNo", "TestCode", "OrdTask"}}, // default preserve
		{"preserve", []string{"OrderNo", "TestCode", "OrdTask"}},
		{"lower", []string{"orderno", "testcode", "ordtask"}},
		{"upper", []string{"ORDERNO", "TESTCODE", "ORDTASK"}},
	}
	for _, tc := range cases {
		opts := DefaultSQLFormattingOptions()
		opts.Style = "canonicalCompact"
		if tc.mode != "" {
			opts.IdentifierCase = tc.mode
		}
		result := NewSQLFormatter(opts).FormatSQL(input, "")
		for _, w := range tc.want {
			if !strings.Contains(result, w) {
				t.Errorf("identifierCase=%q: expected %q in:\n%s", tc.mode, w, result)
			}
		}
		if !strings.Contains(result, "SELECT") || !strings.Contains(result, "FROM") {
			t.Errorf("identifierCase=%q: keywords must stay uppercased:\n%s", tc.mode, result)
		}
	}
}

// --- "compact" is a deprecated alias for canonicalCompact (issue #219) ---

func TestSQLFormatter_CompactAliasesCanonical(t *testing.T) {
	input := "SELECT id, name FROM users WHERE status = 1 AND name = 'x'"

	compact := DefaultSQLFormattingOptions()
	compact.Style = "compact"
	canonical := DefaultSQLFormattingOptions()
	canonical.Style = "canonicalCompact"

	got := NewSQLFormatter(compact).FormatSQL(input, "")
	want := NewSQLFormatter(canonical).FormatSQL(input, "")
	if got != want {
		t.Errorf("compact must alias canonicalCompact:\n--- compact ---\n%s\n--- canonical ---\n%s", got, want)
	}
}

// --- Expanded style puts each item on its own line ---

func TestSQLFormatter_ExpandedStyleBreaksAll(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "expanded"
	f := NewSQLFormatter(opts)

	input := "SELECT id, name, status FROM users WHERE id = 1 AND name = 'test'"
	result := f.FormatSQL(input, "")

	// FROM, WHERE, AND should all be on their own lines
	if !strings.Contains(result, "\nFROM") {
		t.Errorf("expected FROM on own line in expanded, got:\n%s", result)
	}
	if !strings.Contains(result, "\nWHERE") {
		t.Errorf("expected WHERE on own line in expanded, got:\n%s", result)
	}
}

// CONFIGURATION 4.2's expanded example, as written there: each column of
// a SELECT with several on its own line, one level in. A SELECT of one
// column stays on its line.
func TestSQLFormatter_ExpandedStyleColumnPerLine(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "expanded"
	f := NewSQLFormatter(opts)
	input := "SELECT id, name, email, phone, address FROM users INNER JOIN orders ON users.id = orders.user_id WHERE active = 1 AND status = 'open'"
	want := "SELECT\n    id,\n    name,\n    email,\n    phone,\n    address\nFROM users\nINNER JOIN orders\n    ON users.id = orders.user_id\nWHERE active = 1\n    AND status = 'open'"
	if got := f.FormatSQL(input, ""); got != want {
		t.Errorf("expanded:\n%s\nwant:\n%s", got, want)
	}
	if got := f.FormatSQL(want, ""); got != want {
		t.Errorf("expanded again:\n%s", got)
	}
	if got := f.FormatSQL("select distinct a, b from t", ""); got != "SELECT DISTINCT\n    a,\n    b\nFROM t" {
		t.Errorf("expanded DISTINCT:\n%s", got)
	}
	if got := f.FormatSQL("select a from t", ""); got != "SELECT a\nFROM t" {
		t.Errorf("expanded, one column:\n%s", got)
	}
}

// ==================== Optimizer Hint Tests ====================

func TestSQLLexer_OptimizerHint(t *testing.T) {
	input := "SELECT /*+ INDEX(t1) */ col1 FROM t1"
	lexer := NewSQLLexer(input)
	tokens := lexer.Tokenize()

	foundHint := false
	for _, tok := range tokens {
		if tok.Type == SQLTokenHint {
			foundHint = true
			if tok.Text != "/*+ INDEX(t1) */" {
				t.Errorf("expected hint text '/*+ INDEX(t1) */', got %q", tok.Text)
			}
		}
	}

	if !foundHint {
		t.Fatal("expected optimizer hint token")
	}
}

func TestSQLFormatter_PreservesOptimizerHint(t *testing.T) {
	// sql-canonical-compact-reference §4.7: never strip hints
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT /*+ FULL(t1) */ col1, col2 FROM t1 WHERE status = 1"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "/*+ FULL(t1) */") {
		t.Errorf("optimizer hint should be preserved, got:\n%s", result)
	}
}

func TestSQLFormatter_HintNotStripped_MultipleHints(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT /*+ PARALLEL(4) */ id FROM orders WHERE status = 1"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "/*+ PARALLEL(4) */") {
		t.Errorf("optimizer hint should be preserved, got:\n%s", result)
	}
}

func TestSQLFormatter_RegularBlockComment_Preserved(t *testing.T) {
	// Regular comments (without +) should be tokenized as SQLTokenComment and preserved
	input := "SELECT /* regular comment */ id FROM t1"
	lexer := NewSQLLexer(input)
	tokens := lexer.Tokenize()

	foundComment := false
	for _, tok := range tokens {
		if tok.Type == SQLTokenHint {
			t.Error("regular comment should not be treated as hint")
		}
		if tok.Type == SQLTokenComment {
			foundComment = true
		}
	}
	if !foundComment {
		t.Error("regular block comment should be tokenized as SQLTokenComment")
	}

	// Verify comment is preserved in formatted output
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)
	result := f.FormatSQL(input, "")
	if !strings.Contains(result, "/* regular comment */") {
		t.Errorf("comment should be preserved in output, got: %s", result)
	}
}

// --- MERGE statement formatting ---

func TestSQLFormatter_MergeOnWhenAtColumn0(t *testing.T) {
	// sql-canonical-compact-reference §2.12: ON/WHEN at column 0 in MERGE
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "MERGE INTO target t USING source s ON t.id = s.id WHEN MATCHED THEN UPDATE SET t.name = s.name WHEN NOT MATCHED THEN INSERT (id, name) VALUES (s.id, s.name)"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "\nON ") && !strings.Contains(result, "\nON\n") {
		t.Errorf("expected ON at column 0 in MERGE, got:\n%s", result)
	}
	if !strings.Contains(result, "\nWHEN ") {
		t.Errorf("expected WHEN at column 0 in MERGE, got:\n%s", result)
	}
}

func TestSQLFormatter_MergeSubStatementIndent(t *testing.T) {
	// sql-canonical-compact-reference §2.12: UPDATE SET / INSERT indented 4 under WHEN
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "MERGE INTO target t USING source s ON t.id = s.id WHEN MATCHED THEN UPDATE SET t.name = s.name WHEN NOT MATCHED THEN INSERT (id, name) VALUES (s.id, s.name)"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "\n    UPDATE") {
		t.Errorf("expected UPDATE indented 4 spaces under WHEN, got:\n%s", result)
	}
	if !strings.Contains(result, "\n    INSERT") {
		t.Errorf("expected INSERT indented 4 spaces under WHEN, got:\n%s", result)
	}
}

// --- Correlated subquery formatting ---

func TestSQLFormatter_CorrelatedSubquery(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT o.ordno FROM orders o WHERE EXISTS (SELECT 1 FROM ordtask t WHERE t.ordno = o.ordno)"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "\nWHERE") {
		t.Errorf("expected WHERE at column 0, got:\n%s", result)
	}
	// Subquery SELECT should be indented
	if !strings.Contains(result, "    SELECT 1") {
		t.Errorf("expected subquery SELECT indented, got:\n%s", result)
	}
}

// --- CTE formatting ---

func TestSQLFormatter_CTEFormatting(t *testing.T) {
	// Single CTE: body indented one level inside parens, ')' and the main
	// SELECT at column 0 (chained CTEs are covered by _ChainedCTEBreaks).
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "single CTE layout",
		input: "WITH active_orders AS (SELECT ordno, status FROM orders WHERE status = 'Active') SELECT ordno FROM active_orders",
		want: "WITH active_orders AS (\n" +
			"    SELECT ordno, status\n" +
			"    FROM orders\n" +
			"    WHERE status = 'Active'\n" +
			")\n" +
			"SELECT ordno\n" +
			"FROM active_orders",
	}})
}

// --- CASE WHEN indent with nested context ---

// Issue #271: CASE lays out the same way in every clause — CASE stays where
// it is written, WHEN/ELSE 4 past CASE, END aligned with CASE
// (sql-canonical-compact-reference §2.3 "CASE in WHERE", §5.1-5.3). It used
// to move to its own line at the clause column with WHEN/ELSE only 2 under.
func TestSQLFormatter_CaseLayoutEveryClause(t *testing.T) {
	cases := []struct{ name, input, want string }{
		{
			name:  "WHERE",
			input: "SELECT ordno FROM orders WHERE CASE WHEN status = 'L' THEN 1 WHEN status = 'C' THEN 2 ELSE 0 END > 0",
			want: "SELECT ordno\n" +
				"FROM orders\n" +
				"WHERE CASE\n" +
				"          WHEN status = 'L' THEN 1\n" +
				"          WHEN status = 'C' THEN 2\n" +
				"          ELSE 0\n" +
				"      END > 0",
		},
		{
			name:  "AND condition",
			input: "SELECT ordno FROM orders WHERE status = 'X' AND CASE WHEN a = 1 THEN 1 ELSE 0 END = 1",
			want: "SELECT ordno\n" +
				"FROM orders\n" +
				"WHERE status = 'X'\n" +
				"  AND CASE\n" +
				"          WHEN a = 1 THEN 1\n" +
				"          ELSE 0\n" +
				"      END = 1",
		},
		{
			name:  "ORDER BY",
			input: "SELECT ordno, testcode FROM ordtask ORDER BY CASE WHEN status = 'L' THEN 1 WHEN status = 'C' THEN 2 ELSE 3 END, ordno",
			want: "SELECT ordno, testcode\n" +
				"FROM ordtask\n" +
				"ORDER BY CASE\n" +
				"             WHEN status = 'L' THEN 1\n" +
				"             WHEN status = 'C' THEN 2\n" +
				"             ELSE 3\n" +
				"         END, ordno",
		},
		{
			// WHEN used to land left of the assignment it belongs to.
			name:  "UPDATE SET assignment",
			input: "UPDATE ordtask SET status = CASE WHEN result_value > high_limit THEN 'High' ELSE 'Normal' END, moddate = SYSDATE WHERE ordno = ?",
			want: "UPDATE ordtask SET\n" +
				"    status = CASE\n" +
				"                 WHEN result_value > high_limit THEN 'High'\n" +
				"                 ELSE 'Normal'\n" +
				"             END,\n" +
				"    moddate = SYSDATE\n" +
				"WHERE ordno = ?",
		},
		{
			// The first SELECT item keeps its CASE on the SELECT line, at the
			// SELECT-list column (reference §2.10 subquery update).
			name:  "first SELECT item",
			input: "SELECT CASE WHEN status = 1 THEN 'Active' ELSE 'Unknown' END AS label FROM orders",
			want: "SELECT CASE\n" +
				"           WHEN status = 1 THEN 'Active'\n" +
				"           ELSE 'Unknown'\n" +
				"       END AS label\n" +
				"FROM orders",
		},
		{
			name:  "subquery SELECT list",
			input: "SELECT ordno FROM orders WHERE x IN (SELECT CASE WHEN a = 1 THEN b ELSE c END FROM t2)",
			want: "SELECT ordno\n" +
				"FROM orders\n" +
				"WHERE x IN (\n" +
				"    SELECT CASE\n" +
				"               WHEN a = 1 THEN b\n" +
				"               ELSE c\n" +
				"           END\n" +
				"    FROM t2\n" +
				")",
		},
		{
			// Nested CASE as a THEN value: its own line 4 past WHEN, its
			// branches 4 past it (reference §5.3). It used to collapse back
			// to the outer CASE's column.
			name:  "nested CASE in THEN",
			input: "SELECT ordno, CASE WHEN status = 'Complete' THEN CASE WHEN result_value IS NULL THEN 'No Result' WHEN result_value > threshold THEN 'OOS' ELSE 'Within Spec' END ELSE 'Incomplete' END AS evaluation FROM ordresult",
			want: "SELECT ordno,\n" +
				"       CASE\n" +
				"           WHEN status = 'Complete' THEN\n" +
				"               CASE\n" +
				"                   WHEN result_value IS NULL THEN 'No Result'\n" +
				"                   WHEN result_value > threshold THEN 'OOS'\n" +
				"                   ELSE 'Within Spec'\n" +
				"               END\n" +
				"           ELSE 'Incomplete'\n" +
				"       END AS evaluation\n" +
				"FROM ordresult",
		},
		{
			// A branch that overflows with its value inline breaks every THEN
			// value of that CASE 4 past WHEN (consistency rule); a short ELSE
			// stays inline, and its sign stays attached (reference §5.2).
			name: "THEN values broken",
			input: "SELECT ordno, CASE WHEN result_value IS NOT NULL THEN ROUND(result_value / baseline_value * 100, 2) + adjustment_factor " +
				"WHEN result_value IS NULL THEN 0 ELSE -1 END AS pct FROM ordresult",
			want: "SELECT ordno,\n" +
				"       CASE\n" +
				"           WHEN result_value IS NOT NULL THEN\n" +
				"               ROUND(result_value / baseline_value * 100, 2) + adjustment_factor\n" +
				"           WHEN result_value IS NULL THEN\n" +
				"               0\n" +
				"           ELSE -1\n" +
				"       END AS pct\n" +
				"FROM ordresult",
		},
		{
			// A CASE that fits inside a function's argument list stays inline
			// (reference §2.7 / §7.3: SUM(CASE WHEN ... END)).
			name:  "inline inside an aggregate",
			input: "SELECT customer_id, SUM(CASE WHEN status = 'Complete' THEN 1 ELSE 0 END) AS done FROM order_tasks GROUP BY customer_id",
			want: "SELECT customer_id, SUM(CASE WHEN status = 'Complete' THEN 1 ELSE 0 END) AS done\n" +
				"FROM order_tasks\n" +
				"GROUP BY customer_id",
		},
		{
			// A predicate that leaves no room for THEN wraps THEN onto its
			// own line at the WHEN column, the value following it
			// (reference §2.10 form).
			name:  "THEN wrapped under WHEN",
			input: "SELECT ordno, CASE WHEN SUBSTR(sample_text, 1, INSTR(sample_text, ':', 1) - 1) = 'XXXXXXXXXXXX' THEN 'a' ELSE 'b' END AS q FROM t",
			want: "SELECT ordno,\n" +
				"       CASE\n" +
				"           WHEN SUBSTR(sample_text, 1, INSTR(sample_text, ':', 1) - 1) = 'XXXXXXXXXXXX'\n" +
				"           THEN 'a'\n" +
				"           ELSE 'b'\n" +
				"       END AS q\n" +
				"FROM t",
		},
		{
			// A CASE written too far right for its branches continues on the
			// next line instead, like any other wrap.
			name:  "CASE too far right wraps",
			input: "SELECT a FROM t GROUP BY first_long_column_name, second_long_column_name, CASE WHEN status_code = 'A' THEN 'Active' ELSE 'Other' END",
			want: "SELECT a\n" +
				"FROM t\n" +
				"GROUP BY first_long_column_name, second_long_column_name,\n" +
				"    CASE\n" +
				"        WHEN status_code = 'A' THEN 'Active'\n" +
				"        ELSE 'Other'\n" +
				"    END",
		},
		{
			// A parenthesized CASE item moves to its own line as a whole
			// when it would overflow, like any other SELECT item (Rule C).
			name:  "parenthesized CASE item",
			input: "SELECT sample_id, client_id, project_name, project_no, status, (CASE WHEN status = 'A' THEN 'Black' ELSE 'Gray' END) AS row_color FROM projects",
			want: "SELECT sample_id, client_id, project_name, project_no, status,\n" +
				"       (CASE WHEN status = 'A' THEN 'Black' ELSE 'Gray' END) AS row_color\n" +
				"FROM projects",
		},
		{
			name:  "aggregate argument too long to stay inline",
			input: "SELECT customer_id, SUM(CASE WHEN status = 'Complete' AND result_value > threshold_value THEN 1 ELSE 0 END) AS done FROM order_tasks",
			want: "SELECT customer_id,\n" +
				"       SUM(CASE\n" +
				"               WHEN status = 'Complete' AND result_value > threshold_value THEN 1\n" +
				"               ELSE 0\n" +
				"           END) AS done\n" +
				"FROM order_tasks",
		},
	}
	runSQLLayoutCases(t, cases)
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	for _, tc := range cases {
		if again := f.FormatSQL(tc.want, ""); again != tc.want {
			t.Errorf("not idempotent (%s):\n%s", tc.name, again)
		}
	}
}

// Issue #286: a WHEN predicate that fits on its WHEN line keeps its AND/OR
// inline (style guide §5.2); one that overflows still breaks before each
// AND/OR, one step past WHEN (Rule B).
func TestSQLFormatter_WhenPredicateInlineWhenItFits(t *testing.T) {
	cases := []struct{ name, input, want string }{
		{
			name:  "short predicate stays on the WHEN line",
			input: "SELECT CASE WHEN s.status = 'A' AND s.priority = 1 THEN 'urgent' WHEN s.status = 'B' OR s.status = 'C' THEN 'review' ELSE 'normal' END AS label FROM samples s",
			want: "SELECT CASE\n" +
				"           WHEN s.status = 'A' AND s.priority = 1 THEN 'urgent'\n" +
				"           WHEN s.status = 'B' OR s.status = 'C' THEN 'review'\n" +
				"           ELSE 'normal'\n" +
				"       END AS label\n" +
				"FROM samples s",
		},
		{
			name:  "overflowing predicate breaks before AND",
			input: "SELECT CASE WHEN s.status_code_for_the_sample = 'A' AND s.priority_level_of_the_sample = 1 AND s.department_code = 'QC' THEN 'urgent' ELSE 'normal' END AS label FROM samples s",
			want: "SELECT CASE\n" +
				"           WHEN s.status_code_for_the_sample = 'A'\n" +
				"               AND s.priority_level_of_the_sample = 1\n" +
				"               AND s.department_code = 'QC' THEN 'urgent'\n" +
				"           ELSE 'normal'\n" +
				"       END AS label\n" +
				"FROM samples s",
		},
	}
	runSQLLayoutCases(t, cases)
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	for _, tc := range cases {
		if again := f.FormatSQL(tc.want, ""); again != tc.want {
			t.Errorf("not idempotent (%s):\n%s", tc.name, again)
		}
	}
}

// Issue #271: a sign directly after an operand-introducing keyword is
// unary — `ELSE -1` used to become `ELSE - 1`. A sign after a value keyword
// such as END stays a binary operator.
func TestSQLFormatter_UnarySignAfterKeyword(t *testing.T) {
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	got := f.FormatSQL("SELECT CASE WHEN a > 0 THEN -a ELSE -1 END - 1 AS x FROM t WHERE b = 1 AND -c < 0", "")
	for _, want := range []string{"THEN -a", "ELSE -1", "END - 1", "AND -c < 0"} {
		if !strings.Contains(got, want) {
			t.Errorf("expected %q in:\n%s", want, got)
		}
	}
}

// --- Fix 3: CASE in SELECT list stays inline ---

func TestSQLFormatter_CaseInSelectListAligned(t *testing.T) {
	// Simple CASE in SELECT list: CASE at col 7 (SELECT column position),
	// WHEN/ELSE at col 11, END at col 7 (sql-canonical-compact-reference §5.1-5.2).
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "simple CASE aligned in select list",
		input: "SELECT ordno, CASE status WHEN 'L' THEN 'Logged' WHEN 'C' THEN 'Complete' ELSE 'Unknown' END AS label FROM orders",
		want: "SELECT ordno,\n" +
			"       CASE status\n" +
			"           WHEN 'L' THEN 'Logged'\n" +
			"           WHEN 'C' THEN 'Complete'\n" +
			"           ELSE 'Unknown'\n" +
			"       END AS label\n" +
			"FROM orders",
	}})
}

// --- Fix 4: Closing ) on its own line for subqueries ---

func TestSQLFormatter_SubqueryClosingParenOwnLine(t *testing.T) {
	// Subquery closing ) should be on its own line at the outer indent level.
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT o.ordno FROM orders o WHERE EXISTS (SELECT 1 FROM ordtask t WHERE t.ordno = o.ordno)"
	result := f.FormatSQL(input, "")

	// The closing ) should be on its own line, not on the WHERE line
	if !strings.Contains(result, "\n)") {
		t.Errorf("expected closing ) on its own line for subquery, got:\n%s", result)
	}
}

func TestSQLFormatter_FunctionParenNotOnOwnLine(t *testing.T) {
	// Function call closing ) should NOT be on its own line (e.g., COUNT(*))
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT COUNT(*) FROM users WHERE status = 'active'"
	result := f.FormatSQL(input, "")

	// COUNT(*) should stay together
	if !strings.Contains(result, "COUNT(*)") {
		t.Errorf("expected COUNT(*) to stay together, got:\n%s", result)
	}
}

// --- FOR UPDATE on its own line ---

func TestSQLFormatter_ForUpdateOwnLine(t *testing.T) {
	// FOR UPDATE is a compound keyword: never split, on its own line at col 0.
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "for update own line",
		input: "SELECT ordno, status FROM orders WHERE status = 'Active' FOR UPDATE",
		want: "SELECT ordno, status\n" +
			"FROM orders\n" +
			"WHERE status = 'Active'\n" +
			"FOR UPDATE",
	}})
}

// --- Col-7 wrapping for long SELECT lists ---

func TestSQLFormatter_Col7Wrapping(t *testing.T) {
	// When SELECT columns exceed MaxLineLength, continuation wraps at column 7
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	opts.MaxLineLength = 90
	f := NewSQLFormatter(opts)

	input := "SELECT ordno, testcode, status, moddate, created_by, modified_by, long_column_name, extra_col FROM orders WHERE status = 1"
	result := f.FormatSQL(input, "")

	// After wrapping, continuation should be at 7 spaces (aligned under first column after SELECT)
	if !strings.Contains(result, "\n       extra_col") {
		t.Errorf("expected col-7 alignment for wrapped SELECT columns, got:\n%s", result)
	}
}

// --- MERGE DELETE WHERE ---

func TestSQLFormatter_MergeDeleteWhere(t *testing.T) {
	// sql-canonical-compact-reference §2.12: DELETE WHERE indented under WHEN
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "MERGE INTO target t USING source s ON t.id = s.id WHEN MATCHED THEN UPDATE SET t.name = s.name WHEN NOT MATCHED THEN INSERT (id) VALUES (s.id) WHEN MATCHED AND s.active = 0 THEN DELETE WHERE t.status = 0"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "\n    DELETE WHERE t.status = 0") {
		t.Errorf("expected DELETE WHERE on one line, indented under WHEN, got:\n%s", result)
	}

	// Issue #342: the WHERE stays with its DELETE, and its AND/OR sit one
	// level past the DELETE; a later WHEN branch is unaffected.
	input = "MERGE INTO t1 tgt USING t2 src ON (tgt.id = src.id) WHEN MATCHED THEN UPDATE SET tgt.status = src.status DELETE WHERE tgt.status = 'X' AND tgt.qty = 0 WHEN NOT MATCHED THEN INSERT (id) VALUES (src.id)"
	result = f.FormatSQL(input, "")
	want := "    UPDATE SET\n        tgt.status = src.status\n    DELETE WHERE tgt.status = 'X'\n        AND tgt.qty = 0\nWHEN NOT MATCHED THEN\n"
	if !strings.Contains(result, want) {
		t.Errorf("DELETE WHERE layout, want fragment:\n%s\ngot:\n%s", want, result)
	}
}

// --- LISTAGG WITHIN GROUP ---

func TestSQLFormatter_ListaggWithinGroup(t *testing.T) {
	// sql-canonical-compact-reference §3.4 (S51, issue #119): the compound
	// WITHIN GROUP stays glued and a short form stays fully inline.
	runSQLLayoutCases(t, []struct{ name, input, want string }{
		{
			name:  "short_inline",
			input: "SELECT testcode, LISTAGG(name, ', ') WITHIN GROUP (ORDER BY name) AS name_list FROM ordtask GROUP BY testcode",
			want: "SELECT testcode, LISTAGG(name, ', ') WITHIN GROUP (ORDER BY name) AS name_list\n" +
				"FROM ordtask\n" +
				"GROUP BY testcode",
		},
	})
}

// --- LISTAGG ON OVERFLOW ---

func TestSQLFormatter_ListaggOnOverflow(t *testing.T) {
	// §3.4 (S52, issue #119): ON OVERFLOW stays inside the argument list —
	// never treated as a join ON — and a long projection wraps before
	// WITHIN, keeping the WITHIN GROUP (...) AS alias tail together at the
	// SELECT-list column.
	runSQLLayoutCases(t, []struct{ name, input, want string }{
		{
			name:  "overflow_wraps_before_within",
			input: "SELECT LISTAGG(testcode, ', ' ON OVERFLOW TRUNCATE '...') WITHIN GROUP (ORDER BY testcode) AS test_list FROM ordtask WHERE status = ?",
			want: "SELECT LISTAGG(testcode, ', ' ON OVERFLOW TRUNCATE '...')\n" +
				"       WITHIN GROUP (ORDER BY testcode) AS test_list\n" +
				"FROM ordtask\n" +
				"WHERE status = ?",
		},
	})
}

// --- KEEP (DENSE_RANK ...) ---

func TestSQLFormatter_KeepDenseRank(t *testing.T) {
	// sql-canonical-compact-reference §3.5: KEEP (...) gets the WITHIN GROUP
	// treatment — the compound stays glued to its aggregate, the paren
	// contents (DENSE_RANK FIRST/LAST ORDER BY ...) stay inline, and KEEP
	// itself is cased as a keyword (keywordCase) rather than left as written
	// like an identifier (identifierCase defaults to preserve, D14).
	runSQLLayoutCases(t, []struct{ name, input, want string }{
		{
			name:  "short_inline_with_casing",
			input: "select deptno, min(sal) keep (dense_rank first order by sal) as lowest from emp group by deptno",
			want: "SELECT deptno, MIN(sal) KEEP (DENSE_RANK FIRST ORDER BY sal) AS lowest\n" +
				"FROM emp\n" +
				"GROUP BY deptno",
		},
		{
			// The OVER anchor must survive KEEP's paren: MAX(sal) KEEP (...)
			// is one compound call, so the window spec anchors at the
			// aggregate's column, not at a broken continuation line.
			name:  "keep_then_over_window_spec",
			input: "SELECT deptno, empno, MAX(sal) KEEP (DENSE_RANK LAST ORDER BY sal, comm) OVER (PARTITION BY deptno ORDER BY empno ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS best_sal FROM emp WHERE status = ? ORDER BY deptno",
			want: "SELECT deptno, empno,\n" +
				"       MAX(sal) KEEP (DENSE_RANK LAST ORDER BY sal, comm) OVER (\n" +
				"           PARTITION BY deptno\n" +
				"           ORDER BY empno\n" +
				"           ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW\n" +
				"       ) AS best_sal\n" +
				"FROM emp\n" +
				"WHERE status = ?\n" +
				"ORDER BY deptno",
		},
	})
}

// --- MERGE multi-line ON ---

func TestSQLFormatter_MergeMultilineOn(t *testing.T) {
	// sql-canonical-compact-reference §2.12: MERGE ON at column 0, AND inside ON aligned
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "MERGE INTO target t USING source s ON t.ordno = s.ordno AND t.testcode = s.testcode WHEN MATCHED THEN UPDATE SET t.status = s.status"
	result := f.FormatSQL(input, "")

	// ON should be at column 0 (no indent) for MERGE
	if !strings.Contains(result, "\nON ") {
		t.Errorf("expected ON at column 0 in MERGE, got:\n%s", result)
	}
	t.Logf("Formatted MERGE multi-line ON:\n%s", result)
}

// --- MERGE INTO stays on one line ---

func TestSQLFormatter_MergeIntoOnOneLine(t *testing.T) {
	// sql-canonical-compact-reference §2.12: MERGE INTO target on one line,
	// USING/ON/WHEN at column 0, sub-statement indented 4 under WHEN.
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "merge into single condition",
		input: "MERGE INTO ordtask_summary tgt USING source src ON tgt.id = src.id WHEN MATCHED THEN UPDATE SET tgt.status = src.status",
		want: "MERGE INTO ordtask_summary tgt\n" +
			"USING source src\n" +
			"ON tgt.id = src.id\n" +
			"WHEN MATCHED THEN\n" +
			"    UPDATE SET\n" +
			"        tgt.status = src.status",
	}})
}

// --- DELETE FROM stays on one line ---

func TestSQLFormatter_DeleteFromOnOneLine(t *testing.T) {
	// sql-canonical-compact-reference: DELETE FROM stays on one line;
	// WHERE at column 0 with AND at the 2-space clause indent.
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "delete from with where/and",
		input: "DELETE FROM audit_log WHERE logdate < TO_DATE('2024-01-01', 'YYYY-MM-DD') AND status = 'A'",
		want: "DELETE FROM audit_log\n" +
			"WHERE logdate < TO_DATE('2024-01-01', 'YYYY-MM-DD')\n" +
			"  AND status = 'A'",
	}})
}

// --- RETURNING clause on own line ---

func TestSQLFormatter_ReturningClause(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "INSERT INTO audit_log (action, ts) VALUES ('delete', SYSDATE) RETURNING audit_id INTO nID"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "\nRETURNING") {
		t.Errorf("expected RETURNING on its own line, got:\n%s", result)
	}
	// RETURNING INTO should stay on one line (like INSERT INTO, MERGE INTO)
	if strings.Contains(result, "RETURNING audit_id\nINTO") {
		t.Errorf("RETURNING INTO should stay on same line, got:\n%s", result)
	}
	t.Logf("Formatted RETURNING:\n%s", result)
}

// --- ORDER BY NULLS LAST ---

func TestSQLFormatter_NullsLastCasing(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "upper"
	f := NewSQLFormatter(opts)

	input := "SELECT name FROM employees ORDER BY name nulls last"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "NULLS LAST") {
		t.Errorf("expected NULLS LAST uppercased, got:\n%s", result)
	}
}

// --- FormatSQLInString ---

func TestSQLFormatter_FormatSQLInString(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	result := f.FormatSQLInString(
		"SELECT ordno, testcode FROM ordtask WHERE status = ?sStatus? ORDER BY ordno",
		'"',    // quoteChar
		"    ", // baseIndent (4 spaces for SSL code)
	)

	// Should contain the open/close quotes and proper indentation
	if !strings.Contains(result, `"`) {
		t.Errorf("expected quote delimiters, got:\n%s", result)
	}
	if !strings.Contains(result, "SELECT") {
		t.Errorf("expected SELECT in output, got:\n%s", result)
	}
	if !strings.Contains(result, "ORDER BY") {
		t.Errorf("expected ORDER BY in output, got:\n%s", result)
	}
	t.Logf("FormatSQLInString result:\n%s", result)
}

// --- END stays inline in SELECT CASE ---

func TestSQLFormatter_EndInlineInSelectCase(t *testing.T) {
	// END should be at col 7 (aligned with CASE) in SELECT CASE, not col 0
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT ordno, CASE status WHEN 'A' THEN 'Active' ELSE 'Other' END AS label FROM orders"
	result := f.FormatSQL(input, "")

	// END should be at col 7 (not col 0) when closing CASE in SELECT list
	for _, line := range strings.Split(result, "\n") {
		trimmed := strings.TrimLeft(line, " ")
		if strings.HasPrefix(trimmed, "END") && strings.Contains(trimmed, "AS") {
			indent := len(line) - len(trimmed)
			if indent < 7 {
				t.Errorf("END should be at col 7 in SELECT CASE, got col %d:\n%s", indent, result)
			}
		}
	}
	t.Logf("Formatted SELECT CASE END:\n%s", result)
}

// --- Hierarchical query functions ---

func TestSQLFormatter_HierarchicalFunctionCasing(t *testing.T) {
	// LEVEL/SYS_CONNECT_BY_PATH uppercased; START WITH and CONNECT BY at col 0.
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "hierarchical query casing and breaks",
		input: "SELECT level, sys_connect_by_path(name, '/') FROM org START WITH parent_id IS NULL CONNECT BY PRIOR id = parent_id",
		want: "SELECT LEVEL, SYS_CONNECT_BY_PATH(name, '/')\n" +
			"FROM org\n" +
			"START WITH parent_id IS NULL\n" +
			"CONNECT BY PRIOR id = parent_id",
	}})
}

// --- ADD_MONTHS function casing ---

func TestSQLFormatter_AddMonthsFunctionCasing(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.KeywordCase = "upper"
	f := NewSQLFormatter(opts)

	input := "SELECT * FROM orders WHERE logdate > add_months(SYSDATE, -6)"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "ADD_MONTHS") {
		t.Errorf("expected ADD_MONTHS uppercased, got:\n%s", result)
	}
}

// --- D22: IN clause with subquery ---

func TestSQLFormatter_InSubquery(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "IN with subquery",
		input: "SELECT ordno FROM orders WHERE status IN (SELECT status FROM valid_statuses WHERE active = 'Y')",
		want: "SELECT ordno\n" +
			"FROM orders\n" +
			"WHERE status IN (\n" +
			"    SELECT status\n" +
			"    FROM valid_statuses\n" +
			"    WHERE active = 'Y'\n" +
			")",
	}})
}

// --- D23: DISTINCT keyword ---

func TestSQLFormatter_DistinctKeyword(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "distinct stays on select line, keywords uppercased",
		input: "select distinct ordno, status from orders where status = 'A'",
		want: "SELECT DISTINCT ordno, status\n" +
			"FROM orders\n" +
			"WHERE status = 'A'",
	}})
}

// --- D24: Scalar subquery in SELECT list ---

func TestSQLFormatter_ScalarSubqueryInSelect(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "scalar subquery in select list",
		input: "SELECT ordno, (SELECT name FROM users WHERE users.id = orders.userid) AS username FROM orders",
		want: "SELECT ordno, (\n" +
			"    SELECT name\n" +
			"    FROM users\n" +
			"    WHERE users.id = orders.userid\n" +
			") AS username\n" +
			"FROM orders",
	}})
}

// --- D25: INSERT ALL / multi-table INSERT ---

func TestSQLFormatter_InsertAll(t *testing.T) {
	// S37 (issue #118): WHEN branches at 4, INTO/VALUES at 8 with
	// block-style parens (columns at 12, closers at 8), source SELECT at
	// column 0.
	runSQLLayoutCases(t, []struct{ name, input, want string }{
		{
			name:  "multi_branch",
			input: "INSERT ALL WHEN status = 'Complete' THEN INTO completed_tasks (ordno, testcode, completed_date) VALUES (ordno, testcode, SYSDATE) WHEN status = 'Cancelled' THEN INTO cancelled_tasks (ordno, testcode) VALUES (ordno, testcode) SELECT ordno, testcode, status FROM ordtask",
			want: "INSERT ALL\n" +
				"    WHEN status = 'Complete' THEN\n" +
				"        INTO completed_tasks (\n" +
				"            ordno, testcode, completed_date\n" +
				"        )\n" +
				"        VALUES (\n" +
				"            ordno, testcode, SYSDATE\n" +
				"        )\n" +
				"    WHEN status = 'Cancelled' THEN\n" +
				"        INTO cancelled_tasks (\n" +
				"            ordno, testcode\n" +
				"        )\n" +
				"        VALUES (\n" +
				"            ordno, testcode\n" +
				"        )\n" +
				"SELECT ordno, testcode, status\n" +
				"FROM ordtask",
		},
	})
}

// --- SQL: EXISTS keyword formatting ---

func TestSQLFormatter_ExistsSubquery(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "exists subquery",
		input: "SELECT ordno FROM orders o WHERE EXISTS (SELECT 1 FROM details d WHERE d.ordno = o.ordno)",
		want: "SELECT ordno\n" +
			"FROM orders o\n" +
			"WHERE EXISTS (\n" +
			"    SELECT 1\n" +
			"    FROM details d\n" +
			"    WHERE d.ordno = o.ordno\n" +
			")",
	}})
}

// --- SQL: NOT IN formatting ---

func TestSQLFormatter_NotInClause(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "not in literal list stays inline",
		input: "SELECT ordno FROM orders WHERE status NOT IN ('X', 'D', 'R')",
		want: "SELECT ordno\n" +
			"FROM orders\n" +
			"WHERE status NOT IN ('X', 'D', 'R')",
	}})
}

// --- Pass 2: LEFT OUTER JOIN ---

func TestSQLFormatter_LeftOuterJoin(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "left outer join with ON indented",
		input: "SELECT o.ordno, r.result_value FROM orders o LEFT OUTER JOIN ordresult r ON r.ordno = o.ordno WHERE o.status = 'A'",
		want: "SELECT o.ordno, r.result_value\n" +
			"FROM orders o\n" +
			"LEFT OUTER JOIN ordresult r\n" +
			"  ON r.ordno = o.ordno\n" +
			"WHERE o.status = 'A'",
	}})
}

// --- Pass 2: Window function ROW_NUMBER ---

func TestSQLFormatter_WindowFunction_RowNumber(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	opts.KeywordCase = "upper"
	f := NewSQLFormatter(opts)

	input := "select ordno, row_number() over (partition by status order by ordno) as rn from orders"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "ROW_NUMBER") {
		t.Errorf("expected ROW_NUMBER uppercased, got:\n%s", result)
	}
	if !strings.Contains(result, "OVER") {
		t.Errorf("expected OVER keyword, got:\n%s", result)
	}
	if !strings.Contains(result, "PARTITION") {
		t.Errorf("expected PARTITION keyword, got:\n%s", result)
	}
}

// --- Pass 2: String concatenation operator ---
// (long-concat line breaking is covered by _ConcatLeadingOperator, issue #97)

func TestSQLFormatter_StringConcatenation(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "short concatenation stays inline",
		input: "SELECT ordno || ' - ' || testcode || ' - ' || status AS display_name FROM orders",
		want: "SELECT ordno || ' - ' || testcode || ' - ' || status AS display_name\n" +
			"FROM orders",
	}})
}

// --- Pass 2: Optimizer hint preservation ---

func TestSQLFormatter_HintPreservation_ComplexHint(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT /*+ LEADING(o t) USE_NL(t) INDEX(t idx_status) */ o.ordno, t.testcode FROM orders o INNER JOIN ordtask t ON t.ordno = o.ordno"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "/*+ LEADING(o t) USE_NL(t) INDEX(t idx_status) */") {
		t.Errorf("expected optimizer hint preserved exactly, got:\n%s", result)
	}
}

// --- Pass 2: VALUES on same line as opening paren ---

func TestSQLFormatter_ValuesParenOnSameLine(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "INSERT INTO audit_log (log_id, action) VALUES (1, 'INSERT')"
	result := f.FormatSQL(input, "")

	// VALUES ( should be on same line, not VALUES\n(
	if strings.Contains(result, "VALUES\n") {
		t.Errorf("VALUES should have '(' on same line, got:\n%s", result)
	}
}

// --- INSERT canonical compact: opening ( on INSERT INTO line, closing ) on own line ---

func TestSQLFormatter_InsertCanonicalCompactParens(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "INSERT INTO audit_log (log_id, action, username, log_date) VALUES (seq_audit.NEXTVAL, 'UPDATE', 'admin', SYSDATE)"
	result := f.FormatSQL(input, "")

	// INSERT INTO should have ( on same line (with or without space before paren)
	lines := strings.Split(result, "\n")
	if len(lines) == 0 || !strings.Contains(lines[0], "INSERT INTO") || !strings.Contains(lines[0], "(") {
		t.Errorf("expected opening ( on INSERT INTO line, got:\n%s", result)
	}
	// VALUES should have ( on same line
	foundValues := false
	for _, line := range lines {
		if strings.Contains(line, "VALUES") && strings.Contains(line, "(") {
			foundValues = true
			break
		}
	}
	if !foundValues {
		t.Errorf("expected opening ( on VALUES line, got:\n%s", result)
	}
	t.Logf("Formatted INSERT:\n%s", result)
}

// --- INSERT block-style: column list indented inside parens, closing ) aligned ---
// Source of truth: sql-canonical-compact-reference.md §2.9

func TestSQLFormatter_InsertBlockStyleColumnIndent(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	opts.MaxLineLength = 50 // force wrapping for the column list
	f := NewSQLFormatter(opts)

	input := "INSERT INTO audit_log (log_id, action, username, log_date, description) VALUES (seq_audit.NEXTVAL, 'UPDATE', 'admin', SYSDATE, 'test')"
	result := f.FormatSQL(input, "")

	// Verify SQL keywords are uppercase
	if !strings.Contains(result, "INSERT INTO") {
		t.Errorf("expected INSERT INTO uppercase, got:\n%s", result)
	}
	if !strings.Contains(result, "VALUES") {
		t.Errorf("expected VALUES uppercase, got:\n%s", result)
	}

	// Opening paren should be on the INSERT INTO line
	lines := strings.Split(result, "\n")
	if len(lines) == 0 || !strings.Contains(lines[0], "(") {
		t.Errorf("expected opening ( on INSERT INTO line, got:\n%s", result)
	}

	t.Logf("Formatted INSERT block-style:\n%s", result)
}

// --- Pass 2: CROSS JOIN ---

func TestSQLFormatter_CrossJoin(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "cross join on its own line",
		input: "SELECT a.col1, b.col2 FROM table_a a CROSS JOIN table_b b WHERE a.status = 'A'",
		want: "SELECT a.col1, b.col2\n" +
			"FROM table_a a\n" +
			"CROSS JOIN table_b b\n" +
			"WHERE a.status = 'A'",
	}})
}

// --- Pass 2: GROUP BY with multiple columns ---

// --- TestSQLFormatter_BetweenAndStaysInline ---
// (merged with the former TestSQLFormatter_BetweenFormatting duplicate)

func TestSQLFormatter_BetweenAndStaysInline(t *testing.T) {
	// The BETWEEN..AND pair stays inline; the following boolean AND breaks
	// onto its own line at the 2-space clause indent.
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "between-and inline, boolean and breaks",
		input: "SELECT ordno, status FROM orders WHERE logdate BETWEEN '2024-01-01' AND '2024-12-31' AND status = 'A'",
		want: "SELECT ordno, status\n" +
			"FROM orders\n" +
			"WHERE logdate BETWEEN '2024-01-01' AND '2024-12-31'\n" +
			"  AND status = 'A'",
	}})
}

// --- TestSQLFormatter_LeftRightAsFunctionNoParen ---

func TestSQLFormatter_LeftRightAsFunctionNoParen(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT LEFT(name, 3) FROM t"
	result := f.FormatSQL(input, "")

	// LEFT as a function should not have space before (
	if strings.Contains(result, "LEFT (") {
		t.Errorf("expected no space between LEFT and (, got:\n%s", result)
	}
	if !strings.Contains(result, "LEFT(") {
		t.Errorf("expected LEFT( without space, got:\n%s", result)
	}

	t.Logf("Formatted SQL:\n%s", result)
}

// --- TestSQLFormatter_GrantRevokeCasing ---

func TestSQLFormatter_GrantRevokeCasing(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "grant select on t to user1"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "GRANT") {
		t.Errorf("expected GRANT to be uppercased, got:\n%s", result)
	}

	t.Logf("Formatted SQL:\n%s", result)
}

// --- TestSQLFormatter_LineCommentPreserved ---

func TestSQLFormatter_LineCommentPreserved(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT id -- get the id\nFROM t"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "-- get the id") {
		t.Errorf("expected line comment to be preserved, got:\n%s", result)
	}

	t.Logf("Formatted SQL:\n%s", result)
}

// --- TestSQLFormatter_MonthsBetweenCasing ---

func TestSQLFormatter_MonthsBetweenCasing(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT months_between(d1, d2) FROM t"
	result := f.FormatSQL(input, "")

	if !strings.Contains(result, "MONTHS_BETWEEN(") {
		t.Errorf("expected MONTHS_BETWEEN to be uppercased, got:\n%s", result)
	}

	t.Logf("Formatted SQL:\n%s", result)
}

func TestSQLFormatter_GroupByMultipleColumns(t *testing.T) {
	runSQLLayoutCases(t, []struct{ name, input, want string }{{
		name:  "group by and order by each on own line",
		input: "SELECT status, COUNT(*) as cnt FROM orders GROUP BY status, ordno ORDER BY cnt DESC",
		want: "SELECT status, COUNT(*) AS cnt\n" +
			"FROM orders\n" +
			"GROUP BY status, ordno\n" +
			"ORDER BY cnt DESC",
	}})
}

// --- Gap 6: CASE WHEN alignment in SELECT ---

func TestSQLFormatter_CaseWhenAlignmentInSelect(t *testing.T) {
	// sql-canonical-compact-reference §5.1-5.2: CASE at col 7, WHEN/ELSE at col 11, END at col 7
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT ordno, CASE WHEN status = 'L' THEN 'Logged' WHEN status = 'C' THEN 'Complete' ELSE 'Unknown' END AS status_desc FROM orders"
	result := f.FormatSQL(input, "")

	for _, line := range strings.Split(result, "\n") {
		trimmed := strings.TrimLeft(line, " ")
		indent := len(line) - len(trimmed)
		if strings.HasPrefix(trimmed, "WHEN") || strings.HasPrefix(trimmed, "ELSE") {
			if indent != 11 {
				t.Errorf("expected WHEN/ELSE at col 11, got %d: %q", indent, line)
			}
		}
		if strings.HasPrefix(trimmed, "END") && strings.Contains(trimmed, "status_desc") {
			if indent != 7 {
				t.Errorf("expected END at col 7, got %d: %q", indent, line)
			}
		}
	}
	t.Logf("Formatted CASE:\n%s", result)
}

// --- Gap 8: OVER() internal formatting ---

func TestSQLFormatter_OverClauseFormatting(t *testing.T) {
	// sql-canonical-compact-reference §3.1 (issue #122): a long window spec
	// breaks — `OVER (` with a space, each clause on its own line at the
	// window function's column + 4, `) AS alias` at the function's column;
	// a short spec stays fully inline (S48).
	runSQLLayoutCases(t, []struct{ name, input, want string }{
		{
			name:  "long spec breaks per §3.1",
			input: "SELECT ordno, testcode, analysisgroup, ROW_NUMBER() OVER (PARTITION BY ordno, analysisgroup ORDER BY testcode DESC, analysisgroup) AS rn FROM ordresult WHERE ordno = ?",
			want: "SELECT ordno, testcode, analysisgroup,\n" +
				"       ROW_NUMBER() OVER (\n" +
				"           PARTITION BY ordno, analysisgroup\n" +
				"           ORDER BY testcode DESC, analysisgroup\n" +
				"       ) AS rn\n" +
				"FROM ordresult\n" +
				"WHERE ordno = ?",
		},
		{
			name:  "short spec stays inline (S48)",
			input: "SELECT ordno, ROW_NUMBER() OVER (ORDER BY ordno) AS rn FROM ordtask",
			want: "SELECT ordno, ROW_NUMBER() OVER (ORDER BY ordno) AS rn\n" +
				"FROM ordtask",
		},
		{
			name:  "inline spec leaves no stale state for a later call",
			input: "SELECT ROW_NUMBER() OVER (ORDER BY ordno) AS rn, NVL(status, 'X') AS st FROM ordtask WHERE ordno = ?",
			want: "SELECT ROW_NUMBER() OVER (ORDER BY ordno) AS rn, NVL(status, 'X') AS st\n" +
				"FROM ordtask\n" +
				"WHERE ordno = ?",
		},
		{
			name:  "at the 90-col budget stays inline",
			input: "SELECT ROW_NUMBER() OVER (PARTITION BY ordersection_name ORDER BY testcode_sequence) AS rn, ordno FROM ordresult",
			want: "SELECT ROW_NUMBER() OVER (PARTITION BY ordersection_name ORDER BY testcode_sequence) AS rn,\n" +
				"       ordno\n" +
				"FROM ordresult",
		},
		{
			name:  "one past the budget breaks",
			input: "SELECT ROW_NUMBER() OVER (PARTITION BY ordersection_name ORDER BY testcode_sequences) AS rn, ordno FROM ordresult",
			want: "SELECT ROW_NUMBER() OVER (\n" +
				"           PARTITION BY ordersection_name\n" +
				"           ORDER BY testcode_sequences\n" +
				"       ) AS rn,\n" +
				"       ordno\n" +
				"FROM ordresult",
		},
		{
			name:  "frame clause on its own line (§3.2)",
			input: "SELECT ordno, AVG(resultvalue) OVER (PARTITION BY testcode ORDER BY sampledate ROWS BETWEEN 6 PRECEDING AND CURRENT ROW) AS moving_avg_7 FROM ordresult",
			want: "SELECT ordno,\n" +
				"       AVG(resultvalue) OVER (\n" +
				"           PARTITION BY testcode\n" +
				"           ORDER BY sampledate\n" +
				"           ROWS BETWEEN 6 PRECEDING AND CURRENT ROW\n" +
				"       ) AS moving_avg_7\n" +
				"FROM ordresult",
		},
		{
			name:  "two window functions reset state per spec (§3.3)",
			input: "SELECT sampleno, LAG(resultvalue) OVER (PARTITION BY testcode, analysisgroup ORDER BY sampledate DESC) AS prev_result, LEAD(resultvalue) OVER (PARTITION BY testcode, analysisgroup ORDER BY sampledate DESC) AS next_result FROM ordresult",
			want: "SELECT sampleno,\n" +
				"       LAG(resultvalue) OVER (\n" +
				"           PARTITION BY testcode, analysisgroup\n" +
				"           ORDER BY sampledate DESC\n" +
				"       ) AS prev_result,\n" +
				"       LEAD(resultvalue) OVER (\n" +
				"           PARTITION BY testcode, analysisgroup\n" +
				"           ORDER BY sampledate DESC\n" +
				"       ) AS next_result\n" +
				"FROM ordresult",
		},
		{
			name:  "CASE inside a short spec stays inline",
			input: "SELECT ordno, ROW_NUMBER() OVER (PARTITION BY CASE WHEN s = 1 THEN g ELSE v END ORDER BY c) AS r FROM ordtask",
			want: "SELECT ordno,\n" +
				"       ROW_NUMBER() OVER (PARTITION BY CASE WHEN s = 1 THEN g ELSE v END ORDER BY c) AS r\n" +
				"FROM ordtask",
		},
		{
			name:  "CASE inside a long spec stays on its clause line",
			input: "SELECT ordno, ROW_NUMBER() OVER (PARTITION BY CASE WHEN sts = 1 THEN grp ELSE srv END ORDER BY ordno DESC) AS rn FROM ordtask",
			want: "SELECT ordno,\n" +
				"       ROW_NUMBER() OVER (\n" +
				"           PARTITION BY CASE WHEN sts = 1 THEN grp ELSE srv END\n" +
				"           ORDER BY ordno DESC\n" +
				"       ) AS rn\n" +
				"FROM ordtask",
		},
		{
			name:  "empty spec stays inline",
			input: "SELECT ordno, COUNT(*) OVER () AS total FROM ordresult",
			want: "SELECT ordno, COUNT(*) OVER () AS total\n" +
				"FROM ordresult",
		},
	})
}

func TestSQLFormatter_OverClauseNearBudgetWrap(t *testing.T) {
	// Issue #122 review point 2: when the projection is so long that the
	// proactive wrapper moves OVER itself to a continuation line, the spec
	// still breaks deterministically — the anchor is the window function's
	// column on its own (previous) line. Pins the chosen geometry.
	runSQLLayoutCases(t, []struct{ name, input, want string }{
		{
			// The break decision runs after OVER's own wrap settles, so a
			// spec that fits on the continuation line stays inline there.
			name:  "spec fits inline after OVER wraps",
			input: "SELECT SUM(NVL(result_value_for_the_long_test_column_one, 0) + NVL(dilution_factor, 0)) OVER (PARTITION BY testcode ORDER BY sampledate) AS total_for_group FROM ordresult",
			want: "SELECT SUM(NVL(result_value_for_the_long_test_column_one, 0) + NVL(dilution_factor, 0))\n" +
				"       OVER (PARTITION BY testcode ORDER BY sampledate) AS total_for_group\n" +
				"FROM ordresult",
		},
		{
			// A spec too long even for the continuation line breaks, anchored
			// to the window function's column on its previous physical line.
			name:  "long spec still breaks after OVER wraps",
			input: "SELECT SUM(NVL(result_value_for_the_long_test_column_one, 0) + NVL(dilution_factor, 0)) OVER (PARTITION BY testcode, analysisgroup ORDER BY sampledate DESC, sampleno) AS total_for_group FROM ordresult",
			want: "SELECT SUM(NVL(result_value_for_the_long_test_column_one, 0) + NVL(dilution_factor, 0))\n" +
				"       OVER (\n" +
				"           PARTITION BY testcode, analysisgroup\n" +
				"           ORDER BY sampledate DESC, sampleno\n" +
				"       ) AS total_for_group\n" +
				"FROM ordresult",
		},
	})
}

func TestSQLFormatter_OverClauseEmbeddedBaseIndent(t *testing.T) {
	// The function-column math must include baseIndent (embedded strings).
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)
	input := "SELECT ordno, testcode, analysisgroup, ROW_NUMBER() OVER (PARTITION BY ordno, analysisgroup ORDER BY testcode DESC, analysisgroup) AS rn FROM ordresult"
	got := f.FormatSQL(input, "    ")
	want := "SELECT ordno, testcode, analysisgroup,\n" +
		"           ROW_NUMBER() OVER (\n" +
		"               PARTITION BY ordno, analysisgroup\n" +
		"               ORDER BY testcode DESC, analysisgroup\n" +
		"           ) AS rn\n" +
		"    FROM ordresult"
	if got != want {
		t.Errorf("embedded layout mismatch:\n--- got ---\n%s\n--- want ---\n%s", got, want)
	}
}

// --- Gap 7: DECODE argument alignment ---

func TestSQLFormatter_DecodeArgumentAlignment(t *testing.T) {
	// sql-canonical-compact-reference §5.4: DECODE args aligned after opening paren
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	f := NewSQLFormatter(opts)

	input := "SELECT ordno, DECODE(status, 'L', 'Logged', 'C', 'Complete', 'X', 'Cancelled', 'Unknown') AS status_desc FROM orders"
	result := f.FormatSQL(input, "")

	// Verify subsequent value pairs are on new lines
	lines := strings.Split(result, "\n")
	decodeLines := 0
	for _, line := range lines {
		trimmed := strings.TrimSpace(line)
		if strings.Contains(trimmed, "'Logged'") || strings.Contains(trimmed, "'Complete'") || strings.Contains(trimmed, "'Cancelled'") || strings.Contains(trimmed, "'Unknown'") {
			decodeLines++
		}
	}
	if decodeLines < 2 {
		t.Errorf("expected DECODE value pairs on separate lines, got:\n%s", result)
	}
	t.Logf("Formatted DECODE:\n%s", result)
}

// --- Double-quoted identifier casing preserved ---

func TestSQLFormatter_DoubleQuotedIdentifierCasingPreserved(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	opts.Style = "canonicalCompact"
	// The D14 default is identifierCase "preserve", under which nothing is
	// folded; opt into "lower" so the quoted-vs-unquoted contrast is real.
	opts.IdentifierCase = "lower"
	f := NewSQLFormatter(opts)

	input := `SELECT "MyColumn" FROM "MySchema"."MyTable" WHERE Status = 'active'`
	result := f.FormatSQL(input, "")

	// Double-quoted identifiers should NOT be lowercased
	if !strings.Contains(result, `"MyColumn"`) {
		t.Errorf("expected double-quoted identifier to preserve casing, got:\n%s", result)
	}
	if !strings.Contains(result, `"MySchema"`) {
		t.Errorf("expected double-quoted schema to preserve casing, got:\n%s", result)
	}
	if !strings.Contains(result, `"MyTable"`) {
		t.Errorf("expected double-quoted table to preserve casing, got:\n%s", result)
	}
	// Unquoted identifiers are still lowercased under identifierCase "lower"
	if strings.Contains(result, "Status") || !strings.Contains(result, "status") {
		t.Errorf("expected unquoted identifier to be lowercased, got:\n%s", result)
	}
	t.Logf("Formatted SQL:\n%s", result)
}

// ---------------------------------------------------------------------------
// Regression tests pinning user-specified formatter rules (anonymized).
// Rules A–D are SQL-level; rules E/F are SSL-pipeline-level (see formatting_test.go).
// All six rules have shipped; these tests pin them against regression.
// ---------------------------------------------------------------------------

// Rule A: every JOIN keyword starts a new line, including bare JOIN, at every
// nesting level; bare JOIN is never left inline after FROM/ON.
func TestSQLFormatter_RuleA_BareJoinStartsNewLine(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT a.x FROM t1 a JOIN t2 b ON b.x = a.x JOIN t3 c ON c.y = b.y"
	result := f.FormatSQL(input, "")

	for _, line := range strings.Split(result, "\n") {
		trimmed := strings.TrimSpace(line)
		if !strings.Contains(trimmed, "JOIN") {
			continue
		}
		first := strings.SplitN(trimmed, " ", 2)[0]
		if first != "JOIN" && !SQLJoinModifiers[first] {
			t.Errorf("Rule A: JOIN must be the first keyword on its line, got: %q\nfull output:\n%s", line, result)
		}
	}
}

// Rule B: AND/OR continuing a WHEN predicate is indented past the WHEN keyword.
// The continuation never drops back to a small (~2-space) indent.
func TestSQLFormatter_RuleB_WhenContinuationIndent(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT CASE WHEN a.x IS NULL OR a.x = '' THEN 'empty' ELSE 'set' END AS s FROM t1 a"
	result := f.FormatSQL(input, "")

	whenIndent := -1
	for _, line := range strings.Split(result, "\n") {
		trimmed := strings.TrimLeft(line, " ")
		if strings.HasPrefix(trimmed, "WHEN ") {
			whenIndent = len(line) - len(trimmed)
		}
		if whenIndent < 0 {
			continue
		}
		if strings.HasPrefix(trimmed, "OR ") || strings.HasPrefix(trimmed, "AND ") {
			indent := len(line) - len(trimmed)
			if indent <= whenIndent {
				t.Errorf("Rule B: OR/AND continuing WHEN must indent past WHEN (col %d), got col %d: %q\nfull output:\n%s",
					whenIndent, indent, line, result)
			}
		}
	}
}

// Rule C: a projection (<expr> [AS <alias>]) is indivisible. Never split
// between the expression and its AS alias.
func TestSQLFormatter_RuleC_ProjectionAliasNotSplit(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT CONCAT(a.first_name, ' ', a.middle_name, ' ', a.last_name, ' ', a.suffix, ' ', a.title) AS full_display_name FROM t1 a"
	result := f.FormatSQL(input, "")

	for _, line := range strings.Split(result, "\n") {
		trimmed := strings.TrimSpace(line)
		if strings.HasPrefix(trimmed, "AS ") {
			t.Errorf("Rule C: line starts with stranded AS alias — projection was split: %q\nfull output:\n%s",
				line, result)
		}
	}
}

// Rule C (whole-projection move): when continuing a long projection on the
// current SELECT line would overflow the width limit, the whole projection
// should move to its own line aligned with the SELECT columns. Without this,
// two long projections sit on one line that runs well past the limit.
func TestSQLFormatter_RuleC_OverflowingProjectionMovesToNewLine(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT a.short, " +
		"CAST(FORMAT(a.dt_admission, 'MM/dd/yyyy') AS varchar) AS date_of_admission_string, " +
		"CAST(FORMAT(a.dt_collected, 'MM/dd/yyyy') AS varchar) AS date_collected_string " +
		"FROM t1 a"
	result := f.FormatSQL(input, "")
	t.Logf("Output:\n%s", result)

	for _, line := range strings.Split(result, "\n") {
		// Reject lines that contain BOTH "AS date_of_admission_string" and
		// "AS date_collected_string" on the same line — a tell-tale sign of
		// two projections crammed together.
		if strings.Contains(line, "AS date_of_admission_string") &&
			strings.Contains(line, "AS date_collected_string") {
			t.Errorf("Rule C: two long projections must not share a line: %q\nfull output:\n%s", line, result)
		}
	}
}

// LongConvoluted: a single big anonymized query that exercises rules A–D at
// once — multiple JOIN variants (bare + LEFT + JOIN-into-subquery), CASE/WHEN
// with OR continuation, projections with CAST(FORMAT(...)) AS alias, an IN
// list large enough to wrap, and a NOT EXISTS subquery. This is a "smoke" test
// — when any rule regresses, this one fails alongside the targeted rule test.
func TestSQLFormatter_LongConvolutedQuery_AllRules(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT TOP 1 a.id AS accession_number, " +
		"CASE WHEN a.middle_initial IS NOT NULL THEN CONCAT(a.first_name, ' ', a.middle_initial, ' ', a.last_name) " +
		"WHEN a.middle_initial IS NULL OR a.middle_initial = '' THEN CONCAT(a.first_name, ' ', a.last_name) " +
		"ELSE CONCAT(a.first_name, ' ', a.last_name) END AS patient_name, " +
		"CAST(FORMAT(a.dt_admission, 'MM/dd/yyyy') AS varchar) AS date_of_admission_string, " +
		"CAST(FORMAT(a.dt_collected, 'MM/dd/yyyy') AS varchar) AS date_collected_string " +
		"FROM t1 a JOIN t2 b ON b.x = a.x " +
		"LEFT JOIN t3 c ON c.y = a.y " +
		"JOIN (SELECT m.x, MAX(m.dt) AS dt FROM t4 m JOIN t5 n ON n.k = m.k GROUP BY m.x) sub ON sub.x = a.x " +
		"WHERE a.col IN ('aaaaaaaa', 'bbbbbbbb', 'cccccccc', 'dddddddd', 'eeeeeeee', 'ffffffff', 'gggggggg') " +
		"AND NOT EXISTS (SELECT 1 FROM t6 r WHERE r.k = a.k AND r.s LIKE '3%')"

	result := f.FormatSQL(input, "")
	t.Logf("Convoluted query formatted output:\n%s", result)

	// Rule A: every JOIN starts a new line.
	for _, line := range strings.Split(result, "\n") {
		trimmed := strings.TrimSpace(line)
		if !strings.Contains(trimmed, "JOIN") {
			continue
		}
		first := strings.SplitN(trimmed, " ", 2)[0]
		if first != "JOIN" && !SQLJoinModifiers[first] {
			t.Errorf("Rule A (convoluted): JOIN must be first keyword on its line, got: %q", line)
		}
	}

	// Rule B: AND/OR continuing a WHEN must indent past the WHEN.
	whenIndent := -1
	for _, line := range strings.Split(result, "\n") {
		trimmed := strings.TrimLeft(line, " ")
		if strings.HasPrefix(trimmed, "WHEN ") {
			whenIndent = len(line) - len(trimmed)
			continue
		}
		if whenIndent < 0 {
			continue
		}
		if strings.HasPrefix(trimmed, "OR ") || strings.HasPrefix(trimmed, "AND ") {
			// Only check the WHEN's predicate continuations, not the WHERE's
			// AND NOT EXISTS — heuristic: if the trimmed prefix is "OR" we're
			// in WHEN (the WHERE doesn't use OR here). For AND inside WHEN we
			// don't have a case in this query, so skip.
			if strings.HasPrefix(trimmed, "OR ") {
				if got := len(line) - len(trimmed); got <= whenIndent {
					t.Errorf("Rule B (convoluted): OR continuing WHEN must indent past WHEN col %d, got col %d: %q",
						whenIndent, got, line)
				}
			}
		}
	}

	// Rule C: no line should start with a stranded AS alias.
	for _, line := range strings.Split(result, "\n") {
		if strings.HasPrefix(strings.TrimSpace(line), "AS ") {
			t.Errorf("Rule C (convoluted): stranded AS alias on its own line: %q", line)
		}
	}

	// Rule D: the IN-list continuation aligns under '(' (if it wrapped).
	// Find the IN-line, then check the immediately-following line only.
	lines := strings.Split(result, "\n")
	for i, line := range lines {
		idx := strings.Index(line, "IN (")
		if idx < 0 || i+1 >= len(lines) {
			continue
		}
		hangCol := idx + len("IN (")
		next := lines[i+1]
		trimmed := strings.TrimLeft(next, " ")
		if !strings.HasPrefix(trimmed, "'") {
			break // IN list didn't wrap onto a continuation
		}
		if got := len(next) - len(trimmed); got != hangCol {
			t.Errorf("Rule D (convoluted): IN-list continuation should hang at col %d, got col %d: %q",
				hangCol, got, next)
		}
		break
	}
}

// Rule D: wrapped IN (...) lists hang-indent under the opening '(' rather
// than landing at a fixed indent.
func TestSQLFormatter_RuleD_InListHangIndent(t *testing.T) {
	opts := DefaultSQLFormattingOptions()
	f := NewSQLFormatter(opts)

	input := "SELECT a.x FROM t1 a WHERE a.col IN ('aaaaaaaa', 'bbbbbbbb', 'cccccccc', 'dddddddd', 'eeeeeeee', 'ffffffff', 'gggggggg')"
	result := f.FormatSQL(input, "")

	lines := strings.Split(result, "\n")
	hangCol := -1
	for _, line := range lines {
		if idx := strings.Index(line, "IN ("); idx >= 0 {
			hangCol = idx + len("IN (")
			break
		}
	}
	if hangCol < 0 {
		t.Fatalf("Rule D: could not locate `IN (` in output:\n%s", result)
	}
	for _, line := range lines {
		trimmed := strings.TrimLeft(line, " ")
		if strings.HasPrefix(trimmed, "'") && !strings.Contains(line, "IN (") {
			indent := len(line) - len(trimmed)
			if indent != hangCol {
				t.Errorf("Rule D: IN-list continuation should hang-indent at col %d (under '('), got col %d: %q\nfull output:\n%s",
					hangCol, indent, line, result)
			}
			return
		}
	}
}

// Issue #81: bracket-quoted SSL strings open with '[' and close with ']'.
// FormatSQLInString used to write the opening byte at both ends, producing
// an unterminated bracket string that swallowed the rest of the file on the
// next format pass.
func TestSQLFormatter_FormatSQLInString_BracketQuote(t *testing.T) {
	f := NewSQLFormatter(DefaultSQLFormattingOptions())

	multiline := f.FormatSQLInString(
		"SELECT ordno, testcode\nFROM ordtask\nWHERE status = ?sStatus?",
		'[',
		"\t",
	)
	if !strings.HasPrefix(multiline, "[") {
		t.Errorf("multi-line output must open with '[':\n%q", multiline)
	}
	if !strings.HasSuffix(multiline, "]") {
		t.Errorf("multi-line output must close with ']':\n%q", multiline)
	}
	if strings.Count(multiline, "[") != 1 {
		t.Errorf("multi-line output must contain exactly one '[' delimiter:\n%q", multiline)
	}

	singleline := f.FormatSQLInString("SELECT 1 FROM DUAL", '[', "")
	if !strings.HasPrefix(singleline, "[") || !strings.HasSuffix(singleline, "]") {
		t.Errorf("single-line output must be [-...-] delimited:\n%q", singleline)
	}

	// Symmetric quote styles are unchanged.
	double := f.FormatSQLInString("SELECT 1 FROM DUAL", '"', "")
	if !strings.HasPrefix(double, `"`) || !strings.HasSuffix(double, `"`) {
		t.Errorf("double-quote delimiters must be symmetric:\n%q", double)
	}
}

// Issue #82: English sentences that happen to contain SQL trigger-word pairs
// (select…from, update…set, delete…from) must not be detected as SQL —
// runtime string values were being rewritten by the formatter.
func TestIsSQLString_EnglishSentencesRejected(t *testing.T) {
	sentences := []string{
		"Select the samples from the rack and update the status column before continuing with the run",
		"Update your password and set a reminder so that it does not expire while you are away on leave",
		"Delete old records from the archive folder after you have exported them to the backup share",
		"Select a valid sample from the list and update your filter settings before retrying the search",
		"Insert the record into the database now please and thank you very much",
		"Select the samples from the rack",
		"Merge the results into the summary report before the meeting starts",
	}
	for _, s := range sentences {
		if IsSQLString(s) {
			t.Errorf("IsSQLString(%q) = true, want false", s)
		}
	}
}

// Issue #82: real queries — including alias forms, TOP/DISTINCT, dotted
// qualification, and clause-heavy statements — must still be detected.
func TestIsSQLString_RealQueriesStillDetected(t *testing.T) {
	queries := []string{
		"SELECT sample_id FROM samples",
		"select * from users where id = ?id?",
		"SELECT s.sample_id, s.sample_name FROM samples s WHERE s.sample_status = ?status?",
		"SELECT TOP 100 sample_id, created_on FROM samples ORDER BY created_on DESC",
		"SELECT DISTINCT testcode FROM ordtask",
		"SELECT COUNT(*) cnt FROM samples GROUP BY sample_status",
		"SELECT o.ordno FROM orders o INNER JOIN ordtask t ON t.ordno = o.ordno",
		"SELECT sample_id FROM lims.samples WHERE sample_status IN ('A', 'P')",
		"SELECT sample_id FROM samples s FOR UPDATE OF sample_status NOWAIT",
		"UPDATE samples SET sample_status = ? WHERE sample_id = ?",
		"UPDATE ordtask t SET t.status = 'Complete' WHERE t.ordno = ?",
		"DELETE FROM audit_log WHERE log_date < ?",
		"DELETE FROM lims.audit_log al WHERE al.log_date < ?dCutoff?",
		"INSERT INTO sample_audit_log (sample_id, event_type) VALUES (?, ?)",
		"INSERT INTO lims.samples SELECT * FROM staging_samples",
		"MERGE INTO tgt USING src ON (tgt.id = src.id) WHEN MATCHED THEN UPDATE SET tgt.x = src.x",
		"WITH counts AS (SELECT ordno, COUNT(*) c FROM ordtask GROUP BY ordno) SELECT * FROM counts",
	}
	for _, q := range queries {
		if !IsSQLString(q) {
			t.Errorf("IsSQLString(%q) = false, want true", q)
		}
	}
}

// Issue #93 (S34/S35): INSERT column lists and VALUES use block style —
// '(' on the keyword line with a space after the table name, list indented
// one level, ')' on its own line at column 0.
func TestSQLFormatter_InsertValuesBlockStyle(t *testing.T) {
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	got := f.FormatSQL("INSERT INTO sample_audit_log (sample_id, event_type, event_description, created_by, created_on) VALUES (?, ?, ?, ?, ?)", "")
	want := "INSERT INTO sample_audit_log (\n" +
		"    sample_id, event_type, event_description, created_by, created_on\n" +
		")\n" +
		"VALUES (\n" +
		"    ?, ?, ?, ?, ?\n" +
		")"
	if got != want {
		t.Errorf("INSERT block style:\n--- got ---\n%s\n--- want ---\n%s", got, want)
	}
}

// Issue #94 (S68): DECODE with multiple mappings puts each search/result
// pair on its own line aligned under the first argument; the default gets
// its own line; a single-mapping DECODE stays inline.
func TestSQLFormatter_DecodePairAlignment(t *testing.T) {
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	got := f.FormatSQL("SELECT DECODE(status, 'L', 'Logged', 'C', 'Complete', 'Unknown') AS status_desc FROM ordtask WHERE ordno = ? ORDER BY ordno", "")
	want := "SELECT DECODE(status,\n" +
		"              'L', 'Logged',\n" +
		"              'C', 'Complete',\n" +
		"              'Unknown') AS status_desc\n" +
		"FROM ordtask\n" +
		"WHERE ordno = ?\n" +
		"ORDER BY ordno"
	if got != want {
		t.Errorf("DECODE pair layout:\n--- got ---\n%s\n--- want ---\n%s", got, want)
	}

	short := f.FormatSQL("SELECT DECODE(status, 'A', 'Active') AS lbl FROM ordtask WHERE ordno = ? ORDER BY ordno", "")
	if !strings.Contains(short, "DECODE(status, 'A', 'Active')") {
		t.Errorf("single-mapping DECODE must stay inline:\n%s", short)
	}
}

// Issue #95 (S43/S45): MERGE multi-line ON conditions align under the first
// condition with leading AND; UPDATE SET keeps its first assignment inline
// and aligns the rest under it.
func TestSQLFormatter_MergeOnAndSetAlignment(t *testing.T) {
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	// An ON condition that fits stays on the ON line (reference §2.12,
	// issue #327); one that does not aligns its AND under the first
	// condition (S45, issue #95).
	got := f.FormatSQL("MERGE INTO samples_target t USING samples_source s ON (t.sample_id = s.sample_id AND t.site_code = s.site_code) WHEN MATCHED THEN UPDATE SET t.sample_status = s.sample_status, t.modified_on = s.modified_on", "")
	want := "MERGE INTO samples_target t\n" +
		"USING samples_source s\n" +
		"ON (t.sample_id = s.sample_id AND t.site_code = s.site_code)\n" +
		"WHEN MATCHED THEN\n" +
		"    UPDATE SET\n" +
		"        t.sample_status = s.sample_status,\n" +
		"        t.modified_on = s.modified_on"
	if got != want {
		t.Errorf("MERGE alignment:\n--- got ---\n%s\n--- want ---\n%s", got, want)
	}
	got = f.FormatSQL("MERGE INTO samples_target t USING samples_source s ON (t.sample_id = s.sample_id AND t.site_code = s.site_code AND t.collection_date = s.collection_date) WHEN MATCHED THEN UPDATE SET t.sample_status = s.sample_status", "")
	want = "MERGE INTO samples_target t\n" +
		"USING samples_source s\n" +
		"ON (t.sample_id = s.sample_id\n" +
		"    AND t.site_code = s.site_code\n" +
		"    AND t.collection_date = s.collection_date)\n" +
		"WHEN MATCHED THEN\n" +
		"    UPDATE SET\n" +
		"        t.sample_status = s.sample_status"
	if got != want {
		t.Errorf("MERGE long ON alignment:\n--- got ---\n%s\n--- want ---\n%s", got, want)
	}
}

// Issue #96 (S31): chained CTEs — each `name AS (` starts at column 0 after
// the previous `),`, and the main statement starts at column 0 after the
// final `)`.
func TestSQLFormatter_ChainedCTEBreaks(t *testing.T) {
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	got := f.FormatSQL("WITH task_counts AS (SELECT ordno, COUNT(*) AS cnt FROM ordtask GROUP BY ordno), flagged AS (SELECT ordno FROM task_counts WHERE cnt > 10) SELECT o.ordno FROM orders o INNER JOIN flagged f ON f.ordno = o.ordno", "")
	want := "WITH task_counts AS (\n" +
		"    SELECT ordno, COUNT(*) AS cnt\n" +
		"    FROM ordtask\n" +
		"    GROUP BY ordno\n" +
		"),\n" +
		"flagged AS (\n" +
		"    SELECT ordno\n" +
		"    FROM task_counts\n" +
		"    WHERE cnt > 10\n" +
		")\n" +
		"SELECT o.ordno\n" +
		"FROM orders o\n" +
		"INNER JOIN flagged f\n" +
		"  ON f.ordno = o.ordno"
	if got != want {
		t.Errorf("chained CTE layout:\n--- got ---\n%s\n--- want ---\n%s", got, want)
	}
}

// Issue #97 (S72): a long '||' concatenation breaks with the operator
// leading its continuation line at the SELECT-list column.
func TestSQLFormatter_ConcatLeadingOperator(t *testing.T) {
	f := NewSQLFormatter(DefaultSQLFormattingOptions())
	got := f.FormatSQL("SELECT sample_id || ?sSep? || sample_name || ?sSep? || sample_status || ?sSep? || sample_type AS composite_key FROM samples WHERE sample_status = ?s?", "")
	if !strings.Contains(got, "\n       || sample_type AS composite_key") {
		t.Errorf("expected leading '||' continuation at col 7:\n%s", got)
	}
	if strings.Contains(got, "||\n") {
		t.Errorf("'||' must never trail a line:\n%s", got)
	}
}

func TestSQLFormatter_OverClauseReviewRegressions(t *testing.T) {
	// Pre-v0.14.0 review findings: a comment between OVER and '(' must not
	// disable the window-spec layout (F1), and analytic functions must
	// anchor to their own column, not fall back to line start (F2).
	runSQLLayoutCases(t, []struct{ name, input, want string }{
		{
			name:  "comment between OVER and paren still breaks per §3.1",
			input: "SELECT ordno, ROW_NUMBER() OVER /* keep */ (PARTITION BY testcode, analysisgroup ORDER BY sampledate DESC, sampleno) AS rn FROM ordresult",
			want: "SELECT ordno,\n" +
				"       ROW_NUMBER() OVER /* keep */ (\n" +
				"           PARTITION BY testcode, analysisgroup\n" +
				"           ORDER BY sampledate DESC, sampleno\n" +
				"       ) AS rn\n" +
				"FROM ordresult",
		},
		{
			name:  "analytic function anchors at its own column",
			input: "SELECT RATIO_TO_REPORT(resultvalue) OVER (PARTITION BY testcode, analysisgroup ORDER BY sampledate DESC, sampleno) AS ratio_share, ordno FROM ordresult",
			want: "SELECT RATIO_TO_REPORT(resultvalue) OVER (\n" +
				"           PARTITION BY testcode, analysisgroup\n" +
				"           ORDER BY sampledate DESC, sampleno\n" +
				"       ) AS ratio_share,\n" +
				"       ordno\n" +
				"FROM ordresult",
		},
	})
}

// Issue #256 (found by FuzzFormat): the SQL lexer classified and copied
// input byte by byte, so every non-ASCII character outside a quoted string
// was split into Latin-1 runes and re-encoded — "café" came back as
// mojibake once the statement overflowed and was reflowed. Tokens must
// carry whole UTF-8 sequences (and invalid bytes) through verbatim.
func TestSQLLexer_NonASCIIRoundTrip(t *testing.T) {
	for _, in := range []string{
		"SELECT café, ünï FROM tàble WHERE naïve = 1",
		"SELECT a FROM t WHERE x = 1 \u00a0AND y = 2", // NBSP is whitespace
		"SELECT a FROM t WHERE x = \xe9\xbe 1",        // invalid bytes
	} {
		var b strings.Builder
		for _, tok := range NewSQLLexer(in).Tokenize() {
			b.WriteString(tok.Text)
		}
		if b.String() != in {
			t.Errorf("SQL tokens are not lossless:\n in: %q\nout: %q", in, b.String())
		}
	}

	in := `sSQL := [SELECT a, b, c, d, e, f FROM some_table WHERE café = 1 AND other_column = 1 ORDER BY ünï, b];`
	out := formatAll(in, sqlDetecting())
	for _, word := range []string{"café", "ünï"} {
		if !strings.Contains(out, word) {
			t.Errorf("reflowed SQL lost %q:\n%s", word, out)
		}
	}
}

// A T-SQL temporary table is one name, so the query it is in is SQL.
func TestSQL_TemporaryTableNames(t *testing.T) {
	for _, sql := range []string{
		"select A from #Work where B = 1",
		"select w.A from ##Shared w join #Work x on x.A = w.A",
		"insert into #Work (A) values (1)",
		"delete from #Work",
	} {
		if !IsSQLString(sql) {
			t.Errorf("not detected as SQL: %s", sql)
		}
	}
	for _, prose := range []string{
		"Delete from #Twelve the old tickets",
		"Select #Twelve from the archive folder",
	} {
		if IsSQLString(prose) {
			t.Errorf("prose detected as SQL: %s", prose)
		}
	}
	for sql, want := range map[string][]string{
		"#Work":      {"#Work"},
		"##Shared.A": {"##Shared", ".", "A"},
		"SERIAL#, A": {"SERIAL", "#", ",", " ", "A"},
		"SID#SERIAL": {"SID", "#", "SERIAL"},
		"A # 1":      {"A", " ", "#", " ", "1"},
		"#1":         {"#", "1"},
		"#":          {"#"},
		"###Work":    {"#", "#", "#", "Work"},
	} {
		var got []string
		for _, tok := range NewSQLLexer(sql).Tokenize() {
			got = append(got, tok.Text)
		}
		if strings.Join(got, "|") != strings.Join(want, "|") {
			t.Errorf("%s: want %q, got %q", sql, want, got)
		}
	}
}
