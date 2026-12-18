package providers

import (
	"strings"
	"testing"
)

// findingsWithCode returns the messages of the findings with code in text, and
// the place of each.
func findingsWithCode(text, code string, opts DiagnosticOptions) (messages []string, ranges []Range) {
	for _, d := range GetDiagnostics(text, opts) {
		if d.Code == code {
			messages = append(messages, d.Message)
			ranges = append(ranges, d.Range)
		}
	}
	return messages, ranges
}

// A rule that needs the file around a code block (the class's fields and
// methods, the procedure's labels and declarations, the type a variable
// was given) reports in a block what it reports in a statement. A body is
// one expression, judged by itself for the rules of A39; these rules read
// more than the expression, and said nothing of a block.
//
// The SSL runner built from the compiler's source gives the same answer
// in a block as in a statement for each: a bare field written in a block
// leaves the field as it was, a bare field read is an undefined variable,
// `aItems:Count` is an invalid property, a global is assigned, and a name
// nothing declares is undefined.
// [spec feature.diagnostics_pipeline/A41]
func TestCodeBlockBody_RulesThatNeedTheFileAroundIt(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	opts.CheckUndeclaredVars = true
	opts.CheckSQLParams = true
	opts.CheckHungarianTypes = true

	const class = ":CLASS Counter;\n:DECLARE nTotal, aItems;\n\n:PROCEDURE Work;\n:PARAMETERS aRows;\n:DECLARE x, fn, nCount;\n"
	const script = ":PROCEDURE Work;\n:PARAMETERS aRows;\n:DECLARE x, fn, aItems, nCount;\naItems := {1, 2};\n"
	const post = "\n:RETURN x;\n:ENDPROC;\n\n:PROCEDURE Helper;\n:PARAMETERS n;\n:RETURN n;\n:ENDPROC;\n"

	cases := []struct{ pre, statement, body, code string }{
		{class, "x := DoProc(\"Helper\", {1});", "DoProc(\"Helper\", {q})", CodeDoProcInClass},
		{class, "nTotal := 5;", "nTotal := q", CodeUnqualifiedFieldAssignment},
		{class, "nTotal += 5;", "nTotal += q", CodeUnqualifiedFieldAssignment},
		{class, "x := nTotal + 1;", "nTotal + q", CodeUnqualifiedFieldRead},
		{script, "Branch(\"SKIP\");", "Branch(\"SKIP\")", CodeBranchTargetLabel},
		{script, "Branch(\"LABEL NOWHERE\");", "Branch(\"LABEL NOWHERE\")", CodeBranchTargetLabel},
		{script, "x := aItems:Count;", "aItems:Count", CodeInvalidNativeMember},
		{script, "MYUSERNAME := \"x\";", "MYUSERNAME := q", CodeGlobalAssignment},
		{script, "x := nNever + 1;", "nNever + q", CodeUndeclaredVariable},
		{script, "x := SQLExecute(\"select a from t where b = ?nNever?\");", "SQLExecute(\"select a from t where b = ?nNever?\")", CodeInvalidSqlParam},
		{script, "nCount := \"a\";", "nCount := \"a\"", CodeHungarianTypeMismatch},
	}
	for _, c := range cases {
		inStatement, _ := findingsWithCode(c.pre+c.statement+post, c.code, opts)
		if len(inStatement) != 1 {
			t.Fatalf("%s: the statement `%s` gets %d findings, want 1 (the test's own premise)", c.code, c.statement, len(inStatement))
		}
		for _, around := range [][2]string{{"fn := {|q| ", "};"}, {"AEval(aRows, {|q| ", "});"}, {"fn := {|a| AEval(a, {|q| ", "})};"}} {
			open := around[0]
			text := c.pre + open + c.body + around[1] + post
			inBlock, ranges := findingsWithCode(text, c.code, opts)
			if len(inBlock) != 1 {
				t.Errorf("%s: `%s%s...` gets %d findings, want the 1 the statement gets", c.code, open, c.body, len(inBlock))
				continue
			}
			// The words are the statement's, but for the name of the
			// value a block writes where the statement writes a literal.
			if head := strings.SplitN(inStatement[0], "'", 2)[0]; !strings.HasPrefix(inBlock[0], head) {
				t.Errorf("%s: in a block the message is %q, in a statement %q", c.code, inBlock[0], inStatement[0])
			}
			blockLine := strings.Count(c.pre, "\n")
			blockAt := strings.Index(open, "{|q|")
			if ranges[0].Start.Line != blockLine || ranges[0].Start.Character < blockAt+5 || ranges[0].End.Character > len(open)+len(c.body) {
				t.Errorf("%s: `%s%s...` reported at %+v, want inside the body (line %d, columns %d to %d)", c.code, open, c.body, ranges[0], blockLine, blockAt+5, len(open)+len(c.body))
			}
		}
	}
}

// What a block declares is its own: a parameter stands before a field, a
// global or a name of the procedure, as the runner has it (`q := "outer"`
// keeps its value after `Eval({|q| q := 7}, 5)`), in the block and in the
// blocks inside it. Right code in a block gets no word, and a finding both
// readings of a body make is made once.
// [spec feature.diagnostics_pipeline/A41]
func TestCodeBlockBody_ContextRulesLeaveRightCodeAlone(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	opts.CheckUndeclaredVars = true
	opts.CheckSQLParams = true
	opts.CheckHungarianTypes = true

	const class = ":CLASS Counter;\n:DECLARE nTotal, aItems;\n\n:PROCEDURE Work;\n:PARAMETERS aRows;\n:DECLARE x, fn, nCount;\n"
	const script = ":PROCEDURE Work;\n:PARAMETERS aRows;\n:DECLARE x, fn, aItems, nCount;\naItems := {1, 2};\n:LABEL SKIP;\n"
	const post = "\n:RETURN x;\n:ENDPROC;\n\n:PROCEDURE Helper;\n:PARAMETERS n;\n:RETURN n;\n:ENDPROC;\n"
	context := []string{CodeDoProcInClass, CodeUnqualifiedFieldAssignment, CodeUnqualifiedFieldRead, CodeBranchTargetLabel,
		CodeInvalidNativeMember, CodeGlobalAssignment, CodeUndeclaredVariable, CodeInvalidSqlParam, CodeHungarianTypeMismatch}

	silent := []struct{ pre, statement string }{
		{class, "fn := {|nTotal| nTotal := 1};"},
		{class, "fn := {|nTotal| AEval(aRows, {|q| nTotal + q})};"},
		{class, "fn := {|q| Me:nTotal := q};"},
		{class, "fn := {|q| Me:nTotal + q};"},
		{class, "fn := {|q| Me:Helper(q)};"},
		{class, "fn := {|q| ExecFunction(\"Lab.Tools.Helper\", {q})};"},
		{script, "fn := {|q| DoProc(\"Helper\", {q})};"},
		{script, "fn := {|q| Branch(\"LABEL SKIP\")};"},
		{script, "fn := {|q| Len(aItems) + q};"},
		{script, "fn := {|MYUSERNAME| MYUSERNAME := 1};"},
		{script, "fn := {|q| q + x};"},
		{script, "fn := {|a, b| AEval(a, {|c| a + b + c})};"},
		{script, "fn := {|sName| SQLExecute(\"select a from t where b = ?sName?\")};"},
		{script, "fn := {|q| nCount := q};"},
		{script, "fn := {|| 1};\nx := 2;"},
	}
	for _, c := range silent {
		for _, d := range GetDiagnostics(c.pre+c.statement+post, opts) {
			for _, code := range context {
				if d.Code == code {
					t.Errorf("`%s`: %s at %+v (%s), want no word", c.statement, d.Code, d.Range, d.Message)
				}
			}
		}
	}

	// The findings outside the blocks are what they are without them.
	with := GetDiagnostics(script+"fn := {|q| nNever + q};\nx := nGone;"+post, opts)
	without := GetDiagnostics(script+"fn := 1;\nx := nGone;"+post, opts)
	if len(with) != len(without)+1 {
		t.Errorf("a block with one finding adds %d findings to the file, want 1", len(with)-len(without))
	}
}

// A member asked of a literal is read as a keyword that is none, in a
// statement and in a block alike: both get the two findings.
// [spec feature.diagnostics_pipeline/A39]
func TestCodeBlockBody_UnknownKeywordAsInAStatement(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	const pre, post = ":PROCEDURE Work;\n:DECLARE x, fn;\n", "\n:RETURN x;\n:ENDPROC;\n"
	for _, code := range []string{CodeUnknownKeyword, CodeUnexpectedToken} {
		inStatement, _ := findingsWithCode(pre+"x := \"abc\":Nope();"+post, code, opts)
		inBlock, _ := findingsWithCode(pre+"fn := {|q| \"abc\":Nope()};"+post, code, opts)
		if len(inStatement) != 1 || len(inBlock) != 1 {
			t.Errorf("%s: %d in the statement, %d in the block, want 1 and 1", code, len(inStatement), len(inBlock))
		}
	}
	// A member of a variable is no keyword, and a keyword in a block gets
	// the one finding it has.
	for _, body := range []string{"q:Name", "q:Nope()", ":RETURN q"} {
		if got, _ := findingsWithCode(pre+"fn := {|q| "+body+"};"+post, CodeUnknownKeyword, opts); len(got) != 0 {
			t.Errorf("`{|q| %s}` gets unknown_keyword: %v", body, got)
		}
	}
}
