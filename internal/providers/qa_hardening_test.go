package providers

import (
	"fmt"
	"strings"
	"testing"
	"time"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

func TestCodeBlockFormat_PrefixIncDecAndBangEqualsPreserved(t *testing.T) {
	cases := []struct {
		name string
		in   string
		want string
	}{
		{"plus_prefix_inc", "fn := {|a, b| a + ++b};\n", "fn := {|a, b| a + ++b};\n"},
		{"minus_prefix_dec", "fn := {|a, b| a - --b};\n", "fn := {|a, b| a - --b};\n"},
		{"leading_prefix_inc", "fn := {|a| ++a};\n", "fn := {|a| ++a};\n"},
		{"postfix_inc_plus", "fn := {|a, b| a++ + b};\n", "fn := {|a, b| a++ + b};\n"},
		{"bang_space_equals", "fn := {|a| ! = a};\n", "fn := {|a| ! = a};\n"},
		{"bang_operand", "fn := {|a| !a};\n", "fn := {|a| !a};\n"},
	}
	opts := DefaultFormattingOptions()
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			edits1 := FormatDocument(tc.in, opts)
			got1 := tc.in
			if len(edits1) > 0 {
				got1 = edits1[0].NewText
			}
			if got1 != tc.want {
				t.Fatalf("pass 1:\ngot:  %q\nwant: %q", got1, tc.want)
			}
			edits2 := FormatDocument(got1, opts)
			got2 := got1
			if len(edits2) > 0 {
				got2 = edits2[0].NewText
			}
			if got2 != got1 {
				t.Fatalf("not idempotent:\npass1: %q\npass2: %q", got1, got2)
			}
		})
	}
}

func TestFormat_DotOperatorsUppercaseWhenOperatorSpacingOff(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.OperatorSpacing = false
	src := "bA := bX .and. bY .or. .not. bZ;\n"
	edits := FormatDocument(src, opts)
	if len(edits) == 0 {
		t.Fatal("expected formatting edit to uppercase dot logical operators")
	}
	want := "bA := bX .AND. bY .OR. .NOT. bZ;\n"
	if edits[0].NewText != want {
		t.Fatalf("got %q, want %q", edits[0].NewText, want)
	}
}

func TestKeepValueLineEnds_PreservesBareCRInInlineCodeBody(t *testing.T) {
	raw := ":BEGININLINECODE Q;\rline1\rline2\r:ENDINLINECODE;\r"
	got := KeepValueLineEnds(raw)
	if !strings.Contains(got, "line1\rline2\r") {
		t.Fatalf("bare CR inside :BEGININLINECODE was rewritten: %q", got)
	}
	if !strings.HasSuffix(got, ":ENDINLINECODE;\n") {
		t.Fatalf("statement-level bare CR should normalize to LF: %q", got)
	}
}

func TestBlankRepeatedParameters_NonASCIIPreservesOffsetsAndUTF8(t *testing.T) {
	src := "/* 😀😀😀 */\n:PARAMETERS sA := \"é\";\n:PARAMETERS sB := \"ü\";\nSELECT @sA\n"
	symText, ok := DataSourceSymbolText(src)
	if !ok {
		t.Fatal("expected SQL-mode data source symbol text")
	}
	if !strings.Contains(symText, ":PARAMETERS sA := \"é\";") {
		t.Fatalf("first :PARAMETERS was corrupted:\n%s", symText)
	}
	if strings.Contains(symText, "sB") {
		t.Fatalf("second :PARAMETERS was not blanked:\n%s", symText)
	}
}

func TestCodeActions_InvalidUTF8TakesTheBuilderNoPanic(t *testing.T) {
	// Put enough invalid UTF-8 bytes in a preceding comment so len(string([]rune(src)[:off]))
	// exceeds len(src), triggering an out-of-bounds byte slice if takesTheBuilder slices bytes.
	src := "/* " + strings.Repeat("\xff", 16) + ";\n:parameters x;\n:RETURN x;\n"
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	toks := lexer.NewLexer(src).Tokenize()
	p := parser.NewParser(toks)
	ast := p.Parse()
	diags := GetDiagnostics(src, opts)
	_ = GetCodeActions(src, toks, ast, p.ExtractProcedures(ast), diags, Range{Start: Position{0, 0}, End: Position{3, 0}}, CodeActionContext{}, true)
}

func TestCodeActions_ProseDisableNextLineIgnored(t *testing.T) {
	// Prose mentioning @ssl-disable-next-line must not be edited as a directive,
	// nor suppress generating a real suppression quick fix.
	src1 := "/* see @ssl-disable-next-line unused_variable;\n:if .T.;\n:ENDIF;\n"
	opts := DefaultDiagnosticOptions()
	toks1 := lexer.NewLexer(src1).Tokenize()
	p1 := parser.NewParser(toks1)
	ast1 := p1.Parse()
	diags1 := GetDiagnostics(src1, opts)
	actions1 := GetCodeActions(src1, toks1, ast1, p1.ExtractProcedures(ast1), diags1, Range{Start: Position{1, 0}, End: Position{1, 3}}, CodeActionContext{}, false)
	var suppress1 *CodeAction
	for i := range actions1 {
		if strings.Contains(actions1[i].Title, "Suppress 'keyword_uppercase'") {
			suppress1 = &actions1[i]
			break
		}
	}
	if suppress1 == nil {
		t.Fatal("expected Suppress quick fix for keyword_uppercase")
	}
	if len(suppress1.Edits) != 1 || !strings.HasPrefix(strings.TrimSpace(suppress1.Edits[0].NewText), "/* @ssl-disable-next-line keyword_uppercase;") {
		t.Fatalf("expected fresh directive insert, got edit %+v", suppress1.Edits)
	}

	src2 := "/* see @ssl-disable-next-line keyword_uppercase;\n:if .T.;\n:ENDIF;\n"
	toks2 := lexer.NewLexer(src2).Tokenize()
	p2 := parser.NewParser(toks2)
	ast2 := p2.Parse()
	diags2 := GetDiagnostics(src2, opts)
	actions2 := GetCodeActions(src2, toks2, ast2, p2.ExtractProcedures(ast2), diags2, Range{Start: Position{1, 0}, End: Position{1, 3}}, CodeActionContext{}, false)
	found2 := false
	for _, a := range actions2 {
		if strings.Contains(a.Title, "Suppress 'keyword_uppercase'") {
			found2 = true
		}
	}
	if !found2 {
		t.Fatal("prose comment mentioning keyword_uppercase suppressed generating the real quick fix")
	}
}

func TestDiagnostics_CodeBlockSQLParamMemberAndIndexNoFalsePositive(t *testing.T) {
	src := ":DECLARE fn;\nfn := {|oUser, aIds| SQLExecute(\"SELECT * FROM Users WHERE ID = ?oUser:ID? AND Code = ?aIds[1]?\")};\n"
	opts := DefaultDiagnosticOptions()
	opts.CheckSQLParams = true
	for _, d := range GetDiagnostics(src, opts) {
		if d.Code == CodeInvalidSqlParam {
			t.Fatalf("unexpected invalid_sql_param on code-block parameter member/index: %+v", d)
		}
	}
}

func TestSQLFormatter_MaxLineLengthZeroAndExpandedCaseIndent(t *testing.T) {
	optsZero := DefaultFormattingOptions()
	optsZero.SQL.MaxLineLength = 0
	srcZero := "aRows := SQLExecute(\"SELECT SUM(CASE WHEN s = 'C' THEN 1 ELSE 0 END) FROM t WHERE (a = 1 AND b = 2)\");\n"
	editsZero := FormatDocument(srcZero, optsZero)
	gotZero := srcZero
	if len(editsZero) > 0 {
		gotZero = editsZero[0].NewText
	}
	if !strings.Contains(gotZero, "SUM(CASE WHEN s = 'C' THEN 1 ELSE 0 END)") {
		t.Fatalf("MaxLineLength=0 broke inline CASE:\n%s", gotZero)
	}
	if !strings.Contains(gotZero, "(a = 1 AND b = 2)") {
		t.Fatalf("MaxLineLength=0 broke inline paren group:\n%s", gotZero)
	}

	optsExp := DefaultFormattingOptions()
	optsExp.SQL.Style = "expanded"
	optsExp.SQL.IndentSize = 4
	srcExp := "aRows := SQLExecute(\"SELECT a, CASE WHEN b = 1 THEN 'x' ELSE 'y' END AS c, d FROM t WHERE active = 1 ORDER BY a\");\n"
	editsExp := FormatDocument(srcExp, optsExp)
	gotExp := srcExp
	if len(editsExp) > 0 {
		gotExp = editsExp[0].NewText
	}
	var aIndent, caseIndent string
	for _, line := range strings.Split(gotExp, "\n") {
		trimmed := strings.TrimLeft(line, " \t")
		if strings.HasPrefix(trimmed, "a,") {
			aIndent = line[:len(line)-len(trimmed)]
		}
		if strings.HasPrefix(trimmed, "CASE") {
			caseIndent = line[:len(line)-len(trimmed)]
		}
	}
	if aIndent == "" || caseIndent == "" || aIndent != caseIndent {
		t.Fatalf("expanded SELECT misaligned CASE (%q vs %q):\n%s", aIndent, caseIndent, gotExp)
	}
}

func TestFoldingAndSymbols_SameLineRegionsAndMultilineRegionMarkers(t *testing.T) {
	src := "/* region A;\nx := 1;\n/* endregion; /* region B;\ny := 2;\n/* endregion;\n"
	tokens := lexer.NewLexer(src).Tokenize()
	regions := ExtractRegions(tokens)
	if len(regions) != 2 {
		t.Fatalf("expected 2 regions, got %+v", regions)
	}
	if regions[0].Name != "A" || regions[0].StartLine != 1 || regions[0].EndLine != 3 {
		t.Errorf("region 0 = %+v, want A 1..3", regions[0])
	}
	if regions[1].Name != "B" || regions[1].StartLine != 3 || regions[1].EndLine != 5 {
		t.Errorf("region 1 = %+v, want B 3..5", regions[1])
	}

	// Multi-line region marker must not double-fold as a comment and must place
	// NameRange/SelectionRange on the name's actual line.
	multi := "/*\nregion Foo;\nx := 1;\n/* endregion\n;\n"
	mtoks := lexer.NewLexer(multi).Tokenize()
	folds := GetFoldingRangesFromTokens(mtoks, nil)
	for _, f := range folds {
		if f.Kind == "comment" {
			t.Errorf("multi-line region marker emitted comment fold: %+v", f)
		}
	}
	syms := GetDocumentSymbolsFromTokens(mtoks, nil)
	if len(syms) != 1 || syms[0].SelectionRange.Start.Line != 1 || syms[0].SelectionRange.Start.Character != 7 {
		t.Fatalf("multi-line region SelectionRange = %+v, want line 1 char 7", syms)
	}
	tree := BuildSyntaxTree(multi, mtoks, nil)
	if len(tree) == 0 || tree[0].NameRange == nil || tree[0].NameRange.Start.Line != 1 {
		t.Fatalf("syntaxTree multi-line region NameRange = %+v", tree)
	}
}

func TestDocumentSymbols_DottedProcedureEndRangeAndUnclosedRegionContainment(t *testing.T) {
	src := ":PROCEDURE A.B;\n:RETURN 1;\n:ENDPROC;\n:PROCEDURE C;\n:ENDPROC;\n"
	tokens := lexer.NewLexer(src).Tokenize()
	syms := GetDocumentSymbolsFromTokens(tokens, nil)
	if len(syms) != 2 {
		t.Fatalf("expected 2 symbols, got %d", len(syms))
	}
	if syms[0].Name != "A.B" || syms[0].Range.End.Line != 2 || syms[0].Range.End.Character != 9 {
		t.Fatalf("dotted proc A.B Range.End = %+v, want 2:9", syms[0].Range.End)
	}

	unclosed := "/* region Open;\n:PROCEDURE Unclosed;\n:RETURN 1;\n"
	usyms := GetDocumentSymbolsFromTokens(lexer.NewLexer(unclosed).Tokenize(), nil)
	if len(usyms) != 1 || usyms[0].Kind != SymbolKindNamespace || len(usyms[0].Children) != 1 {
		t.Fatalf("expected Unclosed procedure inside Open region, got %+v", usyms)
	}
}

func TestSelectionRange_AdjacentStatementsAndBranchesNotSkipped(t *testing.T) {
	src := ":PROCEDURE P;\n\tx := 1;y := 2;\n:ENDPROC;\n"
	// Cursor right at 'y' (line 1, char 8 — touching end of `x := 1;`)
	ranges := GetSelectionRanges(src, nil, nil, []Position{{Line: 1, Character: 8}})
	if len(ranges) != 1 {
		t.Fatalf("expected 1 range chain, got %d", len(ranges))
	}
	foundSecondStmt := false
	for cur := &ranges[0]; cur != nil; cur = cur.Parent {
		if cur.Range.Start == (Position{Line: 1, Character: 8}) && cur.Range.End == (Position{Line: 1, Character: 15}) {
			foundSecondStmt = true
		}
	}
	if !foundSecondStmt {
		t.Fatalf("selection chain skipped enclosing statement `y := 2;`: %+v", ranges[0])
	}
}

func TestSemanticTokens_SameLineProceduresAndUnparsedDispatchAndMemberDoProc(t *testing.T) {
	// Same-line procedures keep separate scopes for x.
	sameLine := ":PROCEDURE A; :PARAMETERS x; :ENDPROC; :PROCEDURE B; :DECLARE x; :RETURN x; :ENDPROC;\n"
	stoks := GetSemanticTokens(sameLine, lexer.NewLexer(sameLine).Tokenize(), nil, SemanticTokenOptions{})
	// Last `x` (in `:RETURN x;`) is at col 73.
	lastXCol := strings.LastIndex(sameLine, "x")
	foundReturnX := false
	for _, st := range stoks {
		if st.Range.Start.Line == 0 && st.Range.Start.Character == lastXCol {
			foundReturnX = true
			if st.Type != SemanticVariable {
				t.Fatalf("same-line proc B's `:RETURN x;` got type %d, want SemanticVariable (%d)", st.Type, SemanticVariable)
			}
		}
	}
	if !foundReturnX {
		t.Fatal("did not find semantic token for `:RETURN x;`")
	}

	// Member call o:DoProc("Local") must not emit a dispatch function token on "Local".
	memberCall := ":PROCEDURE Local;\n:ENDPROC;\n:PROCEDURE Main;\n\t:DECLARE o;\n\to:DoProc(\"Local\");\n:ENDPROC;\n"
	mtoks := GetSemanticTokens(memberCall, lexer.NewLexer(memberCall).Tokenize(), nil, SemanticTokenOptions{})
	for _, st := range mtoks {
		if st.Range.Start.Line == 4 && st.Type == SemanticFunction {
			t.Fatalf("member call o:DoProc(\"Local\") emitted spurious SemanticFunction: %+v", st)
		}
	}

	// Stranded comment tail with DoProc("Local") must not emit a dispatch function token.
	stranded := ":PROCEDURE Local;\n:ENDPROC;\n/* see; DoProc(\"Local\") bad prose;\n"
	utoks := GetSemanticTokens(stranded, lexer.NewLexer(stranded).Tokenize(), nil, SemanticTokenOptions{})
	for _, st := range utoks {
		if st.Range.Start.Line == 2 {
			t.Fatalf("unparsed stranded comment tail emitted semantic token: %+v", st)
		}
	}
}

func TestSyntaxTree_QuotedInlineCodeName(t *testing.T) {
	src := ":BEGININLINECODE \"MyBlock\";\nx := 1;\n:ENDINLINECODE;\n"
	tree := BuildSyntaxTree(src, lexer.NewLexer(src).Tokenize(), nil)
	if len(tree) != 1 || tree[0].Kind != SyntaxInlineCode || tree[0].Name != "MyBlock" || tree[0].NameRange == nil {
		t.Fatalf("quoted inline code node = %+v", tree)
	}
}

func TestInlayHints_MultilineViewportRangeAndInlineCodeAndUnclosedCall(t *testing.T) {
	// Multi-line call spanning lines 1..5
	src := "a := SQLExecute(\n\tsSQL,\n\tsConn,\n\t.T.\n);\n"
	tokens := lexer.NewLexer(src).Tokenize()
	opts := DefaultInlayHintOptions()
	opts.MinParameterCount = 1

	// Requesting lines 2..5 (callee on line 1) MUST still return the 3 arg hints!
	hArgs := GetInlayHints(tokens, HintTargets{}, 2, 5, opts)
	if len(hArgs) != 3 {
		t.Fatalf("multiline range 2..5 got %d hints (%+v), want 3", len(hArgs), hArgs)
	}
	// Requesting line 1..1 (callee only, args on lines 2..4) MUST return 0 hints!
	hHeader := GetInlayHints(tokens, HintTargets{}, 1, 1, opts)
	if len(hHeader) != 0 {
		t.Fatalf("multiline range 1..1 leaked out-of-range hints: %+v", hHeader)
	}

	// :BEGININLINECODE body must emit no inlay hints.
	inlineSrc := ":BEGININLINECODE Q;\nSELECT Left(NAME, 2) FROM T\n:ENDINLINECODE;\n"
	if got := GetInlayHints(lexer.NewLexer(inlineSrc).Tokenize(), HintTargets{}, 1, 3, opts); len(got) != 0 {
		t.Fatalf("inlay hints leaked inside :BEGININLINECODE: %+v", got)
	}

	// Unclosed call while typing flushes its final argument and stops at `;`.
	unclosed := "x := SubStr(\"Hello\", 1, 5"
	if got := GetInlayHints(lexer.NewLexer(unclosed).Tokenize(), HintTargets{}, 1, 1, opts); len(got) != 3 {
		t.Fatalf("unclosed call got %d hints (%+v), want 3", len(got), got)
	}
}

func TestSignatureHelp_MultilineStringBoundaryAndInlineCodeAndMemberBrace(t *testing.T) {
	// Cursor right before `,` after multi-line string: `Left("a\nb"|, 2)`
	src1 := "x := Left(\"a\nb\", 2);"
	t1 := lexer.NewLexer(src1).Tokenize()
	if sh := GetSignatureHelpFromTokens(t1, 2, 3); sh == nil || sh.ActiveParameter != 0 {
		t.Fatalf("Left(\"a\\nb\"|, 2) = %+v, want activeParameter 0", sh)
	}
	// Cursor right before `)` after multi-line string: `Left("a\nb"|)`
	src2 := "x := Left(\"a\nb\");"
	t2 := lexer.NewLexer(src2).Tokenize()
	if sh := GetSignatureHelpFromTokens(t2, 2, 3); sh == nil || sh.ActiveParameter != 0 {
		t.Fatalf("Left(\"a\\nb\"|) = %+v, want activeParameter 0", sh)
	}
	// Comma at col 1 on next line: `Left(sA\n|, 2)`
	src3 := "x := Left(sA\n, 2);"
	t3 := lexer.NewLexer(src3).Tokenize()
	if sh := GetSignatureHelpFromTokens(t3, 2, 1); sh == nil || sh.ActiveParameter != 0 {
		t.Fatalf("Left(sA\\n|, 2) = %+v, want activeParameter 0", sh)
	}
	// Inside :BEGININLINECODE body -> nil
	inlineSrc := ":BEGININLINECODE Q;\nSELECT Left(NAME, 2) FROM T\n:ENDINLINECODE;\n"
	if sh := GetSignatureHelpFromTokens(lexer.NewLexer(inlineSrc).Tokenize(), 2, 19); sh != nil {
		t.Fatalf("signature help leaked inside :BEGININLINECODE: %+v", sh)
	}
	// Member-colon `o:Email{|}` -> nil (not built-in Email constructor)
	memSrc := "x := o:Email{};"
	if sh := GetSignatureHelpFromTokens(lexer.NewLexer(memSrc).Tokenize(), 1, 14); sh != nil {
		t.Fatalf("o:Email{|} falsely returned constructor signature help: %+v", sh)
	}
}

func TestProviders_MemberCallsAndClassFieldsAndSQLQuotesAndDeclResolution(t *testing.T) {
	// Member calls oObj:DoProc / ExecFunction / RunDS / CreateUdObject ignored
	src := "o:DoProc(\"P\");\no:ExecFunction(\"A.B.C\");\no:RunDS(\"Q.R\");\no:CreateUdObject(\"Rules.Due\");\n"
	toks := lexer.NewLexer(src).Tokenize()
	if sites := ExtractCallSites(toks); len(sites) != 0 {
		t.Fatalf("member calls produced call sites: %+v", sites)
	}
	if csites := ExtractClassSites(toks); len(csites) != 0 {
		t.Fatalf("o:CreateUdObject produced class site: %+v", csites)
	}

	// :PUBLIC outside procedure in :CLASS file is not a class field
	cls := ":CLASS Demo;\n:PUBLIC gShared;\n:DECLARE nField;\n:PROCEDURE Run;\n:ENDPROC;\n"
	ctoks := lexer.NewLexer(cls).Tokenize()
	cp := parser.NewParser(ctoks)
	cast := cp.Parse()
	fields := ClassFieldDecls(cp.ExtractProcedures(cast), cp.ExtractVariables())
	if len(fields) != 1 || fields[0].Name != "nField" {
		t.Fatalf("ClassFieldDecls = %+v, want only [nField]", fields)
	}

	// :PARAMETERS inline default expression does not unsettle class variable
	dsCls := ":PARAMETERS sA := Func(oRule);\n:DECLARE oRule;\noRule := CreateUdObject(\"Rules.DueRule\");\n:RETURN oRule:Check(1);\n"
	sites, _ := ExtractMemberSites(lexer.NewLexer(dsCls).Tokenize())
	foundCheck := false
	for _, s := range sites {
		if s.Kind == ClassMethod && s.Method == "Check" && s.Class == "Rules.DueRule" {
			foundCheck = true
		}
	}
	if !foundCheck {
		t.Fatalf("expected oRule:Check to resolve to Rules.DueRule, got %+v", sites)
	}

	// Hover on ?nA? inside single-quoted SQL text returns nil
	if h := GetSQLPlaceholderHover("SELECT '?nA?' AS a", 9); h != nil {
		t.Fatalf("quoted '?nA?' should not return SQL placeholder hover: %+v", h)
	}

	// includeDeclaration: false excludes top-level :DECLARE even when earlier proc declares same name
	refSrc := ":PROCEDURE First;\n\t:DECLARE sVal;\n\tsVal := 1;\n:ENDPROC;\n:DECLARE sVal;\nsVal := 2;\n"
	rtoks := lexer.NewLexer(refSrc).Tokenize()
	rp := parser.NewParser(rtoks)
	rast := rp.Parse()
	refs := FindReferencesWithScope(refSrc, 6, 1, "file:///t.ssl", false, rp.ExtractProcedures(rast), rp.ExtractVariables())
	for _, r := range refs {
		if r.Range.Start.Line == 4 {
			t.Fatalf("includeDeclaration=false failed to exclude top-level :DECLARE on line 5: %+v", refs)
		}
	}

	// RenamesClassField rejects .T., code-block parameter, and :INCLUDE path
	clsEdge := ":CLASS Rule;\n:DECLARE t, sName;\n:INCLUDE Core.sName;\n:PROCEDURE Run;\n\t:IF .T.;\n\t\tfn := {|sName| sName + 1};\n\t\t:RETURN Me:t;\n\t:ENDIF;\n:ENDPROC;\n"
	etoks := lexer.NewLexer(clsEdge).Tokenize()
	ep := parser.NewParser(etoks)
	east := ep.Parse()
	eprocs, evars := ep.ExtractProcedures(east), ep.ExtractVariables()
	if RenamesClassField(clsEdge, 5, 7, eprocs, evars) {
		t.Error("RenamesClassField returned true on .T.")
	}
	if RenamesClassField(clsEdge, 6, 18, eprocs, evars) {
		t.Error("RenamesClassField returned true on code-block parameter sName")
	}
	if RenamesClassField(clsEdge, 3, 16, eprocs, evars) {
		t.Error("RenamesClassField returned true on :INCLUDE Core.sName")
	}

	// Single-line SQL data source header+SQL allows header completion
	dsOneLine := ":PARAMETERS nLab := 1; SELECT * FROM T WHERE L = @nLab"
	if _, _, inSQL := DataSourceSQLCompletion(dsOneLine, 1, 15); inSQL {
		t.Fatal("header position on single-line SQL data source was misclassified as inSQL")
	}
	items, repl, inSQL := DataSourceSQLCompletion(dsOneLine, 1, len(dsOneLine))
	if !inSQL || len(items) != 1 || items[0].Label != "nLab" || repl.Start.Character != strings.Index(dsOneLine, "@nLab")+1 {
		t.Fatalf("SQL @nLab completion on single-line DS failed: items=%+v repl=%+v inSQL=%v", items, repl, inSQL)
	}
}

func TestHostileInputs_BoundedTimeNoStackOverflow(t *testing.T) {
	cases := map[string]string{
		"repeated_inline_code": strings.Repeat(":BEGININLINECODE a;", 2000),
		"nested_code_blocks":   strings.Repeat("{|a|", 500) + "a" + strings.Repeat("}", 500) + ";",
		"chained_assign":       strings.Repeat("a := ", 2000) + "1;",
		"repeated_boms":        strings.Repeat(ByteOrderMark, 2000) + ":DECLARE x;\n",
		"nested_brackets":      "s := \"?" + strings.Repeat("[", 500) + strings.Repeat("]", 500) + "?\";",
		"long_member_chain":    "x := a" + strings.Repeat(":b", 20000) + ";\n",
		"for_to_member_chain":  ":FOR i := a" + strings.Repeat(":TO", 10000) + ";\n:NEXT;\n",
	}
	for name, src := range cases {
		t.Run(name, func(t *testing.T) {
			start := time.Now()
			toks := lexer.NewLexer(src).Tokenize()
			_ = parser.ExtractStatementExpressions(toks)
			_ = GetDiagnostics(src, DefaultDiagnosticOptions())
			_ = FormatDocument(src, DefaultFormattingOptions())
			_ = StringNamesOf(toks)
			_ = RunsPassedCode(toks)
			if elapsed := time.Since(start); elapsed > 5*time.Second {
				t.Fatalf("%s took %v (possible quadratic blowup)", name, elapsed)
			}
		})
	}
}

func TestPass2Hardening_KeywordMemberLabelSuppressionInlineDottedAndSameLine(t *testing.T) {
	// 1. P1: Keyword-named member after receiver on next line with glued sign (`:Return+1;`)
	// must stay one statement without inserting `;` or uppercasing `:RETURN`.
	for _, kw := range []string{":Return+1;", ":If+1;", ":While-1;", ":Case+1;", ":To+1;", ":Step-1;"} {
		src := ":PROCEDURE P;\n\t:PARAMETERS o;\n\t:DECLARE x;\n\tx := o\n\t" + kw + "\n\t:RETURN x;\n:ENDPROC;\n"
		edits := FormatDocument(src, DefaultFormattingOptions())
		got := src
		if len(edits) > 0 {
			got = edits[0].NewText
		}
		if strings.Contains(got, "x := o;") {
			t.Fatalf("%s: formatter split receiver statement into %q", kw, got)
		}
		memberPrefix := kw[:strings.IndexAny(kw, "+-")]
		if !strings.Contains(got, memberPrefix) {
			t.Fatalf("%s: formatter uppercased or lost member name %q: %q", kw, memberPrefix, got)
		}
		// Must also be idempotent on a second format pass.
		if edits2 := FormatDocument(got, DefaultFormattingOptions()); len(edits2) > 0 && edits2[0].NewText != got {
			t.Fatalf("%s: second format pass drifted: %q -> %q", kw, got, edits2[0].NewText)
		}
	}
	// `:DEFAULT a, o\n:Default;` keeps `:Default` as a member (readsExpression).
	defSrc := ":PROCEDURE P;\n\t:PARAMETERS a, o;\n\t:DEFAULT a, o\n\t:Default;\n\t:RETURN a;\n:ENDPROC;\n"
	for _, d := range GetDiagnostics(defSrc, DefaultDiagnosticOptions()) {
		if d.Code == CodeKeywordUppercase || d.Code == CodeUnexpectedToken {
			t.Fatalf(":DEFAULT a, o\\n:Default; reported %s: %s", d.Code, d.Message)
		}
	}

	// 2. P2: `:LABEL` text is preserved verbatim across dot-operators, receivers, and built-in calls.
	for _, tc := range []struct {
		name  string
		label string
	}{
		{"dot_operator", "retry .and. go"},
		{"receiver", "me:x"},
		{"builtin_call", "upper(1)"},
	} {
		src := ":PROCEDURE P;\n\t:LABEL " + tc.label + ";\n\tBranch(\"LABEL " + tc.label + "\");\n:ENDPROC;\n"
		for _, opSpace := range []bool{true, false} {
			opts := DefaultFormattingOptions()
			opts.OperatorSpacing = opSpace
			edits := FormatDocument(src, opts)
			got := src
			if len(edits) > 0 {
				got = edits[0].NewText
			}
			if !strings.Contains(got, ":LABEL "+tc.label+";") {
				t.Fatalf("%s (opSpace=%v): label text mutated in %q", tc.name, opSpace, got)
			}
			for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
				if d.Code == CodeBranchTargetLabel {
					t.Fatalf("%s (opSpace=%v): formatted output broke Branch target: %+v", tc.name, opSpace, d)
				}
			}
		}
	}

	// 3. P2: Suppression comments require a delimiter after directive name.
	mistypedFile := "/* @ssl-disable-nextline foo, *;\n:DECLARE x;\nx := 1 AND 2;\n"
	hasBareOp := false
	for _, d := range GetDiagnostics(mistypedFile, DefaultDiagnosticOptions()) {
		if d.Code == CodeBareLogicalOperator {
			hasBareOp = true
		}
	}
	if !hasBareOp {
		t.Fatal("mistyped /* @ssl-disable-nextline foo, *; falsely suppressed bare_logical_operator")
	}
	extraNext := "/* @ssl-disable-next-line-extra unused_variable;\n:if .T.;\n:ENDIF;\n"
	extraDiags := GetDiagnostics(extraNext, DefaultDiagnosticOptions())
	hasKwUpper := false
	for _, d := range extraDiags {
		if d.Code == CodeKeywordUppercase {
			hasKwUpper = true
		}
	}
	if !hasKwUpper {
		t.Fatal("mistyped /* @ssl-disable-next-line-extra falsely suppressed keyword_uppercase")
	}
	actions := GetCodeActions(extraNext, nil, nil, nil, extraDiags, Range{Start: Position{Line: 1}, End: Position{Line: 1, Character: 5}}, CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false)
	for _, a := range actions {
		if strings.Contains(a.Title, "Suppress 'keyword_uppercase' on this line") {
			for _, e := range a.Edits {
				if e.Range.Start.Line == 0 && strings.Contains(e.NewText, ", keyword_uppercase") {
					t.Fatalf("suppression quick fix edited mistyped @ssl-disable-next-line-extra comment: %+v", e)
				}
			}
		}
	}

	// 4. P2: Valid :BEGININLINECODE bodies containing body-interior :ENDINLINECODE (no `;`),
	// nested :BEGININLINECODE, or one-line `:PROCEDURE P;` produce no false errors.
	for name, src := range map[string]string{
		"bare_endinline":  ":BEGININLINECODE Q;\n:ENDINLINECODE\n:ENDINLINECODE;\n",
		"nested_inline":   ":BEGININLINECODE Q;\n:BEGININLINECODE Inner;\n:ENDINLINECODE;\n",
		"oneline_dupproc": ":BEGININLINECODE I1;:PROCEDURE P;:ENDPROC;:ENDINLINECODE;\n:PROCEDURE P;\n\t:RETURN 1;\n:ENDPROC;\n",
	} {
		for _, d := range GetDiagnostics(src, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Fatalf("%s produced false error %s: %s", name, d.Code, d.Message)
			}
		}
	}
	// One-line :BEGININLINECODE :LABEL must NOT count as a Branch target.
	oneLineLabel := ":DECLARE n;\nn := 1;\nBranch(\"LABEL Top\");\n:BEGININLINECODE Q;:LABEL Top;:ENDINLINECODE;\n:RETURN n;\n"
	sawBadBranch := false
	for _, d := range GetDiagnostics(oneLineLabel, DefaultDiagnosticOptions()) {
		if d.Code == CodeBranchTargetLabel {
			sawBadBranch = true
		}
	}
	if !sawBadBranch {
		t.Fatal("one-line :BEGININLINECODE :LABEL falsely satisfied Branch target")
	}

	// 5. P2: Nested bracket string default `[a [y]; b]` in SSL data source reports datasource_default_required.
	dsOpts := DefaultDiagnosticOptions()
	dsOpts.IsDataSourceFile = true
	sawBracketCut := false
	for _, d := range GetDiagnostics(":PARAMETERS sE := [a [y]; b], nB := 2;\n:RETURN sE;\n", dsOpts) {
		if d.Code == CodeDatasourceDefaultRequired {
			sawBracketCut = true
		}
	}
	if !sawBracketCut {
		t.Fatal("nested bracket string default [a [y]; b] missed datasource_default_required")
	}

	// 6. P3: Dotted declared variable indexed at 0 inside a code block reports zero_based_array_index.
	sawZeroIdx := false
	for _, d := range GetDiagnostics(":DECLARE a.b, fn;\nfn := {|q| a.b[0]};\n", DefaultDiagnosticOptions()) {
		if d.Code == CodeZeroBasedArrayIndex {
			sawZeroIdx = true
		}
	}
	if !sawZeroIdx {
		t.Fatal("dotted variable a.b[0] inside code block missed zero_based_array_index")
	}

	// 7. P3: Leading BOM + space + BOM stays intact on format.
	bomGap := ByteOrderMark + " " + ByteOrderMark + ":DECLARE x;\nx:=1;\n"
	bomEdits := FormatDocument(bomGap, DefaultFormattingOptions())
	if len(bomEdits) != 1 || !strings.HasPrefix(bomEdits[0].NewText, ByteOrderMark+" "+ByteOrderMark) {
		t.Fatalf("BOM+space+BOM lost second BOM: %+v", bomEdits)
	}

	// 8. P1/P2: Same-line procedures keep isolated scopes across rename/def/refs/hover/completion/symbols,
	// and top-level code after :ENDPROC; on the same line is variable (not parameter) in semantic tokens.
	sameLine := ":PROCEDURE A; :PARAMETERS x; :DECLARE y, aOnly; y := x + 1; :ENDPROC; :PROCEDURE B; :PARAMETERS x; :DECLARE y; y := x + 2; :ENDPROC;\n"
	slToks := lexer.NewLexer(sameLine).Tokenize()
	slP := parser.NewParser(slToks)
	slAST := slP.Parse()
	slProcs := slP.ExtractProcedures(slAST)
	slVars := slP.ExtractVariables()

	// Rename y in A (col 39) -> yA must NOT edit y in B.
	ren := Rename(sameLine, 1, 39, "yA", "file:///sl.ssl", slProcs, slVars)
	if ren == nil || len(ren.Changes["file:///sl.ssl"]) != 2 {
		t.Fatalf("same-line rename of A's y expected 2 edits, got %+v", ren)
	}
	for _, e := range ren.Changes["file:///sl.ssl"] {
		if e.Range.Start.Character > 65 {
			t.Fatalf("same-line rename leaked into procedure B: %+v", e)
		}
	}
	// Definition of x in B (col 117) jumps to B's :PARAMETERS x (col 96), not A's (col 26).
	colXinB := strings.LastIndex(sameLine, "x + 2") + 1
	defB := FindDefinition(sameLine, 1, colXinB, "file:///sl.ssl", slProcs, slVars)
	if defB == nil || defB.Range.Start.Character < 70 {
		t.Fatalf("definition of x in B jumped into A: %+v", defB)
	}
	// Completion inside B must not offer A's local aOnly.
	for _, v := range VisibleVariablesAtPosition(slToks, slProcs, slVars, 1, colXinB) {
		if v.Name == "aOnly" {
			t.Fatalf("VisibleVariablesAtPosition inside B leaked A's local aOnly")
		}
	}
	// DocumentSymbol gives A and B only their own parameter child, and B.Range.Start.Character > 60.
	docSyms := GetDocumentSymbolsFromTokens(slToks, slAST)
	if len(docSyms) != 2 || len(docSyms[0].Children) != 1 || len(docSyms[1].Children) != 1 || docSyms[1].Range.Start.Character < 60 {
		t.Fatalf("same-line documentSymbol scope/range wrong: %+v", docSyms)
	}
	// Semantic tokens: top-level `:DECLARE x; x := 1;` after `:ENDPROC;` on the same line is variable, not parameter.
	afterEnd := ":PROCEDURE A; :PARAMETERS x; :ENDPROC; :DECLARE x; x := 1;\n"
	stToks := lexer.NewLexer(afterEnd).Tokenize()
	sem := GetSemanticTokens(afterEnd, stToks, nil, SemanticTokenOptions{})
	for _, st := range sem {
		if st.Range.Start.Character >= 48 && st.Type == SemanticParameter {
			t.Fatalf("top-level variable after same-line :ENDPROC; misclassified as parameter: %+v", st)
		}
	}

	// 9. P1: Dotted procedure `:PROCEDURE A.B;` hovers & references full `A.B`, and rename refuses (never corrupts).
	dottedSrc := ":PROCEDURE A.B;\n\t:RETURN 1;\n:ENDPROC;\n:PROCEDURE UseAB;\n\t:RETURN DoProc(\"A.B\");\n:ENDPROC;\n"
	dToks := lexer.NewLexer(dottedSrc).Tokenize()
	dP := parser.NewParser(dToks)
	dAST := dP.Parse()
	dProcs := dP.ExtractProcedures(dAST)
	dVars := dP.ExtractVariables()
	if h := GetHover(dottedSrc, 1, 12, dProcs, dVars); h == nil || !strings.Contains(h.Contents, "A.B") {
		t.Fatalf("hover on dotted :PROCEDURE A.B; = %+v, want A.B", h)
	}
	if refs := FindReferencesWithScope(dottedSrc, 1, 12, "file:///ab.ssl", true, dProcs, dVars); len(refs) != 2 {
		t.Fatalf("references on dotted :PROCEDURE A.B; = %+v, want 2 (decl + DoProc)", refs)
	}
	if pr := PrepareRename(dottedSrc, 1, 12, "file:///ab.ssl", dProcs, dVars); pr != nil {
		t.Fatalf("PrepareRename on dotted :PROCEDURE A.B; = %+v, want nil", pr)
	}
	if r := Rename(dottedSrc, 1, 12, "RenamedProc", "file:///ab.ssl", dProcs, dVars); r != nil {
		t.Fatalf("Rename on dotted :PROCEDURE A.B; produced corrupt edits: %+v", r)
	}

	// 10. P2: :BEGININLINECODE bodies excluded from class_sites, documentSymbol, foldingRange, semanticTokens, ExtractCallSites.
	inlSrc := ":CLASS Child;\n:PROCEDURE Own;\n\t:RETURN 1;\n:ENDPROC;\n:BEGININLINECODE Snippet;\n:INHERIT Rules.BaseRule;\nCreateUdObject(\"Rules.BaseRule\");\nMe:Own();\n:PROCEDURE FakeInInline;\n:ENDPROC;\n:PUBLIC gFakeInInline;\n:IF .T.;\n\tExecFunction(\"Shared.Math.Combine\", {1});\n:ENDIF;\n:ENDINLINECODE;\n"
	iToks := lexer.NewLexer(inlSrc).Tokenize()
	iAST := parser.NewParser(iToks).Parse()
	if sites, unsettled := ExtractMemberSites(iToks); len(sites) != 0 || len(unsettled) != 0 {
		t.Fatalf(":BEGININLINECODE leaked class sites: sites=%+v unsettled=%+v", sites, unsettled)
	}
	if calls := ExtractCallSites(iToks); len(calls) != 0 {
		t.Fatalf(":BEGININLINECODE leaked call sites: %+v", calls)
	}
	for _, sym := range GetDocumentSymbolsFromTokens(iToks, iAST) {
		if sym.Name == "FakeInInline" || sym.Name == "gFakeInInline" {
			t.Fatalf(":BEGININLINECODE leaked document symbol: %+v", sym)
		}
	}
	for _, fr := range GetFoldingRangesFromTokens(iToks, iAST) {
		if fr.StartLine >= 5 && fr.EndLine <= 13 {
			t.Fatalf(":BEGININLINECODE leaked inner fold range: %+v", fr)
		}
	}
	for _, st := range GetSemanticTokens(inlSrc, iToks, iAST, SemanticTokenOptions{}) {
		if st.Range.Start.Line >= 5 && st.Range.Start.Line <= 13 {
			t.Fatalf(":BEGININLINECODE leaked semantic token: %+v", st)
		}
	}

	// 11. P2: :INCLUDE inside :PROCEDURE or :IF is ignored by ExtractCallSites (matches ExtractIncludeTargets).
	incInProc := ":PROCEDURE Run;\n\t:INCLUDE Shared.IncLib;\n\t:IF .T.;\n\t\t:INCLUDE Shared.IncLib;\n\t:ENDIF;\n:ENDPROC;\n"
	if sites := ExtractCallSites(lexer.NewLexer(incInProc).Tokenize()); len(sites) != 0 {
		t.Fatalf(":INCLUDE inside :PROCEDURE/:IF leaked into ExtractCallSites: %+v", sites)
	}
}

func TestPass3Hardening_OneLineInlinePostfixIncRegionsDottedCallAndUnusedSameLine(t *testing.T) {
	// 1. P1: Class calling Me:FakeMethod() with one-line :BEGININLINECODE :PROCEDURE FakeMethod;
	// must still report unknown_method.
	clsSrc := ":CLASS Demo;\n:PROCEDURE Run;\n\tMe:FakeMethod();\n:ENDPROC;\n:BEGININLINECODE I1;:PROCEDURE FakeMethod;:ENDPROC;:ENDINLINECODE;\n"
	sawUnknownMethod := false
	for _, d := range GetDiagnostics(clsSrc, DefaultDiagnosticOptions()) {
		if d.Code == CodeUnknownMethod {
			sawUnknownMethod = true
		}
	}
	if !sawUnknownMethod {
		t.Fatal("one-line :BEGININLINECODE :PROCEDURE FakeMethod; falsely suppressed unknown_method")
	}

	// 2. P1: Variable rename with one-line :BEGININLINECODE and GetInlineCode("B1", {nA}) or ExecUdf(GetInlineCode("B1")) must refuse.
	for name, src := range map[string]string{
		"GetInlineCode_plain":    ":PROCEDURE Main;\n\t:DECLARE nA, sCode;\n\tnA := 1;\n\tsCode := GetInlineCode(\"B1\");\n\t:RETURN sCode;\n:ENDPROC;\n:BEGININLINECODE B1;x nA y:ENDINLINECODE;\n",
		"GetInlineCode_var_list": ":PROCEDURE Main;\n\t:DECLARE nA, sCode;\n\tnA := 1;\n\tsCode := GetInlineCode(\"B1\", {nA});\n\t:RETURN sCode;\n:ENDPROC;\n:BEGININLINECODE B1;x nA y:ENDINLINECODE;\n",
		"ExecUdf_GetInlineCode":  ":PROCEDURE Main;\n\t:DECLARE nA;\n\tnA := 5;\n\t:RETURN ExecUdf(GetInlineCode(\"B1\"));\n:ENDPROC;\n:BEGININLINECODE B1;nA * 2:ENDINLINECODE;\n",
	} {
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		if res := Rename(src, 2, 11, "nB", "file:///inl.ssl", p.ExtractProcedures(ast), p.ExtractVariables()); res != nil {
			t.Fatalf("%s: one-line :BEGININLINECODE rename was accepted instead of refused: %+v", name, res)
		}
	}

	// BuiltTextWords catches a new name appearing inside a one-line :BEGININLINECODE when ExecUdf runs built text.
	builtSrc := ":PROCEDURE P;\n\t:DECLARE nA, sCode;\n\tnA := 1;\n\tExecUdf(sCode);\n:ENDPROC;\n:BEGININLINECODE B1;nTarget:ENDINLINECODE;\n"
	bToks := lexer.NewLexer(builtSrc).Tokenize()
	bP := parser.NewParser(bToks)
	bAST := bP.Parse()
	if !RenameNameMayBeBuilt(builtSrc, 2, 11, "nTarget", bP.ExtractProcedures(bAST), bP.ExtractVariables()) {
		t.Fatal("one-line :BEGININLINECODE BuiltTextWords failed to detect nTarget")
	}

	// 3. P2: Keyword-named member with spaced postfix ++/-- on next line stays one statement.
	for _, expr := range []string{":Return ++;", ":Return --;", ":If ++;"} {
		src := ":PROCEDURE P;\n\t:PARAMETERS o;\n\to\n\t" + expr + "\n:ENDPROC;\n"
		edits := FormatDocument(src, DefaultFormattingOptions())
		got := src
		if len(edits) > 0 {
			got = edits[0].NewText
		}
		if strings.Contains(got, "\to;\n") || strings.Contains(got, ":RETURN") || strings.Contains(got, ":IF") {
			t.Fatalf("%s: formatter split spaced postfix member: %q", expr, got)
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Fatalf("%s: formatted output has compile error %s: %s\n%s", expr, d.Code, d.Message, got)
			}
		}
	}

	// 4. P2: ExtractRegions ignores /* region / /* endregion; inside :BEGININLINECODE.
	regInl := "/* region Outer;\n:BEGININLINECODE Q;\n/* endregion;\n/* region Fake;\n/* endregion;\n:ENDINLINECODE;\n:PROCEDURE InsideOuter;\n\t:RETURN 1;\n:ENDPROC;\n/* endregion;\n"
	rToks := lexer.NewLexer(regInl).Tokenize()
	regs := ExtractRegions(rToks)
	if len(regs) != 1 || regs[0].Name != "Outer" || regs[0].StartLine != 1 || regs[0].EndLine != 10 {
		t.Fatalf("ExtractRegions corrupted by :BEGININLINECODE markers: %+v", regs)
	}

	// 5. P3: One-line :BEGININLINECODE emits no inlay hints or signature help.
	oneLineInl := ":BEGININLINECODE Q;SELECT Left(NAME, 2) FROM T:ENDINLINECODE;\n"
	oToks := lexer.NewLexer(oneLineInl).Tokenize()
	ihOpts := DefaultInlayHintOptions()
	ihOpts.MinParameterCount = 1
	if hints := GetInlayHints(oToks, HintTargets{}, 1, 2, ihOpts); len(hints) != 0 {
		t.Fatalf("one-line :BEGININLINECODE leaked inlay hints: %+v", hints)
	}
	if sh := GetSignatureHelpFromTokens(oToks, 1, 34); sh != nil {
		t.Fatalf("one-line :BEGININLINECODE leaked signature help: %+v", sh)
	}

	// 6. P3: Dotted same-file DoProc("A.B", {5}) resolves definition & documentHighlight, and refuses prepareRename.
	dotCall := ":PROCEDURE A.B;\n\t:PARAMETERS nX;\n\t:RETURN nX + 1;\n:ENDPROC;\n:PROCEDURE Caller;\n\t:RETURN DoProc(\"A.B\", {5});\n:ENDPROC;\n"
	dcToks := lexer.NewLexer(dotCall).Tokenize()
	dcP := parser.NewParser(dcToks)
	dcAST := dcP.Parse()
	dcProcs := dcP.ExtractProcedures(dcAST)
	dcVars := dcP.ExtractVariables()
	if pr := PrepareRename(dotCall, 6, 20, "file:///dc.ssl", dcProcs, dcVars); pr != nil {
		t.Fatalf("PrepareRename on dotted DoProc(\"A.B\") = %+v, want nil", pr)
	}
	if defs := FindDefinitionCrossFile(dotCall, dcToks, 6, 19, "file:///dc.ssl", dcProcs, dcVars, nil); len(defs) != 1 || defs[0].Range.Start.Line != 0 {
		t.Fatalf("definition on dotted DoProc(\"A.B\") = %+v, want line 0", defs)
	}
	if hls := GetDocumentHighlights(dotCall, 6, 19, "file:///dc.ssl", dcToks, dcProcs, dcVars); len(hls) != 2 {
		t.Fatalf("documentHighlight on dotted DoProc(\"A.B\") = %+v, want 2 highlights", hls)
	}

	// 7. P3: unused_variable flags unused local x in first of two same-line procedures.
	sameLineUnused := ":PROCEDURE A; :DECLARE x; :ENDPROC; :PROCEDURE B; :DECLARE x; :RETURN x; :ENDPROC;\n"
	uOpts := DefaultDiagnosticOptions()
	uOpts.CheckUnusedVars = true
	sawUnused := false
	for _, d := range GetDiagnostics(sameLineUnused, uOpts) {
		if d.Code == CodeUnusedVariable && d.Range.Start.Character == 23 {
			sawUnused = true
		}
	}
	if !sawUnused {
		t.Fatalf("unused_variable missed unused local x in first same-line procedure: %+v", GetDiagnostics(sameLineUnused, uOpts))
	}
}

func TestPass4Hardening_InlineProcSpansNameRangeEndAndDottedSemantic(t *testing.T) {
	// 1. P1: One-line :BEGININLINECODE with :PROCEDURE on the same line before
	// real procedures must not desync buildProcSpans or leak rename across scopes.
	repro1a := ":BEGININLINECODE B1;:PROCEDURE Fake;:ENDPROC;:ENDINLINECODE; :PROCEDURE RealA; :DECLARE x; x := 1; :ENDPROC;\n:DECLARE x;\nx := 99;\n:PROCEDURE Later;\n\t:RETURN 1;\n:ENDPROC;\n"
	p1aToks := lexer.NewLexer(repro1a).Tokenize()
	p1a := parser.NewParser(p1aToks)
	p1aProcs, p1aVars := p1a.ExtractProcedures(p1a.Parse()), p1a.ExtractVariables()
	ren1a := Rename(repro1a, 1, 92, "xLocal", "file:///r1a.ssl", p1aProcs, p1aVars)
	if ren1a == nil {
		t.Fatal("Repro1a rename returned nil")
	}
	for _, ed := range ren1a.Changes["file:///r1a.ssl"] {
		if ed.Range.Start.Line != 0 {
			t.Fatalf("Repro1a rename leaked onto top-level line %d: %+v", ed.Range.Start.Line, ren1a.Changes)
		}
	}
	if len(ren1a.Changes["file:///r1a.ssl"]) != 2 {
		t.Fatalf("Repro1a expected 2 edits inside RealA, got %+v", ren1a.Changes)
	}

	repro1b := ":BEGININLINECODE B1;:PROCEDURE Fake;:ENDPROC;:ENDINLINECODE; :PROCEDURE RealA; :DECLARE x; x := 1; :ENDPROC; :PROCEDURE RealB; :DECLARE x; x := 2; :ENDPROC;\n"
	p1bToks := lexer.NewLexer(repro1b).Tokenize()
	p1b := parser.NewParser(p1bToks)
	p1bProcs, p1bVars := p1b.ExtractProcedures(p1b.Parse()), p1b.ExtractVariables()
	ren1b := Rename(repro1b, 1, 92, "xOnlyA", "file:///r1b.ssl", p1bProcs, p1bVars)
	if ren1b == nil || len(ren1b.Changes["file:///r1b.ssl"]) != 2 {
		t.Fatalf("Repro1b rename leaked into RealB or failed: %+v", ren1b)
	}
	for _, ed := range ren1b.Changes["file:///r1b.ssl"] {
		if ed.Range.Start.Character > 110 {
			t.Fatalf("Repro1b rename leaked into RealB at col %d: %+v", ed.Range.Start.Character, ren1b.Changes)
		}
	}

	// 2. P2: One-line :BEGININLINECODE containing :PROCEDURE Real before a real
	// :PROCEDURE Real on the same line must not shadow documentSymbol, folding,
	// or go-to-definition.
	repro2 := ":BEGININLINECODE B1;:PROCEDURE Real;:ENDPROC;:ENDINLINECODE; :PROCEDURE Real;\n\t:RETURN 1;\n:ENDPROC;\n:PROCEDURE Caller;\n\t:RETURN DoProc(\"Real\");\n:ENDPROC;\n"
	p2Toks := lexer.NewLexer(repro2).Tokenize()
	p2 := parser.NewParser(p2Toks)
	p2AST := p2.Parse()
	p2Procs, p2Vars := p2.ExtractProcedures(p2AST), p2.ExtractVariables()
	syms2 := GetDocumentSymbols(repro2)
	var realSym *DocumentSymbol
	for i := range syms2 {
		if syms2[i].Name == "Real" {
			realSym = &syms2[i]
		}
	}
	if realSym == nil || realSym.SelectionRange.Start.Character != 72 || realSym.Range.End.Line != 2 {
		t.Fatalf("Repro2 documentSymbol missed or mislocated Real: %+v", syms2)
	}
	folds2 := GetFoldingRanges(repro2)
	sawRealFold := false
	for _, f := range folds2 {
		if f.StartLine == 0 && f.EndLine == 2 {
			sawRealFold = true
		}
	}
	if !sawRealFold {
		t.Fatalf("Repro2 foldingRange missed 0..2 fold for Real: %+v", folds2)
	}
	def2 := FindDefinition(repro2, 5, 19, "file:///r2.ssl", p2Procs, p2Vars)
	if def2 == nil || def2.Range.Start.Line != 0 || def2.Range.Start.Character != 72 {
		t.Fatalf("Repro2 definition on DoProc(\"Real\") = %+v, want 0:72", def2)
	}

	// 3. P2: procedureEnd must ignore :ENDPROC; inside :BEGININLINECODE so
	// documentSymbol range spans to the procedure's own :ENDPROC;.
	repro3 := ":PROCEDURE BuildCode;\n\t:DECLARE s;\n\t:BEGININLINECODE Tpl;\n\t:PROCEDURE Inner;\n\t:ENDPROC;\n\t:ENDINLINECODE;\n\ts := GetInlineCode(\"Tpl\");\n\t:RETURN s;\n:ENDPROC;\n"
	syms3 := GetDocumentSymbols(repro3)
	if len(syms3) != 1 || syms3[0].Name != "BuildCode" || syms3[0].Range.End.Line != 8 || syms3[0].Range.End.Character != 9 {
		t.Fatalf("Repro3 documentSymbol truncated at inline :ENDPROC: %+v", syms3)
	}

	// 4. P2: Dotted same-file :PROCEDURE A.B; + DoProc("A.B") semantic tokens
	// span full "A.B" on header and color "A.B" as SemanticFunction in DoProc.
	repro4 := ":PROCEDURE A.B;\n\t:RETURN 1;\n:ENDPROC;\n:PROCEDURE Caller;\n\t:RETURN DoProc(\"A.B\");\n:ENDPROC;\n"
	toks4 := lexer.NewLexer(repro4).Tokenize()
	ast4 := parser.NewParser(toks4).Parse()
	st4 := GetSemanticTokens(repro4, toks4, ast4, SemanticTokenOptions{})
	sawHeaderFull := false
	sawCallTarget := false
	for _, tok := range st4 {
		if tok.Type == SemanticFunction && tok.Range.Start.Line == 0 && tok.Range.Start.Character == 11 && tok.Range.End.Character == 14 {
			sawHeaderFull = true
		}
		if tok.Type == SemanticFunction && tok.Range.Start.Line == 4 && tok.Range.Start.Character == 17 && tok.Range.End.Character == 20 {
			sawCallTarget = true
		}
	}
	if !sawHeaderFull {
		t.Fatalf("Repro4 semanticTokens did not span full dotted header A.B (0:11..14): %+v", st4)
	}
	if !sawCallTarget {
		t.Fatalf("Repro4 semanticTokens did not color same-file dotted DoProc(\"A.B\") (4:17..20): %+v", st4)
	}
}

func TestPass5Hardening_InlineIsolationUnbalancedEndProcBOMCRLFAndDottedHeaderDef(t *testing.T) {
	// 1. P1: Procedure rename must not mutate :PROCEDURE Real inside :BEGININLINECODE
	// (even if GetInlineCode lists "Real"), and prepareRename/rename inside :BEGININLINECODE must return nil.
	procInl := ":BEGININLINECODE I1;:PROCEDURE Real;:PARAMETERS pFake;:ENDPROC;:ENDINLINECODE;:PROCEDURE Real;:PARAMETERS pReal;:RETURN pReal;:ENDPROC;\n:PROCEDURE Caller;\n\t:DECLARE s;\n\ts := GetInlineCode(\"I1\", {\"Real\"});\n\tDoProc(\"Real\", {1});\n\t:RETURN s;\n:ENDPROC;\n"
	p1Toks := lexer.NewLexer(procInl).Tokenize()
	p1 := parser.NewParser(p1Toks)
	p1Procs, p1Vars := p1.ExtractProcedures(p1.Parse()), p1.ExtractVariables()
	renReal := Rename(procInl, 1, 90, "RealNew", "file:///pi.ssl", p1Procs, p1Vars)
	if renReal == nil || len(renReal.Changes["file:///pi.ssl"]) != 2 {
		t.Fatalf("procedure rename leaked into :BEGININLINECODE or missed call: %+v", renReal)
	}
	for _, ed := range renReal.Changes["file:///pi.ssl"] {
		if ed.Range.Start.Line == 0 && ed.Range.Start.Character < 78 {
			t.Fatalf("procedure rename mutated inline-code body at %+v", ed.Range)
		}
	}
	if pr := PrepareRename(procInl, 1, 32, "file:///pi.ssl", p1Procs, p1Vars); pr != nil {
		t.Fatalf("PrepareRename inside :BEGININLINECODE = %+v, want nil", pr)
	}
	if rn := Rename(procInl, 1, 32, "FakeNew", "file:///pi.ssl", p1Procs, p1Vars); rn != nil {
		t.Fatalf("Rename inside :BEGININLINECODE = %+v, want nil", rn)
	}

	// 2. P1: Top-level variable rename must not leak into an unfetched :BEGININLINECODE body.
	topInl := ":DECLARE x;\nx := 0;\n:BEGININLINECODE I1;:PROCEDURE Fake;:DECLARE x;x := 1;:ENDPROC;:ENDINLINECODE;:PROCEDURE Real;:DECLARE x;x := 2;:ENDPROC;\n"
	p2Toks := lexer.NewLexer(topInl).Tokenize()
	p2 := parser.NewParser(p2Toks)
	p2Procs, p2Vars := p2.ExtractProcedures(p2.Parse()), p2.ExtractVariables()
	renTop := Rename(topInl, 1, 10, "xNew", "file:///ti.ssl", p2Procs, p2Vars)
	if renTop == nil || len(renTop.Changes["file:///ti.ssl"]) != 2 {
		t.Fatalf("top-level variable rename leaked into :BEGININLINECODE: %+v", renTop)
	}

	// 3 & 4. P2: Declarations & procedures inside :BEGININLINECODE must not leak into
	// definition, hover, completion, semanticTokens, undeclared_variable, or unused_variable;
	// same-named inline :PROCEDURE Real must not hijack real Real hover.
	leakSrc := ":DECLARE x, uTop;\nx := 0;\n:BEGININLINECODE I1;:PROCEDURE Fake;:PARAMETERS pFake;:DECLARE x, onlyInline, uInline;x := 1;uTop := 9;:ENDPROC;:ENDINLINECODE;:PROCEDURE Real;:PARAMETERS pReal;:DECLARE x, uReal;x := pReal + 2;:ENDPROC;\n:PROCEDURE Caller;\n\tDoProc(\"Fake\");\n\tDoProc(\"Real\");\n\t:DECLARE y;\n\ty := onlyInline;\n:ENDPROC;\n"
	lToks := lexer.NewLexer(leakSrc).Tokenize()
	lP := parser.NewParser(lToks)
	lAST := lP.Parse()
	lProcs, lVars := lP.ExtractProcedures(lAST), lP.ExtractVariables()
	if def := FindDefinition(leakSrc, 8, 8, "file:///lk.ssl", lProcs, lVars); def != nil {
		t.Fatalf("definition on onlyInline leaked into :BEGININLINECODE: %+v", def)
	}
	if hov := GetHover(leakSrc, 8, 8, lProcs, lVars); hov != nil {
		t.Fatalf("hover on onlyInline leaked into :BEGININLINECODE: %+v", hov)
	}
	for _, v := range VisibleVariablesAtPosition(lToks, lProcs, lVars, 8, 2) {
		if v.Name == "onlyInline" || v.Name == "pFake" || v.Name == "uInline" {
			t.Fatalf("completion visible variables leaked inline var %q", v.Name)
		}
	}
	if hReal := GetHover(procInl, 1, 90, p1Procs, p1Vars); hReal == nil || !strings.Contains(hReal.Contents, "pReal") || strings.Contains(hReal.Contents, "pFake") {
		t.Fatalf("hover on real :PROCEDURE Real hijacked by inline :PROCEDURE Real: %+v", hReal)
	}
	stLeak := GetSemanticTokens(leakSrc, lToks, lAST, SemanticTokenOptions{})
	sawUnknownOnlyInline := false
	for _, tok := range stLeak {
		if tok.Range.Start.Line == 7 && tok.Range.Start.Character == 6 && (tok.Modifiers&SemanticUnknown) != 0 {
			sawUnknownOnlyInline = true
		}
	}
	if !sawUnknownOnlyInline {
		t.Fatalf("semanticTokens failed to mark onlyInline as unknown: %+v", stLeak)
	}
	// Assigning pFake outside :BEGININLINECODE must classify as SemanticVariable (not SemanticParameter from inline :PARAMETERS pFake).
	stParamSrc := ":BEGININLINECODE I1;:PARAMETERS pFake;:ENDINLINECODE;\npFake := 1;\n"
	stParamToks := lexer.NewLexer(stParamSrc).Tokenize()
	stParam := GetSemanticTokens(stParamSrc, stParamToks, parser.NewParser(stParamToks).Parse(), SemanticTokenOptions{})
	sawVarPFake := false
	for _, tok := range stParam {
		if tok.Range.Start.Line == 1 && tok.Range.Start.Character == 0 && tok.Type == SemanticVariable {
			sawVarPFake = true
		}
	}
	if !sawVarPFake {
		t.Fatalf("semanticTokens misclassified pFake from inline :PARAMETERS: %+v", stParam)
	}
	dOpts := DefaultDiagnosticOptions()
	dOpts.CheckUnusedVars = true
	dOpts.CheckUndeclaredVars = true
	diagsLeak := GetDiagnostics(leakSrc, dOpts)
	sawUndecOnlyInline, sawUnusedUTop := false, false
	for _, d := range diagsLeak {
		if d.Code == CodeUndeclaredVariable && strings.Contains(d.Message, "onlyInline") {
			sawUndecOnlyInline = true
		}
		if d.Code == CodeUnusedVariable && strings.Contains(d.Message, "uTop") {
			sawUnusedUTop = true
		}
		if d.Code == CodeUnusedVariable && (strings.Contains(d.Message, "pFake") || strings.Contains(d.Message, "uInline")) {
			t.Fatalf("unused_variable falsely reported inline declaration: %+v", d)
		}
	}
	if !sawUndecOnlyInline || !sawUnusedUTop {
		t.Fatalf("expected undeclared(onlyInline)=%v and unused(uTop)=%v; diags=%+v", sawUndecOnlyInline, sawUnusedUTop, diagsLeak)
	}

	// 5. P2: Unbalanced :ENDPROC; (and unclosed :PROCEDURE) inside :BEGININLINECODE
	// inside :PROCEDURE Outer must not pop Outer or emit false block errors.
	unbal := ":PROCEDURE Outer;\n\t:BEGININLINECODE Inner;\n\t\t:ENDPROC;\n\t:ENDINLINECODE;\n\t:DECLARE x;\n\tx := 1;\n:ENDPROC;\n:PROCEDURE Sib;\n\t:DECLARE x;\n\tx := 2;\n:ENDPROC;\n"
	for _, d := range GetDiagnostics(unbal, DefaultDiagnosticOptions()) {
		if d.Code == CodeUnclosedBlock || d.Code == CodeUnmatchedBlockEnd || d.Code == CodeMismatchedBlockEnd {
			t.Fatalf("false block diagnostic on :ENDPROC; inside :BEGININLINECODE: %+v", d)
		}
	}
	symsU := GetDocumentSymbols(unbal)
	if len(symsU) != 2 || symsU[0].Name != "Outer" || symsU[0].Range.End.Line != 6 || symsU[0].Range.End.Character != 9 {
		t.Fatalf("unbalanced :ENDPROC; inside :BEGININLINECODE corrupted documentSymbol: %+v", symsU)
	}
	foldsU := GetFoldingRanges(unbal)
	sawOuterFold := false
	for _, f := range foldsU {
		if f.StartLine == 0 && f.EndLine == 6 {
			sawOuterFold = true
		}
	}
	if !sawOuterFold {
		t.Fatalf("unbalanced :ENDPROC; inside :BEGININLINECODE truncated foldingRange: %+v", foldsU)
	}
	unclosedInlProc := ":PROCEDURE Outer;\n\t:BEGININLINECODE Inner;\n\t\t:PROCEDURE FakeNoEnd;\n\t:ENDINLINECODE;\n\t:RETURN 1;\n:ENDPROC;\n"
	for _, d := range GetDiagnostics(unclosedInlProc, DefaultDiagnosticOptions()) {
		if d.Code == CodeUnclosedBlock || d.Code == CodeUnmatchedBlockEnd || d.Code == CodeMismatchedBlockEnd {
			t.Fatalf("false block diagnostic on unclosed :PROCEDURE inside :BEGININLINECODE: %+v", d)
		}
	}
	if symsUP := GetDocumentSymbols(unclosedInlProc); len(symsUP) != 1 || symsUP[0].Range.End.Line != 5 {
		t.Fatalf("unclosed :PROCEDURE inside :BEGININLINECODE corrupted documentSymbol: %+v", symsUP)
	}

	// 6. P2: Multi-BOM CRLF document must normalize CRLF in the leading BOM prefix to LF.
	bomCRLF := "\ufeff\r\n\ufeff:DECLARE x;\r\nx:=1;\r\n"
	fmtEdits := FormatDocument(bomCRLF, DefaultFormattingOptions())
	if len(fmtEdits) != 1 || strings.Contains(fmtEdits[0].NewText, "\r") || fmtEdits[0].NewText != "\ufeff\n\ufeff:DECLARE x;\n\nx := 1;\n" {
		t.Fatalf("FormatDocument on CRLF multi-BOM retained CR or lost BOM: %+v", fmtEdits)
	}

	// 8. P3: Unterminated :BEGININLINECODE header (missing ';') must not swallow next :PROCEDURE.
	noSemi := ":BEGININLINECODE NoSemi\n:PROCEDURE AfterNoSemi;\n\t:DECLARE x;\n\tx := 1;\n:ENDPROC;\n"
	nsSyms := GetDocumentSymbols(noSemi)
	if len(nsSyms) != 1 || nsSyms[0].Name != "AfterNoSemi" || nsSyms[0].Range.End.Line != 4 || nsSyms[0].Range.End.Character != 9 {
		t.Fatalf("missing ';' on :BEGININLINECODE corrupted AfterNoSemi documentSymbol: %+v", nsSyms)
	}
	nsToks := lexer.NewLexer(noSemi).Tokenize()
	nsP := parser.NewParser(nsToks)
	nsAST := nsP.Parse()
	if stNS := GetSemanticTokens(noSemi, nsToks, nsAST, SemanticTokenOptions{}); len(stNS) < 3 {
		t.Fatalf("missing ';' on :BEGININLINECODE swallowed semanticTokens in AfterNoSemi: %+v", stNS)
	}

	// 9. P3: Go to definition on dotted :PROCEDURE A.B; header returns full A.B range.
	dotHdr := ":PROCEDURE A.B;\n\t:RETURN 2;\n:ENDPROC;\n"
	dhToks := lexer.NewLexer(dotHdr).Tokenize()
	dhP := parser.NewParser(dhToks)
	dhProcs, dhVars := dhP.ExtractProcedures(dhP.Parse()), dhP.ExtractVariables()
	for _, col := range []int{12, 13, 14} {
		def := FindDefinition(dotHdr, 1, col, "file:///dh.ssl", dhProcs, dhVars)
		if def == nil || def.Range.Start.Line != 0 || def.Range.Start.Character != 11 || def.Range.End.Character != 14 {
			t.Fatalf("FindDefinition on :PROCEDURE A.B; col %d = %+v, want 0:11..14", col, def)
		}
	}

	// 10. P2: Unfetched :BEGININLINECODE identifiers & GetInlineCode lists on procedure rename
	// must not falsely trigger conflictsWith / listsIntoABodyWord.
	confInl := ":BEGININLINECODE I1;\n:PROCEDURE RealNew;\n:DECLARE xNew;\n:ENDPROC;\n:ENDINLINECODE;\n:DECLARE x;\nx := 0;\n:PROCEDURE Real;\n\t:RETURN x;\n:ENDPROC;\n"
	ciToks := lexer.NewLexer(confInl).Tokenize()
	ciP := parser.NewParser(ciToks)
	ciProcs, ciVars := ciP.ExtractProcedures(ciP.Parse()), ciP.ExtractVariables()
	if RenameConflicts(confInl, 6, 10, "xNew", ciProcs, ciVars) {
		t.Fatal("RenameConflicts falsely blocked variable rename due to unfetched :BEGININLINECODE")
	}
	if RenameConflicts(confInl, 8, 12, "RealNew", ciProcs, ciVars) {
		t.Fatal("RenameConflicts falsely blocked procedure rename due to unfetched :BEGININLINECODE")
	}
	procListSrc := ":BEGININLINECODE I1;\nRealNew\n:ENDINLINECODE;\n:PROCEDURE Real;\n\t:RETURN 1;\n:ENDPROC;\n:PROCEDURE Caller;\n\t:DECLARE s;\n\ts := GetInlineCode(\"I1\", {\"Real\"});\n\tDoProc(\"Real\");\n\t:RETURN s;\n:ENDPROC;\n"
	plToks := lexer.NewLexer(procListSrc).Tokenize()
	plP := parser.NewParser(plToks)
	plProcs, plVars := plP.ExtractProcedures(plP.Parse()), plP.ExtractVariables()
	if RenameConflicts(procListSrc, 4, 12, "RealNew", plProcs, plVars) {
		t.Fatal("listsIntoABodyWord falsely blocked procedure rename")
	}

	// 11. P2: Dotted :PROCEDURE A.B; hover, references, and documentHighlight must ignore earlier inline :PROCEDURE A.B;.
	dotInl := ":BEGININLINECODE I1;:PROCEDURE A.B;:PARAMETERS pFake;:ENDPROC;:ENDINLINECODE;\n:PROCEDURE A.B;\n\t:PARAMETERS pReal;\n\t:RETURN pReal;\n:ENDPROC;\n:PROCEDURE Caller;\n\t:RETURN DoProc(\"A.B\", {1});\n:ENDPROC;\n"
	diToks := lexer.NewLexer(dotInl).Tokenize()
	diP := parser.NewParser(diToks)
	diProcs, diVars := diP.ExtractProcedures(diP.Parse()), diP.ExtractVariables()
	if h := GetHover(dotInl, 2, 12, diProcs, diVars); h == nil || !strings.Contains(h.Contents, "pReal") || strings.Contains(h.Contents, "pFake") {
		t.Fatalf("dotted :PROCEDURE A.B; hover hijacked by inline body: %+v", h)
	}
	if refs := FindReferencesWithScope(dotInl, 2, 12, "file:///di.ssl", true, diProcs, diVars); len(refs) != 2 {
		t.Fatalf("dotted :PROCEDURE A.B; references polluted by inline body: %+v", refs)
	}

	// 12. P3: Cursor inside :BEGININLINECODE returns nil for definition, references, and documentHighlight.
	curInl := ":DECLARE x;\nx := 1;\n:BEGININLINECODE I1;\nx := 2;\n:ENDINLINECODE;\n"
	cuToks := lexer.NewLexer(curInl).Tokenize()
	cuP := parser.NewParser(cuToks)
	cuProcs, cuVars := cuP.ExtractProcedures(cuP.Parse()), cuP.ExtractVariables()
	if def := FindDefinition(curInl, 4, 1, "file:///cu.ssl", cuProcs, cuVars); def != nil {
		t.Fatalf("FindDefinition inside :BEGININLINECODE = %+v, want nil", def)
	}
	if refs := FindReferencesWithScope(curInl, 4, 1, "file:///cu.ssl", true, cuProcs, cuVars); len(refs) != 0 {
		t.Fatalf("FindReferencesWithScope inside :BEGININLINECODE = %+v, want empty", refs)
	}
	if hls := GetDocumentHighlights(curInl, 4, 1, "file:///cu.ssl", cuToks, cuProcs, cuVars); len(hls) != 0 {
		t.Fatalf("GetDocumentHighlights inside :BEGININLINECODE = %+v, want empty", hls)
	}

	// 13. P3: Unclosed :PROCEDURE inside :BEGININLINECODE must not break ownInlineFetches for top-level GetInlineCode rename.
	ownInl := ":BEGININLINECODE I1;\n:PROCEDURE Fake;\nx nA y\n:ENDINLINECODE;\n:DECLARE nA, sCode;\nnA := 1;\nsCode := GetInlineCode(\"I1\", {\"nA\"});\n"
	oiToks := lexer.NewLexer(ownInl).Tokenize()
	oiP := parser.NewParser(oiToks)
	oiProcs, oiVars := oiP.ExtractProcedures(oiP.Parse()), oiP.ExtractVariables()
	if ren := Rename(ownInl, 5, 10, "nB", "file:///oi.ssl", oiProcs, oiVars); ren == nil || len(ren.Changes["file:///oi.ssl"]) != 4 {
		t.Fatalf("ownInlineFetches broke rename after unclosed inline :PROCEDURE: %+v", ren)
	}

	// 14. P3: Unterminated :BEGININLINECODE head (with or without block name) followed by a non-keyword statement
	// or keyword must not swallow subsequent :PROCEDUREs.
	for _, src := range []string{
		":BEGININLINECODE NoSemi\nx := 1;\n:PROCEDURE AfterNoSemi;\n\t:RETURN 1;\n:ENDPROC;\n",
		":BEGININLINECODE\nx := 1;\n:PROCEDURE AfterBare;\n\t:RETURN 1;\n:ENDPROC;\n",
		":BEGININLINECODE\n:PROCEDURE AfterBareKW;\n\t:RETURN 1;\n:ENDPROC;\n",
	} {
		if syms := GetDocumentSymbols(src); len(syms) != 1 {
			t.Fatalf("unterminated :BEGININLINECODE head swallowed procedure in %q: %+v", src, syms)
		}
	}

	// 15. P2: InferReceivers must ignore UDObject/typed assignments inside :BEGININLINECODE,
	// and FindDefinitionCrossFile must return nil when cursor is inside :BEGININLINECODE.
	recInl := ":PARAMETERS oX;\n:DECLARE oObj;\noObj := CreateUdObject();\noObj:realProp := 1;\n:BEGININLINECODE I1;\noObj:realProp := 2;\noObj:fakeProp := 99;\noX := Email{};\n:ENDINLINECODE;\n:RETURN oObj:fakeProp;\n"
	riToks := lexer.NewLexer(recInl).Tokenize()
	riP := parser.NewParser(riToks)
	riProcs, riVars := riP.ExtractProcedures(riP.Parse()), riP.ExtractVariables()
	recs := InferReceivers(riToks, riProcs, riVars, false)
	if typ := recs.TypeAt("oX", 10); typ != "" {
		t.Fatalf("InferReceivers leaked Email type from :BEGININLINECODE: %q", typ)
	}
	if shape, ok := recs.ShapeAt("oObj", 10); ok {
		for _, prop := range shape.Properties {
			if prop.Name == "fakeProp" {
				t.Fatalf("InferReceivers leaked UDObject property fakeProp from :BEGININLINECODE: %+v", shape)
			}
		}
	}
	if defs := FindDefinitionCrossFile(recInl, riToks, 6, 8, "file:///ri.ssl", riProcs, riVars, nil); len(defs) != 0 {
		t.Fatalf("FindDefinitionCrossFile resolved member inside :BEGININLINECODE: %+v", defs)
	}
}

func TestMaintainerCorrections_BOMPrefixTrimAndSQLTopExpanded(t *testing.T) {
	// 1. Trailing spaces on a BOM-only line before a second BOM are trimmed when
	// TrimTrailingWhitespace is enabled, and preserved when disabled.
	bomTrail := "\ufeff   \n\ufeff:DECLARE x;\nx:=1;\n"
	optsTrim := DefaultFormattingOptions()
	optsTrim.TrimTrailingWhitespace = true
	editsTrim := FormatDocument(bomTrail, optsTrim)
	if len(editsTrim) != 1 || editsTrim[0].NewText != "\ufeff\n\ufeff:DECLARE x;\n\nx := 1;\n" {
		t.Fatalf("TrimTrailingWhitespace=true on BOM-only line = %+v", editsTrim)
	}
	optsKeep := DefaultFormattingOptions()
	optsKeep.TrimTrailingWhitespace = false
	editsKeep := FormatDocument(bomTrail, optsKeep)
	if len(editsKeep) != 1 || editsKeep[0].NewText != "\ufeff   \n\ufeff:DECLARE x;\n\nx := 1;\n" {
		t.Fatalf("TrimTrailingWhitespace=false on BOM-only line = %+v", editsKeep)
	}
	// Leading spaces before a BOM on a code line stay intact.
	spaceBOM := "  \ufeff:DECLARE x;\nx:=1;\n"
	if e := FormatDocument(spaceBOM, optsTrim); len(e) != 1 || !strings.HasPrefix(e[0].NewText, "  \ufeff:DECLARE x;") {
		t.Fatalf("leading spaces before BOM on code line were altered: %+v", e)
	}

	// 2. sql.style "expanded" breaks before the first column after SELECT TOP clauses
	// when selecting multiple columns, while single-column SELECT TOP stays on one line.
	sqlOpts := DefaultSQLFormattingOptions()
	sqlOpts.Style = "expanded"
	sf := NewSQLFormatter(sqlOpts)
	for _, tc := range []struct {
		in   string
		want string
	}{
		{"SELECT TOP 10 col1, col2 FROM t", "SELECT TOP 10\n    col1,\n    col2\nFROM t"},
		{"SELECT TOP (10) col1, col2 FROM t", "SELECT TOP (10)\n    col1,\n    col2\nFROM t"},
		{"SELECT TOP 10 PERCENT col1, col2 FROM t", "SELECT TOP 10 PERCENT\n    col1,\n    col2\nFROM t"},
		{"SELECT TOP 10 WITH TIES col1, col2 FROM t", "SELECT TOP 10 WITH TIES\n    col1,\n    col2\nFROM t"},
		{"SELECT DISTINCT TOP 10 col1, col2 FROM t", "SELECT DISTINCT TOP 10\n    col1,\n    col2\nFROM t"},
		{"SELECT TOP 10 col1 FROM t", "SELECT TOP 10 col1\nFROM t"},
	} {
		if got := sf.FormatSQL(tc.in, ""); got != tc.want {
			t.Errorf("expanded SQL %q:\ngot:\n%s\nwant:\n%s", tc.in, got, tc.want)
		}
	}
	// End-to-end FormatDocument must detect and format SELECT TOP ... WITH TIES
	// inside SQLExecute (not reject TIES as a bare English word).
	docOpts := DefaultFormattingOptions()
	docOpts.SQL.Style = "expanded"
	docOpts.MaxLineLength = 25
	tiesSrc := "SQLExecute(\"SELECT TOP 10 WITH TIES col1, col2 FROM t\");\n"
	if edits := FormatDocument(tiesSrc, docOpts); len(edits) != 1 || !strings.Contains(edits[0].NewText, "SELECT TOP 10 WITH TIES\n") {
		t.Fatalf("FormatDocument did not format SELECT TOP 10 WITH TIES: %+v", edits)
	}
	// Column named `ties` keeps its identifier casing.
	if got := sf.FormatSQL("SELECT ties FROM matches", ""); !strings.Contains(got, "SELECT ties") {
		t.Fatalf("column named ties was uppercased as keyword: %q", got)
	}
}

// [spec diag.execfunction_missing_quotes] [spec diag.dot_property_access] [spec feature.code_actions]
func TestDecisionPass_UnquotedTargetPathsAndFixes(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.CheckUndeclaredVars = true

	applyFixAll := func(src string) string {
		diags := GetDiagnostics(src, DefaultDiagnosticOptions())
		actions := GetCodeActions(src, nil, nil, nil, diags, Range{End: Position{Line: 99}}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
		if len(actions) == 0 {
			return src
		}
		return applyProviderEdits(t, src, actions[0].Edits)
	}

	// 1. RunDS, CreateUdObject, ExecFunction, and DoProc unquoted namespace paths
	// emit execfunction_missing_quotes (never dot_property_access or undeclared_variable)
	// and Fix All wraps each path in double quotes so the result validates clean.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{
			in:   ":DECLARE aRows;\naRows := RunDS(Orders.GetPending, {1});\n",
			want: ":DECLARE aRows;\naRows := RunDS(\"Orders.GetPending\", {1});\n",
		},
		{
			in:   ":DECLARE oRule;\noRule := CreateUdObject(Rules.DueRule);\n",
			want: ":DECLARE oRule;\noRule := CreateUdObject(\"Rules.DueRule\");\n",
		},
		{
			in:   ":DECLARE nVal;\nnVal := ExecFunction(Billing.Tax.Rate.Calc, {1});\n",
			want: ":DECLARE nVal;\nnVal := ExecFunction(\"Billing.Tax.Rate.Calc\", {1});\n",
		},
		{
			in:   "DoProc(Reports.BuildSummary, {});\n",
			want: "DoProc(\"Reports.BuildSummary\", {});\n",
		},
	} {
		diags := GetDiagnostics(tc.in, opts)
		var missingQuotes, dotProp, undeclared int
		for _, d := range diags {
			switch d.Code {
			case CodeExecFunctionMissingQuotes:
				missingQuotes++
			case CodeDotPropertyAccess:
				dotProp++
			case CodeUndeclaredVariable:
				undeclared++
			}
		}
		if missingQuotes != 1 || dotProp != 0 || undeclared != 0 {
			t.Errorf("%q: missingQuotes=%d dotProp=%d undeclared=%d (all=%+v)", tc.in, missingQuotes, dotProp, undeclared, diags)
		}
		got := applyFixAll(tc.in)
		if got != tc.want {
			t.Errorf("Fix All %q:\ngot:  %q\nwant: %q", tc.in, got, tc.want)
		}
		if after := GetDiagnostics(got, DefaultDiagnosticOptions()); len(after) != 0 {
			t.Errorf("post-fix diagnostics on %q: %+v", got, after)
		}
	}

	// 2. Declared/assigned variable receiver in RunDS/CreateUdObject stays dot_property_access -> ':'.
	boundSrc := ":DECLARE oCfg, aRows;\noCfg := CreateUdObject();\naRows := RunDS(oCfg.QueryName);\n"
	boundDiags := GetDiagnostics(boundSrc, DefaultDiagnosticOptions())
	for _, d := range boundDiags {
		if d.Code == CodeExecFunctionMissingQuotes {
			t.Fatalf("declared object variable in RunDS falsely reported as execfunction_missing_quotes: %+v", boundDiags)
		}
	}
	if got := applyFixAll(boundSrc); !strings.Contains(got, "RunDS(oCfg:QueryName)") {
		t.Fatalf("declared object variable in RunDS did not fix to colon access: %q", got)
	}

	// 3. Method call or expression in first arg is never wrapped in quotes.
	for _, exprSrc := range []string{
		":DECLARE aRows;\naRows := RunDS(oObj.GetQuery());\n",
		":DECLARE nVal, sSuffix;\nsSuffix := \"\";\nnVal := ExecFunction(Utils.Helper + sSuffix);\n",
	} {
		diags := GetDiagnostics(exprSrc, DefaultDiagnosticOptions())
		actions := GetCodeActions(exprSrc, nil, nil, nil, diags, Range{End: Position{Line: 99}}, CodeActionContext{}, false)
		for _, a := range actions {
			if strings.HasPrefix(a.Title, "Quote namespace path") {
				t.Errorf("%q: unsafe quote quick fix offered: %+v", exprSrc, a)
			}
		}
	}

	// 4. Built-in receivers (Me, Base, Request, Response) and declared/assigned
	// variables stay dot_property_access across ALL FOUR calls (ExecFunction,
	// DoProc, RunDS, CreateUdObject) and never auto-quote into literal strings.
	for _, tc := range []struct {
		src     string
		wantFix string
	}{
		{":CLASS C;\n:DECLARE sDs;\n:PROCEDURE Run;\n\tRunDS(Me.sDs);\n:ENDPROC;\n", "RunDS(Me:sDs)"},
		{":CLASS C;\n:DECLARE sCls;\n:PROCEDURE Run;\n\tCreateUdObject(Me.sCls);\n:ENDPROC;\n", "CreateUdObject(Me:sCls)"},
		{":CLASS C;\n:DECLARE sTarget;\n:PROCEDURE Run;\n\tExecFunction(Me.sTarget);\n:ENDPROC;\n", "ExecFunction(Me:sTarget)"},
		{"/* Endpoint: /api/orders;\nRunDS(Request.DsName);\n", "RunDS(Request:DsName)"},
		{":DECLARE oCfg;\noCfg := CreateUdObject();\nExecFunction(oCfg.ProcName, {1});\n", "ExecFunction(oCfg:ProcName, {1})"},
		{":DECLARE oCfg;\noCfg := CreateUdObject();\nDoProc(oCfg.ProcName, {1});\n", "DoProc(oCfg:ProcName, {1})"},
	} {
		diags := GetDiagnostics(tc.src, DefaultDiagnosticOptions())
		for _, d := range diags {
			if d.Code == CodeExecFunctionMissingQuotes {
				t.Errorf("%q: falsely emitted execfunction_missing_quotes: %+v", tc.src, diags)
			}
		}
		if got := applyFixAll(tc.src); !strings.Contains(got, tc.wantFix) {
			t.Errorf("Fix All %q:\ngot:  %q\nwant substring: %q", tc.src, got, tc.wantFix)
		}
	}
	// Base.sDs inside class also must never emit execfunction_missing_quotes or quote.
	baseSrc := ":CLASS C;\n:INHERIT Cat.Base;\n:PROCEDURE Run;\n\tRunDS(Base.sDs);\n:ENDPROC;\n"
	for _, d := range GetDiagnostics(baseSrc, DefaultDiagnosticOptions()) {
		if d.Code == CodeExecFunctionMissingQuotes {
			t.Fatalf("RunDS(Base.sDs) falsely emitted execfunction_missing_quotes: %+v", d)
		}
	}
	if got := applyFixAll(baseSrc); strings.Contains(got, `"Base.sDs"`) {
		t.Fatalf("RunDS(Base.sDs) was falsely quoted by Fix All: %q", got)
	}

	// 5. Inside code blocks, outer declared variables and enclosing code-block
	// parameters stay dot_property_access (never execfunction_missing_quotes),
	// while sibling code-block parameters and :BEGININLINECODE declarations
	// never leak into host code or unrelated sibling blocks.
	for _, cbSrc := range []string{
		":DECLARE oCfg, fn;\noCfg := CreateUdObject();\nfn := {|x| RunDS(oCfg.Query)};\n",
		":DECLARE oCfg, fn;\noCfg := CreateUdObject();\nfn := {|x| CreateUdObject(oCfg.ClassName)};\n",
		":DECLARE fn;\nfn := {|oCfg| RunDS(oCfg.Query)};\n",
		":DECLARE fn;\nfn := {|oCfg| {|x| RunDS(oCfg.Query)}};\n",
	} {
		diags := GetDiagnostics(cbSrc, DefaultDiagnosticOptions())
		hasDot := false
		for _, d := range diags {
			if d.Code == CodeExecFunctionMissingQuotes {
				t.Errorf("%q: code block falsely emitted execfunction_missing_quotes: %+v", cbSrc, diags)
			}
			if d.Code == CodeDotPropertyAccess {
				hasDot = true
			}
		}
		if !hasDot {
			t.Errorf("%q: expected dot_property_access inside code block, got %+v", cbSrc, diags)
		}
	}
	// Inline-code :DECLARE and code-block parameters must NOT leak into host code or sibling blocks.
	for _, leakSrc := range []string{
		":BEGININLINECODE Q;\n:DECLARE x;\n:ENDINLINECODE;\nx.y := 5;\n",
		":DECLARE fn;\nfn := {|x| x};\nx.y := 5;\n",
	} {
		if got := applyFixAll(leakSrc); strings.Contains(got, "x:y") {
			t.Errorf("%q: namesBoundIn leak caused Fix All to rewrite runnable x.y to x:y: %q", leakSrc, got)
		}
	}
	for _, leakRunDS := range []string{
		":BEGININLINECODE Q;\n:DECLARE Orders;\n:ENDINLINECODE;\n:DECLARE v;\nv := RunDS(Orders.GetPending);\n",
		":PROCEDURE P1;\n\t:DECLARE fn;\n\tfn := {|Orders| Orders};\n:ENDPROC;\n:PROCEDURE P2;\n\t:DECLARE a;\n\ta := RunDS(Orders.GetPending);\n:ENDPROC;\n",
		":DECLARE fn1, fn2;\nfn1 := {|Orders| Orders};\nfn2 := {|x| RunDS(Orders.GetPending)};\n",
	} {
		diags := GetDiagnostics(leakRunDS, DefaultDiagnosticOptions())
		hasMQ := false
		for _, d := range diags {
			if d.Code == CodeExecFunctionMissingQuotes {
				hasMQ = true
			}
		}
		if !hasMQ {
			t.Errorf("%q: leaked parameter/inline decl suppressed execfunction_missing_quotes: %+v", leakRunDS, diags)
		}
		if got := applyFixAll(leakRunDS); strings.Contains(got, "Orders:GetPending") {
			t.Errorf("%q: Fix All rewrote Orders.GetPending to Orders:GetPending: %q", leakRunDS, got)
		}
	}

	// 6. Trailing dot (`Orders.`, `Orders.GetPending.`, `o.prop.`) and double dot
	// (`Orders..GetPending`) stay unknown_token alone — never execfunction_missing_quotes,
	// never dot_property_access, and never edited by Fix All.
	for _, broken := range []string{
		"RunDS(Orders.);\n",
		"ExecFunction(Orders.);\n",
		"RunDS(Orders..GetPending);\n",
		"ExecFunction(Orders..GetPending);\n",
		"RunDS(Orders.GetPending.);\n",
		"ExecFunction(Orders.GetPending.);\n",
		":DECLARE o, v;\no := CreateUdObject();\nv := o.prop.;\n",
		":DECLARE o, a;\no := CreateUdObject();\na := RunDS(o.GetPending.);\n",
	} {
		diags := GetDiagnostics(broken, DefaultDiagnosticOptions())
		hasUnknown := false
		for _, d := range diags {
			if d.Code == CodeExecFunctionMissingQuotes || d.Code == CodeDotPropertyAccess {
				t.Errorf("%q: malformed dotted token falsely emitted %s: %+v", broken, d.Code, diags)
			}
			if d.Code == CodeUnknownToken {
				hasUnknown = true
			}
		}
		if !hasUnknown {
			t.Errorf("%q: expected unknown_token, got %+v", broken, diags)
		}
		if got := applyFixAll(broken); got != broken {
			t.Errorf("%q: Fix All mutated malformed dotted token to %q", broken, got)
		}
	}

	// 6b. 3+ segment paths ending in '.' or containing '..' also never emit
	// execfunction_missing_quotes or dot_property_access, stay on unknown_token,
	// and never get edited by Fix All (even when a root or inner segment is declared).
	for _, broken3 := range []string{
		"ExecFunction(Orders.Sub.GetPending.);\n",
		"DoProc(Orders.Sub.GetPending.);\n",
		"RunDS(Orders.Sub.GetPending.);\n",
		"CreateUdObject(Orders.Sub.GetPending.);\n",
		"ExecFunction(Orders.Sub.Mid..GetPending);\n",
		"RunDS(Orders.Sub.Mid..GetPending);\n",
		"ExecFunction(Orders.Sub..GetPending);\n",
		"ExecFunction(Orders.Sub1.GetPending.);\n",
		"DoProc(Orders.Sub1.GetPending.);\n",
		"ExecFunction(Orders.Sub1.);\n",
		"ExecFunction(Orders.Sub1..GetPending);\n",
		"ExecFunction(Orders.Sub_1.GetPending.);\n",
		"ExecFunction(A.B.C.D.);\n",
		"ExecFunction(A..B.C.D);\n",
		":DECLARE o;\no := CreateUdObject();\no.A.B.;\n",
		":DECLARE Orders;\nExecFunction(Orders.Sub.GetPending.);\n",
		":DECLARE B;\nA..B.C := 5;\n",
		":DECLARE D;\nExecFunction(A.B.C..D.E);\n",
	} {
		diags := GetDiagnostics(broken3, DefaultDiagnosticOptions())
		hasUnknown := false
		for _, d := range diags {
			if d.Code == CodeExecFunctionMissingQuotes || d.Code == CodeDotPropertyAccess {
				t.Errorf("%q: 3+ segment malformed path falsely emitted %s: %+v", broken3, d.Code, diags)
			}
			if d.Code == CodeUnknownToken {
				hasUnknown = true
			}
		}
		if !hasUnknown {
			t.Errorf("%q: expected unknown_token, got %+v", broken3, diags)
		}
		if got := applyFixAll(broken3); got != broken3 {
			t.Errorf("%q: Fix All mutated 3+ segment malformed path to %q", broken3, got)
		}
	}
	// Valid digit/underscore-bearing unquoted namespace paths get one full-span
	// execfunction_missing_quotes diagnostic and quote cleanly under Fix All.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{"ExecFunction(Orders.V2);\n", `ExecFunction("Orders.V2");`},
		{"RunDS(Orders.V2, {1});\n", `RunDS("Orders.V2", {1});`},
		{"CreateUdObject(Rules.Rule_2);\n", `CreateUdObject("Rules.Rule_2");`},
		{"ExecFunction(Orders.Sub1.GetPending);\n", `ExecFunction("Orders.Sub1.GetPending");`},
		{"ExecFunction(Orders.Sub_1.GetPending);\n", `ExecFunction("Orders.Sub_1.GetPending");`},
	} {
		diags := GetDiagnostics(tc.in, DefaultDiagnosticOptions())
		mq := 0
		for _, d := range diags {
			if d.Code == CodeExecFunctionMissingQuotes {
				mq++
			}
			if d.Code == CodeDotPropertyAccess || d.Code == CodeUnknownToken {
				t.Errorf("%q: valid digit/underscore path emitted %s: %+v", tc.in, d.Code, diags)
			}
		}
		if mq != 1 {
			t.Errorf("%q: expected 1 execfunction_missing_quotes, got %d (%+v)", tc.in, mq, diags)
		}
		got := applyFixAll(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("%q: Fix All got %q, want %q", tc.in, got, tc.want)
		}
		if after := GetDiagnostics(got, DefaultDiagnosticOptions()); len(after) != 0 {
			t.Errorf("%q: Fix All left diagnostics %+v on %q", tc.in, after, got)
		}
	}
	// Float literal glued into an unquoted path (`Orders.V2.5`) is not a valid namespace path.
	for _, d := range GetDiagnostics("ExecFunction(Orders.V2.5);\n", DefaultDiagnosticOptions()) {
		if d.Code == CodeExecFunctionMissingQuotes {
			t.Errorf("ExecFunction(Orders.V2.5) falsely emitted execfunction_missing_quotes: %+v", d)
		}
	}

	// 7. Spaced/commented first dot (`RunDS(Orders .GetPending);`, `RunDS(Orders /* c; .GetPending);`)
	// is not an adjacent unquoted namespace path (never execfunction_missing_quotes), and
	// multi-segment chains with undeclared root (`A.B.C.D := 5;`, `ExecFunction(A.B.C .D);`)
	// never get a colon quick fix even when an inner segment matches a declared variable.
	for _, nonAdj := range []string{
		"RunDS(Orders .GetPending);\n",
		"RunDS(Orders /* c; .GetPending);\n",
		"RunDS(Orders\n.GetPending);\n",
	} {
		for _, d := range GetDiagnostics(nonAdj, DefaultDiagnosticOptions()) {
			if d.Code == CodeExecFunctionMissingQuotes {
				t.Errorf("%q: non-adjacent dot falsely emitted execfunction_missing_quotes: %+v", nonAdj, d)
			}
		}
	}
	for _, spaced := range []string{
		"ExecFunction(A.B /* c; .C);\n",
		"ExecFunction(A.B .C);\n",
		":DECLARE B;\nA.B.C.D := 5;\n",
		":DECLARE C;\nA.B.C.D := 5;\n",
		":DECLARE B;\nExecFunction(A.B.C .D);\n",
		":DECLARE C;\nExecFunction(A.B.C .D);\n",
	} {
		if got := applyFixAll(spaced); got != spaced {
			t.Errorf("%q: Fix All offered unsafe colon fix on undeclared root chain: %q", spaced, got)
		}
	}
	// Logical-word-prefixed multi-segment chains (`OR.x.r.s`, `NOT.x.r.s`, `AND.x.r.s`,
	// `OR.Base.r.s`, `OR.x.Me.s`, declared dotted `x.r.s`) validate ONLY the root `x`
	// after the logical word — never an inner segment `r`/`Me` — so Fix All fixes only
	// `OR.`/`NOT.`/`AND.` and never emits `:s` or `:t`.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{":DECLARE x.r.s, r, b;\nb := .T.;\n:IF b OR.x.r.s;\n:ENDIF;\n", ":IF b .OR. x.r.s;"},
		{":DECLARE x, x.r.s, b;\nb := .T.;\n:IF b OR.x.r.s;\n:ENDIF;\n", ":IF b .OR. x.r.s;"},
		{":DECLARE r;\nx.r.s := .T.;\n:IF NOT.x.r.s;\n:ENDIF;\n", ":IF .NOT. x.r.s;"},
		{":DECLARE b, r;\nb := .T.;\n:IF b AND.x.r.s;\n:ENDIF;\n", ":IF b .AND. x.r.s;"},
		{":DECLARE b, r;\nb := .T.;\n:IF b OR.x.r.s.t;\n:ENDIF;\n", ":IF b .OR. x.r.s.t;"},
		{":DECLARE b, r;\nb := .T.;\n:IF b OR.Foo.r.s;\n:ENDIF;\n", ":IF b .OR. Foo.r.s;"},
		{":DECLARE b;\nb := .T.;\n:IF b OR.x.Me.s;\n:ENDIF;\n", ":IF b .OR. x.Me.s;"},
	} {
		got := applyFixAll(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("logical-word chain %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		if strings.Contains(got, ":r") || strings.Contains(got, ":s") || strings.Contains(got, ":t") {
			t.Errorf("logical-word chain %q corrupted inner segment with colon:\n%s", tc.in, got)
		}
	}
	// Logical-word-prefixed chains glued on either side (`o.p.OR.x.r.s`, `o.p.OR.x.y`,
	// `o.p.OR.request.x`, `b OR.o.p.q.AND.c`) must still recognize declared dotted
	// variables and never rewrite them to colon access across individual fixes or
	// multi-pass Fix All.
	applyFixAllConverge := func(src string) string {
		cur := src
		for range 4 {
			next := applyFixAll(cur)
			if next == cur {
				break
			}
			cur = next
		}
		return cur
	}
	for _, tc := range []struct {
		in      string
		want    string
		forbids []string
	}{
		{
			in:      ":DECLARE o, x, x.r.s;\no := CreateUdObject();\nx := CreateUdObject();\n:IF o.p.OR.x.r.s;\n:ENDIF;\n",
			want:    ":IF o:p .OR. x.r.s;",
			forbids: []string{"x:r", "r:s"},
		},
		{
			in:      ":DECLARE o, x, x.y;\no := CreateUdObject();\nx := CreateUdObject();\n:IF o.p.OR.x.y;\n:ENDIF;\n",
			want:    ":IF o:p .OR. x.y;",
			forbids: []string{"x:y"},
		},
		{
			in:      ":DECLARE o, request.x;\no := CreateUdObject();\n:IF o.p.OR.request.x;\n:ENDIF;\n",
			want:    ":IF o:p .OR. request.x;",
			forbids: []string{"request:x"},
		},
		{
			in:      ":DECLARE b, o, o.p.q, c;\nb := .F.;\no := CreateUdObject();\nc := .T.;\n:IF b OR.o.p.q.AND.c;\n:ENDIF;\n",
			want:    ":IF b .OR. o.p.q .AND. c;",
			forbids: []string{"o:p", "p:q"},
		},
		{
			in:      ":DECLARE b, o, o.p.q.r, c;\nb := .F.;\no := CreateUdObject();\nc := .T.;\n:IF b OR.o.p.q.r.AND.c;\n:ENDIF;\n",
			want:    ":IF b .OR. o.p.q.r .AND. c;",
			forbids: []string{"o:p", "p:q", "q:r"},
		},
		{
			in:      ":DECLARE o, o.p.q.r, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.r.AND.c;\n:ENDIF;\n",
			want:    ":IF o.p.q.r .AND. c;",
			forbids: []string{"o:p", "p:q", "q:r"},
		},
		{
			in:      ":DECLARE o, o.p.q.r, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.r.OR.c;\n:ENDIF;\n",
			want:    ":IF o.p.q.r .OR. c;",
			forbids: []string{"o:p", "p:q", "q:r"},
		},
		{
			in:      ":DECLARE o, x1.q;\no := CreateUdObject();\n:IF o.p.OR.x1.q;\n:ENDIF;\n",
			want:    ":IF o:p .OR. x1.q;",
			forbids: []string{"x1:q"},
		},
	} {
		// Individual quick fixes must never insert any forbidden colon.
		diags := GetDiagnostics(tc.in, DefaultDiagnosticOptions())
		for _, a := range GetCodeActions(tc.in, nil, nil, nil, diags, wholeText(tc.in), CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false) {
			if strings.HasPrefix(a.Title, "Suppress") {
				continue
			}
			out := applyProviderEdits(t, tc.in, a.Edits)
			for _, bad := range tc.forbids {
				if strings.Contains(out, bad) {
					t.Errorf("quick fix %q on %q corrupted declared dotted variable (%q):\n%s", a.Title, tc.in, bad, out)
				}
			}
		}
		// Multi-pass Fix All must converge cleanly to expected valid SSL.
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("multi-pass Fix All on %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("multi-pass Fix All on %q corrupted declared dotted variable (%q):\n%s", tc.in, bad, got)
			}
		}
		if after := GetDiagnostics(got, DefaultDiagnosticOptions()); len(after) != 0 {
			for _, d := range after {
				if d.Severity == SeverityError || d.Code == CodeDotPropertyAccess {
					t.Errorf("multi-pass Fix All on %q left error %+v on:\n%s", tc.in, d, got)
				}
			}
		}
	}
	// Glued logical words with digit-split or spaced right-hand operands (`o.p.OR.x1.q`,
	// `o.p.OR.x1_a.q`, `o.p.AND.x1.r.s`, `o.p.OR.x .y`, `o.p.OR.x\n.y`) must never walk
	// across OR/AND into the left-hand bound receiver `o` and corrupt an undeclared RHS.
	for _, tc := range []struct {
		in      string
		want    string
		forbids []string
	}{
		{
			in:      ":DECLARE o;\no := CreateUdObject();\nx1.q := .T.;\n:IF o.p.OR.x1.q;\n:ENDIF;\n",
			want:    ":IF o:p .OR. x1.q;",
			forbids: []string{"x1:q"},
		},
		{
			in:      ":DECLARE o;\no := CreateUdObject();\nx1_a.q := .T.;\n:IF o.p.OR.x1_a.q;\n:ENDIF;\n",
			want:    ":IF o:p .OR. x1_a.q;",
			forbids: []string{"x1_a:q"},
		},
		{
			in:      ":DECLARE o;\no := CreateUdObject();\n:IF o.p.AND.x1.r.s;\n:ENDIF;\n",
			want:    ":IF o:p .AND. x1.r.s;",
			forbids: []string{"x1:r", "r:s"},
		},
		{
			in:      ":DECLARE o;\no := CreateUdObject();\n:IF o.p.OR.x .y;\n:ENDIF;\n",
			want:    ":IF o:p .OR. x .y;",
			forbids: []string{":y"},
		},
		{
			in:      ":DECLARE o;\no := CreateUdObject();\n:IF o.p.OR.x\n.y;\n:ENDIF;\n",
			want:    ":IF o:p .OR. x\n.y;",
			forbids: []string{":y"},
		},
	} {
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("glued logical RHS %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("glued logical RHS %q crossed operator into left receiver (%q):\n%s", tc.in, bad, got)
			}
		}
	}
	// When `x1` or `o` IS declared (and `o.p.q.r` is NOT declared), multi-pass Fix All fixes both sides cleanly.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{
			in:   ":DECLARE o, x1;\no := CreateUdObject();\nx1 := CreateUdObject();\n:IF o.p.OR.x1.q;\n:ENDIF;\n",
			want: ":IF o:p .OR. x1:q;",
		},
		{
			in:   ":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.r.AND.c;\n:ENDIF;\n",
			want: ":IF o:p:q:r .AND. c;",
		},
	} {
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("bound glued logical %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("bound glued logical %q left error %+v on:\n%s", tc.in, d, got)
			}
		}
	}
	// Missing-closing-dot logical operators after multi-segment dotted chains
	// (`o.p.AND c`, `o.p.OR c`, `o.p.q.AND c`, `o.p.q.r.AND c`, `b OR.o.p.q.AND c`)
	// must never rewrite `.AND`/`.OR` into `:AND`/`:OR`, never corrupt declared dotted
	// variables, and never add a new unexpected_token error under Fix All.
	for _, tc := range []struct {
		in      string
		want    string
		forbids []string
	}{
		{
			in:      ":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.AND c;\n:ENDIF;\n",
			want:    ":IF o:p.AND c;",
			forbids: []string{":AND"},
		},
		{
			in:      ":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.OR c;\n:ENDIF;\n",
			want:    ":IF o:p.OR c;",
			forbids: []string{":OR"},
		},
		{
			in:      ":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.r.AND c;\n:ENDIF;\n",
			want:    ":IF o:p:q:r.AND c;",
			forbids: []string{":AND"},
		},
		{
			in:      ":DECLARE o, o.p, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.AND c;\n:ENDIF;\n",
			want:    ":IF o.p.AND c;",
			forbids: []string{"o:p", ":AND"},
		},
		{
			in:      ":DECLARE o, o.p.q, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.AND c;\n:ENDIF;\n",
			want:    ":IF o.p.q.AND c;",
			forbids: []string{"o:p", "p:q", ":AND"},
		},
		{
			in:      ":DECLARE o, o.p.q.r, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.r.AND c;\n:ENDIF;\n",
			want:    ":IF o.p.q.r.AND c;",
			forbids: []string{"o:p", "p:q", "q:r", ":AND"},
		},
		{
			in:      ":DECLARE b, o, o.p.q, c;\nb := .F.;\no := CreateUdObject();\nc := .T.;\n:IF b OR.o.p.q.AND c;\n:ENDIF;\n",
			want:    ":IF b .OR. o.p.q.AND c;",
			forbids: []string{"o:p", "p:q", ":AND"},
		},
		{
			in:      ":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.NOT c;\n:ENDIF;\n",
			want:    ":IF o:p.NOT c;",
			forbids: []string{"..NOT.", ":NOT"},
		},
		{
			in:      ":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.r.NOT c;\n:ENDIF;\n",
			want:    ":IF o:p:q:r.NOT c;",
			forbids: []string{"..NOT.", ":NOT"},
		},
		{
			in:      ":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.NOT(c);\n:ENDIF;\n",
			want:    ":IF o:p.NOT(c);",
			forbids: []string{"..NOT.", ":NOT"},
		},
		{
			in:      ":DECLARE o, o.p, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.NOT c;\n:ENDIF;\n",
			want:    ":IF o.p.NOT c;",
			forbids: []string{"o:p", "..NOT.", ":NOT"},
		},
		{
			in:      ":DECLARE r, r.s, c;\nr := CreateUdObject();\nc := .T.;\n:IF .NOT.r.s.OR c;\n:ENDIF;\n",
			want:    ":IF .NOT.r.s.OR c;",
			forbids: []string{"r:s", ":OR"},
		},
		{
			in:      ":DECLARE b, r, r.s, c;\nb := .T.;\nr := CreateUdObject();\nc := .T.;\n:IF b .AND.r.s.OR c;\n:ENDIF;\n",
			want:    ":IF b .AND.r.s.OR c;",
			forbids: []string{"r:s", ":OR"},
		},
		{
			in:      ":DECLARE o, o.p.q, r, r.s, c;\no := CreateUdObject();\nr := CreateUdObject();\nc := .T.;\n:IF o.p.q.AND.r.s.OR c;\n:ENDIF;\n",
			want:    ":IF o.p.q.AND.r.s.OR c;",
			forbids: []string{"o:p", "p:q", "r:s", ":OR"},
		},
		{
			in:      ":DECLARE b, c;\nb := .F.;\nc := .T.;\n:IF b OR.Request.AND c;\n:ENDIF;\n",
			want:    ":IF b .OR. Request.AND c;",
			forbids: []string{"Request:AND"},
		},
		{
			in:      ":CLASS MyCls;\n:PROCEDURE Run;\n\t:DECLARE b, c;\n\tb := .F.;\n\tc := .T.;\n\t:IF b OR.Me.AND c;\n\t:ENDIF;\n:ENDPROC;\n",
			want:    ":IF b .OR. Me.AND c;",
			forbids: []string{"Me:AND"},
		},
		{
			in:      ":DECLARE b, c;\nb := .F.;\nc := .T.;\no := CreateUdObject();\n:IF b OR.o.AND c;\n:ENDIF;\n",
			want:    ":IF b .OR. o.AND c;",
			forbids: []string{"o:AND"},
		},
		{
			in:      ":DECLARE c;\nc := .T.;\no := CreateUdObject();\n:IF NOT.o.OR c;\n:ENDIF;\n",
			want:    ":IF .NOT. o.OR c;",
			forbids: []string{"o:OR"},
		},
	} {
		beforeDiags := GetDiagnostics(tc.in, DefaultDiagnosticOptions())
		beforeUnexpected := 0
		for _, d := range beforeDiags {
			if d.Code == CodeUnexpectedToken {
				beforeUnexpected++
			}
			if d.Code == CodeBareLogicalOperator {
				t.Errorf("unclosed logical op %q falsely emitted bare_logical_operator: %+v", tc.in, beforeDiags)
			}
		}
		if beforeUnexpected == 0 {
			t.Errorf("unclosed logical op %q: expected unexpected_token before fix, got %+v", tc.in, beforeDiags)
		}
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("unclosed logical op %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("unclosed logical op %q emitted forbidden %q:\n%s", tc.in, bad, got)
			}
		}
		afterUnexpected := 0
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Code == CodeUnexpectedToken {
				afterUnexpected++
			}
			if d.Code == CodeDotPropertyAccess || d.Code == CodeUnknownToken || d.Code == CodeBareLogicalOperator {
				t.Errorf("unclosed logical op %q left %s after Fix All: %+v\n%s", tc.in, d.Code, d, got)
			}
		}
		if afterUnexpected > beforeUnexpected {
			t.Errorf("unclosed logical op %q increased unexpected_token count (%d -> %d):\n%s", tc.in, beforeUnexpected, afterUnexpected, got)
		}
	}
	// Glued `.AND.` after ambient/assigned-only receiver in `OR.<recv>.AND.c`
	// must never turn `.AND.` into `: .AND.`, and `b .AND.r.s.OR.c` must keep
	// declared dotted variable `r.s` intact.
	for _, tc := range []struct {
		in      string
		want    string
		forbids []string
	}{
		{
			in:      "/* Endpoint: /api;\n:DECLARE b, c;\nb := .F.;\nc := .T.;\n:IF b OR.Request.AND.c;\n:ENDIF;\n",
			want:    ":IF b .OR. Request .AND. c;",
			forbids: []string{"Request:"},
		},
		{
			in:      ":CLASS Box;\n:PROCEDURE Run;\n:DECLARE b, c;\nb := .F.;\nc := .T.;\n:IF b OR.Me.AND.c;\n:ENDIF;\n:ENDPROC;\n",
			want:    ":IF b .OR. Me .AND. c;",
			forbids: []string{"Me:"},
		},
		{
			in:      ":DECLARE b, c;\nb := .F.;\nc := .T.;\no := CreateUdObject();\n:IF b OR.o.AND.c;\n:ENDIF;\n",
			want:    ":IF b .OR. o .AND. c;",
			forbids: []string{"o:"},
		},
		{
			in:      ":DECLARE b, r, r.s, c;\nb := .T.;\nr := CreateUdObject();\nc := .T.;\n:IF b .AND.r.s.OR.c;\n:ENDIF;\n",
			want:    ":IF b .AND.r.s .OR. c;",
			forbids: []string{"r:s"},
		},
	} {
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("glued ambient/dotted %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("glued ambient/dotted %q emitted forbidden %q:\n%s", tc.in, bad, got)
			}
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("glued ambient/dotted %q left error %+v on:\n%s", tc.in, d, got)
			}
		}
	}
	// Declared dotted variables ending in AND/OR/NOT used with `+`, `[1]`, `++`,
	// or declared with inline comments (`:DECLARE o.AND /* note; ;`), are valid
	// runnable SSL and must produce zero errors and zero Fix All edits.
	for _, validDotted := range []string{
		":DECLARE o.p.AND, x;\no.p.AND := 1;\nx := o.p.AND + 1;\n",
		":DECLARE o, o.p.AND, x;\no := CreateUdObject();\no.p.AND := 1;\nx := o.p.AND + 1;\n",
		":DECLARE o, o.p.AND, x;\no := CreateUdObject();\no.p.AND := {1};\nx := o.p.AND[1];\n",
		":DECLARE o, o.p.AND;\no := CreateUdObject();\no.p.AND := 1;\no.p.AND++;\n",
		":DECLARE o, o.AND, x;\no := CreateUdObject();\no.AND := 1;\nx := o.AND + 1;\n",
		":DECLARE o, o.p.NOT, x;\no := CreateUdObject();\no.p.NOT := 1;\nx := o.p.NOT + 1;\n",
		":DECLARE o, o.p.AND /* note; , x;\no := CreateUdObject();\no.p.AND := 1;\nx := o.p.AND + 1;\n",
		":DECLARE o.AND /* note; ;\no.AND := 1;\n",
		":PARAMETERS o.AND /* note; ;\n:DECLARE x;\nx := o.AND + 1;\n",
		":PUBLIC o.AND /* note; ;\no.AND := 1;\n",
	} {
		for _, d := range GetDiagnostics(validDotted, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("declared dotted op-named var %q emitted error %+v", validDotted, d)
			}
		}
		if got := applyFixAllConverge(validDotted); got != validDotted {
			t.Errorf("declared dotted op-named var %q was mutated by Fix All to:\n%s", validDotted, got)
		}
	}
	// Declared dotted variables ending in AND/OR/NOT or containing parity-shifted
	// `.t.`/`.f.` after glued logical words must never be corrupted by Fix All.
	for _, tc := range []struct {
		in      string
		want    string
		forbids []string
	}{
		{
			in:      ":DECLARE b, o, o.p.AND;\nb := .F.;\no := CreateUdObject();\no.p.AND := 1;\n:IF b OR.o.p.AND + 1 == 2;\n:ENDIF;\n",
			want:    ":IF b .OR. o.p.AND + 1 == 2;",
			forbids: []string{"o:p"},
		},
		{
			in:      ":DECLARE b, o, o.p.NOT;\nb := .F.;\no := CreateUdObject();\no.p.NOT := 1;\n:IF b OR.o.p.NOT + 1 == 2;\n:ENDIF;\n",
			want:    ":IF b .OR. o.p.NOT + 1 == 2;",
			forbids: []string{"o:p"},
		},
		{
			in:      ":DECLARE b, o, o.p.q.AND;\nb := .F.;\no := CreateUdObject();\no.p.q.AND := 1;\n:IF b OR.o.p.q.AND + 1 == 2;\n:ENDIF;\n",
			want:    ":IF b .OR. o.p.q.AND + 1 == 2;",
			forbids: []string{"o:p", "p:q"},
		},
		{
			in:      ":DECLARE o, o.p.AND;\no := CreateUdObject();\no.p.AND := 1;\n:IF NOT.o.p.AND + 1 == 2;\n:ENDIF;\n",
			want:    ":IF .NOT. (o.p.AND + 1 == 2);",
			forbids: []string{"o:p"},
		},
		{
			in:      ":DECLARE o, o.p.AND;\no := CreateUdObject();\no.p.AND := 1;\n:IF o.x.OR.o.p.AND + 1 == 2;\n:ENDIF;\n",
			want:    ":IF o:x .OR. o.p.AND + 1 == 2;",
			forbids: []string{"o:p"},
		},
		{
			in:      ":DECLARE b, o, o.p.AND;\nb := .F.;\no := CreateUdObject();\no.p.AND := {1};\n:IF b OR.o.p.AND[1];\n:ENDIF;\n",
			want:    ":IF b .OR. o.p.AND[1];",
			forbids: []string{"o:p"},
		},
		{
			in:      ":DECLARE b, o, o.p.AND;\nb := .F.;\no := CreateUdObject();\no.p.AND := 1;\n:IF b OR.o.p.AND++ > 0;\n:ENDIF;\n",
			want:    ":IF b .OR. o.p.AND++ > 0;",
			forbids: []string{"o:p"},
		},
		{
			in:      ":DECLARE b, r, r.s.t.u;\nb := .F.;\nr := CreateUdObject();\nr.s.t.u := .T.;\n:IF b OR.r.s.t.u;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.t.u;",
			forbids: []string{"r:s"},
		},
		{
			in:      ":DECLARE b, r, r.s.t.u, c;\nb := .F.;\nr := CreateUdObject();\nr.s.t.u := .T.;\nc := .T.;\n:IF b OR.r.s.t.u.AND.c;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.t.u .AND. c;",
			forbids: []string{"r:s"},
		},
		{
			in:      ":DECLARE b, r;\nb := .F.;\nr := CreateUdObject();\n:IF b OR.r.s.t.u;\n:ENDIF;\n",
			want:    ":IF b .OR. r:s:t:u;",
			forbids: []string{"r:s.t"},
		},
		{
			in:      ":DECLARE b, r, r.s.t.u.v, u;\nb := .F.;\nr := CreateUdObject();\nr.s.t.u.v := .T.;\nu := CreateUdObject();\n:IF b OR.r.s.t.u.v;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.t.u.v;",
			forbids: []string{"r:s", "u:v"},
		},
		{
			in:      ":DECLARE o, r, r.s.t.u.v, u;\no := CreateUdObject();\nr := CreateUdObject();\nr.s.t.u.v := .T.;\nu := CreateUdObject();\n:IF o.p.AND.r.s.t.u.v;\n:ENDIF;\n",
			want:    ":IF o:p .AND. r.s.t.u.v;",
			forbids: []string{"r:s", "u:v"},
		},
		{
			in:      ":DECLARE b, r, r.s.f.u.v, u;\nb := .F.;\nr := CreateUdObject();\nr.s.f.u.v := .T.;\nu := CreateUdObject();\n:IF b OR.r.s.f.u.v;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.f.u.v;",
			forbids: []string{"r:s", "u:v"},
		},
		{
			in:      ":DECLARE b, r, r.s.t.u.v.w, u;\nb := .F.;\nr := CreateUdObject();\nr.s.t.u.v.w := .T.;\nu := CreateUdObject();\n:IF b OR.r.s.t.u.v.w;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.t.u.v.w;",
			forbids: []string{"r:s", "u:v", "v:w"},
		},
		{
			in:      ":DECLARE b, r, r.s.t.Request.v;\nb := .F.;\nr := CreateUdObject();\nr.s.t.Request.v := .T.;\n:IF b OR.r.s.t.Request.v;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.t.Request.v;",
			forbids: []string{"r:s", "Request:v"},
		},
		{
			in:      ":DECLARE b, t, t.u.v, u;\nb := .F.;\nt := CreateUdObject();\nt.u.v := .T.;\nu := CreateUdObject();\n:IF b OR.t.u.v;\n:ENDIF;\n",
			want:    ":IF b .OR. t.u.v;",
			forbids: []string{"..", "u:v"},
		},
		{
			in:      ":DECLARE b, f, f.u.v, u;\nb := .F.;\nf := CreateUdObject();\nf.u.v := .T.;\nu := CreateUdObject();\n:IF b OR.f.u.v;\n:ENDIF;\n",
			want:    ":IF b .OR. f.u.v;",
			forbids: []string{"..", "u:v"},
		},
		{
			in:      ":DECLARE b, t, t.u.v, u;\nb := .F.;\nt := CreateUdObject();\nt.u.v := .T.;\nu := CreateUdObject();\n:IF b AND.t.u.v;\n:ENDIF;\n",
			want:    ":IF b .AND. t.u.v;",
			forbids: []string{"..", "u:v"},
		},
		{
			in:      ":DECLARE t, t.u.v, u;\nt := CreateUdObject();\nt.u.v := .T.;\nu := CreateUdObject();\n:IF NOT.t.u.v;\n:ENDIF;\n",
			want:    ":IF .NOT. t.u.v;",
			forbids: []string{"..", "u:v"},
		},
		{
			in:      ":DECLARE b, t;\nb := .F.;\nt := CreateUdObject();\n:IF b OR.t.u.v;\n:ENDIF;\n",
			want:    ":IF b .OR. t:u:v;",
			forbids: []string{".."},
		},
		{
			in:      ":DECLARE b, r, r.s.t.u.v, u, c;\nb := .F.;\nr := CreateUdObject();\nr.s.t.u.v := .T.;\nu := CreateUdObject();\nc := .T.;\n:IF b OR.r.s.t.u.v.AND.c;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.t.u.v .AND. c;",
			forbids: []string{"r:s", "u:v"},
		},
		{
			in:      ":DECLARE b, r;\nb := .F.;\nr := CreateUdObject();\n:IF b OR.r.s.t.u.v.w;\n:ENDIF;\n",
			want:    ":IF b .OR. r:s:t:u:v:w;",
			forbids: []string{"r:s.t"},
		},
	} {
		// Pass 1 (single Fix All pass) AND full convergence must never increase any SeverityError count (A13).
		beforeCounts := map[string]int{}
		for _, d := range GetDiagnostics(tc.in, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				beforeCounts[d.Code]++
			}
		}
		pass1 := applyFixAll(tc.in)
		pass1Counts := map[string]int{}
		for _, d := range GetDiagnostics(pass1, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				pass1Counts[d.Code]++
			}
		}
		for code, n := range pass1Counts {
			if n > beforeCounts[code] {
				t.Errorf("op-named/parity chain Pass 1 %q increased %s (%d -> %d):\n%s", tc.in, code, beforeCounts[code], n, pass1)
			}
		}
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("op-named/parity chain %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("op-named/parity chain %q emitted forbidden %q:\n%s", tc.in, bad, got)
			}
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("op-named/parity chain %q left error %+v on:\n%s", tc.in, d, got)
			}
		}
	}
	// Glued bare logical operator before `.t.OR c` or `.5e1` / `.7e2` must never emit `..` or add new errors.
	if src := ":DECLARE b, c;\nb := .F.;\nc := .T.;\n:IF b OR.t.OR c;\n:ENDIF;\n"; true {
		got := applyFixAllConverge(src)
		if !strings.Contains(got, ":IF b .OR. t.OR c;") || strings.Contains(got, "..") {
			t.Errorf("b OR.t.OR c got:\n%s", got)
		}
	}
	for _, gluedNumOp := range []string{
		":DECLARE b;\nb := .F.;\n:IF b OR.5e1;\n:ENDIF;\n",
		":DECLARE b;\nb := .F.;\n:IF b AND.5e1;\n:ENDIF;\n",
		":IF NOT.7e2;\n:ENDIF;\n",
	} {
		if got := applyFixAllConverge(gluedNumOp); got != gluedNumOp {
			t.Errorf("glued op before sci-num %q mutated to:\n%s", gluedNumOp, got)
		}
	}
	// Undeclared `r` with inner `u` declared in `b OR.r.s.t.u.v` must only fix `OR.` and never emit `u:v`.
	if src := ":DECLARE b, u;\nb := .F.;\nu := CreateUdObject();\n:IF b OR.r.s.t.u.v;\n:ENDIF;\n"; true {
		got := applyFixAllConverge(src)
		if !strings.Contains(got, ":IF b .OR. r.s.t.u.v;") || strings.Contains(got, "u:v") {
			t.Errorf("undeclared r + declared u parity chain got:\n%s", got)
		}
	}
	// Parity-shifted `.t.`/`.f.` before unclosed `.OR`/`.NOT` must report unexpected_token
	// BEFORE Fix All (zero A13 increase) and never emit `..OR.` or corrupt `r.s.t`.
	for _, tc := range []struct {
		in      string
		want    string
		forbids []string
	}{
		{
			in:      ":DECLARE o, r, r.s.t, c;\no := CreateUdObject();\nr := CreateUdObject();\nr.s.t := .T.;\nc := .T.;\n:IF o.p.AND.r.s.t.OR c;\n:ENDIF;\n",
			want:    ":IF o:p .AND. r.s.t.OR c;",
			forbids: []string{"r:s", "..OR."},
		},
		{
			in:      ":DECLARE b, r, r.s.t, c;\nb := .F.;\nr := CreateUdObject();\nr.s.t := .T.;\nc := .T.;\n:IF b OR.r.s.t.OR c;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.t.OR c;",
			forbids: []string{"r:s", "..OR."},
		},
		{
			in:      ":DECLARE b, r, c;\nb := .F.;\nr := CreateUdObject();\nc := .T.;\n:IF b OR.r.s.t.OR c;\n:ENDIF;\n",
			want:    ":IF b .OR. r:s:t.OR c;",
			forbids: []string{"..OR.", "r:s.t"},
		},
		{
			in:      ":DECLARE o, r, r.s.t, c;\no := CreateUdObject();\nr := CreateUdObject();\nr.s.t := .T.;\nc := .T.;\n:IF o.p.AND.r.s.t.NOT c;\n:ENDIF;\n",
			want:    ":IF o:p .AND. r.s.t.NOT c;",
			forbids: []string{"r:s", "..NOT."},
		},
		{
			in:      ":DECLARE b, r, r.s.t.u, c;\nb := .F.;\nr := CreateUdObject();\nr.s.t.u := .T.;\nc := .T.;\n:IF b OR.r.s.t.u.OR c;\n:ENDIF;\n",
			want:    ":IF b .OR. r.s.t.u.OR c;",
			forbids: []string{"r:s", "..OR."},
		},
	} {
		beforeUnexpected := 0
		for _, d := range GetDiagnostics(tc.in, DefaultDiagnosticOptions()) {
			if d.Code == CodeUnexpectedToken {
				beforeUnexpected++
			}
		}
		if beforeUnexpected == 0 {
			t.Errorf("parity unclosed op %q: expected unexpected_token before fix", tc.in)
		}
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("parity unclosed op %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("parity unclosed op %q emitted forbidden %q:\n%s", tc.in, bad, got)
			}
		}
		afterUnexpected := 0
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Code == CodeUnexpectedToken {
				afterUnexpected++
			}
			if d.Code == CodeDotPropertyAccess || d.Code == CodeBareLogicalOperator || d.Code == CodeUnknownToken {
				t.Errorf("parity unclosed op %q left %s after Fix All:\n%s", tc.in, d.Code, got)
			}
		}
		if afterUnexpected > beforeUnexpected {
			t.Errorf("parity unclosed op %q increased unexpected_token (%d -> %d):\n%s", tc.in, beforeUnexpected, afterUnexpected, got)
		}
	}
	// Glued infix `.NOT.` after an operand (`o.p.NOT.c`, `o.p.q.NOT.c`, `o.p.q.r.NOT.c`,
	// `NOT.o.NOT.c`, `NOT.o.p.NOT.c`, `b OR.r.s.t.NOT.c`) must NOT rewrite into invalid
	// binary `.NOT.` or add a new unexpected_token / glued_logical_operator (A13),
	// while valid unary prefix forms (`NOT.c`, `b OR NOT.c`, `b .AND. NOT.c`) still fix cleanly.
	for _, infixNot := range []string{
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q.r.NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF NOT.o.NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF NOT.o.p.NOT.c;\n:ENDIF;\n",
		":DECLARE b, r, r.s.t, c;\nb := .F.;\nr := CreateUdObject();\nr.s.t := .T.;\nc := .T.;\n:IF b OR.r.s.t.NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p:q.NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p[1].NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p().NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p.q NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p NOT c;\n:ENDIF;\n",
	} {
		beforeCounts := map[string]int{}
		for _, d := range GetDiagnostics(infixNot, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				beforeCounts[d.Code]++
			}
		}
		got := applyFixAllConverge(infixNot)
		if strings.Contains(got, " .NOT. c") {
			t.Errorf("infix NOT %q was rewritten to invalid binary .NOT.:\n%s", infixNot, got)
		}
		afterCounts := map[string]int{}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				afterCounts[d.Code]++
			}
		}
		for code, n := range afterCounts {
			if n > beforeCounts[code] {
				t.Errorf("infix NOT %q increased %s (%d -> %d):\n%s", infixNot, code, beforeCounts[code], n, got)
			}
		}
	}
	for _, tc := range []struct {
		in   string
		want string
	}{
		{":DECLARE c;\nc := .T.;\n:IF NOT.c;\n:ENDIF;\n", ":IF .NOT. c;"},
		{":DECLARE b, c;\nb := .F.;\nc := .T.;\n:IF b OR NOT.c;\n:ENDIF;\n", ":IF b .OR. .NOT. c;"},
		{":DECLARE b, c;\nb := .F.;\nc := .T.;\n:IF b .AND. NOT.c;\n:ENDIF;\n", ":IF b .AND. .NOT. c;"},
	} {
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("valid prefix NOT %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("valid prefix NOT %q left error %+v:\n%s", tc.in, d, got)
			}
		}
	}
	// Genuine property named `and` (not opening an operand) still fixes both dots cleanly.
	if got := applyFixAll(":DECLARE o, x;\no := CreateUdObject();\nx := o.p.and;\n"); !strings.Contains(got, "x := o:p:and;") {
		t.Errorf("genuine o.p.and property did not fix cleanly: %q", got)
	}
	// Digit-suffixed dot members (`o.prop1.sub2` vs undeclared `A.B1.C`) preserve root check.
	if got := applyFixAll(":DECLARE o, x;\no := CreateUdObject();\nx := o.prop1.sub2;\n"); !strings.Contains(got, "o:prop1:sub2") {
		t.Errorf("o.prop1.sub2 did not fix cleanly: %q", got)
	}
	if src := "A.B1.C := 5;\n"; applyFixAll(src) != src {
		t.Errorf("undeclared A.B1.C was mutated by Fix All: %q", applyFixAll(src))
	}
	// Genuine bound/ambient logical-word chains and parenthesized/subscripted chains fix cleanly in one pass.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{":DECLARE o, x;\no := CreateUdObject();\nx := o.Name.Length.Value;\n", "o:Name:Length:Value"},
		{":DECLARE b;\nb := .F.;\n:IF b OR.Request.QueryString.Count;\n:ENDIF;\n", ":IF b .OR. Request:QueryString:Count;"},
		{":DECLARE o, a, x;\no := CreateUdObject();\na := {o};\nx := (o.a).Prop;\n", "(o:a):Prop"},
		{":DECLARE o, a, x;\no := CreateUdObject();\na := {o};\nx := a[o.i].Prop;\n", "a[o:i]:Prop"},
	} {
		got := applyFixAll(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("valid chain %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
	}

	// Colon-accessed members named OR/AND/NOT (`o:OR.c`, `o:AND.c`, `o:NOT.c`,
	// `o : OR.c`, `Me:OR.c`, `o:OR.p.q`, `o.p:AND.c`, `o.p:NOT.c`) are property
	// accesses, NOT bare logical operators — Fix All must emit `:c` and never
	// corrupt them into `.OR.` / `.AND.` / `.NOT.`.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{":DECLARE o, x;\no := CreateUdObject();\nx := o:OR.c;\n", "x := o:OR:c;"},
		{":DECLARE o, x;\no := CreateUdObject();\nx := o:AND.c;\n", "x := o:AND:c;"},
		{":DECLARE o, x;\no := CreateUdObject();\nx := o:NOT.c;\n", "x := o:NOT:c;"},
		{":DECLARE o, x;\no := CreateUdObject();\nx := o : OR.c;\n", "x := o : OR:c;"},
		{":CLASS MyCls;\n:PROCEDURE Run;\n\t:DECLARE x;\n\tx := Me:OR.c;\n:ENDPROC;\n", "x := Me:OR:c;"},
		{":DECLARE o, x;\no := CreateUdObject();\nx := o:OR.p.q;\n", "x := o:OR:p:q;"},
		{":DECLARE o;\no := CreateUdObject();\n:IF o.p:AND.c;\n:ENDIF;\n", ":IF o:p:AND:c;"},
		{":DECLARE o;\no := CreateUdObject();\n:IF o.p:NOT.c;\n:ENDIF;\n", ":IF o:p:NOT:c;"},
	} {
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("colon-accessed logical-word member %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("colon-accessed logical-word member %q left error %+v:\n%s", tc.in, d, got)
			}
		}
	}

	// Glued NOT before a comparison (`NOT.t.u.v == 1`, `NOT.f.u.v == 1`, `NOT.T. == b`,
	// `NOT.5e1 == 1`, `NOT.7e2 == 1`) must consume parity-shifted `.t.`/`.f.` cleanly,
	// preserve declared dotted variables, fix bound chains to colons, and refuse edits
	// that would expose scientific_notation errors (A13).
	for _, tc := range []struct {
		in      string
		want    string
		forbids []string
	}{
		{
			in:      ":DECLARE t, t.u.v, u;\nt := CreateUdObject();\nt.u.v := 1;\nu := CreateUdObject();\n:IF NOT.t.u.v == 1;\n:ENDIF;\n",
			want:    ":IF .NOT. (t.u.v == 1);",
			forbids: []string{"u:v", ".t."},
		},
		{
			in:      ":DECLARE t;\nt := CreateUdObject();\n:IF NOT.t.u.v == 1;\n:ENDIF;\n",
			want:    ":IF .NOT. (t:u:v == 1);",
			forbids: []string{"..NOT.", ".t."},
		},
		{
			in:      ":DECLARE f;\nf := CreateUdObject();\n:IF NOT.f.u.v == 1;\n:ENDIF;\n",
			want:    ":IF .NOT. (f:u:v == 1);",
			forbids: []string{"..NOT.", ".f."},
		},
		{
			in:   ":DECLARE b;\nb := .T.;\n:IF NOT.T. == b;\n:ENDIF;\n",
			want: ":IF .NOT. (.T. == b);",
		},
		{
			in:   ":DECLARE b, t, c;\nb := .F.;\nt := .T.;\nc := .T.;\n:IF b OR.t.OR.c;\n:ENDIF;\n",
			want: ":IF b .OR. t .OR. c;",
		},
		{
			in:   ":DECLARE b, c;\nb := .F.;\nc := .T.;\n:IF b OR.t.OR.c;\n:ENDIF;\n",
			want: ":IF b .OR. t .OR. c;",
		},
	} {
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("glued NOT comparison / parity chain %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("glued NOT comparison / parity chain %q emitted forbidden %q:\n%s", tc.in, bad, got)
			}
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("glued NOT comparison / parity chain %q left error %+v:\n%s", tc.in, d, got)
			}
		}
	}

	// Single quick fixes and Fix All must NEVER introduce a new SeverityError across
	// glued NOT + scientific literals, grouped/call/arithmetic infix NOT, fractional or
	// zero array indices, bare logical operators with non-logical left literals,
	// out-of-class Me/Base after OR., or downstream syntax errors (A13).
	for _, unsafe := range []string{
		":IF NOT.5e1 == 1;\n:ENDIF;\n",
		":IF NOT.7e2 == 1;\n:ENDIF;\n",
		":DECLARE b, t, c;\nb := .F.;\nt := .T.;\nc := .T.;\n:IF b OR.t.OR.c;\n:ENDIF;\n",
		":DECLARE b, r, r.s, c;\nb := .F.;\nr := CreateUdObject();\nr.s := .T.;\nc := .T.;\n:IF b OR.r.s.NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF (o.p).NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF ((o.p)).NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF (o.p:q).NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF (o.p) NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF (o.p) NOT c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF f(o.p).NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF (o.p + 1).NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF f(o.p, 1).NOT.c;\n:ENDIF;\n",
		":DECLARE o, c;\no := CreateUdObject();\nc := .T.;\n:IF o.p + 1 .NOT. c;\n:ENDIF;\n",
		":DECLARE o, a, c;\no := CreateUdObject();\na := {1};\nc := .T.;\n:IF a[o.p + 1].NOT.c;\n:ENDIF;\n",
		":DECLARE o, x;\no := CreateUdObject();\nx := o.a[1.5];\n",
		":DECLARE o, x;\no := CreateUdObject();\nx := o:p.a[1.5];\n",
		":DECLARE o, x;\no := CreateUdObject();\nx := GetArr(o.x)[1.5];\n",
		":DECLARE o, x;\no := CreateUdObject();\nx := o.a[1.0e-1];\n",
		":DECLARE o, x;\no := CreateUdObject();\nx := o.a[0];\n",
		":DECLARE b;\nb := .T.;\n:IF 1 OR b;\n:ENDIF;\n",
		":DECLARE b;\nb := .T.;\n:IF 0 AND b;\n:ENDIF;\n",
		":DECLARE x, b;\nb := .T.;\nx := 1 OR b;\n",
		":DECLARE b;\nb := .T.;\n:IF \"hi\" OR b;\n:ENDIF;\n",
		":DECLARE b;\nb := .T.;\n:IF 1 OR.b;\n:ENDIF;\n",
		":DECLARE b;\nb := .T.;\n:IF b OR.Me;\n:ENDIF;\n",
		":DECLARE b;\nb := .T.;\n:IF b OR.Base.r.s;\n:ENDIF;\n",
	} {
		diags := GetDiagnostics(unsafe, DefaultDiagnosticOptions())
		beforeErr := map[string]int{}
		for _, d := range diags {
			if d.Severity == SeverityError {
				beforeErr[d.Code]++
			}
		}
		actions := GetCodeActions(unsafe, nil, nil, nil, diags, wholeText(unsafe), CodeActionContext{}, false)
		for _, a := range actions {
			if len(a.Edits) == 0 || strings.HasPrefix(a.Title, "Suppress ") {
				continue
			}
			after := applyProviderEdits(t, unsafe, a.Edits)
			afterErr := map[string]int{}
			for _, d := range GetDiagnostics(after, DefaultDiagnosticOptions()) {
				if d.Severity == SeverityError {
					afterErr[d.Code]++
				}
			}
			for code, n := range afterErr {
				if n > beforeErr[code] {
					t.Errorf("action %q (%s) on %q increased %s (%d -> %d):\n%s", a.Title, a.Kind, unsafe, code, beforeErr[code], n, after)
				}
			}
		}
	}

	// Round 12 fixes:
	// 1. `NOT.<expr> <cmp> <rhs>` must parenthesize the comparison just like `NOT <expr> <cmp> <rhs>`
	//    so the fixed code never raises at runtime or triggers `parenthesize_negated_comparison`.
	// 2. `negatedComparisonEnd` must treat colon-accessed `:OR`/`:AND` members and declared
	//    `OR`/`AND` variables as operands (both LHS and RHS), never logical boundaries.
	// 3. Multi-operator glued binary chains (`b OR.o.p.q.AND.r.AND.c`, `o.p.AND.r.AND.s.AND.c`,
	//    `b OR.o.AND.r.AND.c`, `b OR.o.p.q.AND.c`) must space every glued binary operator cleanly
	//    in a single quick fix, while chained infix `.NOT.` (`b OR.o.p.q.AND.r.NOT.c`,
	//    `NOT.o.p.q.AND.r.NOT.c`, `b OR.o.p.q.AND.r.OR.s.NOT.c`) must never add `glued_logical_operator`.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{":DECLARE n;\nn := 1;\n:IF NOT.n == 1;\n:ENDIF;\n", ":IF .NOT. (n == 1);"},
		{":DECLARE s;\ns := \"x\";\n:IF NOT.s == \"x\";\n:ENDIF;\n", ":IF .NOT. (s == \"x\");"},
		{":DECLARE o;\no := CreateUdObject();\n:IF NOT.o.p == 1;\n:ENDIF;\n", ":IF .NOT. (o:p == 1);"},
		{":DECLARE o;\no := CreateUdObject();\n:IF NOT.o.p.q == 1;\n:ENDIF;\n", ":IF .NOT. (o:p:q == 1);"},
		{":DECLARE a;\na := {1};\n:IF NOT.a[1] == 1;\n:ENDIF;\n", ":IF .NOT. (a[1] == 1);"},
		{":IF NOT.Today() == 1;\n:ENDIF;\n", ":IF .NOT. (Today() == 1);"},
		{":DECLARE r;\nr := CreateUdObject();\n:IF NOT.r.s.t.u == 1;\n:ENDIF;\n", ":IF .NOT. (r:s:t:u == 1);"},
		{":DECLARE n;\nn := 1;\n:IF NOT.n < 2;\n:ENDIF;\n", ":IF .NOT. (n < 2);"},
		{":DECLARE s;\ns := \"a\";\n:IF NOT.s $ \"abc\";\n:ENDIF;\n", ":IF .NOT. (s $ \"abc\");"},
		{":DECLARE b, n;\nb := .T.;\nn := 1;\n:IF b .AND. NOT.n == 1;\n:ENDIF;\n", ":IF b .AND. .NOT. (n == 1);"},
		{":DECLARE b, n;\nb := .T.;\nn := 1;\n:IF b OR NOT.n == 1;\n:ENDIF;\n", ":IF b .OR. .NOT. (n == 1);"},
		{":DECLARE b, n;\nb := .T.;\nn := 1;\n:IF NOT.n == 1 AND b;\n:ENDIF;\n", ":IF .NOT. (n == 1) .AND. b;"},
		{":DECLARE b, n;\nb := .T.;\nn := 1;\n:IF NOT.n == 1 AND.b;\n:ENDIF;\n", ":IF .NOT. (n == 1) .AND. b;"},
		{":DECLARE o, b;\no := CreateUdObject();\nb := .T.;\n:IF NOT.o.p.q.AND.b == 1;\n:ENDIF;\n", ":IF .NOT. o:p:q .AND. b == 1;"},
		{":DECLARE o;\no := CreateUdObject();\n:IF NOT o:OR == 1;\n:ENDIF;\n", ":IF .NOT. (o:OR == 1);"},
		{":DECLARE o;\no := CreateUdObject();\n:IF NOT o:AND == 1;\n:ENDIF;\n", ":IF .NOT. (o:AND == 1);"},
		{":DECLARE o;\no := CreateUdObject();\n:IF NOT o:OR.c == 1;\n:ENDIF;\n", ":IF .NOT. (o:OR:c == 1);"},
		{":DECLARE t;\nt := CreateUdObject();\n:IF NOT.t.u.v:OR == 1;\n:ENDIF;\n", ":IF .NOT. (t:u:v:OR == 1);"},
		{":DECLARE OR;\nOR := 1;\n:IF NOT OR == 1;\n:ENDIF;\n", ":IF .NOT. (OR == 1);"},
		{":DECLARE o;\no := CreateUdObject();\n:IF NOT o:x == o:OR;\n:ENDIF;\n", ":IF .NOT. (o:x == o:OR);"},
		{":DECLARE o;\no := CreateUdObject();\n:IF NOT o:x == o:AND;\n:ENDIF;\n", ":IF .NOT. (o:x == o:AND);"},
		{":DECLARE t, o;\nt := CreateUdObject();\no := CreateUdObject();\n:IF NOT.t.u.v == o:OR;\n:ENDIF;\n", ":IF .NOT. (t:u:v == o:OR);"},
		{":DECLARE x, OR;\nx := 1;\nOR := 1;\n:IF NOT x == OR;\n:ENDIF;\n", ":IF .NOT. (x == OR);"},
		{":DECLARE x, AND;\nx := 1;\nAND := 1;\n:IF NOT x == AND;\n:ENDIF;\n", ":IF .NOT. (x == AND);"},
	} {
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("negated comparison fix %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, d := range GetDiagnostics(got, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError || d.Code == CodeParenthesizeNegatedComparison {
				t.Errorf("negated comparison fix %q left %+v:\n%s", tc.in, d, got)
			}
		}
	}

	// Single quick fixes on chained glued binary operators must space every glued
	// binary operator in one edit (no glued_logical_operator), and Fix All must converge cleanly.
	for _, tc := range []struct {
		in            string
		wantSingleSub string
		wantFixAllSub string
	}{
		{
			in:            ":DECLARE b, o, o.p.q, c;\nb := .F.;\no := CreateUdObject();\no.p.q := .T.;\nc := .T.;\n:IF b OR.o.p.q.AND.c;\n:ENDIF;\n",
			wantSingleSub: ":IF b .OR. o.p.q .AND. c;",
			wantFixAllSub: ":IF b .OR. o.p.q .AND. c;",
		},
		{
			in:            ":DECLARE b, o, r, c;\nb := .F.;\no := CreateUdObject();\nr := CreateUdObject();\nc := .T.;\n:IF b OR.o.p.q.AND.r.AND.c;\n:ENDIF;\n",
			wantSingleSub: ":IF b .OR. o:p.q .AND. r .AND. c;",
			wantFixAllSub: ":IF b .OR. o:p:q .AND. r .AND. c;",
		},
		{
			in:            ":DECLARE b, o, r, c;\nb := .F.;\no := CreateUdObject();\nr := CreateUdObject();\nc := .T.;\n:IF b OR.o.p.q.AND.r.OR.c;\n:ENDIF;\n",
			wantSingleSub: ":IF b .OR. o:p.q .AND. r .OR. c;",
			wantFixAllSub: ":IF b .OR. o:p:q .AND. r .OR. c;",
		},
		{
			in:            ":DECLARE o, r, s, c;\no := CreateUdObject();\nr := CreateUdObject();\ns := CreateUdObject();\nc := .T.;\n:IF o.p.AND.r.AND.s.AND.c;\n:ENDIF;\n",
			wantSingleSub: ":IF o.p .AND. r .AND. s .AND. c;",
			wantFixAllSub: ":IF o:p .AND. r .AND. s .AND. c;",
		},
		{
			in:            ":DECLARE b, r, c;\nb := .F.;\nr := CreateUdObject();\nc := .T.;\n:IF b OR.r.s.t.AND.r.AND.c;\n:ENDIF;\n",
			wantSingleSub: ":IF b .OR. r:s:t .AND. r .AND. c;",
			wantFixAllSub: ":IF b .OR. r:s:t .AND. r .AND. c;",
		},
		{
			in:            ":DECLARE b, o, r, c;\nb := .F.;\no := CreateUdObject();\nr := CreateUdObject();\nc := .T.;\n:IF b OR.o.AND.r.AND.c;\n:ENDIF;\n",
			wantSingleSub: ":IF b .OR. o .AND. r .AND. c;",
			wantFixAllSub: ":IF b .OR. o .AND. r .AND. c;",
		},
		{
			in:            ":DECLARE o, r, c;\no := CreateUdObject();\nr := CreateUdObject();\nc := .T.;\n:IF NOT.o.p.q.AND.r.AND.c;\n:ENDIF;\n",
			wantSingleSub: ":IF .NOT. o:p.q .AND. r .AND. c;",
			wantFixAllSub: ":IF .NOT. o:p:q .AND. r .AND. c;",
		},
	} {
		diags := GetDiagnostics(tc.in, DefaultDiagnosticOptions())
		actions := GetCodeActions(tc.in, nil, nil, nil, diags, wholeText(tc.in), CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false)
		matchedSingle := false
		for _, a := range actions {
			if len(a.Edits) == 0 || strings.HasPrefix(a.Title, "Suppress ") {
				continue
			}
			after := applyProviderEdits(t, tc.in, a.Edits)
			if strings.Contains(after, tc.wantSingleSub) {
				matchedSingle = true
			}
			for _, d := range GetDiagnostics(after, DefaultDiagnosticOptions()) {
				if d.Code == CodeGluedLogicalOperator {
					t.Errorf("chained glued op single QF %q on %q added glued_logical_operator:\n%s", a.Title, tc.in, after)
				}
			}
		}
		if !matchedSingle {
			t.Errorf("chained glued op %q: no single quick fix produced %q (actions=%+v)", tc.in, tc.wantSingleSub, actions)
		}
		if got := applyFixAllConverge(tc.in); !strings.Contains(got, tc.wantFixAllSub) {
			t.Errorf("chained glued op Fix All %q:\n got: %q\nwant substring: %q", tc.in, got, tc.wantFixAllSub)
		}
	}

	// Chained glued operators ending in infix `.NOT.` and >64 KB scripts must NEVER
	// introduce any new SeverityError under single quick fixes or Fix All (A13).
	for _, unsafe := range []string{
		":DECLARE b, o, r, c;\nb := .F.;\no := CreateUdObject();\nr := CreateUdObject();\nc := .T.;\n:IF b OR.o.p.q.AND.r.NOT.c;\n:ENDIF;\n",
		":DECLARE o, r, c;\no := CreateUdObject();\nr := CreateUdObject();\nc := .T.;\n:IF NOT.o.p.q.AND.r.NOT.c;\n:ENDIF;\n",
		":DECLARE b, o, r, s, c;\nb := .F.;\no := CreateUdObject();\nr := CreateUdObject();\ns := CreateUdObject();\nc := .T.;\n:IF b OR.o.p.q.AND.r.OR.s.NOT.c;\n:ENDIF;\n",
		"/* " + strings.Repeat("x", 70000) + ";\n:DECLARE b, o, x;\nb := .T.;\no := CreateUdObject();\n:IF 1 OR b;\n:ENDIF;\nx := o.a[1.5];\n",
	} {
		diags := GetDiagnostics(unsafe, DefaultDiagnosticOptions())
		beforeErr := map[string]int{}
		for _, d := range diags {
			if d.Severity == SeverityError {
				beforeErr[d.Code]++
			}
		}
		actions := GetCodeActions(unsafe, nil, nil, nil, diags, wholeText(unsafe), CodeActionContext{}, false)
		for _, a := range actions {
			if len(a.Edits) == 0 || strings.HasPrefix(a.Title, "Suppress ") {
				continue
			}
			after := applyProviderEdits(t, unsafe, a.Edits)
			afterErr := map[string]int{}
			for _, d := range GetDiagnostics(after, DefaultDiagnosticOptions()) {
				if d.Severity == SeverityError {
					afterErr[d.Code]++
				}
			}
			for code, n := range afterErr {
				if n > beforeErr[code] {
					t.Errorf("unsafe Round 12 case action %q (%s) increased %s (%d -> %d)", a.Title, a.Kind, code, beforeErr[code], n)
				}
			}
		}
	}

	// Assigned-only dotted variables (`a.b := "Orders.Run";`) are valid SSL variables
	// literally named `a.b` — ExecFunction/RunDS/DoProc/CreateUdObject must NOT flag
	// them as `execfunction_missing_quotes` or quote them into literal strings.
	for _, src := range []string{
		"a.b := \"Orders.Run\";\nExecFunction(a.b);\n",
		"a.b := \"Orders.GetPending\";\nRunDS(a.b);\n",
		"a.b := \"Helper\";\nDoProc(a.b);\n",
		"a.b := \"Rules.MyCls\";\nCreateUdObject(a.b);\n",
		"a.b.c := \"Orders.Run\";\nExecFunction(a.b.c);\n",
		"a.b /* note; := \"Orders.Run\";\nExecFunction(a.b);\n",
		"a.b := \"Orders.Run\";\n:DECLARE fn;\nfn := {|| ExecFunction(a.b)};\n",
	} {
		for _, d := range GetDiagnostics(src, DefaultDiagnosticOptions()) {
			if d.Code == CodeExecFunctionMissingQuotes {
				t.Errorf("assigned dotted var %q falsely emitted execfunction_missing_quotes: %+v", src, d)
			}
		}
		if got := applyFixAllConverge(src); strings.Contains(got, `"a.b"`) || strings.Contains(got, `"a.b.c"`) {
			t.Errorf("assigned dotted var %q was quoted into a string literal:\n%s", src, got)
		}
	}

	// Round 13 fixes:
	// 1. Member assignments (`o:x := 1;`, `Me:Foo := 1;`, `o:Orders := 1;`) and `.ds`
	//    `:PARAMETERS` default expressions (`:PARAMETERS s := oFoo;`) must NOT bind
	//    identifiers as host variables in `namesBoundIn`.
	for _, tc := range []struct {
		isDS       bool
		in         string
		want       string
		wantDiag   string
		forbidSubs []string
	}{
		{
			in:         ":DECLARE o;\no := CreateUdObject();\no:x := 1;\nx.y := 5;\n",
			want:       "x.y := 5;",
			forbidSubs: []string{"x:y"},
		},
		{
			in:         ":DECLARE o;\no := CreateUdObject();\no : x := 1;\nx.y := 5;\n",
			want:       "x.y := 5;",
			forbidSubs: []string{"x:y"},
		},
		{
			in:         ":CLASS C;\n:DECLARE x;\n:PROCEDURE Run;\n\tMe:Foo := 1;\n\tFoo.Bar := 5;\n:ENDPROC;\n",
			want:       "Foo.Bar := 5;",
			forbidSubs: []string{"Foo:Bar"},
		},
		{
			in:         ":DECLARE o;\no := CreateUdObject();\no:Orders := 1;\nExecFunction(Orders.Run);\n",
			want:       `ExecFunction("Orders.Run");`,
			wantDiag:   CodeExecFunctionMissingQuotes,
			forbidSubs: []string{"Orders:Run"},
		},
		{
			in:         ":DECLARE o;\no := CreateUdObject();\no:Orders := 1;\nRunDS(Orders.GetPending);\n",
			want:       `RunDS("Orders.GetPending");`,
			wantDiag:   CodeExecFunctionMissingQuotes,
			forbidSubs: []string{"Orders:GetPending"},
		},
		{
			in:         ":DECLARE o;\no := CreateUdObject();\no:Rules := 1;\nCreateUdObject(Rules.DueRule);\n",
			want:       `CreateUdObject("Rules.DueRule");`,
			wantDiag:   CodeExecFunctionMissingQuotes,
			forbidSubs: []string{"Rules:DueRule"},
		},
		{
			in:         ":DECLARE o;\no := CreateUdObject();\no:Mod := 1;\nDoProc(Mod.Helper);\n",
			want:       `DoProc("Mod.Helper");`,
			wantDiag:   CodeExecFunctionMissingQuotes,
			forbidSubs: []string{"Mod:Helper"},
		},
		{
			isDS:       true,
			in:         ":PARAMETERS s := oFoo;\noFoo.Bar := 1;\n",
			want:       "oFoo.Bar := 1;",
			forbidSubs: []string{"oFoo:Bar"},
		},
		{
			isDS:       true,
			in:         ":PARAMETERS s := oFoo;\n:DECLARE n;\nn := ExecFunction(oFoo.Bar);\n",
			want:       `n := ExecFunction("oFoo.Bar");`,
			wantDiag:   CodeExecFunctionMissingQuotes,
			forbidSubs: []string{"oFoo:Bar"},
		},
		{
			isDS:       true,
			in:         ":PARAMETERS s := Today();\nToday.Year := 1;\n",
			want:       "Today.Year := 1;",
			forbidSubs: []string{"Today:Year"},
		},
		{
			isDS:       true,
			in:         ":PARAMETERS a := Func(oX, oY), b := oBar;\n:DECLARE r;\nr := b.Prop;\noX.Z := 1;\noY.Z := 1;\noBar.Z := 1;\n",
			want:       "r := b:Prop;",
			forbidSubs: []string{"oX:Z", "oY:Z", "oBar:Z"},
		},
	} {
		opts := DefaultDiagnosticOptions()
		opts.IsDataSourceFile = tc.isDS
		beforeDiags := GetDiagnostics(tc.in, opts)
		if tc.wantDiag != "" {
			found := false
			for _, d := range beforeDiags {
				if d.Code == tc.wantDiag {
					found = true
					break
				}
			}
			if !found {
				t.Errorf("namesBoundIn leak %q: expected diagnostic %s, got %+v", tc.in, tc.wantDiag, beforeDiags)
			}
		}
		cur := tc.in
		for range 3 {
			diags := GetDiagnostics(cur, opts)
			actions := GetCodeActions(cur, nil, nil, nil, diags, wholeText(cur), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, tc.isDS)
			if len(actions) == 0 || len(actions[0].Edits) == 0 {
				break
			}
			nxt := applyProviderEdits(t, cur, actions[0].Edits)
			if nxt == cur {
				break
			}
			cur = nxt
		}
		if !strings.Contains(cur, tc.want) {
			t.Errorf("namesBoundIn leak %q:\n got: %q\nwant substring: %q", tc.in, cur, tc.want)
		}
		for _, bad := range tc.forbidSubs {
			if strings.Contains(cur, bad) {
				t.Errorf("namesBoundIn leak %q emitted forbidden %q:\n%s", tc.in, bad, cur)
			}
		}
	}

	// 2. `:DECLARE OR/AND/NOT;` inside `:BEGININLINECODE` bodies must NOT leak into
	//    `isNegatedComparisonStopOp`, `logicalWordBefore`, or `notOperandStart` (D23).
	for _, tc := range []struct {
		in       string
		want     string
		wantDiag string
		forbids  []string
	}{
		{
			in:      ":BEGININLINECODE Q;\n:DECLARE OR;\n:ENDINLINECODE;\n:DECLARE n, b;\nn := 1;\nb := .T.;\n:IF NOT n == 1 OR b;\n:ENDIF;\n",
			want:    ":IF .NOT. (n == 1) .OR. b;",
			forbids: []string{"(n == 1 .OR. b)"},
		},
		{
			in:      ":BEGININLINECODE Q;\n:DECLARE OR;\n:ENDINLINECODE;\n:DECLARE n, b;\nn := 1;\nb := .T.;\n:IF NOT.n == 1 OR b;\n:ENDIF;\n",
			want:    ":IF .NOT. (n == 1) .OR. b;",
			forbids: []string{"(n == 1 .OR. b)"},
		},
		{
			in:      ":BEGININLINECODE Q;\n:DECLARE OR;\n:ENDINLINECODE;\n:DECLARE o, b;\no := CreateUdObject();\nb := .T.;\n:IF NOT.o.p == 1 OR b;\n:ENDIF;\n",
			want:    ":IF .NOT. (o:p == 1) .OR. b;",
			forbids: []string{"(o:p == 1 .OR. b)"},
		},
		{
			in:       ":BEGININLINECODE Q;\n:DECLARE NOT;\n:ENDINLINECODE;\n:DECLARE a;\na := 1;\n:IF NOT -a;\n:ENDIF;\n",
			want:     ":IF .NOT. -a;",
			wantDiag: CodeBareLogicalOperator,
		},
		{
			in:   ":BEGININLINECODE Q;\n:DECLARE OR, NOT;\n:ENDINLINECODE;\n:DECLARE b, c;\nb := .T.;\nc := .T.;\n:IF b OR.c;\n:ENDIF;\n:IF NOT.b;\n:ENDIF;\n",
			want: ":IF b .OR. c;\n:ENDIF;\n:IF .NOT. b;",
		},
	} {
		if tc.wantDiag != "" {
			found := false
			for _, d := range GetDiagnostics(tc.in, DefaultDiagnosticOptions()) {
				if d.Code == tc.wantDiag {
					found = true
					break
				}
			}
			if !found {
				t.Errorf("D23 inline declaration leak %q: expected %s", tc.in, tc.wantDiag)
			}
		}
		got := applyFixAllConverge(tc.in)
		if !strings.Contains(got, tc.want) {
			t.Errorf("D23 inline declaration leak %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("D23 inline declaration leak %q emitted forbidden %q:\n%s", tc.in, bad, got)
			}
		}
	}

	// 3. Digit/underscore-bearing dotted variables (`a.v2`, `a.sub_1`, `a.v2.c`, `:DECLARE a.v2;`)
	//    must be recorded by `dottedNameFromOpt` / `namesBoundIn` so they are never flagged as
	//    `execfunction_missing_quotes` or quoted into literal strings.
	for _, tc := range []struct {
		in           string
		wantClean    bool
		forbidQuotes string
	}{
		{in: "a.v2 := \"Orders.Run\";\nExecFunction(a.v2);\n", forbidQuotes: `"a.v2"`},
		{in: "a.sub_1 := \"Orders.Run\";\nExecFunction(a.sub_1);\n", forbidQuotes: `"a.sub_1"`},
		{in: "a.v2.c := \"Orders.Run\";\nRunDS(a.v2.c);\n", forbidQuotes: `"a.v2.c"`},
		{in: "a.v2 := \"Helper\";\nDoProc(a.v2);\n", forbidQuotes: `"a.v2"`},
		{in: "a.v2 := \"Rules.MyCls\";\nCreateUdObject(a.v2);\n", forbidQuotes: `"a.v2"`},
		{in: ":DECLARE a.v2;\na.v2 := \"Orders.Run\";\nExecFunction(a.v2);\n", wantClean: true, forbidQuotes: `"a.v2"`},
		{in: ":DECLARE a.v2.c;\na.v2.c := \"Orders.Run\";\nExecFunction(a.v2.c);\n", wantClean: true, forbidQuotes: `"a.v2.c"`},
	} {
		diags := GetDiagnostics(tc.in, DefaultDiagnosticOptions())
		for _, d := range diags {
			if d.Code == CodeExecFunctionMissingQuotes {
				t.Errorf("digit/underscore dotted var %q falsely emitted execfunction_missing_quotes: %+v", tc.in, d)
			}
			if tc.wantClean && d.Severity == SeverityError {
				t.Errorf("declared digit/underscore dotted var %q had error %+v", tc.in, d)
			}
		}
		if got := applyFixAllConverge(tc.in); strings.Contains(got, tc.forbidQuotes) || strings.Contains(got, "a:v2") || strings.Contains(got, "a:sub_1") {
			t.Errorf("digit/underscore dotted var %q was corrupted:\n%s", tc.in, got)
		}
	}

	// 4. TokenUnknown unclosed `.OR`/`.AND` boundaries in negated comparisons must never
	//    be wrapped inside `.NOT. (...)`, and `NOT.n == o.p.OR b` / `NOT.n == o.p.AND.b`
	//    must place `)` before `.OR` / `.AND.`.
	for _, tc := range []struct {
		in      string
		want    string
		forbids []string
	}{
		{
			in:      ":DECLARE n, b;\nn := 1;\nb := .T.;\n:IF NOT.n == 1 .OR b;\n:ENDIF;\n",
			forbids: []string{"(n == 1 .OR b)"},
		},
		{
			in:      ":DECLARE n, b;\nn := 1;\nb := .T.;\n:IF NOT n == 1 .OR b;\n:ENDIF;\n",
			forbids: []string{"(n == 1 .OR b)"},
		},
		{
			in:      ":DECLARE o, b;\no := CreateUdObject();\nb := .T.;\n:IF NOT.o.p == 1 .AND b;\n:ENDIF;\n",
			forbids: []string{"(o:p == 1 .AND b)"},
		},
		{
			in:      ":DECLARE n, o, b;\nn := 1;\no := CreateUdObject();\nb := .T.;\n:IF NOT.n == o.p.OR b;\n:ENDIF;\n",
			want:    ":IF .NOT. (n == o:p).OR b;",
			forbids: []string{"(n == o:p.OR b)", "(n == o:p.)"},
		},
		{
			in:      ":DECLARE n, o, b;\nn := 1;\no := CreateUdObject();\nb := .T.;\n:IF NOT.n == o.p.AND.b;\n:ENDIF;\n",
			want:    ":IF .NOT. (n == o:p).AND.b;",
			forbids: []string{"(n == o:p.)"},
		},
		{
			in:      ":DECLARE o, o.p.AND;\no := CreateUdObject();\no.p.AND := 1;\n:IF NOT o.p.AND + 1 == 2;\n:ENDIF;\n",
			want:    ":IF .NOT. (o.p.AND + 1 == 2);",
			forbids: []string{"o:p"},
		},
	} {
		got := applyFixAllConverge(tc.in)
		if tc.want != "" && !strings.Contains(got, tc.want) {
			t.Errorf("unclosed op boundary %q:\n got: %q\nwant substring: %q", tc.in, got, tc.want)
		}
		for _, bad := range tc.forbids {
			if strings.Contains(got, bad) {
				t.Errorf("unclosed op boundary %q emitted forbidden %q:\n%s", tc.in, bad, got)
			}
		}
	}

	// Round 14 fixes:
	// 1. `.ds` `:PARAMETERS` defaults with nested commas (`IIf(.T., 1, OR)`, `{1, NOT}`,
	//    `Func(1, OR)`, `Max(1, nY)`) must NOT leak RHS identifiers through CollectDeclarations.
	for _, src := range []string{
		":PARAMETERS a := IIf(.T., 1, OR), b := 1;\n:DECLARE n, c;\nn := 1;\nc := .T.;\n:IF NOT n == 1 OR c;\n:ENDIF;\n",
		":PARAMETERS a := {1, OR}, b := 1;\n:DECLARE n, c;\nn := 1;\nc := .T.;\n:IF NOT n == 1 OR c;\n:ENDIF;\n",
	} {
		opts := DefaultDiagnosticOptions()
		opts.IsDataSourceFile = true
		diags := GetDiagnostics(src, opts)
		actions := GetCodeActions(src, nil, nil, nil, diags, wholeText(src), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, true)
		if len(actions) == 0 {
			t.Fatalf("%q: expected Fix All action", src)
		}
		got := applyProviderEdits(t, src, actions[0].Edits)
		if !strings.Contains(got, ":IF .NOT. (n == 1) .OR. c;") || strings.Contains(got, "(n == 1 .OR. c)") {
			t.Errorf("nested .ds default OR leaked into negatedComparisonEnd:\n%s", got)
		}
	}
	{
		opts := DefaultDiagnosticOptions()
		opts.IsDataSourceFile = true
		src := ":PARAMETERS a := {1, NOT}, b := 1;\n:DECLARE x;\nx := 1;\n:IF NOT -x;\n:ENDIF;\n"
		found := false
		for _, d := range GetDiagnostics(src, opts) {
			if d.Code == CodeBareLogicalOperator {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("%q: nested .ds default NOT silenced bare_logical_operator", src)
		}
		srcOR := ":PARAMETERS a := Func(1, OR), b := 1;\n:DECLARE c;\nc := .T.;\n:IF b OR.c;\n:ENDIF;\n"
		diagsOR := GetDiagnostics(srcOR, opts)
		actsOR := GetCodeActions(srcOR, nil, nil, nil, diagsOR, wholeText(srcOR), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, true)
		if len(actsOR) == 0 || !strings.Contains(applyProviderEdits(t, srcOR, actsOR[0].Edits), ":IF b .OR. c;") {
			t.Errorf("%q: nested .ds default OR disabled glued OR. fix: %+v", srcOR, actsOR)
		}
	}

	// 2. Dotted code-block parameters (`{|a.b| a.b[0]}`, `{|a.v2| a.v2[0]}`, nested
	//    `{|a.b| {|q| a.b[0]}}`) must report `zero_based_array_index` (SeverityError).
	for _, src := range []string{
		":DECLARE fn;\nfn := {|a.b| a.b[0]};\n",
		":DECLARE fn;\nfn := {|a.v2| a.v2[0]};\n",
		":DECLARE fn;\nfn := {|a.b| {|q| a.b[0]}};\n",
		":DECLARE fn;\nfn := {|a.sub_1| a.sub_1[0]};\n",
	} {
		found := false
		for _, d := range GetDiagnostics(src, DefaultDiagnosticOptions()) {
			if d.Code == CodeZeroBasedArrayIndex && d.Severity == SeverityError {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("dotted code-block param %q missed zero_based_array_index error: %+v", src, GetDiagnostics(src, DefaultDiagnosticOptions()))
		}
	}

	// 3. Digit-bearing dotted variables before `:` member access (`a.v2:ToUpper()`,
	//    `a.sub_1:Prop`, `a.v2:Method(1)`, `{|a.v2| a.v2:Prop}`) and inside code-block
	//    subscripts/continuations (`{|a.v2| a.v2[1]}`, `{|a.v2.c| a.v2.c == 1}`,
	//    `a.v2: Prop;`, `a.v2\n:Prop;`) must validate clean, keep the dotted name intact,
	//    and preserve member casing under formatting (never `a.v 2 :PROP` or `:TOUPPER()`).
	for _, tc := range []struct {
		src  string
		want string
	}{
		{":DECLARE a.v2;\na.v2 := \"hello\";\n:RETURN a.v2:ToUpper();\n", "a.v2:ToUpper()"},
		{":DECLARE a.sub_1;\na.sub_1 := CreateUdObject();\n:RETURN a.sub_1:Prop;\n", "a.sub_1:Prop;"},
		{":DECLARE a.v2;\na.v2 := CreateUdObject();\n:RETURN a.v2:Method(1);\n", "a.v2:Method(1);"},
		{":DECLARE a.v2;\na.v2 := CreateUdObject();\n:RETURN a.v2 : Prop;\n", "a.v2:Prop;"},
		{":DECLARE a.v2;\na.v2 := CreateUdObject();\n:RETURN a.v2\n:Prop;\n", "a.v2\n\t:Prop;"},
		{":DECLARE fn;\nfn := {|a.v2| a.v2:Prop};\n", "{|a.v2| a.v2:Prop}"},
		{":DECLARE fn;\nfn := {|a.v2| a.v2[1]};\n", "{|a.v2| a.v2[1]}"},
		{":DECLARE fn;\nfn := {|a.b| a.b[1]};\n", "{|a.b| a.b[1]}"},
		{":DECLARE fn;\nfn := {|a.v2.c| a.v2.c==1};\n", "{|a.v2.c| a.v2.c == 1}"},
	} {
		if diags := GetDiagnostics(tc.src, DefaultDiagnosticOptions()); len(diags) != 0 {
			t.Errorf("digit-dotted member access %q had unexpected diagnostics: %+v", tc.src, diags)
		}
		formatted := applyProviderEdits(t, tc.src, FormatDocument(tc.src, DefaultFormattingOptions()))
		if !strings.Contains(formatted, tc.want) {
			t.Errorf("digit-dotted member access %q formatted unexpectedly (want %q):\n%s", tc.src, tc.want, formatted)
		}
		// Formatting must be idempotent on digit-dotted receivers.
		again := applyProviderEdits(t, formatted, FormatDocument(formatted, DefaultFormattingOptions()))
		if again != formatted {
			t.Errorf("digit-dotted format not idempotent for %q:\npass1:\n%s\npass2:\n%s", tc.src, formatted, again)
		}
	}
}

// [spec diag.zero_based_array_index] [spec feature.rename] [spec feature.hover] [spec feature.definition] [spec diag.undeclared_variable] [spec feature.formatting] [spec fmt.code_block_literals] [spec fmt.semicolon_enforcement] [spec fmt.operator_spacing] [spec fmt.keyword_case]
func TestDecisionPass_Round15CodeBlockAndColonFormatting(t *testing.T) {
	// 1. Dotted code-block parameters (`{|a.b| ...}`, `{|a.v2_3| ...}`) must NOT
	//    register raw prefix/suffix pieces (`a`, `_3`) as shadowing parameters.
	infoOpts := DefaultDiagnosticOptions()
	infoOpts.IncludeInfoDiagnostics = true
	for _, src := range []string{
		":DECLARE fn, a, oInt;\noInt := CreateUdObject();\na := oInt:ToByteArray();\nfn := {|a.b| a[0]};\n",
		":DECLARE fn, _3, oInt;\noInt := CreateUdObject();\n_3 := oInt:ToByteArray();\nfn := {|a.v2_3| _3[0]};\n",
	} {
		var sawInfo, sawErr bool
		for _, d := range GetDiagnostics(src, infoOpts) {
			if d.Code == CodeZeroBasedArrayIndex {
				if d.Severity == SeverityInfo {
					sawInfo = true
				} else if d.Severity == SeverityError {
					sawErr = true
				}
			}
		}
		if !sawInfo || sawErr {
			t.Errorf("dotted block param falsely shadowed outer .NET-derived var in %q: info=%v err=%v", src, sawInfo, sawErr)
		}
	}

	// Rename, Hover, and Definition on outer `a` / `_3` alongside `{|a.b| a + a.b}` / `{|a.v2_3| _3 + a.v2_3}`.
	{
		src := ":DECLARE fn, a;\na := 1;\nfn := {|a.b| a + a.b};\n"
		p := parser.NewParser(lexer.NewLexer(src).Tokenize())
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		ren := Rename(src, 2, 1, "nVal", "file:///cb.ssl", procs, vars)
		if ren == nil || len(ren.Changes["file:///cb.ssl"]) != 3 {
			t.Fatalf("Rename outer a alongside {|a.b| a + a.b} = %+v, want 3 edits", ren)
		}
		got := applyProviderEdits(t, src, ren.Changes["file:///cb.ssl"])
		want := ":DECLARE fn, nVal;\nnVal := 1;\nfn := {|a.b| nVal + a.b};\n"
		if got != want {
			t.Errorf("Rename outer a produced:\n%s\nwant:\n%s", got, want)
		}

		// Hover and definition on standalone `a` at line 3, col 14 must resolve to outer `:DECLARE fn, a;` on line 1.
		h := GetHover(src, 3, 14, procs, vars)
		if h == nil || strings.Contains(h.Contents, "code block parameter") || !strings.Contains(h.Contents, "Line 1") {
			t.Errorf("Hover on outer a inside {|a.b| a + a.b} = %+v, want outer Line 1 variable", h)
		}
		def := FindDefinition(src, 3, 14, "file:///cb.ssl", procs, vars)
		if def == nil || def.Range.Start.Line != 0 {
			t.Errorf("Definition on outer a inside {|a.b| a + a.b} = %+v, want line 0", def)
		}

		src2 := ":DECLARE fn, _3;\n_3 := 1;\nfn := {|a.v2_3| _3 + a.v2_3};\n"
		p2 := parser.NewParser(lexer.NewLexer(src2).Tokenize())
		ast2 := p2.Parse()
		ren2 := Rename(src2, 2, 1, "nVal", "file:///cb2.ssl", p2.ExtractProcedures(ast2), p2.ExtractVariables())
		if ren2 == nil {
			t.Fatalf("Rename outer _3 alongside {|a.v2_3| _3 + a.v2_3} = nil")
		}
		got2 := applyProviderEdits(t, src2, ren2.Changes["file:///cb2.ssl"])
		want2 := ":DECLARE fn, nVal;\nnVal := 1;\nfn := {|a.v2_3| nVal + a.v2_3};\n"
		if got2 != want2 {
			t.Errorf("Rename outer _3 produced:\n%s\nwant:\n%s", got2, want2)
		}
	}

	// Strict undeclared_variable must fire on undeclared `a` / `_3` inside `{|a.b| a[1]}` / `{|a.v2_3| _3[1]}`
	// while staying silent on the dotted parameters themselves (`{|a.b| a.b + 1}`, `{|a.v2_3| a.v2_3[1]}`).
	{
		strict := DefaultDiagnosticOptions()
		strict.CheckUndeclaredVars = true
		for _, src := range []string{
			":DECLARE fn;\nfn := {|a.b| a[1]};\n",
			":DECLARE fn;\nfn := {|a.v2_3| _3[1]};\n",
		} {
			found := false
			for _, d := range GetDiagnostics(src, strict) {
				if d.Code == CodeUndeclaredVariable {
					found = true
					break
				}
			}
			if !found {
				t.Errorf("strict check missed undeclared_variable in %q: %+v", src, GetDiagnostics(src, strict))
			}
		}
		for _, src := range []string{
			":DECLARE fn;\nfn := {|a.b| a.b + 1};\n",
			":DECLARE fn;\nfn := {|a.v2_3| a.v2_3[1]};\n",
		} {
			for _, d := range GetDiagnostics(src, strict) {
				if d.Code == CodeUndeclaredVariable {
					t.Errorf("strict check falsely flagged dotted block param in %q: %+v", src, d)
				}
			}
		}
	}

	// 2. Spaced-colon member access before LABEL*, :FOR :To/:Step, and newline keywords
	//    must stay valid SSL and idempotent after formatting (never glued into keywords).
	for _, tc := range []struct {
		src  string
		want string
	}{
		{":DECLARE a.v2;\na.v2 := CreateUdObject();\n:RETURN a.v2 : LABEL;\n", "a.v2: LABEL;"},
		{":DECLARE o;\no := CreateUdObject();\n:RETURN o : LABEL;\n", "o: LABEL;"},
		{":DECLARE a.v2;\na.v2 := CreateUdObject();\n:RETURN a.v2 : LABELX;\n", "a.v2: LABELX;"},
		{":DECLARE o;\no := CreateUdObject();\n:RETURN o\n: LABEL;\n", "o\n\t: LABEL;"},
		{":DECLARE a.v2;\na.v2 := CreateUdObject();\n:RETURN a.v2\n: LABEL;\n", "a.v2\n\t: LABEL;"},
		{":DECLARE o;\no := CreateUdObject();\n:RETURN o\n: EndIf;\n", "o\n\t: EndIf;"},
		{":DECLARE fn;\nfn := {|a.v2| a.v2 : LABEL};\n", "{|a.v2| a.v2: LABEL}"},
		{":DECLARE fn;\nfn := {|o| o : LABEL};\n", "{|o| o: LABEL}"},
		{":DECLARE i, a.v2;\na.v2 := CreateUdObject();\n:FOR i := 1 :TO a.v2 : Step;\n:NEXT;\n", ":TO a.v2: Step;"},
		{":DECLARE i, a.v2;\na.v2 := CreateUdObject();\n:FOR i := a.v2 : To :TO 5;\n:NEXT;\n", ":FOR i := a.v2: To :TO 5;"},
		{":DECLARE i, a.v2, b;\na.v2 := CreateUdObject();\nb := CreateUdObject();\n:FOR i := 1 :TO IIf(.T., a.v2, b) : Step;\n:NEXT;\n", ": Step;"},
		{":DECLARE i, a.v2, b;\na.v2 := CreateUdObject();\nb := CreateUdObject();\n:FOR i := IIf(.T., a.v2, b) : To :TO 5;\n:NEXT;\n", ": To :TO 5;"},
	} {
		if diags := GetDiagnostics(tc.src, DefaultDiagnosticOptions()); len(diags) != 0 {
			t.Fatalf("input %q should start clean, got %+v", tc.src, diags)
		}
		formatted := applyProviderEdits(t, tc.src, FormatDocument(tc.src, DefaultFormattingOptions()))
		if !strings.Contains(formatted, tc.want) {
			t.Errorf("format %q want %q, got:\n%s", tc.src, tc.want, formatted)
		}
		if diags := GetDiagnostics(formatted, DefaultDiagnosticOptions()); len(diags) != 0 {
			t.Errorf("format broke valid SSL for %q -> %q: %+v", tc.src, formatted, diags)
		}
		if again := applyProviderEdits(t, formatted, FormatDocument(formatted, DefaultFormattingOptions())); again != formatted {
			t.Errorf("format not idempotent for %q:\n%s\nvs\n%s", tc.src, formatted, again)
		}
	}

	// 3. Code-block orphan-colon and `: =` guards.
	for _, tc := range []struct {
		src      string
		want     string
		wantErrs bool
	}{
		{":DECLARE fn;\nfn := {|x| 123: Prop};\n", "{|x| 123: Prop}", false},
		{":DECLARE fn;\nfn := {|x| 1.2 : Prop};\n", "{|x| 1.2 : Prop}", false},
		{":DECLARE fn;\nfn := {|a.v2| a.v2 : = 1};\n", "{|a.v2| a.v2: = 1}", true},
	} {
		formatted := applyProviderEdits(t, tc.src, FormatDocument(tc.src, DefaultFormattingOptions()))
		if !strings.Contains(formatted, tc.want) {
			t.Errorf("code-block colon guard %q want %q, got:\n%s", tc.src, tc.want, formatted)
		}
		hasErr := false
		for _, d := range GetDiagnostics(formatted, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				hasErr = true
			}
		}
		if hasErr != tc.wantErrs {
			t.Errorf("code-block colon guard %q post-format err=%v want %v: %+v", formatted, hasErr, tc.wantErrs, GetDiagnostics(formatted, DefaultDiagnosticOptions()))
		}
		if again := applyProviderEdits(t, formatted, FormatDocument(formatted, DefaultFormattingOptions())); again != formatted {
			t.Errorf("code-block colon guard not idempotent for %q", tc.src)
		}
	}

	// 4. Statement formatter enforces semicolon & attaches postfix ++/-- on dotted and digit-dotted names.
	for _, tc := range []struct {
		src  string
		want string
	}{
		{":DECLARE a.v2;\na.v2 := 1;\na.v2++\n", "a.v2++;"},
		{":DECLARE a.b;\na.b := 1;\na.b++\n", "a.b++;"},
		{":DECLARE a.v2;\na.v2 := 1;\na.v2 ++;\n", "a.v2++;"},
		{":DECLARE a.b;\na.b := 1;\na.b ++;\n", "a.b++;"},
	} {
		formatted := applyProviderEdits(t, tc.src, FormatDocument(tc.src, DefaultFormattingOptions()))
		if !strings.Contains(formatted, tc.want) {
			t.Errorf("dotted postfix ++ format %q want %q, got:\n%s", tc.src, tc.want, formatted)
		}
		if diags := GetDiagnostics(formatted, DefaultDiagnosticOptions()); len(diags) != 0 {
			t.Errorf("dotted postfix ++ post-format diags for %q: %+v", formatted, diags)
		}
	}

	// 5. forHeaderGluedKeyword must NOT split/uppercase :Step before :TO.
	for _, tc := range []struct {
		src  string
		want string
	}{
		{":DECLARE i, a.v2;\na.v2 := CreateUdObject();\n:FOR i := a.v2:Step :TO 5;\n:NEXT;\n", ":FOR i := a.v2:Step :TO 5;"},
		{":DECLARE i, a.v2;\na.v2 := CreateUdObject();\n:FOR i := a.v2:Step + 1 :TO 5;\n:NEXT;\n", ":FOR i := a.v2:Step + 1 :TO 5;"},
		{":DECLARE i, o;\no := CreateUdObject();\n:FOR i := o:Step :TO 5;\n:NEXT;\n", ":FOR i := o:Step :TO 5;"},
	} {
		formatted := applyProviderEdits(t, tc.src, FormatDocument(tc.src, DefaultFormattingOptions()))
		if !strings.Contains(formatted, tc.want) {
			t.Errorf("forHeaderGluedKeyword mutated %q -> %s", tc.src, formatted)
		}
		if diags := GetDiagnostics(formatted, DefaultDiagnosticOptions()); len(diags) != 0 {
			t.Errorf("forHeaderGluedKeyword post-format diags for %q: %+v", formatted, diags)
		}
	}
}

// [spec feature.rename] [spec feature.hover] [spec feature.definition] [spec feature.references] [spec feature.document_highlight] [spec feature.formatting] [spec diag.undeclared_variable] [spec fmt.operator_spacing]
func TestDecisionPass_Round16DottedNavPlaceholderAndUnary(t *testing.T) {
	// 1. Renaming outer variables must never corrupt dotted vars/params in ?...? SQL placeholders
	//    or top-level digit-bearing dotted variables (`a.v2_3`).
	for _, tc := range []struct {
		src     string
		line    int
		col     int
		newName string
		want    string
	}{
		{
			src:     ":DECLARE fn, a;\na := 1;\nfn := {|a.b| SQLExecute(\"SELECT ?a.b?\") + a};\n",
			line:    2,
			col:     1,
			newName: "nVal",
			want:    ":DECLARE fn, nVal;\nnVal := 1;\nfn := {|a.b| SQLExecute(\"SELECT ?a.b?\") + nVal};\n",
		},
		{
			src:     ":DECLARE fn, _3;\n_3 := 1;\nfn := {|a.v2_3| SQLExecute(\"SELECT ?a.v2_3?\") + _3};\n",
			line:    2,
			col:     1,
			newName: "nVal",
			want:    ":DECLARE fn, nVal;\nnVal := 1;\nfn := {|a.v2_3| SQLExecute(\"SELECT ?a.v2_3?\") + nVal};\n",
		},
		{
			src:     ":DECLARE _3, a.v2_3, x;\n_3 := 1;\na.v2_3 := 2;\nx := a.v2_3 + _3;\nSQLExecute(\"SELECT ?a.v2_3?\");\n",
			line:    2,
			col:     1,
			newName: "nVal",
			want:    ":DECLARE nVal, a.v2_3, x;\nnVal := 1;\na.v2_3 := 2;\nx := a.v2_3 + nVal;\nSQLExecute(\"SELECT ?a.v2_3?\");\n",
		},
		{
			src:     ":DECLARE a, a.b;\na := 1;\na.b := 2;\nSQLExecute(\"SELECT ?a.b?\");\n",
			line:    2,
			col:     1,
			newName: "nVal",
			want:    ":DECLARE nVal, a.b;\nnVal := 1;\na.b := 2;\nSQLExecute(\"SELECT ?a.b?\");\n",
		},
		{
			src:     ":DECLARE fn, a;\na := 1;\nfn := {|a.AND| SQLExecute(\"SELECT ?a.AND + 1?\") + a.AND + a};\n",
			line:    2,
			col:     1,
			newName: "nVal",
			want:    ":DECLARE fn, nVal;\nnVal := 1;\nfn := {|a.AND| SQLExecute(\"SELECT ?a.AND + 1?\") + a.AND + nVal};\n",
		},
	} {
		p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
		ast := p.Parse()
		ren := Rename(tc.src, tc.line, tc.col, tc.newName, "file:///r16.ssl", p.ExtractProcedures(ast), p.ExtractVariables())
		if ren == nil {
			t.Fatalf("Rename returned nil for %q", tc.src)
		}
		got := applyProviderEdits(t, tc.src, ren.Changes["file:///r16.ssl"])
		if got != tc.want {
			t.Errorf("Rename corrupted dotted var/placeholder:\ngot:\n%s\nwant:\n%s", got, tc.want)
		}
	}

	// 2. Cursor on any segment (`a` or `b`) of dotted code-block param `a.b` or top-level `a.b`
	//    must resolve to `a.b` (hover, definition, references, highlights) and refuse rename,
	//    never falling through to unrelated outer `a` or `b`.
	{
		src := ":DECLARE fn, a, b;\na := 1;\nb := 2;\nfn := {|a.b| a + b + a.b};\n"
		tokens := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(tokens)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		// Line 4 (1-based): `fn := {|a.b| a + b + a.b};`
		// Col 9 = `a` of `|a.b|`, col 11 = `b` of `|a.b|`, col 22 = `a` of body `a.b`, col 24 = `b` of body `a.b`.
		for _, col := range []int{9, 11, 22, 24} {
			h := GetHover(src, 4, col, procs, vars)
			if h == nil || !strings.Contains(h.Contents, "**a.b**") || !strings.Contains(h.Contents, "code block parameter") {
				t.Errorf("GetHover(4,%d) on a.b = %+v, want a.b code block parameter", col, h)
			}
			def := FindDefinition(src, 4, col, "file:///ab.ssl", procs, vars)
			if def == nil || def.Range.Start.Line != 3 || def.Range.Start.Character != 8 || def.Range.End.Character != 11 {
				t.Errorf("FindDefinition(4,%d) on a.b = %+v, want line 3 cols 8..11", col, def)
			}
			refs := FindReferencesWithScope(src, 4, col, "file:///ab.ssl", true, procs, vars)
			if len(refs) != 2 || refs[0].Range.Start.Line != 3 || refs[1].Range.Start.Line != 3 {
				t.Errorf("FindReferences(4,%d) on a.b = %+v, want 2 refs on line 3", col, refs)
			}
			hl := GetDocumentHighlights(src, 4, col, "file:///ab.ssl", tokens, procs, vars)
			if len(hl) != 2 || hl[0].Range.Start.Line != 3 || hl[1].Range.Start.Line != 3 {
				t.Errorf("GetDocumentHighlights(4,%d) on a.b = %+v, want 2 highlights on line 3", col, hl)
			}
			if pr := PrepareRename(src, 4, col, "file:///ab.ssl", procs, vars); pr != nil {
				t.Errorf("PrepareRename(4,%d) on a.b = %+v, want nil", col, pr)
			}
			if rn := Rename(src, 4, col, "nVal", "file:///ab.ssl", procs, vars); rn != nil {
				t.Errorf("Rename(4,%d) on a.b = %+v, want nil", col, rn)
			}
		}

		// Top-level `:DECLARE a, a.b;`: cursor on `a` (col 1) or `b` (col 3) of `a.b := 2;` on line 3.
		top := ":DECLARE a, a.b;\na := 1;\na.b := 2;\n"
		topToks := lexer.NewLexer(top).Tokenize()
		pt := parser.NewParser(topToks)
		astT := pt.Parse()
		procsT, varsT := pt.ExtractProcedures(astT), pt.ExtractVariables()
		for _, col := range []int{1, 3} {
			h := GetHover(top, 3, col, procsT, varsT)
			if h == nil || !strings.Contains(h.Contents, "**a.b**") {
				t.Errorf("top-level GetHover(3,%d) on a.b = %+v, want **a.b**", col, h)
			}
			def := FindDefinition(top, 3, col, "file:///top.ssl", procsT, varsT)
			if def == nil || def.Range.Start.Line != 0 || def.Range.Start.Character != 12 {
				t.Errorf("top-level FindDefinition(3,%d) on a.b = %+v, want :DECLARE a.b at 0:12", col, def)
			}
			refs := FindReferencesWithScope(top, 3, col, "file:///top.ssl", true, procsT, varsT)
			if len(refs) != 2 {
				t.Errorf("top-level FindReferences(3,%d) on a.b = %+v, want 2", col, refs)
			}
			if pr := PrepareRename(top, 3, col, "file:///top.ssl", procsT, varsT); pr != nil {
				t.Errorf("top-level PrepareRename(3,%d) on a.b = %+v, want nil", col, pr)
			}
		}
	}

	// 3. Newline `: LabelX` (case-insensitive LABEL* prefix) must keep the space after `:`
	//    so Pass 2 never re-lexes `:LabelX` as a TokenKeyword or splits statements.
	{
		src1 := ":DECLARE o, x;\no := CreateUdObject();\nx := o\n: LabelX\n1;\n"
		fmt1 := applyProviderEdits(t, src1, FormatDocument(src1, DefaultFormattingOptions()))
		if strings.Contains(fmt1, ":LabelX") || strings.Contains(fmt1, "x := o;") {
			t.Errorf("newline : LabelX glued or split statement:\n%s", fmt1)
		}
		src2 := ":DECLARE o, x;\no := CreateUdObject();\nx := (o\n: LabelX\n"
		fmt2 := applyProviderEdits(t, src2, FormatDocument(src2, DefaultFormattingOptions()))
		if strings.Contains(fmt2, ":LabelX") {
			t.Errorf("unclosed paren newline : LabelX glued:\n%s", fmt2)
		}
		optsNoSemi := DefaultFormattingOptions()
		optsNoSemi.SemicolonEnforcement = false
		src3 := ":DECLARE o, x;\no := CreateUdObject();\nx := o\n: LabelX\n"
		fmt3 := applyProviderEdits(t, src3, FormatDocument(src3, optsNoSemi))
		if strings.Contains(fmt3, ":LabelX") {
			t.Errorf("semicolonEnforcement=false newline : LabelX glued:\n%s", fmt3)
		}
	}

	// 4. Dotted code-block parameters ending in AND/OR (`{|a.AND| a.AND + 1}`, `{|a.OR| a.OR + 1}`)
	//    must NOT report --strict undeclared_variable.
	{
		strict := DefaultDiagnosticOptions()
		strict.CheckUndeclaredVars = true
		for _, src := range []string{
			":DECLARE fn;\nfn := {|a.AND| a.AND + 1};\n",
			":DECLARE fn;\nfn := {|a.OR| a.OR + 1};\n",
		} {
			for _, d := range GetDiagnostics(src, strict) {
				if d.Code == CodeUndeclaredVariable {
					t.Errorf("strict check falsely flagged logical-suffix dotted param in %q: %+v", src, d)
				}
			}
		}
	}

	// 5. Postfix ++/-- followed by binary +/- (`x := a.v2++ + 1;`, `x := a.v2++ +1;`,
	//    `x := a.v2++ - b;`, `x := n++ + 1;`, `x := a.v2++ + -1;`) must preserve binary operator spacing.
	for _, tc := range []struct {
		src  string
		want string
	}{
		{":DECLARE a.v2, x;\na.v2 := 1;\nx := a.v2++ + 1;\n", "x := a.v2++ + 1;"},
		{":DECLARE a.v2, x;\na.v2 := 1;\nx := a.v2++ +1;\n", "x := a.v2++ + 1;"},
		{":DECLARE a.v2, b, x;\na.v2 := 1;\nb := 2;\nx := a.v2++ - b;\n", "x := a.v2++ - b;"},
		{":DECLARE n, x;\nn := 1;\nx := n++ + 1;\n", "x := n++ + 1;"},
		{":DECLARE a.v2, x;\na.v2 := 1;\nx := a.v2++ + -1;\n", "x := a.v2++ + -1;"},
	} {
		formatted := applyProviderEdits(t, tc.src, FormatDocument(tc.src, DefaultFormattingOptions()))
		if !strings.Contains(formatted, tc.want) {
			t.Errorf("postfix ++ binary +/- spacing failed for %q (want %q):\n%s", tc.src, tc.want, formatted)
		}
		if again := applyProviderEdits(t, formatted, FormatDocument(formatted, DefaultFormattingOptions())); again != formatted {
			t.Errorf("postfix ++ binary +/- format not idempotent for %q", tc.src)
		}
	}
}

// [spec feature.rename] [spec feature.references] [spec feature.document_highlight] [spec feature.hover] [spec feature.definition] [spec diag.undeclared_variable]
func TestDecisionPass_Round17DottedScopeSQLAndHighlights(t *testing.T) {
	// P1-1: Renaming outer AND/OR/NOT must never corrupt 3-segment dotted variables/params
	// (`a.b.AND`, `a.b.OR`, `a.b.NOT`) before `+`/`-`/operand (top-level, code block, SQL placeholder).
	for _, tc := range []struct {
		src  string
		line int
		col  int
		want string
	}{
		{
			src:  ":DECLARE AND, a.b.AND, x;\nAND := 1;\na.b.AND := 2;\nx := a.b.AND + AND;\nSQLExecute(\"SELECT ?a.b.AND + AND?\");\n",
			line: 2, col: 1,
			want: ":DECLARE nVal, a.b.AND, x;\nnVal := 1;\na.b.AND := 2;\nx := a.b.AND + nVal;\nSQLExecute(\"SELECT ?a.b.AND + nVal?\");\n",
		},
		{
			src:  ":DECLARE OR, a.b.OR, x;\nOR := 1;\na.b.OR := 2;\nx := a.b.OR + OR;\n",
			line: 2, col: 1,
			want: ":DECLARE nVal, a.b.OR, x;\nnVal := 1;\na.b.OR := 2;\nx := a.b.OR + nVal;\n",
		},
		{
			src:  ":DECLARE NOT, a.b.NOT, x;\nNOT := 1;\na.b.NOT := 2;\nx := a.b.NOT + NOT;\n",
			line: 2, col: 1,
			want: ":DECLARE nVal, a.b.NOT, x;\nnVal := 1;\na.b.NOT := 2;\nx := a.b.NOT + nVal;\n",
		},
		{
			src:  ":DECLARE fn, AND;\nAND := 1;\nfn := {|a.b.AND| a.b.AND + AND};\n",
			line: 2, col: 1,
			want: ":DECLARE fn, nVal;\nnVal := 1;\nfn := {|a.b.AND| a.b.AND + nVal};\n",
		},
	} {
		p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
		ast := p.Parse()
		ren := Rename(tc.src, tc.line, tc.col, "nVal", "file:///r17p1.ssl", p.ExtractProcedures(ast), p.ExtractVariables())
		if ren == nil {
			t.Fatalf("Rename returned nil for %q", tc.src)
		}
		if got := applyProviderEdits(t, tc.src, ren.Changes["file:///r17p1.ssl"]); got != tc.want {
			t.Errorf("P1-1 rename corrupted 3-segment dotted logical name:\ngot:\n%s\nwant:\n%s", got, tc.want)
		}
	}

	// P1-2: Variable-held SQL (`sSQL := "SELECT ?a.b + a?"`, `?a.v2_3 + _3?`) and `:REGION` bodies
	// must parse dotted names inside `?...?` via readsAsExpression so rename never silently skips them.
	{
		varSQL := ":DECLARE a, a.b, sSQL;\na := 1;\na.b := 2;\nsSQL := \"SELECT ?a.b + a?\";\nSQLExecute(sSQL);\n"
		p := parser.NewParser(lexer.NewLexer(varSQL).Tokenize())
		ast := p.Parse()
		if why := RenameSplitsABinding(varSQL, 2, 1, p.ExtractProcedures(ast), p.ExtractVariables()); why == "" {
			t.Errorf("P1-2: expected RenameSplitsABinding refusal on variable-held SQL with ?a.b + a?, got empty reason")
		}
		varSQL2 := ":DECLARE _3, a.v2_3, sSQL;\n_3 := 1;\na.v2_3 := 2;\nsSQL := \"SELECT ?a.v2_3 + _3?\";\nSQLExecute(sSQL);\n"
		p2 := parser.NewParser(lexer.NewLexer(varSQL2).Tokenize())
		ast2 := p2.Parse()
		if why := RenameSplitsABinding(varSQL2, 2, 1, p2.ExtractProcedures(ast2), p2.ExtractVariables()); why == "" {
			t.Errorf("P1-2: expected RenameSplitsABinding refusal on variable-held SQL with ?a.v2_3 + _3?, got empty reason")
		}

		regSQL := ":DECLARE a, a.b;\na := 1;\na.b := 2;\n:REGION Q;\nSELECT ?a.b + a?\n:ENDREGION;\nSQLExecute(GetRegion(\"Q\"));\n"
		pr := parser.NewParser(lexer.NewLexer(regSQL).Tokenize())
		astR := pr.Parse()
		if why := RenameSplitsABinding(regSQL, 2, 1, pr.ExtractProcedures(astR), pr.ExtractVariables()); why == "" {
			t.Errorf("P1-2: expected RenameSplitsABinding refusal on :REGION with unsure ?a.b + a?, got empty reason")
		}
	}

	// P1-3: Inline comment after logical-suffix dotted code-block parameter (`{|a.AND /* note; | ...}`)
	// must neither break rename nor emit false unexpected_token / undeclared_variable under --strict.
	{
		srcRen := ":DECLARE fn, a;\na := 1;\nfn := {|a.AND /* note; | a.AND + a};\n"
		p := parser.NewParser(lexer.NewLexer(srcRen).Tokenize())
		ast := p.Parse()
		ren := Rename(srcRen, 2, 1, "nVal", "file:///r17p3.ssl", p.ExtractProcedures(ast), p.ExtractVariables())
		if ren == nil {
			t.Fatalf("P1-3 rename returned nil")
		}
		want := ":DECLARE fn, nVal;\nnVal := 1;\nfn := {|a.AND /* note; | a.AND + nVal};\n"
		if got := applyProviderEdits(t, srcRen, ren.Changes["file:///r17p3.ssl"]); got != want {
			t.Errorf("P1-3 rename missed outer a in body:\ngot:\n%s\nwant:\n%s", got, want)
		}

		strict := DefaultDiagnosticOptions()
		strict.CheckUndeclaredVars = true
		srcStrict := ":DECLARE fn;\nfn := {|a.AND /* note; | a.AND + 1};\n"
		if diags := GetDiagnostics(srcStrict, strict); len(diags) != 0 {
			t.Errorf("P1-3 strict diagnostics on {|a.AND /* note; | a.AND + 1} = %+v, want empty", diags)
		}
	}

	// P2-1: FindReferencesWithScope with includeDeclaration=false excludes the :DECLARE of a.b and a.v2_3.
	{
		src := ":DECLARE a, b, a.b;\na := 1;\nb := 2;\na.b := 3;\n"
		p := parser.NewParser(lexer.NewLexer(src).Tokenize())
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		for _, pos := range [][2]int{{1, 16}, {1, 18}, {4, 1}, {4, 3}} {
			refs := FindReferencesWithScope(src, pos[0], pos[1], "file:///p21.ssl", false, procs, vars)
			if len(refs) != 1 || refs[0].Range.Start.Line != 3 {
				t.Errorf("P2-1 includeDeclaration=false at %v returned %+v, want only line 3", pos, refs)
			}
		}

		src2 := ":DECLARE a, _3, a.v2_3;\na := 1;\n_3 := 2;\na.v2_3 := 3;\n"
		p2 := parser.NewParser(lexer.NewLexer(src2).Tokenize())
		ast2 := p2.Parse()
		procs2, vars2 := p2.ExtractProcedures(ast2), p2.ExtractVariables()
		for _, col := range []int{1, 3, 4, 6} {
			refs := FindReferencesWithScope(src2, 4, col, "file:///p21b.ssl", false, procs2, vars2)
			if len(refs) != 1 || refs[0].Range.Start.Line != 3 {
				t.Errorf("P2-1 a.v2_3 includeDeclaration=false at col %d returned %+v, want only line 3", col, refs)
			}
		}
	}

	// P2-2: Procedure-scoped :DECLARE a.b; stays isolated across procedures and respects top-level shadowing.
	{
		twoProcs := ":PROCEDURE P1;\n\t:DECLARE a.b;\n\ta.b := 1;\n:ENDPROC;\n:PROCEDURE P2;\n\t:DECLARE a.b;\n\ta.b := 2;\n:ENDPROC;\n"
		toks := lexer.NewLexer(twoProcs).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		refs1 := FindReferencesWithScope(twoProcs, 3, 2, "file:///p22.ssl", true, procs, vars)
		if len(refs1) != 2 || refs1[0].Range.Start.Line != 1 || refs1[1].Range.Start.Line != 2 {
			t.Errorf("P2-2 P1 refs leaked into P2: %+v", refs1)
		}
		hl1 := GetDocumentHighlights(twoProcs, 3, 2, "file:///p22.ssl", toks, procs, vars)
		if len(hl1) != 2 || hl1[0].Range.Start.Line != 1 || hl1[1].Range.Start.Line != 2 {
			t.Errorf("P2-2 P1 highlights leaked into P2: %+v", hl1)
		}

		shadow := ":DECLARE a.b;\na.b := 1;\n:PROCEDURE P1;\n\t:DECLARE a.b;\n\ta.b := 2;\n:ENDPROC;\n:PROCEDURE P2;\n\ta.b := 3;\n:ENDPROC;\n"
		ps := parser.NewParser(lexer.NewLexer(shadow).Tokenize())
		astS := ps.Parse()
		procsS, varsS := ps.ExtractProcedures(astS), ps.ExtractVariables()
		refsTop := FindReferencesWithScope(shadow, 2, 1, "file:///p22s.ssl", true, procsS, varsS)
		if len(refsTop) != 3 || refsTop[0].Range.Start.Line != 0 || refsTop[1].Range.Start.Line != 1 || refsTop[2].Range.Start.Line != 7 {
			t.Errorf("P2-2 top-level refs did not exclude shadowing P1: %+v", refsTop)
		}
		refsP1 := FindReferencesWithScope(shadow, 5, 2, "file:///p22s.ssl", true, procsS, varsS)
		if len(refsP1) != 2 || refsP1[0].Range.Start.Line != 3 || refsP1[1].Range.Start.Line != 4 {
			t.Errorf("P2-2 shadowing P1 refs leaked outside P1: %+v", refsP1)
		}
	}

	// P2-4: Undeclared dot typo (`o.prop` when outer `o` and `prop` exist) returns nil for all nav/rename features.
	{
		typo := ":DECLARE o, prop, x;\no := CreateUdObject();\nprop := 1;\nx := o.prop;\n"
		toks := lexer.NewLexer(typo).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		for _, col := range []int{6, 8} {
			if h := GetHover(typo, 4, col, procs, vars); h != nil {
				t.Errorf("P2-4 hover on undeclared o.prop col %d = %+v, want nil", col, h)
			}
			if d := FindDefinition(typo, 4, col, "file:///p24.ssl", procs, vars); d != nil {
				t.Errorf("P2-4 def on undeclared o.prop col %d = %+v, want nil", col, d)
			}
			if r := FindReferencesWithScope(typo, 4, col, "file:///p24.ssl", true, procs, vars); len(r) != 0 {
				t.Errorf("P2-4 refs on undeclared o.prop col %d = %+v, want empty", col, r)
			}
			if hl := GetDocumentHighlights(typo, 4, col, "file:///p24.ssl", toks, procs, vars); len(hl) != 0 {
				t.Errorf("P2-4 highlights on undeclared o.prop col %d = %+v, want empty", col, hl)
			}
			if pr := PrepareRename(typo, 4, col, "file:///p24.ssl", procs, vars); pr != nil {
				t.Errorf("P2-4 prepareRename on undeclared o.prop col %d = %+v, want nil", col, pr)
			}
		}
	}

	// P2-5: DocumentHighlight classifies dotted-variable writes (`a.b := 1;`, `a.b++;`) as Write (3).
	{
		hlSrc := ":DECLARE a.b, x;\na.b := 1;\na.b++;\nx := a.b;\n"
		toks := lexer.NewLexer(hlSrc).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		hl := GetDocumentHighlights(hlSrc, 2, 1, "file:///p25.ssl", toks, p.ExtractProcedures(ast), p.ExtractVariables())
		if len(hl) != 4 {
			t.Fatalf("P2-5 expected 4 highlights, got %+v", hl)
		}
		wantKinds := []DocumentHighlightKind{DocumentHighlightWrite, DocumentHighlightWrite, DocumentHighlightWrite, DocumentHighlightRead}
		for i, want := range wantKinds {
			if hl[i].Kind != want {
				t.Errorf("P2-5 highlight[%d] (line %d) kind = %d, want %d", i, hl[i].Range.Start.Line, hl[i].Kind, want)
			}
		}
	}
}

// [spec feature.rename] [spec feature.hover] [spec feature.definition] [spec feature.references] [spec feature.document_highlight]
func TestDecisionPass_Round18TokenUnknownUseInTextAndSameLineProcs(t *testing.T) {
	// 1. P1: Unclosed logical operators (`.AND`, `.OR`, `.NOT`) and leading-dot typos (`.T`, `.foo`,
	//    `o.AND + 1`) are TokenUnknown and must return nil/empty for hover, definition, references,
	//    documentHighlight, prepareRename, and rename even when like-named outer variables exist.
	for _, tc := range []struct {
		src  string
		line int
		col  int
	}{
		{":DECLARE a, b, AND, x;\na := .T.;\nb := .F.;\nAND := 1;\nx := a .AND b;\n", 5, 9},
		{":DECLARE a, b, OR, x;\na := .T.;\nb := .F.;\nOR := 1;\nx := a .OR b;\n", 5, 9},
		{":DECLARE a, NOT, x;\na := .T.;\nNOT := 1;\nx := .NOT a;\n", 4, 7},
		{":DECLARE o, AND, x;\no := CreateUdObject();\nAND := 1;\nx := o.AND + 1;\n", 4, 8},
		{":DECLARE t, x;\nt := 1;\nx := .T;\n", 3, 7},
		{":DECLARE foo, x;\nfoo := 1;\nx := .foo;\n", 3, 7},
		{":DECLARE IF, x;\nIF := 1;\nx := .IF;\n", 3, 7},
	} {
		toks := lexer.NewLexer(tc.src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		if h := GetHover(tc.src, tc.line, tc.col, procs, vars); h != nil {
			t.Errorf("TokenUnknown hover at (%d,%d) in %q = %+v, want nil", tc.line, tc.col, tc.src, h)
		}
		if d := FindDefinition(tc.src, tc.line, tc.col, "file:///u.ssl", procs, vars); d != nil {
			t.Errorf("TokenUnknown definition at (%d,%d) in %q = %+v, want nil", tc.line, tc.col, tc.src, d)
		}
		if r := FindReferencesWithScope(tc.src, tc.line, tc.col, "file:///u.ssl", true, procs, vars); len(r) != 0 {
			t.Errorf("TokenUnknown references at (%d,%d) in %q = %+v, want empty", tc.line, tc.col, tc.src, r)
		}
		if hl := GetDocumentHighlights(tc.src, tc.line, tc.col, "file:///u.ssl", toks, procs, vars); len(hl) != 0 {
			t.Errorf("TokenUnknown highlights at (%d,%d) in %q = %+v, want empty", tc.line, tc.col, tc.src, hl)
		}
		if pr := PrepareRename(tc.src, tc.line, tc.col, "file:///u.ssl", procs, vars); pr != nil {
			t.Errorf("TokenUnknown prepareRename at (%d,%d) in %q = %+v, want nil", tc.line, tc.col, tc.src, pr)
		}
		if rn := Rename(tc.src, tc.line, tc.col, "nVal", "file:///u.ssl", procs, vars); rn != nil {
			t.Errorf("TokenUnknown rename at (%d,%d) in %q = %+v, want nil", tc.line, tc.col, tc.src, rn)
		}
	}

	// 2. P2: useInText populates s.declaredDotted so cursor on a logical/root segment inside
	//    SQLExecute("SELECT ?a.b.AND + AND?") or SQLExecute("SELECT ?a.AND + a?") never leaks
	//    unrelated outer AND / a.
	for _, tc := range []struct {
		src  string
		line int
		col  int
	}{
		{":DECLARE AND, a.b.AND;\nAND := 1;\na.b.AND := 2;\nSQLExecute(\"SELECT ?a.b.AND + AND?\");\n", 4, 25},
		{":DECLARE a, AND, a.AND;\na := 1;\nAND := 2;\na.AND := 3;\nSQLExecute(\"SELECT ?a.AND + a?\");\n", 5, 21},
	} {
		toks := lexer.NewLexer(tc.src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		if d := FindDefinition(tc.src, tc.line, tc.col, "file:///sql.ssl", procs, vars); d != nil {
			t.Errorf("useInText leaked outer var on definition at (%d,%d) in %q: %+v", tc.line, tc.col, tc.src, d)
		}
		if r := FindReferencesWithScope(tc.src, tc.line, tc.col, "file:///sql.ssl", true, procs, vars); len(r) != 0 {
			t.Errorf("useInText leaked outer var on references at (%d,%d) in %q: %+v", tc.line, tc.col, tc.src, r)
		}
		if hl := GetDocumentHighlights(tc.src, tc.line, tc.col, "file:///sql.ssl", toks, procs, vars); len(hl) != 0 {
			t.Errorf("useInText leaked outer var on highlights at (%d,%d) in %q: %+v", tc.line, tc.col, tc.src, hl)
		}
	}

	// 3. P2: Same-line procedures declaring `:DECLARE a.b;` / `:PARAMETERS a.b;` stay isolated
	//    in hover, definition, references (includeDeclaration=false), and undeclared P2 silence.
	{
		sameLine := ":PROCEDURE P1; :DECLARE a.b; a.b := 1; :ENDPROC; :PROCEDURE P2; :PARAMETERS a.b; :RETURN a.b; :ENDPROC;\n"
		toks := lexer.NewLexer(sameLine).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		p2UseCol := strings.LastIndex(sameLine, "a.b") + 1
		p2DeclCol := strings.Index(sameLine, ":PARAMETERS a.b") + len(":PARAMETERS ") + 1

		h := GetHover(sameLine, 1, p2UseCol, procs, vars)
		if h == nil || !strings.Contains(h.Contents, "**a.b**") || !strings.Contains(h.Contents, "parameter") || strings.Contains(h.Contents, "Column 25") {
			t.Errorf("same-line P2 hover leaked P1: %+v", h)
		}
		def := FindDefinition(sameLine, 1, p2UseCol, "file:///sl.ssl", procs, vars)
		if def == nil || def.Range.Start.Character != p2DeclCol-1 {
			t.Errorf("same-line P2 def = %+v, want char %d", def, p2DeclCol-1)
		}
		refsNoDecl := FindReferencesWithScope(sameLine, 1, p2UseCol, "file:///sl.ssl", false, procs, vars)
		if len(refsNoDecl) != 1 || refsNoDecl[0].Range.Start.Character != p2UseCol-1 {
			t.Errorf("same-line P2 references(includeDeclaration=false) = %+v, want only char %d", refsNoDecl, p2UseCol-1)
		}

		undeclP2 := ":PROCEDURE P1; :DECLARE a.b; a.b := 1; :ENDPROC; :PROCEDURE P2; :RETURN a.b; :ENDPROC;\n"
		toksU := lexer.NewLexer(undeclP2).Tokenize()
		pU := parser.NewParser(toksU)
		astU := pU.Parse()
		procsU, varsU := pU.ExtractProcedures(astU), pU.ExtractVariables()
		uCol := strings.LastIndex(undeclP2, "a.b") + 1
		if h := GetHover(undeclP2, 1, uCol, procsU, varsU); h != nil {
			t.Errorf("same-line undeclared P2 hover leaked P1: %+v", h)
		}
		if d := FindDefinition(undeclP2, 1, uCol, "file:///slu.ssl", procsU, varsU); d != nil {
			t.Errorf("same-line undeclared P2 def leaked P1: %+v", d)
		}
		if r := FindReferencesWithScope(undeclP2, 1, uCol, "file:///slu.ssl", true, procsU, varsU); len(r) != 0 {
			t.Errorf("same-line undeclared P2 refs leaked P1: %+v", r)
		}
		if hl := GetDocumentHighlights(undeclP2, 1, uCol, "file:///slu.ssl", toksU, procsU, varsU); len(hl) != 0 {
			t.Errorf("same-line undeclared P2 highlights leaked P1: %+v", hl)
		}
	}
}

// [spec feature.rename] [spec feature.hover] [spec feature.definition] [spec feature.references] [spec feature.document_highlight]
func TestDecisionPass_Round19DotGluedTailsKeywordHoverAndMultilineHL(t *testing.T) {
	// Defect A (P1): Odd-dot-chain and parity-shifted logical-op tails (`o.b.AND + 1`, `o.b.AND c`,
	// `o.b.OR + 1`, `o.b.NOT c`, `o.b.c.d.AND + 1`, `o.t.AND c`, `o.p.AND.T.`, `{|x| o.b.AND + x}`,
	// `SQLExecute("SELECT ?o.b.AND + AND?")`) must never corrupt on rename or hijack outer variables.
	for _, tc := range []struct {
		src      string
		renLine  int
		renCol   int
		tailLine int
		tailCol  int
		wantLine string
	}{
		{
			src:     ":DECLARE o, b, AND, x;\no := 1; b := 1; AND := 1;\nx := o.b.AND + 1;\n",
			renLine: 1, renCol: 16, tailLine: 3, tailCol: 11,
			wantLine: "x := o.b.AND + 1;",
		},
		{
			src:     ":DECLARE o, b, AND, c, x;\no := 1; b := 1; AND := 1; c := 1;\nx := o.b.AND c;\n",
			renLine: 1, renCol: 16, tailLine: 3, tailCol: 11,
			wantLine: "x := o.b.AND c;",
		},
		{
			src:     ":DECLARE o, b, OR, x;\no := 1; b := 1; OR := 1;\nx := o.b.OR + 1;\n",
			renLine: 1, renCol: 16, tailLine: 3, tailCol: 11,
			wantLine: "x := o.b.OR + 1;",
		},
		{
			src:     ":DECLARE o, b, NOT, c, x;\no := 1; b := 1; NOT := 1; c := 1;\nx := o.b.NOT c;\n",
			renLine: 1, renCol: 16, tailLine: 3, tailCol: 11,
			wantLine: "x := o.b.NOT c;",
		},
		{
			src:     ":DECLARE o, b, c, d, AND, x;\no := 1; b := 1; c := 1; d := 1; AND := 1;\nx := o.b.c.d.AND + 1;\n",
			renLine: 1, renCol: 22, tailLine: 3, tailCol: 15,
			wantLine: "x := o.b.c.d.AND + 1;",
		},
		{
			src:     ":DECLARE o, AND, c, x;\no := 1; AND := 1; c := 1;\nx := o.t.AND c;\n",
			renLine: 1, renCol: 13, tailLine: 3, tailCol: 11,
			wantLine: "x := o.t.AND c;",
		},
		{
			src:     ":DECLARE o, p, AND, x;\no := 1; p := 1; AND := 1;\nx := o.p.AND.T.;\n",
			renLine: 1, renCol: 16, tailLine: 3, tailCol: 11,
			wantLine: "x := o.p.AND.T.;",
		},
		{
			src:     ":DECLARE o, b, AND, fn;\no := 1; b := 1; AND := 1;\nfn := {|x| o.b.AND + x};\n",
			renLine: 1, renCol: 16, tailLine: 3, tailCol: 17,
			wantLine: "fn := {|x| o.b.AND + x};",
		},
		{
			src:     ":DECLARE o, AND;\no := 1; AND := 1;\nSQLExecute(\"SELECT ?o.b.AND + AND?\");\n",
			renLine: 1, renCol: 13, tailLine: 3, tailCol: 26,
			wantLine: "SQLExecute(\"SELECT ?o.b.AND + nSafe?\");",
		},
	} {
		toks := lexer.NewLexer(tc.src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		ren := Rename(tc.src, tc.renLine, tc.renCol, "nSafe", "file:///r19a.ssl", procs, vars)
		if ren == nil {
			t.Fatalf("Defect A rename returned nil for %q", tc.src)
		}
		got := applyProviderEdits(t, tc.src, ren.Changes["file:///r19a.ssl"])
		if !strings.Contains(got, tc.wantLine) {
			t.Errorf("Defect A rename corrupted dot-glued tail:\ngot:\n%s\nwant line: %s", got, tc.wantLine)
		}
		if !strings.Contains(tc.src, "SQLExecute(") {
			if h := GetHover(tc.src, tc.tailLine, tc.tailCol, procs, vars); h != nil {
				t.Errorf("Defect A hover at (%d,%d) in %q = %+v, want nil", tc.tailLine, tc.tailCol, tc.src, h)
			}
		}
		if d := FindDefinition(tc.src, tc.tailLine, tc.tailCol, "file:///r19a.ssl", procs, vars); d != nil {
			t.Errorf("Defect A def at (%d,%d) in %q = %+v, want nil", tc.tailLine, tc.tailCol, tc.src, d)
		}
		if r := FindReferencesWithScope(tc.src, tc.tailLine, tc.tailCol, "file:///r19a.ssl", true, procs, vars); len(r) != 0 {
			t.Errorf("Defect A refs at (%d,%d) in %q = %+v, want empty", tc.tailLine, tc.tailCol, tc.src, r)
		}
		if hl := GetDocumentHighlights(tc.src, tc.tailLine, tc.tailCol, "file:///r19a.ssl", toks, procs, vars); len(hl) != 0 {
			t.Errorf("Defect A hl at (%d,%d) in %q = %+v, want empty", tc.tailLine, tc.tailCol, tc.src, hl)
		}
		if pr := PrepareRename(tc.src, tc.tailLine, tc.tailCol, "file:///r19a.ssl", procs, vars); pr != nil {
			t.Errorf("Defect A prepareRename at (%d,%d) in %q = %+v, want nil", tc.tailLine, tc.tailCol, tc.src, pr)
		}
		if rn := Rename(tc.src, tc.tailLine, tc.tailCol, "nSafe", "file:///r19a.ssl", procs, vars); rn != nil {
			t.Errorf("Defect A tail rename at (%d,%d) in %q = %+v, want nil", tc.tailLine, tc.tailCol, tc.src, rn)
		}
	}

	// Defect C (P2): GetHover must return nil on unknown/non-standard colon keywords
	// (`:FOO;`, `:Len;`, `:ENDFOR;`, `:LABEL1;`, `:MyProc;`, `:NIL;`) while preserving
	// valid `:IF`, `.T.`, `.AND.`, `.NOT.bDone`, and `NIL` (including right edge).
	for _, tc := range []struct {
		src  string
		line int
		col  int
	}{
		{":DECLARE FOO;\nFOO := 1;\n:FOO;\n", 3, 3},
		{":DECLARE x;\n:Len;\n", 2, 3},
		{":DECLARE ENDFOR;\nENDFOR := 1;\n:ENDFOR;\n", 3, 3},
		{":DECLARE LABEL1;\nLABEL1 := 1;\n:LABEL1;\n", 3, 3},
		{":PROCEDURE MyProc;\n:ENDPROC;\n:MyProc;\n", 3, 3},
		{":DECLARE x;\n:NIL;\n", 2, 3},
	} {
		toks := lexer.NewLexer(tc.src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		if h := GetHover(tc.src, tc.line, tc.col, p.ExtractProcedures(ast), p.ExtractVariables()); h != nil {
			t.Errorf("Defect C GetHover on unknown keyword in %q = %+v, want nil", tc.src, h)
		}
	}
	// Verify valid keyword & NIL hovers still work (including right edge of NIL).
	{
		okSrc := ":DECLARE x;\nx := NIL;\n:IF .T. .AND. .F.;\n:ENDIF;\n"
		p := parser.NewParser(lexer.NewLexer(okSrc).Tokenize())
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		if h := GetHover(okSrc, 2, 6, procs, vars); h == nil || !strings.Contains(h.Contents, "NIL") {
			t.Errorf("NIL hover regressed: %+v", h)
		}
		if h := GetHover(okSrc, 2, 9, procs, vars); h == nil || !strings.Contains(h.Contents, "NIL") {
			t.Errorf("NIL right-edge hover regressed: %+v", h)
		}
		if h := GetHover(okSrc, 3, 2, procs, vars); h == nil || !strings.Contains(h.Contents, ":IF") {
			t.Errorf(":IF hover regressed: %+v", h)
		}
	}

	// Defect D (P2/P3): GetDocumentHighlights inside multi-line strings inside code blocks.
	{
		ml1 := ":DECLARE a, AND, fn;\na := 1;\nAND := 2;\nfn := {|a.AND| SQLExecute(\"SELECT 1\nWHERE x = ?a.AND + a?\")};\n"
		toks1 := lexer.NewLexer(ml1).Tokenize()
		p1 := parser.NewParser(toks1)
		ast1 := p1.Parse()
		hl1 := GetDocumentHighlights(ml1, 5, 20, "file:///ml1.ssl", toks1, p1.ExtractProcedures(ast1), p1.ExtractVariables())
		if len(hl1) != 3 {
			t.Errorf("Defect D multi-line code-block SQL highlight (a) = %+v, want 3", hl1)
		}

		ml2 := ":DECLARE sId, fn;\nsId := 1;\nfn := {|x| SQLExecute(\"SELECT 1\nWHERE id = ?sId?\")};\n"
		toks2 := lexer.NewLexer(ml2).Tokenize()
		p2 := parser.NewParser(toks2)
		ast2 := p2.Parse()
		hl2 := GetDocumentHighlights(ml2, 4, 14, "file:///ml2.ssl", toks2, p2.ExtractProcedures(ast2), p2.ExtractVariables())
		if len(hl2) != 3 {
			t.Errorf("Defect D multi-line code-block SQL highlight (sId) = %+v, want 3", hl2)
		}
	}
}

// [spec feature.hover] [spec feature.definition] [spec feature.references] [spec feature.document_highlight] [spec feature.rename]
func TestDecisionPass_Round20ParityChainedDottedAndDotGluedNil(t *testing.T) {
	// Defect 3 (P2): Parity-shifted `.t.`/`.f.` chains (`o.t.a.b`, `o.f.a.b`, `o.p.q.t.a.b`,
	// `o.p.AND.T.a.b`, `o.t.a.AND`, `o.t.a.v2_3`, `{|a.b| o.t.a.b + 1}`) must never leak
	// unrelated `:DECLARE a.b;`, `:DECLARE a.AND;`, `:DECLARE _3;`, or `{|a.b| ...}` in
	// hover, definition, references, documentHighlight, prepareRename, or rename.
	for _, tc := range []struct {
		src  string
		line int
		cols []int
	}{
		{":DECLARE o, a.b, x;\no := 1; a.b := 1;\nx := o.t.a.b;\n", 3, []int{10, 11, 12}},
		{":DECLARE o, a.b, x;\no := 1; a.b := 1;\nx := o.f.a.b;\n", 3, []int{10, 12}},
		{":DECLARE o, a.b, x;\no := 1; a.b := 1;\nx := o.p.q.t.a.b;\n", 3, []int{14, 16}},
		{":DECLARE o, a.b, x;\no := 1; a.b := 1;\nx := o.p.AND.T.a.b;\n", 3, []int{16, 18}},
		{":DECLARE o, a.AND, x;\no := 1; a.AND := 1;\nx := o.t.a.AND;\n", 3, []int{10, 12, 13, 14}},
		{":DECLARE o, a.v2_3, _3, x;\no := 1; a.v2_3 := 1; _3 := 1;\nx := o.t.a.v2_3;\n", 3, []int{10, 12, 13, 14, 15}},
		{":DECLARE o, fn;\no := 1;\nfn := {|a.b| o.t.a.b + 1};\n", 3, []int{18, 19, 20}},
	} {
		toks := lexer.NewLexer(tc.src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		for _, col := range tc.cols {
			if h := GetHover(tc.src, tc.line, col, procs, vars); h != nil {
				t.Errorf("parity chain hover at (%d,%d) in %q = %+v, want nil", tc.line, col, tc.src, h)
			}
			if d := FindDefinition(tc.src, tc.line, col, "file:///r20.ssl", procs, vars); d != nil {
				t.Errorf("parity chain def at (%d,%d) in %q = %+v, want nil", tc.line, col, tc.src, d)
			}
			if r := FindReferencesWithScope(tc.src, tc.line, col, "file:///r20.ssl", true, procs, vars); len(r) != 0 {
				t.Errorf("parity chain refs at (%d,%d) in %q = %+v, want empty", tc.line, col, tc.src, r)
			}
			if hl := GetDocumentHighlights(tc.src, tc.line, col, "file:///r20.ssl", toks, procs, vars); len(hl) != 0 {
				t.Errorf("parity chain hl at (%d,%d) in %q = %+v, want empty", tc.line, col, tc.src, hl)
			}
			if pr := PrepareRename(tc.src, tc.line, col, "file:///r20.ssl", procs, vars); pr != nil {
				t.Errorf("parity chain prepareRename at (%d,%d) in %q = %+v, want nil", tc.line, col, tc.src, pr)
			}
		}
	}

	// Defect 4 (P3): Dot-glued NIL (`o.b.NIL`, `o.t.NIL`, `o.p.NIL.T.`, `{|y| o.b.NIL + y}`)
	// must return nil on GetHover while standalone `NIL` and `.NOT.NIL` keep literal hover.
	nilSrc := ":DECLARE o, b, p, x;\no := 1; b := 1; p := 1;\nx := o.b.NIL;\nx := o.t.NIL;\nx := o.p.NIL.T.;\nx := {|y| o.b.NIL + y};\nx := NIL;\nx := .NOT.NIL;\n"
	pN := parser.NewParser(lexer.NewLexer(nilSrc).Tokenize())
	astN := pN.Parse()
	procsN, varsN := pN.ExtractProcedures(astN), pN.ExtractVariables()
	for _, pos := range [][2]int{
		{3, 10}, {3, 11}, {3, 12},
		{4, 10}, {4, 11}, {4, 12},
		{5, 10}, {5, 11}, {5, 12},
		{6, 15}, {6, 16}, {6, 17},
	} {
		if h := GetHover(nilSrc, pos[0], pos[1], procsN, varsN); h != nil {
			t.Errorf("dot-glued NIL hover at %v = %+v, want nil", pos, h)
		}
	}
	for _, pos := range [][2]int{{7, 6}, {7, 9}, {8, 11}, {8, 13}} {
		if h := GetHover(nilSrc, pos[0], pos[1], procsN, varsN); h == nil || !strings.Contains(h.Contents, "**NIL**") {
			t.Errorf("standalone NIL hover at %v = %+v, want NIL literal", pos, h)
		}
	}
}

// [spec diag.scientific_notation] [spec diag.unexpected_token] [spec feature.code_actions]
func TestDecisionPass_ScientificNotationTighteningAndFix(t *testing.T) {
	opts := DefaultDiagnosticOptions()

	// 1. Bare `2e;`, trailing non-digits `1e0AND`, `.5evil`, `9E+nVar`, and
	// glued trailing garbage (`9E+1AND`, `.5e+1AND`, `7e2.5`, `9E+1e2`) are NOT
	// scientific_notation and MUST report unexpected_token (never validate clean
	// and never suggest or apply invalid SSL fixes).
	for _, src := range []string{
		":DECLARE x;\nx := 2e;\n",
		":DECLARE x;\nx := 1e0AND;\n",
		":DECLARE x;\nx := .5evil;\n",
		":DECLARE x, nVar;\nnVar := 1;\nx := 9E+nVar;\n",
		":DECLARE x;\nx := 9E+1AND;\n",
		":DECLARE x;\nx := .5e+1AND;\n",
		":DECLARE x;\nx := 7e2.5;\n",
		":DECLARE x;\nx := 9E+1e2;\n",
		":DECLARE x, b;\nb := .T.;\nx := 1e5.AND.b;\n",
		":DECLARE n, b;\nn := 1;\nb := .T.;\n:IF n > 1e5.AND.b;\n:ENDIF;\n",
		":DECLARE x, b;\nb := .T.;\nx := 9E+1.AND.b;\n",
		":DECLARE x, b;\nb := .T.;\nx := 1e5.NOT.b;\n",
		":DECLARE x;\nx := 1e5.T.;\n",
		":DECLARE foo, x;\nfoo := 1;\nx := foo.5e1;\n",
		":DECLARE x;\nx := (1).5e1;\n",
		":DECLARE a, x;\na := {1};\nx := a[1].5e1;\n",
		":DECLARE x;\nx := {|a| a}.5e1;\n",
		":DECLARE x;\nx := {|a| a}7e2;\n",
		":DECLARE x;\nx := 1;\nx++.5e1;\n",
		":DECLARE x;\nx := 1;\nx--7e2;\n",
		":DECLARE x;\nx := 7e2(1);\n",
		":DECLARE x;\nx := .5e1(1);\n",
		":DECLARE x;\nx := 7e2\"a\";\n",
		":DECLARE x;\nx := 9E+1\"a\";\n",
		":DECLARE x;\nx := 7e2{|a| a};\n",
		":DECLARE x;\nx := 7e2{1};\n",
		":DECLARE x;\nx := 7e2:ENDIF;\n",
		":DECLARE x;\nx := 7e2!1;\n",
		":DECLARE x;\nx := 9E+1!1;\n",
		":DECLARE x;\nx := .5e1!1;\n",
		"7e2:=1;\n",
		"7e2+=1;\n",
		"7e2++;\n",
		".5e1:=1;\n",
	} {
		diags := GetDiagnostics(src, opts)
		hasError := false
		for _, d := range diags {
			if d.Code == CodeScientificNotation {
				t.Errorf("%q: falsely reported as scientific_notation (%s)", src, d.Message)
			}
			if d.Severity == SeverityError {
				hasError = true
			}
		}
		if !hasError {
			t.Errorf("%q: expected error diagnostic, got %+v", src, diags)
		}
		actions := GetCodeActions(src, nil, nil, nil, diags, Range{End: Position{Line: 9}}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
		if len(actions) != 0 {
			t.Errorf("%q: expected no source.fixAll action, got %+v", src, actions)
		}
	}

	// 1a. Spaced invalid contexts around a scientific notation literal (`7e2 := 1;`,
	// `7e2 += 1;`, `x := 7e2 ! 1;`, `x := 7e2 .NOT. .T.;`, `x := 1 7e2;`,
	// `:IF 7e2;`, `:WHILE 7e2;`, `x := 7e2 .OR. b;`, `:IF 7e2 .AND. b;`, `:IF 7e2 OR b;`)
	// must NOT offer a quick fix / Fix All edit that introduces a new SeverityError (A13).
	for _, src := range []string{
		"7e2 := 1;\n",
		"7e2 += 1;\n",
		":DECLARE x;\nx := 7e2 ! 1;\n",
		":DECLARE x;\nx := 7e2 .NOT. .T.;\n",
		":IF 7e2;\n:ENDIF;\n",
		":WHILE 7e2;\n:ENDWHILE;\n",
		":DECLARE b, x;\nb := .T.;\nx := 7e2 .OR. b;\n",
		":DECLARE b;\nb := .T.;\n:IF 7e2 .AND. b;\n:ENDIF;\n",
		":DECLARE a, x;\na := {1};\nx := a[1e-1];\n",
		":BEGINCASE;\n:CASE 7e2;\n    :EXITCASE;\n:ENDCASE;\n",
	} {
		diags := GetDiagnostics(src, opts)
		actions := GetCodeActions(src, nil, nil, nil, diags, wholeText(src), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
		if len(actions) != 0 {
			t.Errorf("%q: expected no source.fixAll action (would add SeverityError), got %+v", src, actions)
		}
		for _, a := range GetCodeActions(src, nil, nil, nil, diags, wholeText(src), CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false) {
			if len(a.Diagnostics) == 1 && a.Diagnostics[0].Code == CodeScientificNotation && !strings.HasPrefix(a.Title, "Suppress") {
				t.Errorf("%q: offered scientific_notation quick fix (would add SeverityError): %+v", src, a)
			}
		}
	}
	// Bare `OR`/`AND` after `7e2` (`:IF 7e2 OR b;`) must not apply scientific_notation fix
	// (otherwise Fix All fixes both and introduces non_logical_condition).
	for _, src := range []string{
		":DECLARE b;\nb := .T.;\n:IF 7e2 OR b;\n:ENDIF;\n",
		":DECLARE b, x;\nb := .T.;\nx := 7e2 AND b;\n",
	} {
		diags := GetDiagnostics(src, opts)
		for _, a := range GetCodeActions(src, nil, nil, nil, diags, wholeText(src), CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false) {
			if len(a.Diagnostics) == 1 && a.Diagnostics[0].Code == CodeScientificNotation && !strings.HasPrefix(a.Title, "Suppress") {
				t.Errorf("%q: offered scientific_notation fix before bare logical op: %+v", src, a)
			}
		}
	}

	// Combining dot_property_access + scientific_notation in a fractional subscript
	// (`o.a[1e-1]`, `o:p.a[1e-1]`, `GetArr(o.x)[1e-1]`) under source.fixAll must NOT
	// apply 1e-1 -> 1.0e-1 and introduce array_index_whole_number (A13).
	for _, tc := range []struct {
		in   string
		want string
	}{
		{":DECLARE o, x;\no := CreateUdObject();\nx := o.a[1e-1];\n", "x := o:a[1e-1];"},
		{":DECLARE o, x;\no := CreateUdObject();\nx := o:p.a[1e-1];\n", "x := o:p:a[1e-1];"},
		{":DECLARE o, x;\no := CreateUdObject();\nx := GetArr(o.x)[1e-1];\n", "x := GetArr(o:x)[1e-1];"},
	} {
		cur := tc.in
		for range 4 {
			actions := GetCodeActions(cur, nil, nil, nil, GetDiagnostics(cur, opts), wholeText(cur), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
			if len(actions) == 0 {
				break
			}
			next := applyProviderEdits(t, cur, actions[0].Edits)
			if next == cur {
				break
			}
			cur = next
		}
		if !strings.Contains(cur, tc.want) {
			t.Errorf("combined subscript fixAll %q:\n got: %q\nwant substring: %q", tc.in, cur, tc.want)
		}
		for _, d := range GetDiagnostics(cur, opts) {
			if d.Code == CodeArrayIndexWholeNumber {
				t.Errorf("combined subscript fixAll %q introduced array_index_whole_number: %+v\n%s", tc.in, d, cur)
			}
		}
	}
	// 1b. Digit-split dot-members (`o.v2e3`, `o.v2e+3`, `o.v2e-3`, `a[1].v2e3`)
	// and unquoted paths (`ExecFunction(Orders.V2e3)`, `RunDS(Orders.V2e3, {1})`,
	// `CreateUdObject(Rules.R2e1)`, `ExecFunction(Orders.V2e+3)`) must NEVER emit
	// scientific_notation and must converge cleanly under Fix All.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{":DECLARE o, x;\no := CreateUdObject();\nx := o.v2e3;\n", "x := o:v2e3;"},
		{":DECLARE o, x;\no := CreateUdObject();\nx := o.v2e+3;\n", "x := o:v2e+3;"},
		{":DECLARE o, x;\no := CreateUdObject();\nx := o.v2e-3;\n", "x := o:v2e-3;"},
		{":DECLARE a, x;\na := {CreateUdObject()};\nx := a[1].v2e3;\n", "x := a[1]:v2e3;"},
		{"ExecFunction(Orders.V2e3);\n", `ExecFunction("Orders.V2e3");`},
		{"RunDS(Orders.V2e3, {1});\n", `RunDS("Orders.V2e3", {1});`},
		{"CreateUdObject(Rules.R2e1);\n", `CreateUdObject("Rules.R2e1");`},
		{"ExecFunction(Orders.V2e+3);\n", "ExecFunction(Orders.V2e+3);"},
	} {
		diags := GetDiagnostics(tc.in, opts)
		for _, d := range diags {
			if d.Code == CodeScientificNotation {
				t.Errorf("%q: falsely emitted scientific_notation: %+v", tc.in, diags)
			}
		}
		cur := tc.in
		for pass := range 4 {
			actions := GetCodeActions(cur, nil, nil, nil, GetDiagnostics(cur, opts), wholeText(cur), CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
			if len(actions) == 0 {
				break
			}
			next := applyProviderEdits(t, cur, actions[0].Edits)
			if next == cur {
				break
			}
			cur = next
			if pass == 3 {
				t.Errorf("%q: source.fixAll failed to converge: %q", tc.in, cur)
			}
		}
		if !strings.Contains(cur, tc.want) {
			t.Errorf("%q: Fix All got %q, want %q", tc.in, cur, tc.want)
		}
	}

	// 2. Genuine missing-decimal / missing-leading-digit forms report scientific_notation
	// and Fix All repairs each to valid SSL with zero diagnostics.
	for _, tc := range []struct {
		in   string
		want string
	}{
		{":DECLARE x;\nx := 7e2;\n", ":DECLARE x;\nx := 7.0e2;\n"},
		{":DECLARE x;\nx := 9E+1;\n", ":DECLARE x;\nx := 9.0E+1;\n"},
		{":DECLARE x;\nx := 3e-2;\n", ":DECLARE x;\nx := 3.0e-2;\n"},
		{":DECLARE x;\nx := .5e1;\n", ":DECLARE x;\nx := 0.5e1;\n"},
		{":DECLARE x;\nx := .5e-2;\n", ":DECLARE x;\nx := 0.5e-2;\n"},
		{":DECLARE n, b;\nn := 1;\nb := .T.;\n:IF n > 1e5 .AND. b;\n:ENDIF;\n", ":DECLARE n, b;\nn := 1;\nb := .T.;\n:IF n > 1.0e5 .AND. b;\n:ENDIF;\n"},
	} {
		diags := GetDiagnostics(tc.in, opts)
		actions := GetCodeActions(tc.in, nil, nil, nil, diags, Range{End: Position{Line: 9}}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
		if len(actions) != 1 {
			t.Fatalf("%q: expected 1 source.fixAll action, got %+v (diags=%+v)", tc.in, actions, diags)
		}
		got := applyProviderEdits(t, tc.in, actions[0].Edits)
		if got != tc.want {
			t.Errorf("Fix All %q: got %q, want %q", tc.in, got, tc.want)
		}
		if after := GetDiagnostics(got, opts); len(after) != 0 {
			t.Errorf("post-fix diagnostics on %q: %+v", got, after)
		}
	}
}

// [spec diag.named_sql_param_unsupported] [spec feature.formatting/A21]
func TestDecisionPass_GetSSLDatasetSQLRulesAndInlineSQLByUse(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true

	// 1. GetSSLDataset triggers named_sql_param_unsupported (mentioning @name) and SQL advisories.
	bad := `:DECLARE oDs;
oDs := GetSSLDataset("SELECT * FROM ORDERS WHERE ID = ?nId?", {}, {});
`
	diags := GetDiagnostics(bad, opts)
	var hasNamedParam, hasSelectStar bool
	for _, d := range diags {
		if d.Code == CodeNamedSqlParamUnsupported && strings.Contains(d.Message, "@name") {
			hasNamedParam = true
		}
		if d.Code == CodeSQLSelectStar {
			hasSelectStar = true
		}
	}
	if !hasNamedParam || !hasSelectStar {
		t.Fatalf("GetSSLDataset expected named_sql_param_unsupported(@name) and sql_select_star, got %+v", diags)
	}

	// 2. GetSSLDataset triggers sql_injection on concatenated input.
	inj := `:DECLARE oDs, sId;
sId := "1";
oDs := GetSSLDataset("SELECT ID FROM ORDERS WHERE ID = '" + sId + "'", {}, {});
`
	var hasInj bool
	for _, d := range GetDiagnostics(inj, DefaultDiagnosticOptions()) {
		if d.Code == CodeSqlInjection {
			hasInj = true
		}
	}
	if !hasInj {
		t.Fatal("GetSSLDataset did not trigger sql_injection")
	}

	// 3. Valid GetSSLDataset with @name markers emits no errors.
	good := `:DECLARE oDs, nId;
nId := 1;
oDs := GetSSLDataset("SELECT ID FROM ORDERS WHERE ID = @nId", {"nId"}, {nId});
`
	if got := GetDiagnostics(good, DefaultDiagnosticOptions()); len(got) != 0 {
		t.Fatalf("valid GetSSLDataset emitted diagnostics: %+v", got)
	}

	// 4. Unclosed :PROCEDURE inside :BEGININLINECODE must not corrupt sqlStringsByUse scopes.
	src := ":DECLARE sSQL, aRows;\n:BEGININLINECODE Q;\n:PROCEDURE Fake;\n:ENDINLINECODE;\nsSQL := \"select id, name from orders where status = 'A' and active = 1 order by id\";\naRows := SQLExecute(sSQL);\n"
	fmtOpts := DefaultFormattingOptions()
	fmtOpts.MaxLineLength = 40
	edits := FormatDocument(src, fmtOpts)
	if len(edits) != 1 || !strings.Contains(edits[0].NewText, "SELECT id, name") {
		t.Fatalf("inline :PROCEDURE corrupted sqlStringsByUse formatting: %+v", edits)
	}
}

// [spec feature.rename] [spec diag.dot_property_access] [spec diag.unexpected_token]
func TestDecisionPass_Round21DigitLogicalSegmentsAndCodeBlockAdjacency(t *testing.T) {
	// 1. Defect #1a (P1): Zero-whitespace digit-continued logical-named dotted
	//    segments (a.AND2_3, a.OR2_3, a.NOT2_3, o.AND2_3, o.t.a.AND2_3, SQL ?o.AND2_3 + _3?)
	//    must stay whole dotted names so renaming / finding references / highlighting `_3`
	//    never corrupts them.
	for _, tc := range []struct {
		name     string
		src      string
		line     int
		col      int
		want     string
		wantRefs int
		strictOK bool
	}{
		{
			name:     "declared a.AND2_3",
			src:      ":DECLARE a.AND2_3, _3, x;\na.AND2_3 := 1;\n_3 := 2;\nx := a.AND2_3 + _3;\n",
			line:     1,
			col:      20,
			want:     ":DECLARE a.AND2_3, nNew, x;\na.AND2_3 := 1;\nnNew := 2;\nx := a.AND2_3 + nNew;\n",
			wantRefs: 3,
			strictOK: true,
		},
		{
			name:     "declared a.OR2_3",
			src:      ":DECLARE a.OR2_3, _3, x;\na.OR2_3 := 1;\n_3 := 2;\nx := a.OR2_3 + _3;\n",
			line:     1,
			col:      19,
			want:     ":DECLARE a.OR2_3, nNew, x;\na.OR2_3 := 1;\nnNew := 2;\nx := a.OR2_3 + nNew;\n",
			wantRefs: 3,
			strictOK: true,
		},
		{
			name:     "declared a.NOT2_3",
			src:      ":DECLARE a.NOT2_3, _3, x;\na.NOT2_3 := 1;\n_3 := 2;\nx := a.NOT2_3 + _3;\n",
			line:     1,
			col:      20,
			want:     ":DECLARE a.NOT2_3, nNew, x;\na.NOT2_3 := 1;\nnNew := 2;\nx := a.NOT2_3 + nNew;\n",
			wantRefs: 3,
			strictOK: true,
		},
		{
			name:     "code block param a.AND2_3",
			src:      ":DECLARE fn, _3;\n_3 := 1;\nfn := {|a.AND2_3| a.AND2_3 + _3};\n",
			line:     2,
			col:      1,
			want:     ":DECLARE fn, nNew;\nnNew := 1;\nfn := {|a.AND2_3| a.AND2_3 + nNew};\n",
			wantRefs: 3,
			strictOK: true,
		},
		{
			name:     "code block param _3 with o.AND2_3",
			src:      ":DECLARE fn, o;\nfn := {|_3| o.AND2_3 + _3};\n",
			line:     2,
			col:      9,
			want:     ":DECLARE fn, o;\nfn := {|nNew| o.AND2_3 + nNew};\n",
			wantRefs: 2,
		},
		{
			name:     "undeclared o.AND2_3 o.t.a.AND2_3 o.b.a.OR2_3",
			src:      ":DECLARE o, _3, x;\n_3 := 1;\nx := o.AND2_3 + o.OR2_3 + o.NOT2_3 + o.t.a.AND2_3 + o.b.a.OR2_3 + _3;\n",
			line:     2,
			col:      1,
			want:     ":DECLARE o, nNew, x;\nnNew := 1;\nx := o.AND2_3 + o.OR2_3 + o.NOT2_3 + o.t.a.AND2_3 + o.b.a.OR2_3 + nNew;\n",
			wantRefs: 3,
		},
		{
			name:     "SQL placeholder ?o.AND2_3 + _3?",
			src:      ":DECLARE o, _3, a;\n_3 := 1;\na := SQLExecute(\"SELECT ?o.AND2_3 + _3?\");\n",
			line:     2,
			col:      1,
			want:     ":DECLARE o, nNew, a;\nnNew := 1;\na := SQLExecute(\"SELECT ?o.AND2_3 + nNew?\");\n",
			wantRefs: 3,
		},
		{
			name:     "rename head a alongside a.AND2",
			src:      ":DECLARE a, x;\na := 1;\nx := a.AND2 + a;\n",
			line:     2,
			col:      1,
			want:     ":DECLARE nNew, x;\nnNew := 1;\nx := a.AND2 + nNew;\n",
			wantRefs: 3,
		},
	} {
		if tc.strictOK {
			strict := DefaultDiagnosticOptions()
			strict.CheckUndeclaredVars = true
			if diags := GetDiagnostics(tc.src, strict); len(diags) != 0 {
				t.Errorf("%s: strict diagnostics = %+v, want none", tc.name, diags)
			}
		}
		toks := lexer.NewLexer(tc.src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		ren := Rename(tc.src, tc.line, tc.col, "nNew", "file:///r21.ssl", procs, vars)
		if ren == nil {
			t.Fatalf("%s: Rename returned nil", tc.name)
		}
		got := applyProviderEdits(t, tc.src, ren.Changes["file:///r21.ssl"])
		if got != tc.want {
			t.Errorf("%s: Rename produced:\n%s\nwant:\n%s", tc.name, got, tc.want)
		}
		refs := FindReferencesWithScope(tc.src, tc.line, tc.col, "file:///r21.ssl", true, procs, vars)
		if len(refs) != tc.wantRefs {
			t.Errorf("%s: FindReferencesWithScope returned %d refs (%+v), want %d", tc.name, len(refs), refs, tc.wantRefs)
		}
		hls := GetDocumentHighlights(tc.src, tc.line, tc.col, "file:///r21.ssl", toks, procs, vars)
		if len(hls) != tc.wantRefs {
			t.Errorf("%s: GetDocumentHighlights returned %d highlights (%+v), want %d", tc.name, len(hls), hls, tc.wantRefs)
		}
	}

	// 2. Defect #1b (P1): Digit-continued `.AND2`/`.AND2_3` must NOT emit bogus
	//    unexpected_token ("the operator is written '.AND.'"): o.AND2 / o.AND2_3 /
	//    undeclared a.AND2_3 := 1 emit dot_property_access, ExecFunction(Cat.AND2)
	//    emits only execfunction_missing_quotes, while spaced `b .AND 2` and float
	//    `b .AND2.5` still emit unexpected_token.
	for _, tc := range []struct {
		name     string
		src      string
		wantCode string
		forbid   string
	}{
		{"o.AND2", ":DECLARE o, x;\nx := o.AND2;\n", CodeDotPropertyAccess, CodeUnexpectedToken},
		{"o.AND2_3", ":DECLARE o, x;\nx := o.AND2_3;\n", CodeDotPropertyAccess, CodeUnexpectedToken},
		{"o.OR2_3", ":DECLARE o, x;\nx := o.OR2_3;\n", CodeDotPropertyAccess, CodeUnexpectedToken},
		{"o.NOT2_3", ":DECLARE o, x;\nx := o.NOT2_3;\n", CodeDotPropertyAccess, CodeUnexpectedToken},
		{"undeclared a.AND2_3 :=", "a.AND2_3 := 1;\n", CodeDotPropertyAccess, CodeUnexpectedToken},
		{"ExecFunction(Cat.AND2)", "ExecFunction(Cat.AND2);\n", CodeExecFunctionMissingQuotes, CodeUnexpectedToken},
		{"spaced b .AND 2", ":DECLARE b;\n:IF b .AND 2;\n:ENDIF;\n", CodeUnexpectedToken, CodeDotPropertyAccess},
		{"float b .AND2.5", ":DECLARE b;\n:IF b .AND2.5 > 0;\n:ENDIF;\n", CodeUnexpectedToken, CodeDotPropertyAccess},
	} {
		diags := GetDiagnostics(tc.src, DefaultDiagnosticOptions())
		var sawWant, sawForbid bool
		for _, d := range diags {
			if d.Code == tc.wantCode {
				sawWant = true
			}
			if d.Code == tc.forbid {
				sawForbid = true
			}
		}
		if !sawWant || sawForbid {
			t.Errorf("%s: diags = %+v, want %s and forbid %s", tc.name, diags, tc.wantCode, tc.forbid)
		}
	}

	//    A procedure may have such a name, which is then no member.
	for _, name := range []string{"o.AND2", "o.OR2_3", "o.NOT2"} {
		src := ":PROCEDURE " + name + ";\n:RETURN 1;\n:ENDPROC;\n"
		if got := codesOf(t, src, DefaultDiagnosticOptions(), CodeDotPropertyAccess); len(got) != 0 {
			t.Errorf("%q: %v, want no dot_property_access", src, got)
		}
	}

	// 3. Adjacency guard in dottedNameFromOpt: `{|a|.b}` must not merge header `a`
	//    with body `.b` across the stripped `|` delimiter into outer `a.b`.
	{
		src := ":DECLARE a.b, fn;\nfn := {|a|.b};\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		block := CodeBlockAt(toks, 2, 9)
		if block == nil {
			t.Fatal("CodeBlockAt({|a|.b}) = nil")
		}
		procs, vars = block.SymbolsIn(toks, 2, 9, procs, vars)
		h := GetHover(src, 2, 9, procs, vars)
		if h == nil || !strings.Contains(h.Contents, "code block parameter") || strings.Contains(h.Contents, "a.b") {
			t.Errorf("Hover on param a in {|a|.b} = %+v, want code block parameter a", h)
		}
	}
}

// [spec feature.rename] [spec feature.hover] [spec feature.references] [spec feature.document_highlight]
func TestDecisionPass_Round22DotGluedDigitSuffixAndParityKeywordHover(t *testing.T) {
	// 1. Defect #1 (P1): Digit-continued dot-property suffixes after non-identifier
	//    receivers or whitespace (`GetObj().v2_3`, `aRows[1].AND2_3`, `(o).AND2_3`,
	//    `o .AND2_3`, `o\n.AND2_3`, `o:p .v2_3`, `o.b.2_3`, `o.t.2_3`, `GetObj().v2a`,
	//    code blocks, SQL placeholders, ExecUdf) must never be renamed/referenced/highlighted.
	for _, tc := range []struct {
		name     string
		src      string
		line     int
		col      int
		want     string
		wantRefs int
	}{
		{
			name: "GetObj().v2_3",
			src:  ":DECLARE _3, x;\n_3 := 1;\nx := GetObj().v2_3 + _3;\n",
			line: 2, col: 1,
			want:     ":DECLARE nNew, x;\nnNew := 1;\nx := GetObj().v2_3 + nNew;\n",
			wantRefs: 3,
		},
		{
			name: "GetObj().AND2_3",
			src:  ":DECLARE _3, x;\n_3 := 1;\nx := GetObj().AND2_3 + _3;\n",
			line: 2, col: 1,
			want:     ":DECLARE nNew, x;\nnNew := 1;\nx := GetObj().AND2_3 + nNew;\n",
			wantRefs: 3,
		},
		{
			name: "aRows[1].v2_3 and aRows[1].AND2_3",
			src:  ":DECLARE aRows, _3, x;\n_3 := 1;\nx := aRows[1].v2_3 + aRows[1].AND2_3 + _3;\n",
			line: 2, col: 1,
			want:     ":DECLARE aRows, nNew, x;\nnNew := 1;\nx := aRows[1].v2_3 + aRows[1].AND2_3 + nNew;\n",
			wantRefs: 3,
		},
		{
			name: "grouped and spaced receivers",
			src:  ":DECLARE o, _3, x;\n_3 := 1;\nx := (o).AND2_3 + o .v2_3 + o .AND2_3 + o\n.AND2_3 + o:p .v2_3 + o.b.2_3 + o.t.2_3 + _3;\n",
			line: 2, col: 1,
			want:     ":DECLARE o, nNew, x;\nnNew := 1;\nx := (o).AND2_3 + o .v2_3 + o .AND2_3 + o\n.AND2_3 + o:p .v2_3 + o.b.2_3 + o.t.2_3 + nNew;\n",
			wantRefs: 3,
		},
		{
			name: "GetObj().v2a",
			src:  ":DECLARE a, x;\na := 1;\nx := GetObj().v2a + a;\n",
			line: 2, col: 1,
			want:     ":DECLARE nNew, x;\nnNew := 1;\nx := GetObj().v2a + nNew;\n",
			wantRefs: 3,
		},
		{
			name: "code blocks with non-ident receivers",
			src:  ":DECLARE fn, o, aRows, _3;\n_3 := 1;\nfn := {|y| GetObj().AND2_3 + aRows[1].v2_3 + o .AND2_3 + _3 + y};\n",
			line: 2, col: 1,
			want:     ":DECLARE fn, o, aRows, nNew;\nnNew := 1;\nfn := {|y| GetObj().AND2_3 + aRows[1].v2_3 + o .AND2_3 + nNew + y};\n",
			wantRefs: 3,
		},
		{
			name: "SQL placeholder ?GetObj().AND2_3 + _3?",
			src:  ":DECLARE _3, a;\n_3 := 1;\na := SQLExecute(\"SELECT ?GetObj().AND2_3 + _3?\");\n",
			line: 2, col: 1,
			want:     ":DECLARE nNew, a;\nnNew := 1;\na := SQLExecute(\"SELECT ?GetObj().AND2_3 + nNew?\");\n",
			wantRefs: 3,
		},
		{
			name: "ExecUdf GetObj().AND2_3 + _3",
			src:  ":DECLARE _3, x;\n_3 := 1;\nx := ExecUdf(\"GetObj().AND2_3 + _3\");\n",
			line: 2, col: 1,
			want:     ":DECLARE nNew, x;\nnNew := 1;\nx := ExecUdf(\"GetObj().AND2_3 + nNew\");\n",
			wantRefs: 3,
		},
	} {
		toks := lexer.NewLexer(tc.src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		ren := Rename(tc.src, tc.line, tc.col, "nNew", "file:///r22.ssl", procs, vars)
		if ren == nil {
			t.Fatalf("%s: Rename returned nil", tc.name)
		}
		if got := applyProviderEdits(t, tc.src, ren.Changes["file:///r22.ssl"]); got != tc.want {
			t.Errorf("%s: Rename produced:\n%s\nwant:\n%s", tc.name, got, tc.want)
		}
		if refs := FindReferencesWithScope(tc.src, tc.line, tc.col, "file:///r22.ssl", true, procs, vars); len(refs) != tc.wantRefs {
			t.Errorf("%s: FindReferencesWithScope returned %d refs (%+v), want %d", tc.name, len(refs), refs, tc.wantRefs)
		}
		if hls := GetDocumentHighlights(tc.src, tc.line, tc.col, "file:///r22.ssl", toks, procs, vars); len(hls) != tc.wantRefs {
			t.Errorf("%s: GetDocumentHighlights returned %d highlights (%+v), want %d", tc.name, len(hls), hls, tc.wantRefs)
		}
	}

	// Cursor directly on `_3` inside `GetObj().AND2_3` must refuse hover/def/rename.
	{
		src := ":DECLARE _3, x;\n_3 := 1;\nx := GetObj().AND2_3;\n"
		p := parser.NewParser(lexer.NewLexer(src).Tokenize())
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		if h := GetHover(src, 3, 19, procs, vars); h != nil {
			t.Errorf("GetHover on _3 of GetObj().AND2_3 = %+v, want nil", h)
		}
		if def := FindDefinition(src, 3, 19, "file:///r22.ssl", procs, vars); def != nil {
			t.Errorf("FindDefinition on _3 of GetObj().AND2_3 = %+v, want nil", def)
		}
		if pr := PrepareRename(src, 3, 19, "file:///r22.ssl", procs, vars); pr != nil {
			t.Errorf("PrepareRename on _3 of GetObj().AND2_3 = %+v, want nil", pr)
		}
	}

	// 2. Defect #3 (P3): Parity-shifted `.t.`/`.f.` inside `o.t.a` / `o.f.a` / `{|y| o.t.a + y}`
	//    must return nil hover across every column (never boolean `.T.`/`.F.` or variable `o`),
	//    and renaming `o` must skip `o.t.a` (both top-level and inside SQL placeholders),
	//    while spaced `o .t.` still hovers `.T.`.
	{
		src := ":DECLARE o, x, fn;\no := 1;\nx := o.t.a + o;\nx := o.f.a;\nfn := {|y| o.t.a + y};\nx := SQLExecute(\"SELECT ?o.t.a + o?\");\nx := o .t.;\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, tc := range []struct {
			line int
			col  int
			span int
		}{
			{3, 6, len("o.t.a")},
			{4, 6, len("o.f.a")},
			{5, 12, len("o.t.a")},
		} {
			for off := 0; off < tc.span; off++ {
				if h := GetHover(src, tc.line, tc.col+off, procs, vars); h != nil {
					t.Errorf("parity-shifted hover(%d,%d) leaked %+v, want nil", tc.line, tc.col+off, h)
				}
			}
		}
		// Spaced `o .t.` on line 7 col 9 must still hover `.T.` literal.
		if h := GetHover(src, 7, 9, procs, vars); h == nil || !strings.Contains(h.Contents, ".T.") {
			t.Errorf("spaced o .t. hover = %+v, want .T. literal", h)
		}

		// Rename `o` must NOT edit `o.t.a` or `o.f.a` (top-level, code block, or SQL placeholder).
		ren := Rename(src, 2, 1, "nObj", "file:///r22_parity.ssl", procs, vars)
		if ren == nil {
			t.Fatal("Rename o returned nil")
		}
		got := applyProviderEdits(t, src, ren.Changes["file:///r22_parity.ssl"])
		want := ":DECLARE nObj, x, fn;\nnObj := 1;\nx := o.t.a + nObj;\nx := o.f.a;\nfn := {|y| o.t.a + y};\nx := SQLExecute(\"SELECT ?o.t.a + nObj?\");\nx := nObj .t.;\n"
		if got != want {
			t.Errorf("Rename o alongside o.t.a produced:\n%s\nwant:\n%s", got, want)
		}
	}
}

// [spec feature.rename] [spec feature.hover/A9] [spec feature.hover/A15] [spec feature.completion/A20]
func TestDecisionPass_Round23NumberGluedIdentShapesStmtStartAndGluedDotBool(t *testing.T) {
	// 1. Defect #1 (P1): Any identifier glued directly after a TokenNumber
	//    (`GetObj().t.2_3`, `aRows[1].t.2_3`, `(o).t.2_3`, `o .t.2_3`, `o.v2.t.2_3`,
	//    `GetObj().f.2_3`, `o.2_3`, `GetObj().2_3`, `o.b.2.5_3`, `7e2`, `.5e2`, `2_3`,
	//    and SQL `?GetObj().t.2_3 + _3?`) must never be renamed/referenced/highlighted/hovered.
	for _, tc := range []struct {
		name     string
		src      string
		line     int
		col      int
		newName  string
		want     string
		wantRefs int
	}{
		{
			name: "parity-shifted non-ident receivers with .t.2_3",
			src:  ":DECLARE o, aRows, _3, x;\n_3 := 1;\nx := GetObj().t.2_3 + aRows[1].t.2_3 + (o).t.2_3 + o .t.2_3 + o.v2.t.2_3 + GetObj().f.2_3 + _3;\n",
			line: 2, col: 1, newName: "nNew",
			want:     ":DECLARE o, aRows, nNew, x;\nnNew := 1;\nx := GetObj().t.2_3 + aRows[1].t.2_3 + (o).t.2_3 + o .t.2_3 + o.v2.t.2_3 + GetObj().f.2_3 + nNew;\n",
			wantRefs: 3,
		},
		{
			name: "SQL placeholder ?GetObj().t.2_3 + _3?",
			src:  ":DECLARE _3, a;\n_3 := 1;\na := SQLExecute(\"SELECT ?GetObj().t.2_3 + _3?\");\n",
			line: 2, col: 1, newName: "nNew",
			want:     ":DECLARE nNew, a;\nnNew := 1;\na := SQLExecute(\"SELECT ?GetObj().t.2_3 + nNew?\");\n",
			wantRefs: 3,
		},
		{
			name: "decimal / dot-leading numeric segments o.2_3 / o.b.2.5_3",
			src:  ":DECLARE o, aRows, _3, x;\n_3 := 1;\nx := o.2_3 + GetObj().2_3 + aRows[1].2_3 + (o).2_3 + o.b.2.5_3 + _3;\n",
			line: 2, col: 1, newName: "nNew",
			want:     ":DECLARE o, aRows, nNew, x;\nnNew := 1;\nx := o.2_3 + GetObj().2_3 + aRows[1].2_3 + (o).2_3 + o.b.2.5_3 + nNew;\n",
			wantRefs: 3,
		},
		{
			name: "scientific notation 7e2 and .5e2 alongside e2",
			src:  ":DECLARE e2, x;\ne2 := 1;\nx := 7e2 + .5e2 + e2;\n",
			line: 2, col: 1, newName: "nExp",
			want:     ":DECLARE nExp, x;\nnExp := 1;\nx := 7e2 + .5e2 + nExp;\n",
			wantRefs: 3,
		},
		{
			name: "malformed 2_3 alongside _3",
			src:  ":DECLARE _3, x;\n_3 := 1;\nx := 2_3 + _3;\n",
			line: 2, col: 1, newName: "nThree",
			want:     ":DECLARE nThree, x;\nnThree := 1;\nx := 2_3 + nThree;\n",
			wantRefs: 3,
		},
	} {
		toks := lexer.NewLexer(tc.src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		ren := Rename(tc.src, tc.line, tc.col, tc.newName, "file:///r23.ssl", procs, vars)
		if ren == nil {
			t.Fatalf("%s: Rename returned nil", tc.name)
		}
		if got := applyProviderEdits(t, tc.src, ren.Changes["file:///r23.ssl"]); got != tc.want {
			t.Errorf("%s: Rename produced:\n%s\nwant:\n%s", tc.name, got, tc.want)
		}
		if refs := FindReferencesWithScope(tc.src, tc.line, tc.col, "file:///r23.ssl", true, procs, vars); len(refs) != tc.wantRefs {
			t.Errorf("%s: FindReferencesWithScope = %d, want %d (%+v)", tc.name, len(refs), tc.wantRefs, refs)
		}
		if hls := GetDocumentHighlights(tc.src, tc.line, tc.col, "file:///r23.ssl", toks, procs, vars); len(hls) != tc.wantRefs {
			t.Errorf("%s: GetDocumentHighlights = %d, want %d (%+v)", tc.name, len(hls), tc.wantRefs, hls)
		}
	}

	// 2. Defect #2 (P2): buildShapes must ignore property assignments
	//    (`oOuter:oTarget := CreateUdObject(...)` and `oOuter:oTarget := oSrc:clone()`),
	//    and never poison endpoint `Request` via `oOuter:Request := CreateUdObject(...)`.
	{
		src := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE oOuter, oSrc, oTarget;",
			"\toSrc := CreateUdObject({{\"FromSrc\", 1}});",
			"\toOuter:oTarget := CreateUdObject({{\"FromDict\", 1}});",
			":ENDPROC;",
			":PROCEDURE Q;",
			"\t:DECLARE oOuter, oSrc, oTarget;",
			"\toSrc := CreateUdObject({{\"FromSrc\", 1}});",
			"\toOuter:oTarget := oSrc:clone();",
			":ENDPROC;",
			":PROCEDURE G;",
			"\t:DECLARE oOuter;",
			"\toOuter:Request := CreateUdObject({{\"LeakProp\", 1}});",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		receivers := InferReceivers(toks, p.ExtractProcedures(ast), p.ExtractVariables(), true)
		if sh, ok := receivers.ShapeAtPosition("oTarget", 4, 2); ok {
			t.Errorf("P oOuter:oTarget := CreateUdObject bound shape to oTarget: %+v", sh)
		}
		if sh, ok := receivers.ShapeAtPosition("oTarget", 9, 2); ok {
			t.Errorf("Q oOuter:oTarget := oSrc:clone() bound shape to oTarget: %+v", sh)
		}
		if sh, ok := receivers.ShapeAtPosition("Request", 13, 2); ok {
			t.Errorf("G oOuter:Request := CreateUdObject bound shape to Request: %+v", sh)
		}
		if sh, ok := receivers.ShapeAtPosition("oSrc", 3, 2); !ok || FindShapeProperty(sh, "FromSrc") == nil {
			t.Errorf("P oSrc shape missing FromSrc: ok=%v sh=%+v", ok, sh)
		}
	}

	// 3. Defect #4 (P3): Glued `.t.`/`.f.` after non-identifier receivers (`)`, `]`, number)
	//    or before an identifier/number must NOT hover `.T.`/`.F.`, while standalone/spaced
	//    `.T.`/`.F.` (`GetObj() .t.`, `(.T.)`, `.NOT..T.`, `.T..AND..F.`) keep literal hover.
	{
		src := strings.Join([]string{
			":DECLARE o, aRows, x, fn;",
			"x := GetObj().t.a;",
			"x := aRows[1].t.a;",
			"x := (o).t.a;",
			"x := o.v2.t.a;",
			"x := o .t.a;",
			"fn := {|y| GetObj().t.a + y};",
			"x := GetObj() .t.;",
			"x := (.T.) .AND. .NOT..F.;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, tc := range []struct {
			line int
			col  int
			span int
		}{
			{2, 14, len(".t.a")},
			{3, 14, len(".t.a")},
			{4, 9, len(".t.a")},
			{5, 10, len(".t.a")},
			{6, 8, len(".t.a")},
			{7, 20, len(".t.a")},
		} {
			for off := 0; off < tc.span; off++ {
				if h := GetHover(src, tc.line, tc.col+off, procs, vars); h != nil {
					t.Errorf("glued .t.a hover(%d,%d) leaked %+v, want nil", tc.line, tc.col+off, h)
				}
			}
		}
		if h := GetHover(src, 8, 16, procs, vars); h == nil || !strings.Contains(h.Contents, ".T.") {
			t.Errorf("spaced GetObj() .t. hover = %+v, want .T.", h)
		}
		if h := GetHover(src, 9, 8, procs, vars); h == nil || !strings.Contains(h.Contents, ".T.") {
			t.Errorf("parenthesized (.T.) hover = %+v, want .T.", h)
		}
		if h := GetHover(src, 9, 24, procs, vars); h == nil || !strings.Contains(h.Contents, ".F.") {
			t.Errorf(".NOT..F. hover = %+v, want .F.", h)
		}
	}
}

// [spec diag.unknown_procedure] [spec feature.hover/A9] [spec feature.hover/A15] [spec feature.rename]
func TestDecisionPass_Round24InlineClassSitesAtStmtStartGluedBoolAndDotNumber(t *testing.T) {
	// 1. Finding #1 (P1): variableClasses must skip :BEGININLINECODE bodies (D23) so
	//    inline :PUBLIC, :ENDPROC, and CreateUdObject assignments never alter host scopes.
	{
		srcPub := ":PROCEDURE P;\n\t:DECLARE oRule;\n\toRule := CreateUdObject(\"Rules.DueRule\");\n\t:RETURN oRule:NoSuchMethod();\n:ENDPROC;\n:BEGININLINECODE Q;\n:PUBLIC oRule;\n:ENDINLINECODE;\n"
		toksPub := lexer.NewLexer(srcPub).Tokenize()
		if got := SettledClassInScope(toksPub, "oRule", 4, 10); got != "Rules.DueRule" {
			t.Errorf("inline :PUBLIC unsettled oRule: got %q, want Rules.DueRule", got)
		}

		srcEnd := ":PROCEDURE P;\n\t:DECLARE oRule;\n\toRule := CreateUdObject(\"Rules.DueRule\");\n\t:BEGININLINECODE Q;\n\t:ENDPROC;\n\t:ENDINLINECODE;\n\t:RETURN oRule:NoSuchMethod();\n:ENDPROC;\n"
		toksEnd := lexer.NewLexer(srcEnd).Tokenize()
		if got := SettledClassInScope(toksEnd, "oRule", 7, 10); got != "Rules.DueRule" {
			t.Errorf("inline :ENDPROC unsettled oRule: got %q, want Rules.DueRule", got)
		}

		srcReq := "/* Endpoint: Ep;\n:DECLARE sPath;\nsPath := Request:SaveInputStream();\n:BEGININLINECODE Q;\nRequest := CreateUdObject(\"Rules.DueRule\");\n:ENDINLINECODE;\n"
		toksReq := lexer.NewLexer(srcReq).Tokenize()
		if got := SettledClassInScope(toksReq, "Request", 3, 10); got != "" {
			t.Errorf("inline Request := CreateUdObject poisoned host scope: got %q, want empty", got)
		}
	}

	// 2. Finding #2 (P2): MemberAccessAt, ExtractClassSites, and FindDefinitionCrossFile
	//    must reject chained member receivers (`oOuter:Request:`, `oOuter:oMail:`, `oOuter:oObj:`)
	//    and dot/number-glued receivers (`o.2Request:`, `o.b.oMail:`, `o.b.oObj:`, `o.b.oRule:`).
	{
		src := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE oOuter, oMail, oObj, oRule, o, x;",
			"\toMail := Email{};",
			"\toObj := CreateUdObject({{\"Name\", \"x\"}});",
			"\toRule := CreateUdObject(\"Rules.DueRule\");",
			"\tx := oOuter:Request:SaveInputStream();",
			"\tx := oOuter:oMail:Subject;",
			"\tx := oOuter:oObj:Name;",
			"\tx := o.2Request:SaveInputStream();",
			"\tx := o.b.oMail:Subject;",
			"\tx := o.b.oObj:Name;",
			"\tx := o.b.oRule:Check();",
			"\tx := o.2oRule:Check();",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, tc := range []struct {
			line int
			col  int
			name string
		}{
			{6, 22, "oOuter:Request:SaveInputStream"},
			{7, 20, "oOuter:oMail:Subject"},
			{8, 19, "oOuter:oObj:Name"},
			{9, 18, "o.2Request:SaveInputStream"},
			{10, 17, "o.b.oMail:Subject"},
			{11, 16, "o.b.oObj:Name"},
		} {
			if recv, member, ok := MemberAccessAt(toks, tc.line, tc.col); ok {
				t.Errorf("MemberAccessAt(%s) = (%q,%q,true), want false", tc.name, recv, member)
			}
		}
		if locs := FindDefinitionCrossFile(src, toks, 8, 19, "file:///r24.ssl", procs, vars, nil); len(locs) != 0 {
			t.Errorf("FindDefinitionCrossFile(oOuter:oObj:Name) = %+v, want nil", locs)
		}
		if locs := FindDefinitionCrossFile(src, toks, 11, 16, "file:///r24.ssl", procs, vars, nil); len(locs) != 0 {
			t.Errorf("FindDefinitionCrossFile(o.b.oObj:Name) = %+v, want nil", locs)
		}
		for _, site := range ExtractClassSites(toks) {
			if site.Range.Start.Line == 11 || site.Range.Start.Line == 12 {
				t.Errorf("ExtractClassSites emitted site on dot/number-glued receiver: %+v", site)
			}
		}
	}

	// 3. Finding #3 (P2): atStatementStart must reject `.T.`/`.F.`/`NIL` TokenKeyword
	//    and dot-glued identifiers, and variableClasses must guard LHS with atStatementStart.
	{
		src := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE o, oTarget, oRule, oSpaced;",
			"\to.t.oTarget := CreateUdObject({{\"LeakFromDotT\", 1}});",
			"\to.t.oTarget := Email{};",
			"\to.t.oTarget:AugLeak := 1;",
			"\to.t.Request := 42;",
			"\to.b.Request := CreateUdObject(\"Rules.DueRule\");",
			"\to.b.oRule := CreateUdObject(\"Rules.DueRule\");",
			"\t:IF .T. oSpaced := Email{};",
			"\t:ENDIF;",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		receivers := InferReceivers(toks, p.ExtractProcedures(ast), p.ExtractVariables(), true)
		if sh, ok := receivers.ShapeAtPosition("oTarget", 5, 2); ok {
			t.Errorf("o.t.oTarget bound UDObject shape: %+v", sh)
		}
		if typ := receivers.TypeAtPosition("oTarget", 5, 2); typ != "" {
			t.Errorf("o.t.oTarget bound type %q, want empty", typ)
		}
		if typ := receivers.TypeAtPosition("oSpaced", 9, 2); typ != "" {
			t.Errorf(".T. oSpaced := Email{} bound type %q, want empty", typ)
		}
		if receivers.AssignedAtPosition("Request", 6, 2) {
			t.Error("o.t.Request := 42 marked Request as assigned")
		}
		if got := SettledClassInScope(toks, "Request", 7, 2); got != "" {
			t.Errorf("o.b.Request := CreateUdObject settled Request to %q", got)
		}
		if got := SettledClassInScope(toks, "oRule", 8, 2); got != "" {
			t.Errorf("o.b.oRule := CreateUdObject settled oRule to %q", got)
		}
	}

	// 4. Finding #4 (P3) + dot-leading number chains (`o.2_3`, `o.2`):
	//    isGluedDotBooleanToken must reject `Email{}.t.`, `"abc".t.`, `o.b..t.`, `o .t.NIL`,
	//    while preserving `(.T.)`, `{.T.}`, `a[.T.]`, `.NOT..F.`, `.T..AND..F.`, `"a" .t.`;
	//    and renaming/hovering `o` must skip `o.2_3`, `o.2`, and `?o.2_3 + o?`.
	{
		src := strings.Join([]string{
			":DECLARE o, x;",
			"o := 1;",
			"x := Email{}.t.;",
			"x := \"abc\".t.;",
			"x := o.b..t.;",
			"x := o .t.NIL;",
			"x := {.T.} + \"a\" .t.;",
			"x := o.2_3 + o.2 + o;",
			"x := SQLExecute(\"SELECT ?o.2_3 + o?\");",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, tc := range []struct {
			line int
			col  int
			span int
		}{
			{3, 13, 3}, // Email{}.t.
			{4, 11, 3}, // "abc".t.
			{5, 10, 3}, // o.b..t.
			{6, 8, 3},  // o .t.NIL
			{8, 6, 5},  // o.2_3
			{8, 14, 3}, // o.2
		} {
			for off := 0; off < tc.span; off++ {
				if h := GetHover(src, tc.line, tc.col+off, procs, vars); h != nil {
					t.Errorf("R24 hover(%d,%d) leaked %+v, want nil", tc.line, tc.col+off, h)
				}
			}
		}
		if h := GetHover(src, 7, 8, procs, vars); h == nil || !strings.Contains(h.Contents, ".T.") {
			t.Errorf("{.T.} hover = %+v, want .T.", h)
		}
		if h := GetHover(src, 7, 19, procs, vars); h == nil || !strings.Contains(h.Contents, ".T.") {
			t.Errorf(`"a" .t. hover = %+v, want .T.`, h)
		}

		ren := Rename(src, 2, 1, "nObj", "file:///r24_dotnum.ssl", procs, vars)
		if ren == nil {
			t.Fatal("Rename o returned nil")
		}
		got := applyProviderEdits(t, src, ren.Changes["file:///r24_dotnum.ssl"])
		if !strings.Contains(got, "x := o.2_3 + o.2 + nObj;") || !strings.Contains(got, `SQLExecute("SELECT ?o.2_3 + nObj?")`) {
			t.Errorf("Rename o corrupted o.2_3 / o.2:\n%s", got)
		}
	}
}

// [spec feature.hover/A15] [spec diag.glued_logical_operator] [spec feature.rename] [spec feature.hover]
func TestDecisionPass_Round25ArgPropagationGluedLogicalAndSymmetricDotBool(t *testing.T) {
	// 1. Defect #3 (P2): collectArgIdentifiers must preserve skipped commas (`{sA,, oSrc}`,
	//    `{, oSrc}`), track nested parens/brackets (`{Fn(a, b), oSrc}`), and ignore compound
	//    expressions (`{oSrc:SubProp}`, `{oSrc[1]}`, `{oSrc == NIL}`, `{oOuter:oSrc}`).
	{
		src := strings.Join([]string{
			":PROCEDURE Caller;",
			"\t:DECLARE oSrc, oOuter, sA;",
			"\toSrc := CreateUdObject({{\"SrcProp\", \"hello\"}});",
			"\tDoProc(\"TargetSkip\", {sA,, oSrc});",
			"\tDoProc(\"TargetLead\", {, oSrc});",
			"\tDoProc(\"TargetCall\", {Fn(sA, oOuter), oSrc});",
			"\tDoProc(\"TargetMember\", {oSrc:SubProp});",
			"\tDoProc(\"TargetIndex\", {oSrc[1]});",
			"\tDoProc(\"TargetExpr\", {oSrc == NIL});",
			"\tDoProc(\"TargetChained\", {oOuter:oSrc});",
			":ENDPROC;",
			":PROCEDURE TargetSkip;",
			"\t:PARAMETERS p1, p2, p3;",
			"\t:RETURN p2:SrcProp + p3:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetLead;",
			"\t:PARAMETERS l1, l2;",
			"\t:RETURN l1:SrcProp + l2:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetCall;",
			"\t:PARAMETERS c1, c2;",
			"\t:RETURN c1:SrcProp + c2:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetMember;",
			"\t:PARAMETERS pm;",
			"\t:RETURN pm:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetIndex;",
			"\t:PARAMETERS pi;",
			"\t:RETURN pi:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetExpr;",
			"\t:PARAMETERS pe;",
			"\t:RETURN pe:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetChained;",
			"\t:PARAMETERS pc;",
			"\t:RETURN pc:SrcProp;",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		receivers := InferReceivers(toks, p.ExtractProcedures(ast), p.ExtractVariables(), false)

		if sh, ok := receivers.ShapeAtPosition("p2", 14, 10); ok {
			t.Errorf("TargetSkip p2 got shape from skipped arg: %+v", sh)
		}
		if sh, ok := receivers.ShapeAtPosition("p3", 14, 24); !ok || FindShapeProperty(sh, "SrcProp") == nil {
			t.Errorf("TargetSkip p3 missing SrcProp: ok=%v sh=%+v", ok, sh)
		}
		if sh, ok := receivers.ShapeAtPosition("l1", 18, 10); ok {
			t.Errorf("TargetLead l1 got shape from leading skipped comma: %+v", sh)
		}
		if sh, ok := receivers.ShapeAtPosition("l2", 18, 24); !ok || FindShapeProperty(sh, "SrcProp") == nil {
			t.Errorf("TargetLead l2 missing SrcProp: ok=%v sh=%+v", ok, sh)
		}
		if sh, ok := receivers.ShapeAtPosition("c1", 22, 10); ok {
			t.Errorf("TargetCall c1 got shape from Fn(sA, oOuter): %+v", sh)
		}
		if sh, ok := receivers.ShapeAtPosition("c2", 22, 24); !ok || FindShapeProperty(sh, "SrcProp") == nil {
			t.Errorf("TargetCall c2 missing SrcProp: ok=%v sh=%+v", ok, sh)
		}
		for _, tc := range []struct {
			name string
			line int
		}{
			{"pm", 26}, {"pi", 30}, {"pe", 34}, {"pc", 38},
		} {
			if sh, ok := receivers.ShapeAtPosition(tc.name, tc.line, 10); ok {
				t.Errorf("%s leaked shape from compound argument: %+v", tc.name, sh)
			}
		}
	}

	// 2. Defect #4 (P2): Glued-left `.AND.`/`.OR.`/`.NOT.` (`o.AND.b`, `o.AND.oMail:Subject`,
	//    `o.AND.oRule:Check()`, `?o.AND.b + b?`) fuse into one name in SSL, so hover,
	//    MemberAccessAt, ExtractClassSites, and rename on `o` or `b` must skip them — while
	//    spaced-left `o .AND.b`, `(o).AND.b`, `.NOT.oMail:Subject` keep working.
	{
		src := strings.Join([]string{
			":DECLARE o, b, oMail, oRule, x;",
			"o := 1;",
			"b := 2;",
			"oMail := Email{};",
			"oRule := CreateUdObject(\"Rules.DueRule\");",
			"x := o.AND.b + o.OR.b + o.NOT.b + b + o;",
			"x := SQLExecute(\"SELECT ?o.AND.b + b + o?\");",
			"x := o.AND.oMail:Subject + o.AND.oRule:Check();",
			"x := o .AND.oMail:Subject + .NOT.oMail:Subject;",
			"x := o .AND.b + (o).AND.b;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		// Hover on `o` and `b` in `o.AND.b` (line 6) must return nil.
		if h := GetHover(src, 6, 6, procs, vars); h != nil {
			t.Errorf("hover on o of o.AND.b = %+v, want nil", h)
		}
		if h := GetHover(src, 6, 12, procs, vars); h != nil {
			t.Errorf("hover on b of o.AND.b = %+v, want nil", h)
		}
		// MemberAccessAt and ExtractClassSites must skip glued-left `o.AND.oMail:Subject` / `o.AND.oRule:Check()`.
		if recv, mem, ok := MemberAccessAt(toks, 8, 19); ok {
			t.Errorf("MemberAccessAt(o.AND.oMail:Subject) = (%q,%q,true), want false", recv, mem)
		}
		for _, site := range ExtractClassSites(toks) {
			if site.Range.Start.Line == 7 {
				t.Errorf("ExtractClassSites emitted site on glued o.AND.oRule:Check(): %+v", site)
			}
		}
		// Spaced-left `o .AND.oMail:Subject` and `.NOT.oMail:Subject` must STILL match MemberAccessAt.
		if recv, mem, ok := MemberAccessAt(toks, 9, 20); !ok || recv != "oMail" || mem != "Subject" {
			t.Errorf("MemberAccessAt(o .AND.oMail:Subject) = (%q,%q,%v), want (oMail,Subject,true)", recv, mem, ok)
		}
		if recv, mem, ok := MemberAccessAt(toks, 9, 41); !ok || recv != "oMail" || mem != "Subject" {
			t.Errorf("MemberAccessAt(.NOT.oMail:Subject) = (%q,%q,%v), want (oMail,Subject,true)", recv, mem, ok)
		}

		// Rename `b` -> `nFlag` must skip `o.AND.b`/`o.OR.b`/`o.NOT.b` and `?o.AND.b`, but rename spaced-left `o .AND.b` and `(o).AND.b`.
		renB := Rename(src, 3, 1, "nFlag", "file:///r25_glued.ssl", procs, vars)
		if renB == nil {
			t.Fatal("Rename b returned nil")
		}
		gotB := applyProviderEdits(t, src, renB.Changes["file:///r25_glued.ssl"])
		if !strings.Contains(gotB, "x := o.AND.b + o.OR.b + o.NOT.b + nFlag + o;") ||
			!strings.Contains(gotB, `SQLExecute("SELECT ?o.AND.b + nFlag + o?")`) ||
			!strings.Contains(gotB, "x := o .AND.nFlag + (o).AND.nFlag;") {
			t.Errorf("Rename b wrong:\n%s", gotB)
		}

		// Rename `o` -> `nObj` must skip `o.AND.b`/`o.OR.b`/`o.NOT.b`/`o.AND.oMail`/`o.AND.oRule`, but rename spaced-left `o .AND.` and `(o).AND.`.
		renO := Rename(src, 2, 1, "nObj", "file:///r25_glued.ssl", procs, vars)
		if renO == nil {
			t.Fatal("Rename o returned nil")
		}
		gotO := applyProviderEdits(t, src, renO.Changes["file:///r25_glued.ssl"])
		if !strings.Contains(gotO, "x := o.AND.b + o.OR.b + o.NOT.b + b + nObj;") ||
			!strings.Contains(gotO, `SQLExecute("SELECT ?o.AND.b + b + nObj?")`) ||
			!strings.Contains(gotO, "x := nObj .AND.b + (nObj).AND.b;") {
			t.Errorf("Rename o wrong:\n%s", gotO)
		}
	}

	// 3. Defect #5 (P3): Symmetric glued `.t.`/`.f.` neighbors (`NIL.t.`, `NIL.f.`,
	//    `{|a| a}.t.`, `o .t..b`, `o .f..b`, `:RETURN.T.`, `.T..f.`, `o .t..t.`) and
	//    trailing bare dot (`o.;`, `o..;`) must return nil hover and skip rename.
	{
		src := strings.Join([]string{
			":DECLARE o, x;",
			"o := 1;",
			"x := NIL.t.;",
			"x := NIL.f.;",
			"x := {|a| a}.t.;",
			"x := o .t..b;",
			"x := o .f..b;",
			":RETURN.T.;",
			"x := .T..f.;",
			"x := o.;",
			"x := o..;",
			":RETURN .T.;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, tc := range []struct {
			line int
			col  int
			span int
		}{
			{3, 9, 3},  // NIL.t.
			{4, 9, 3},  // NIL.f.
			{5, 13, 3}, // {|a| a}.t.
			{6, 8, 3},  // o .t..b
			{7, 8, 3},  // o .f..b
			{8, 8, 3},  // :RETURN.T.
			{9, 6, 6},  // .T..f.
			{10, 6, 1}, // o.;
			{11, 6, 1}, // o..;
		} {
			for off := 0; off < tc.span; off++ {
				if h := GetHover(src, tc.line, tc.col+off, procs, vars); h != nil {
					t.Errorf("R25 symmetric/bare-dot hover(%d,%d) leaked %+v, want nil", tc.line, tc.col+off, h)
				}
			}
		}
		if h := GetHover(src, 12, 10, procs, vars); h == nil || !strings.Contains(h.Contents, ".T.") {
			t.Errorf(":RETURN .T.; hover = %+v, want .T.", h)
		}

		ren := Rename(src, 2, 1, "nObj", "file:///r25_baredot.ssl", procs, vars)
		if ren == nil {
			t.Fatal("Rename o returned nil")
		}
		got := applyProviderEdits(t, src, ren.Changes["file:///r25_baredot.ssl"])
		if !strings.Contains(got, "x := o.;") || !strings.Contains(got, "x := o..;") {
			t.Errorf("Rename o corrupted trailing bare dot:\n%s", got)
		}
	}
}

// [spec feature.rename] [spec feature.hover] [spec feature.hover/A15] [spec diag.glued_logical_operator]
func TestDecisionPass_Round26TrailingDotChainsDoProcReceiverAndGluedTokenHover(t *testing.T) {
	// 1. Defect #2 (P2): Trailing-dot and double-dot chains (`o.b.;`, `o.b.t.;`,
	//    `o.b.c.;`, `o.b..c;`, `o.v2.;`, `?o.b. + o.b.t. + o?`, `{|z| o.b. + o.b.t. + o}`)
	//    must NOT be renamed, hovered, or jumped to as `o`, while valid declared
	//    `:DECLARE a.b, a.v2;` still resolve cleanly.
	{
		src := strings.Join([]string{
			":DECLARE o, a.b, a.v2, x, fn;",
			"o := 1;",
			"a.b := 2;",
			"a.v2 := 3;",
			"x := o.b.;",
			"x := o.b.t.;",
			"x := o.b.c.;",
			"x := o.b..c;",
			"x := o.v2.;",
			"x := SQLExecute(\"SELECT ?o.b. + o.b.t. + o?\");",
			"fn := {|z| o.b. + o.b.t. + o + z};",
			"x := a.b + a.v2 + o;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, line := range []int{5, 6, 7, 8, 9} {
			if h := GetHover(src, line, 6, procs, vars); h != nil {
				t.Errorf("trailing-dot hover(%d,6) leaked %+v, want nil", line, h)
			}
			if def := FindDefinition(src, line, 6, "file:///r26_trail.ssl", procs, vars); def != nil {
				t.Errorf("trailing-dot definition(%d,6) leaked %+v, want nil", line, def)
			}
		}
		// Positive controls: declared a.b and a.v2 on line 12 still hover & jump.
		if h := GetHover(src, 12, 6, procs, vars); h == nil || !strings.Contains(h.Contents, "a.b") {
			t.Errorf("declared a.b hover = %+v, want a.b", h)
		}
		if h := GetHover(src, 12, 12, procs, vars); h == nil || !strings.Contains(h.Contents, "a.v2") {
			t.Errorf("declared a.v2 hover = %+v, want a.v2", h)
		}

		ren := Rename(src, 2, 1, "nObj", "file:///r26_trail.ssl", procs, vars)
		if ren == nil {
			t.Fatal("Rename o returned nil")
		}
		got := applyProviderEdits(t, src, ren.Changes["file:///r26_trail.ssl"])
		for _, keep := range []string{
			"x := o.b.;",
			"x := o.b.t.;",
			"x := o.b.c.;",
			"x := o.b..c;",
			"x := o.v2.;",
			`SQLExecute("SELECT ?o.b. + o.b.t. + nObj?")`,
			"fn := {|z| o.b. + o.b.t. + nObj + z};",
			"x := a.b + a.v2 + nObj;",
		} {
			if !strings.Contains(got, keep) {
				t.Errorf("Rename o missing %q in:\n%s", keep, got)
			}
		}
	}

	// 2. Defect #3 (P2): `oOuter:DoProc(...)`, `o.AND.DoProc(...)`, and `o.b.DoProc(...)`
	//    must NOT propagate caller UDObject shapes into same-file procedures.
	{
		src := strings.Join([]string{
			":PROCEDURE Caller;",
			"\t:DECLARE oSrc, oOuter, o;",
			"\toSrc := CreateUdObject({{\"SrcProp\", \"hello\"}});",
			"\toOuter:DoProc(\"TargetMethodCall\", {oSrc});",
			"\to.AND.DoProc(\"TargetGluedCall\", {oSrc});",
			"\to.b.DoProc(\"TargetDotCall\", {oSrc});",
			":ENDPROC;",
			":PROCEDURE TargetMethodCall;",
			"\t:PARAMETERS pmc;",
			"\t:RETURN pmc:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetGluedCall;",
			"\t:PARAMETERS pgc;",
			"\t:RETURN pgc:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetDotCall;",
			"\t:PARAMETERS pdc;",
			"\t:RETURN pdc:SrcProp;",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		receivers := InferReceivers(toks, p.ExtractProcedures(ast), p.ExtractVariables(), false)
		for _, tc := range []struct {
			name string
			line int
		}{
			{"pmc", 10}, {"pgc", 14}, {"pdc", 18},
		} {
			if sh, ok := receivers.ShapeAtPosition(tc.name, tc.line, 10); ok {
				t.Errorf("%s leaked shape from non-standalone DoProc call: %+v", tc.name, sh)
			}
		}
	}

	// 3. Defect #5 (P3): Glued `.AND.`/`.NOT.`/`NIL.`/`:RETURN.T.`/`o.AND..t.` must return
	//    nil hover across EVERY character, while spaced valid tokens preserve hover.
	{
		src := strings.Join([]string{
			":DECLARE o, b, x;",
			"x := o.AND.b;",
			":IF.NOT.b;",
			":RETURN.T.;",
			"x := NIL.t.;",
			"x := NIL.b;",
			"x := NIL.;",
			"x := NIL.AND.b;",
			"x := o.AND..t.;",
			"x := o .AND. b;",
			":IF .NOT. b;",
			":RETURN NIL;",
			"x := .T..AND..F.;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, tc := range []struct {
			line int
			col  int
			span int
			desc string
		}{
			{2, 6, len("o.AND.b"), "o.AND.b"},
			{3, 1, len(":IF.NOT."), ":IF.NOT."},
			{4, 1, len(":RETURN.T."), ":RETURN.T."},
			{5, 6, len("NIL.t."), "NIL.t."},
			{6, 6, len("NIL.b"), "NIL.b"},
			{7, 6, len("NIL."), "NIL."},
			{8, 6, len("NIL.AND.b"), "NIL.AND.b"},
			{9, 6, len("o.AND..t."), "o.AND..t."},
		} {
			for off := 0; off < tc.span; off++ {
				if h := GetHover(src, tc.line, tc.col+off, procs, vars); h != nil {
					t.Errorf("%s hover(%d,%d) leaked %+v, want nil", tc.desc, tc.line, tc.col+off, h)
				}
			}
		}
		if h := GetHover(src, 10, 9, procs, vars); h == nil || !strings.Contains(h.Contents, ".AND.") {
			t.Errorf("spaced .AND. hover = %+v, want .AND.", h)
		}
		if h := GetHover(src, 11, 6, procs, vars); h == nil || !strings.Contains(h.Contents, ".NOT.") {
			t.Errorf("spaced .NOT. hover = %+v, want .NOT.", h)
		}
		if h := GetHover(src, 12, 10, procs, vars); h == nil || !strings.Contains(h.Contents, "NIL") {
			t.Errorf("spaced NIL hover = %+v, want NIL", h)
		}
		if h := GetHover(src, 13, 15, procs, vars); h == nil || !strings.Contains(h.Contents, ".F.") {
			t.Errorf(".T..AND..F. hover on .F. = %+v, want .F.", h)
		}
	}
}

// [spec diag.glued_logical_operator] [spec feature.hover] [spec feature.definition] [spec feature.references] [spec feature.rename] [spec feature.signature_help] [spec feature.inlay_hints]
func TestDecisionPass_Round27CodeBlockNotDotGluedCallsDoubleDotAndDottedTails(t *testing.T) {
	// 1. Defect #1 (P2): `{|x|.NOT.x}`, `{|x|.NOT.b}`, `{|x|.NOT.Empty(x)}`, `{|x|.NOT. x}`
	//    are valid SSL — readCodeBlock strips `|` between header and body, so
	//    gluedLogicalOperator / dotAfterKeyword must check line+column adjacency.
	//    Genuinely glued `{|x|x.NOT.x}` and `:IF.NOT.b` stay suppressed.
	{
		src := strings.Join([]string{
			":DECLARE b, fn1, fn2, fn3, fn4, fnBad;",
			"b := .T.;",
			"fn1 := {|x|.NOT.x};",
			"fn2 := {|x|.NOT.b};",
			"fn3 := {|x|.NOT.Empty(x)};",
			"fn4 := {|x|.NOT. x};",
			"fnBad := {|x|x.NOT.x};",
			":IF.NOT.b;",
			":ENDIF;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		lines := strings.Split(src, "\n")

		// `{|x|.NOT.x}`: hover on `.NOT.` and body `x`, def on body `x`.
		notCol := strings.Index(lines[2], ".NOT.") + 2 // 1-based inside .NOT.
		if h := GetHover(src, 3, notCol, procs, vars); h == nil || !strings.Contains(h.Contents, ".NOT.") {
			t.Errorf("{|x|.NOT.x} hover on .NOT. = %+v, want .NOT.", h)
		}
		bodyXCol := strings.LastIndex(lines[2], "x") + 1
		if block := CodeBlockAt(toks, 3, bodyXCol); block == nil {
			t.Fatalf("{|x|.NOT.x} CodeBlockAt = nil")
		} else {
			bProcs, bVars := block.SymbolsIn(toks, 3, bodyXCol, procs, vars)
			if h := GetHover(src, 3, bodyXCol, bProcs, bVars); h == nil || !strings.Contains(h.Contents, "x") {
				t.Errorf("{|x|.NOT.x} hover on body x = %+v, want parameter x", h)
			}
		}
		if loc := FindDefinition(src, 3, bodyXCol, "file:///r27_cb.ssl", procs, vars); loc == nil || loc.Range.Start.Line != 2 || loc.Range.Start.Character != strings.Index(lines[2], "x") {
			t.Errorf("{|x|.NOT.x} def on body x = %+v, want header x", loc)
		}
		// `{|x|.NOT.b}`: hover, def, refs, highlights, prepareRename on `b`.
		bCol := strings.LastIndex(lines[3], "b") + 1
		if h := GetHover(src, 4, bCol, procs, vars); h == nil || !strings.Contains(h.Contents, "b") {
			t.Errorf("{|x|.NOT.b} hover on b = %+v, want variable b", h)
		}
		if loc := FindDefinition(src, 4, bCol, "file:///r27_cb.ssl", procs, vars); loc == nil || loc.Range.Start.Line != 0 {
			t.Errorf("{|x|.NOT.b} def on b = %+v, want line 0", loc)
		}
		refs := FindReferences(src, 4, bCol, "file:///r27_cb.ssl", true)
		hasLine3Ref := false
		for _, r := range refs {
			if r.Range.Start.Line == 3 && r.Range.Start.Character == bCol-1 {
				hasLine3Ref = true
			}
		}
		if !hasLine3Ref {
			t.Errorf("{|x|.NOT.b} references on b missing line 3 use: %+v", refs)
		}
		hls := GetDocumentHighlights(src, 4, bCol, "file:///r27_cb.ssl", toks, procs, vars)
		if len(hls) < 3 {
			t.Errorf("{|x|.NOT.b} documentHighlights = %+v, want >= 3", hls)
		}
		if pr := PrepareRename(src, 4, bCol, "file:///r27_cb.ssl", procs, vars); pr == nil {
			t.Errorf("{|x|.NOT.b} PrepareRename on b = nil, want non-nil")
		}
		// `{|x|.NOT.Empty(x)}`: hover on `Empty`.
		emptyCol := strings.Index(lines[4], "Empty") + 2
		if h := GetHover(src, 5, emptyCol, procs, vars); h == nil || !strings.Contains(h.Contents, "Empty") {
			t.Errorf("{|x|.NOT.Empty(x)} hover on Empty = %+v, want Empty()", h)
		}
		// `{|x|.NOT. x}`: hover on `.NOT.` and spaced `x`.
		if h := GetHover(src, 6, strings.Index(lines[5], ".NOT.")+2, procs, vars); h == nil || !strings.Contains(h.Contents, ".NOT.") {
			t.Errorf("{|x|.NOT. x} hover on .NOT. = %+v, want .NOT.", h)
		}
		spacedXCol := strings.LastIndex(lines[5], "x") + 1
		if block := CodeBlockAt(toks, 6, spacedXCol); block == nil {
			t.Fatalf("{|x|.NOT. x} CodeBlockAt = nil")
		} else {
			bProcs, bVars := block.SymbolsIn(toks, 6, spacedXCol, procs, vars)
			if h := GetHover(src, 6, spacedXCol, bProcs, bVars); h == nil || !strings.Contains(h.Contents, "x") {
				t.Errorf("{|x|.NOT. x} hover on x = %+v, want parameter x", h)
			}
		}
		// Negative control: genuinely glued `{|x|x.NOT.x}` and `:IF.NOT.b` stay suppressed.
		if h := GetHover(src, 7, strings.Index(lines[6], ".NOT.")+2, procs, vars); h != nil {
			t.Errorf("{|x|x.NOT.x} hover on glued .NOT. leaked %+v, want nil", h)
		}
		if h := GetHover(src, 7, strings.LastIndex(lines[6], "x")+1, procs, vars); h != nil {
			t.Errorf("{|x|x.NOT.x} hover on glued body x leaked %+v, want nil", h)
		}
		if h := GetHover(src, 8, 5, procs, vars); h != nil {
			t.Errorf(":IF.NOT.b hover on .NOT. leaked %+v, want nil", h)
		}
	}

	// 2. Defect #3 (P2): Non-standalone dot-glued call/instantiation sites (`o.AND.DoProc`,
	//    `o.b.DoProc`, `o.AND.ExecFunction`, `o.AND.RunDS`, `o.AND.CreateUdObject`,
	//    `o.b.CreateUdObject`, `o.AND.Email{`, `o.b.Email{`, `o.AND.Left(`, `o.b.Left(`,
	//    `o.AND.IsDefined("nK")`, `o.b.ExecUdf("nK + 1")`) must be ignored across
	//    ExtractCallSites, ExtractLooseTargets, ExtractClassSites, isDispatchTargetMatch,
	//    textArgument, signature help, and inlay hints.
	{
		src := strings.Join([]string{
			":PROCEDURE Caller;",
			"\t:DECLARE o, s, nK, sSuffix;",
			"\tnK := 1;",
			"\tsSuffix := \"X\";",
			"\to.AND.DoProc(\"Helper\", {1});",
			"\to.b.DoProc(\"Helper\", {1});",
			"\to.AND.ExecFunction(\"Cat.Mod.Run\");",
			"\to.AND.RunDS(\"Orders.Q\");",
			"\to.AND.CreateUdObject(\"Rules.DueRule\");",
			"\to.b.CreateUdObject(\"Rules.DueRule\");",
			"\to.AND.Email{s};",
			"\to.b.Email{s};",
			"\to.AND.Left(s, 1);",
			"\to.b.Left(s, 1);",
			"\to.AND.IsDefined(\"nK\");",
			"\to.b.ExecUdf(\"nK + 1\");",
			"\to.AND.DoProc(\"H\" + sSuffix);",
			"\tDoProc(\"Helper\", {1});",
			"\tEmail{s};",
			"\tLeft(s, 1);",
			"\tIsDefined(\"nK\");",
			":ENDPROC;",
			":PROCEDURE Helper;",
			"\t:PARAMETERS nVal;",
			"\t:RETURN nVal;",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		lines := strings.Split(src, "\n")

		// ExtractCallSites must only find valid line 17 (`DoProc("Helper", {1})`), never lines 4..7.
		sites := ExtractCallSites(toks)
		if len(sites) != 1 || sites[0].Range.Start.Line != 17 {
			t.Errorf("ExtractCallSites = %+v, want only line 17", sites)
		}
		// ExtractLooseTargets must skip line 16 (`o.AND.DoProc("H" + sSuffix)`).
		for _, lt := range ExtractLooseTargets(toks) {
			if lt.Line == 16 {
				t.Errorf("ExtractLooseTargets leaked dot-glued call on line 16: %+v", lt)
			}
		}
		// ExtractClassSites must emit zero sites for lines 8..9 (`o.AND.CreateUdObject` / `o.b.CreateUdObject`).
		if csites := ExtractClassSites(toks); len(csites) != 0 {
			t.Errorf("ExtractClassSites = %+v, want empty", csites)
		}
		// Rename `:PROCEDURE Helper;` must skip `o.AND.DoProc("Helper")` / `o.b.DoProc("Helper")` (isDispatchTargetMatch).
		renProc := Rename(src, 23, 13, "RenamedHelper", "file:///r27_calls.ssl", procs, vars)
		if renProc == nil {
			t.Fatal("Rename Helper returned nil")
		}
		gotProc := applyProviderEdits(t, src, renProc.Changes["file:///r27_calls.ssl"])
		if !strings.Contains(gotProc, `o.AND.DoProc("Helper", {1});`) ||
			!strings.Contains(gotProc, `o.b.DoProc("Helper", {1});`) ||
			!strings.Contains(gotProc, "\tDoProc(\"RenamedHelper\", {1});") {
			t.Errorf("Rename Helper corrupted dot-glued DoProc:\n%s", gotProc)
		}
		// Rename `nK` must skip `o.AND.IsDefined("nK")` and `o.b.ExecUdf("nK + 1")` (textArgument).
		renVar := Rename(src, 3, 2, "nKey", "file:///r27_calls.ssl", procs, vars)
		if renVar == nil {
			t.Fatal("Rename nK returned nil")
		}
		gotVar := applyProviderEdits(t, src, renVar.Changes["file:///r27_calls.ssl"])
		if !strings.Contains(gotVar, `o.AND.IsDefined("nK");`) ||
			!strings.Contains(gotVar, `o.b.ExecUdf("nK + 1");`) ||
			!strings.Contains(gotVar, "\tIsDefined(\"nKey\");") {
			t.Errorf("Rename nK corrupted dot-glued IsDefined/ExecUdf:\n%s", gotVar)
		}
		// Signature help must return nil inside `o.AND.Email{`, `o.b.Email{`, `o.AND.Left(`, `o.b.Left(`,
		// while valid `Email{` and `Left(` return signatures.
		if sig := GetSignatureHelpFromTokens(toks, 11, strings.Index(lines[10], "{")+2); sig != nil {
			t.Errorf("o.AND.Email{ signatureHelp leaked: %+v", sig)
		}
		if sig := GetSignatureHelpFromTokens(toks, 12, strings.Index(lines[11], "{")+2); sig != nil {
			t.Errorf("o.b.Email{ signatureHelp leaked: %+v", sig)
		}
		if sig := GetSignatureHelpFromTokens(toks, 13, strings.Index(lines[12], "(")+2); sig != nil {
			t.Errorf("o.AND.Left( signatureHelp leaked: %+v", sig)
		}
		if sig := GetSignatureHelpFromTokens(toks, 14, strings.Index(lines[13], "(")+2); sig != nil {
			t.Errorf("o.b.Left( signatureHelp leaked: %+v", sig)
		}
		if sig := GetSignatureHelpFromTokens(toks, 19, strings.Index(lines[18], "{")+2); sig == nil {
			t.Errorf("valid Email{ signatureHelp = nil, want signature")
		}
		if sig := GetSignatureHelpFromTokens(toks, 20, strings.Index(lines[19], "(")+2); sig == nil {
			t.Errorf("valid Left( signatureHelp = nil, want signature")
		}
		// Inlay hints must emit nothing on dot-glued call lines 5, 6, 13, 14 (1-based),
		// while emitting hints on valid line 20 (`Left(s, 1)`).
		hints := GetInlayHints(toks, HintTargets{Procedures: procs}, 1, 26, DefaultInlayHintOptions())
		hasValidLeftHint := false
		for _, h := range hints {
			switch h.Line {
			case 5, 6, 13, 14:
				t.Errorf("inlay hint leaked on dot-glued call line %d: %+v", h.Line, h)
			case 20:
				hasValidLeftHint = true
			}
		}
		if !hasValidLeftHint {
			t.Errorf("valid Left(s, 1) missing inlay hint; hints=%+v", hints)
		}
	}

	// 3. Defect #4 (P3): Double-dot glued logical operators (`o.b..AND.c`, `o...AND.c`,
	//    `o.AND..NOT.c`, `o.b..AND..t.`), bare keyword names in glued chains (`Step.AND.c`,
	//    `o.AND.Step`), and declared `:DECLARE o.b.c;` against `o.b.c.t.d`, `o.b.c.2`,
	//    `o.b.c.AND.c`, and `?o.b.c.t.d + o.b.c.AND.c + o.b.c?` must never leak hover,
	//    definition, references, or rename — while valid spaced / `.T..AND.` / `.NOT..NOT.` stay intact.
	{
		src := strings.Join([]string{
			":DECLARE o, c, o.b.c, x;",
			"o := 1;",
			"c := 2;",
			"o.b.c := 3;",
			"x := o.b..AND.c;",
			"x := o...AND.c;",
			"x := o.AND..NOT.c;",
			"x := o.b..AND..t.;",
			"x := Step.AND.c + o.AND.Step;",
			"x := o.b.c.t.d;",
			"x := o.b.c.2;",
			"x := o.b.c.AND.c;",
			"x := SQLExecute(\"SELECT ?o.b.c.t.d + o.b.c.AND.c + o.b.c?\");",
			"x := o.b. .AND. c;",
			"x := .T..AND.c;",
			"x := .NOT..NOT.c;",
			"x := o.b.c .AND. c;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, tc := range []struct {
			line int
			col  int
			span int
			desc string
		}{
			{5, 6, len("o.b..AND.c"), "o.b..AND.c"},
			{6, 6, len("o...AND.c"), "o...AND.c"},
			{7, 6, len("o.AND..NOT.c"), "o.AND..NOT.c"},
			{8, 6, len("o.b..AND..t."), "o.b..AND..t."},
			{9, 6, len("Step.AND.c"), "Step.AND.c"},
			{9, 19, len("o.AND.Step"), "o.AND.Step"},
			{10, 6, len("o.b.c.t.d"), "o.b.c.t.d"},
			{11, 6, len("o.b.c.2"), "o.b.c.2"},
			{12, 6, len("o.b.c.AND.c"), "o.b.c.AND.c"},
		} {
			for off := 0; off < tc.span; off++ {
				if h := GetHover(src, tc.line, tc.col+off, procs, vars); h != nil {
					t.Errorf("%s hover(%d,%d) leaked %+v, want nil", tc.desc, tc.line, tc.col+off, h)
				}
			}
		}
		if loc := FindDefinition(src, 5, 15, "file:///r27_dd.ssl", procs, vars); loc != nil {
			t.Errorf("o.b..AND.c def on c leaked: %+v", loc)
		}
		if loc := FindDefinition(src, 10, 6, "file:///r27_dd.ssl", procs, vars); loc != nil {
			t.Errorf("o.b.c.t.d def on o leaked: %+v", loc)
		}
		if loc := FindDefinition(src, 11, 6, "file:///r27_dd.ssl", procs, vars); loc != nil {
			t.Errorf("o.b.c.2 def on o leaked: %+v", loc)
		}
		if loc := FindDefinition(src, 12, 6, "file:///r27_dd.ssl", procs, vars); loc != nil {
			t.Errorf("o.b.c.AND.c def on o leaked: %+v", loc)
		}
		// Rename `c` -> `nC` must skip lines 5, 6, 7, 9, 12 and rename valid lines 14, 15, 16, 17.
		renC := Rename(src, 3, 1, "nC", "file:///r27_dd.ssl", procs, vars)
		if renC == nil {
			t.Fatal("Rename c returned nil")
		}
		gotC := applyProviderEdits(t, src, renC.Changes["file:///r27_dd.ssl"])
		for _, want := range []string{
			"x := o.b..AND.c;",
			"x := o...AND.c;",
			"x := o.AND..NOT.c;",
			"x := o.b.c.AND.c;",
			"x := o.b. .AND. nC;",
			"x := .T..AND.nC;",
			"x := .NOT..NOT.nC;",
			"x := o.b.c .AND. nC;",
		} {
			if !strings.Contains(gotC, want) {
				t.Errorf("Rename c missing %q in:\n%s", want, gotC)
			}
		}
		// FindReferences on `o.b.c` must include decl(0), assign(3), ?o.b.c?(12), and spaced(16),
		// and NEVER lines 9 (o.b.c.t.d), 10 (o.b.c.2), or 11 (o.b.c.AND.c).
		refsDotted := FindReferences(src, 1, 16, "file:///r27_dd.ssl", true)
		var refLines []int
		for _, r := range refsDotted {
			refLines = append(refLines, r.Range.Start.Line)
			if r.Range.Start.Line == 9 || r.Range.Start.Line == 10 || r.Range.Start.Line == 11 {
				t.Errorf("o.b.c references leaked line %d: %+v", r.Range.Start.Line, r)
			}
		}
		if len(refLines) != 4 {
			t.Errorf("o.b.c references count = %d (%v), want 4 (lines 0, 3, 12, 16)", len(refLines), refLines)
		}
		// Valid positive controls: spaced `o.b. .AND. c`, `.T..AND.c`, `.NOT..NOT.c`, `o.b.c .AND. c`.
		if h := GetHover(src, 14, 12, procs, vars); h == nil || !strings.Contains(h.Contents, ".AND.") {
			t.Errorf("o.b. .AND. c hover on .AND. = %+v, want .AND.", h)
		}
		if h := GetHover(src, 15, 11, procs, vars); h == nil || !strings.Contains(h.Contents, ".AND.") {
			t.Errorf(".T..AND.c hover on .AND. = %+v, want .AND.", h)
		}
		if h := GetHover(src, 16, 12, procs, vars); h == nil || !strings.Contains(h.Contents, ".NOT.") {
			t.Errorf(".NOT..NOT.c hover on second .NOT. = %+v, want .NOT.", h)
		}
		if h := GetHover(src, 17, 6, procs, vars); h == nil || !strings.Contains(h.Contents, "o.b.c") {
			t.Errorf("o.b.c .AND. c hover on o.b.c = %+v, want o.b.c", h)
		}
	}
}

// [spec feature.rename] [spec diag.glued_logical_operator] [spec feature.hover] [spec feature.definition] [spec feature.references] [spec feature.signature_help] [spec feature.inlay_hints] [spec diag.createudobject_builtin_misuse] [spec diag.runsql_non_dml] [spec feature.semantic_tokens]
func TestDecisionPass_Round28BuiltinBuildsTextGluedBoolNumOpsUnclosedDottedAndDiags(t *testing.T) {
	// 1. Defect #1 (P2): builtinBuildsText and RunsPassedCode must ignore member calls
	//    (`oRow:GetByName`, `oRow:Eval`), `:BEGININLINECODE` bodies (D23), and dot-glued
	//    non-calls (`o.AND.IsDefined`, `o.AND.Eval`), while standalone calls still guard rename.
	{
		for _, tc := range []struct {
			name string
			call string
		}{
			{"member_GetByName", "\tnTotal := oRow:GetByName(sKey);"},
			{"inline_IsDefined", "\t:BEGININLINECODE RawJS;\n\tIsDefined(sKey);\n\t:ENDINLINECODE;\n\tnTotal := 1;"},
			{"dotglued_IsDefined", "\tnTotal := o.AND.IsDefined(sKey);"},
		} {
			src := strings.Join([]string{
				":PROCEDURE Main;",
				"\t:DECLARE oRow, o, sKey, sSuffix, nTotal;",
				"\tsSuffix := \"Total\";",
				"\tsKey := \"n\" + sSuffix;",
				tc.call,
				"\t:RETURN nTotal;",
				":ENDPROC;",
			}, "\n") + "\n"
			toks := lexer.NewLexer(src).Tokenize()
			if BuildsText(toks) {
				t.Errorf("%s: BuildsText = true, want false", tc.name)
			}
			p := parser.NewParser(toks)
			ast := p.Parse()
			procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
			lines := strings.Split(src, "\n")
			retLine := len(lines) - 3 // 1-based line of ":RETURN nTotal;"
			if RenameNameMayBeBuilt(src, retLine, strings.Index(lines[retLine-1], "nTotal")+1, "nSum", procs, vars) {
				t.Errorf("%s: RenameNameMayBeBuilt(nTotal->nSum) = true, want false", tc.name)
			}
		}
		// Standalone IsDefined(sKey) with built text must STILL refuse.
		standalone := strings.Join([]string{
			":PROCEDURE Main;",
			"\t:DECLARE sKey, sSuffix, nTotal;",
			"\tsSuffix := \"Total\";",
			"\tsKey := \"n\" + sSuffix;",
			"\tnTotal := IsDefined(sKey);",
			"\t:RETURN nTotal;",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(standalone).Tokenize()
		if !BuildsText(toks) {
			t.Errorf("standalone IsDefined(sKey): BuildsText = false, want true")
		}
		p := parser.NewParser(toks)
		ast := p.Parse()
		if !RenameNameMayBeBuilt(standalone, 6, 10, "nSum", p.ExtractProcedures(ast), p.ExtractVariables()) {
			t.Errorf("standalone IsDefined(sKey): RenameNameMayBeBuilt = false, want true")
		}
		// RunsPassedCode ignores member/inline/dot-glued Eval, but catches standalone Eval(sCode).
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"member_Eval", ":DECLARE o, sCode; o:Eval(sCode);", false},
			{"inline_Eval", ":BEGININLINECODE Raw;\nEval(sCode);\n:ENDINLINECODE;", false},
			{"dotglued_Eval", ":DECLARE o, sCode; o.AND.Eval(sCode);", false},
			{"standalone_Eval", ":DECLARE sCode; Eval(sCode);", true},
		} {
			if got := RunsPassedCode(lexer.NewLexer(tc.src).Tokenize()); got != tc.want {
				t.Errorf("RunsPassedCode(%s) = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 2. Defect #2 (P2): isDotGluedLogicalOp must cover logical operators glued after
	//    glued `.t.`/`.f.` (`o.t..AND.*`, `o.f..OR.*`) and dot-glued decimals (`o.b.2.5.AND.*`,
	//    `o.t.2.5.AND.*`, `o.AND.2.5.AND.*`, `o.2.5.AND.*`, `o.v2.5.AND.*`, `GetObj().2.5.AND.*`),
	//    while preserving valid standalone `.T..AND.c` and `2.5.AND.c`.
	{
		src := strings.Join([]string{
			":PROCEDURE Caller;",
			"\t:DECLARE o, s, c, nX, x;",
			"\tc := 1;",
			"\tnX := 2;",
			"\to.t..AND.DoProc(\"Helper\", {1});",
			"\to.t..OR.DoProc(\"Helper\", {1});",
			"\to.f..NOT.DoProc(\"Helper\", {1});",
			"\to.b.2.5.AND.DoProc(\"Helper\", {1});",
			"\to.t.2.5.AND.DoProc(\"Helper\", {1});",
			"\to.AND.2.5.AND.DoProc(\"Helper\", {1});",
			"\to.2.5.AND.DoProc(\"Helper\", {1});",
			"\to.v2.5.AND.DoProc(\"Helper\", {1});",
			"\tGetObj().2.5.AND.DoProc(\"Helper\", {1});",
			"\to.t..AND.CreateUdObject(\"Rules.DueRule\");",
			"\to.b.2.5.AND.CreateUdObject(\"Rules.DueRule\");",
			"\to.t..AND.IsDefined(\"nX\");",
			"\to.b.2.5.AND.IsDefined(\"nX\");",
			"\to.t..AND.Left(s, 1);",
			"\to.b.2.5.AND.Left(s, 1);",
			"\to.t..AND.Email{s};",
			"\to.b.2.5.AND.Email{s};",
			"\tx := o.t..AND.c + o.f..OR.c + o.t..NOT.c;",
			"\tx := o.b.2.5.AND.c + o.t..AND..t. + o.b.2.5.AND..t.;",
			"\tx := .T..AND.c + 2.5.AND.c;",
			"\tDoProc(\"Helper\", {1});",
			"\tIsDefined(\"nX\");",
			":ENDPROC;",
			":PROCEDURE Helper;",
			"\t:PARAMETERS nV;",
			"\t:RETURN nV;",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
		lines := strings.Split(src, "\n")

		// ExtractCallSites must find ONLY valid line 24 (`DoProc("Helper", {1})`).
		sites := ExtractCallSites(toks)
		if len(sites) != 1 || sites[0].Range.Start.Line != 24 {
			t.Errorf("ExtractCallSites = %+v, want only line 24", sites)
		}
		// ExtractClassSites must be empty.
		if csites := ExtractClassSites(toks); len(csites) != 0 {
			t.Errorf("ExtractClassSites = %+v, want empty", csites)
		}
		// Rename `Helper` skips all 9 glued DoProc lines.
		renH := Rename(src, 28, 13, "Helper2", "file:///r28_ops.ssl", procs, vars)
		if renH == nil {
			t.Fatal("Rename Helper returned nil")
		}
		gotH := applyProviderEdits(t, src, renH.Changes["file:///r28_ops.ssl"])
		for _, intact := range []string{
			`o.t..AND.DoProc("Helper", {1});`,
			`o.f..NOT.DoProc("Helper", {1});`,
			`o.b.2.5.AND.DoProc("Helper", {1});`,
			`o.t.2.5.AND.DoProc("Helper", {1});`,
			`o.AND.2.5.AND.DoProc("Helper", {1});`,
			`o.2.5.AND.DoProc("Helper", {1});`,
			`o.v2.5.AND.DoProc("Helper", {1});`,
			`GetObj().2.5.AND.DoProc("Helper", {1});`,
			"\tDoProc(\"Helper2\", {1});",
		} {
			if !strings.Contains(gotH, intact) {
				t.Errorf("Rename Helper missing %q", intact)
			}
		}
		// Rename `nX` skips `o.t..AND.IsDefined("nX")` and `o.b.2.5.AND.IsDefined("nX")`.
		renX := Rename(src, 4, 2, "nY", "file:///r28_ops.ssl", procs, vars)
		if renX == nil {
			t.Fatal("Rename nX returned nil")
		}
		gotX := applyProviderEdits(t, src, renX.Changes["file:///r28_ops.ssl"])
		if !strings.Contains(gotX, `o.t..AND.IsDefined("nX");`) ||
			!strings.Contains(gotX, `o.b.2.5.AND.IsDefined("nX");`) ||
			!strings.Contains(gotX, "\tIsDefined(\"nY\");") {
			t.Errorf("Rename nX corrupted glued IsDefined:\n%s", gotX)
		}
		// Signature help & inlay hints stay nil/empty on glued Left/Email lines.
		if sig := GetSignatureHelpFromTokens(toks, 18, strings.Index(lines[17], "(")+2); sig != nil {
			t.Errorf("o.t..AND.Left( sigHelp leaked: %+v", sig)
		}
		if sig := GetSignatureHelpFromTokens(toks, 19, strings.Index(lines[18], "(")+2); sig != nil {
			t.Errorf("o.b.2.5.AND.Left( sigHelp leaked: %+v", sig)
		}
		if sig := GetSignatureHelpFromTokens(toks, 20, strings.Index(lines[19], "{")+2); sig != nil {
			t.Errorf("o.t..AND.Email{ sigHelp leaked: %+v", sig)
		}
		if sig := GetSignatureHelpFromTokens(toks, 21, strings.Index(lines[20], "{")+2); sig != nil {
			t.Errorf("o.b.2.5.AND.Email{ sigHelp leaked: %+v", sig)
		}
		for _, h := range GetInlayHints(toks, HintTargets{Procedures: procs}, 1, 31, DefaultInlayHintOptions()) {
			if h.Line >= 5 && h.Line <= 19 {
				t.Errorf("inlay hint leaked on glued line %d: %+v", h.Line, h)
			}
		}
		// Hover on glued lines 22 & 23 (1-based) returns nil everywhere in each glued expression.
		for _, tc := range []struct {
			line int
			sub  string
		}{
			{22, "o.t..AND.c"},
			{22, "o.f..OR.c"},
			{22, "o.t..NOT.c"},
			{23, "o.b.2.5.AND.c"},
			{23, "o.t..AND..t."},
			{23, "o.b.2.5.AND..t."},
		} {
			col := strings.Index(lines[tc.line-1], tc.sub) + 1
			for off := 0; off < len(tc.sub); off++ {
				if h := GetHover(src, tc.line, col+off, procs, vars); h != nil {
					t.Errorf("%s hover(%d,%d) leaked %+v, want nil", tc.sub, tc.line, col+off, h)
				}
			}
		}
		// Positive controls: `.T..AND.c` and `2.5.AND.c` on line 24 still hover `.AND.` and `c`,
		// and Rename `c` -> `nFlag` renames both while skipping lines 22..23.
		if h := GetHover(src, 24, strings.Index(lines[23], ".AND.")+2, procs, vars); h == nil || !strings.Contains(h.Contents, ".AND.") {
			t.Errorf(".T..AND.c hover on .AND. = %+v, want .AND.", h)
		}
		if h := GetHover(src, 24, strings.LastIndex(lines[23], ".AND.")+2, procs, vars); h == nil || !strings.Contains(h.Contents, ".AND.") {
			t.Errorf("2.5.AND.c hover on .AND. = %+v, want .AND.", h)
		}
		renC := Rename(src, 3, 2, "nFlag", "file:///r28_ops.ssl", procs, vars)
		if renC == nil {
			t.Fatal("Rename c returned nil")
		}
		gotC := applyProviderEdits(t, src, renC.Changes["file:///r28_ops.ssl"])
		if !strings.Contains(gotC, "x := o.t..AND.c + o.f..OR.c + o.t..NOT.c;") ||
			!strings.Contains(gotC, "x := o.b.2.5.AND.c + o.t..AND..t. + o.b.2.5.AND..t.;") ||
			!strings.Contains(gotC, "x := .T..AND.nFlag + 2.5.AND.nFlag;") {
			t.Errorf("Rename c wrong:\n%s", gotC)
		}
	}

	// 3. Defect #3 (P3): Declared `o.b.c` / `o` must NOT resolve hover, definition, or
	//    references on glued unclosed logical operators (`o.b.c.AND d`, `o.b.c.OR d`,
	//    `o.b.c.NOT d`, `o.AND d`), while declared `o.b.c.AND` STILL resolves cleanly.
	{
		src := strings.Join([]string{
			":DECLARE o, o.b.c, d;",
			"o := 1;",
			"o.b.c := 2;",
			":IF o.b.c.AND d;",
			":ENDIF;",
			":IF o.b.c.OR d;",
			":ENDIF;",
			":IF o.b.c.NOT d;",
			":ENDIF;",
			":IF o.AND d;",
			":ENDIF;",
			"SQLExecute(\"SELECT ?o.b.c.AND d + o.b.c?\");",
			":IF o.b.c .AND. d;",
			":ENDIF;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()

		for _, tc := range []struct {
			line int
			col  int
			span int
		}{
			{4, 5, len("o.b.c.AND")},
			{6, 5, len("o.b.c.OR")},
			{8, 5, len("o.b.c.NOT")},
			{10, 5, len("o.AND")},
		} {
			for off := 0; off < tc.span; off++ {
				if h := GetHover(src, tc.line, tc.col+off, procs, vars); h != nil {
					t.Errorf("unclosed op hover(%d,%d) leaked %+v, want nil", tc.line, tc.col+off, h)
				}
			}
			if loc := FindDefinition(src, tc.line, tc.col, "file:///r28_unclosed.ssl", procs, vars); loc != nil {
				t.Errorf("unclosed op def(%d,%d) leaked %+v, want nil", tc.line, tc.col, loc)
			}
		}
		refs := FindReferences(src, 1, 13, "file:///r28_unclosed.ssl", true)
		for _, r := range refs {
			if r.Range.Start.Line == 3 || r.Range.Start.Line == 5 || r.Range.Start.Line == 7 {
				t.Errorf("o.b.c references leaked unclosed op line %d: %+v", r.Range.Start.Line, r)
			}
		}
		if len(refs) != 4 { // lines 0 (decl), 2 (assign), 11 (?o.b.c?), 12 (spaced)
			t.Errorf("o.b.c references count = %d (%+v), want 4", len(refs), refs)
		}
		renO := Rename(src, 2, 1, "nObj", "file:///r28_unclosed.ssl", procs, vars)
		if renO == nil {
			t.Fatal("Rename o returned nil")
		}
		gotO := applyProviderEdits(t, src, renO.Changes["file:///r28_unclosed.ssl"])
		if !strings.Contains(gotO, ":IF o.AND d;") || !strings.Contains(gotO, ":IF o.b.c.AND d;") {
			t.Errorf("Rename o corrupted unclosed op lines:\n%s", gotO)
		}
		// Positive control: when `o.b.c.AND` IS declared, hover/def/refs still resolve it!
		declSrc := ":DECLARE o.b.c.AND, d;\n:IF o.b.c.AND + d;\n:ENDIF;\n"
		dtoks := lexer.NewLexer(declSrc).Tokenize()
		dp := parser.NewParser(dtoks)
		dast := dp.Parse()
		if h := GetHover(declSrc, 2, 5, dp.ExtractProcedures(dast), dp.ExtractVariables()); h == nil || !strings.Contains(h.Contents, "o.b.c.AND") {
			t.Errorf("declared o.b.c.AND hover = %+v, want o.b.c.AND", h)
		}
	}

	// 4. Minor P3: dot-glued `CreateUdObject("Email")`, `RunSQL("SELECT 1")`, and
	//    semantic tokens for `o.AND.Left(...)` / `o.AND.Email{}`.
	{
		src := strings.Join([]string{
			":DECLARE o, s;",
			"o.AND.CreateUdObject(\"Email\");",
			"o.b.CreateUdObject(\"Email\");",
			"o.AND.RunSQL(\"SELECT 1\");",
			"o.AND.Left(s, 1);",
			"o.AND.Email{};",
			"CreateUdObject(\"Email\");",
			"RunSQL(\"SELECT 1\");",
		}, "\n") + "\n"
		diags := GetDiagnostics(src, DefaultDiagnosticOptions())
		var sawValidCreate, sawValidRunSQL bool
		for _, d := range diags {
			switch d.Code {
			case CodeCreateUdObjectBuiltinMisuse:
				if d.Range.Start.Line == 1 || d.Range.Start.Line == 2 {
					t.Errorf("createudobject_builtin_misuse leaked on dot-glued line %d: %+v", d.Range.Start.Line, d)
				}
				if d.Range.Start.Line == 6 {
					sawValidCreate = true
				}
			case CodeRunSQLNonDML:
				if d.Range.Start.Line == 3 {
					t.Errorf("runsql_non_dml leaked on dot-glued line 3: %+v", d)
				}
				if d.Range.Start.Line == 7 {
					sawValidRunSQL = true
				}
			}
		}
		if !sawValidCreate || !sawValidRunSQL {
			t.Errorf("missing valid diagnostics: create=%v runsql=%v", sawValidCreate, sawValidRunSQL)
		}
		toks := lexer.NewLexer(src).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		sem := GetSemanticTokens(src, toks, ast, SemanticTokenOptions{})
		for _, st := range sem {
			if (st.Range.Start.Line == 4 && st.Type == SemanticFunction) ||
				(st.Range.Start.Line == 5 && st.Type == SemanticClass) {
				t.Errorf("semantic token leaked on dot-glued call/instantiation line %d: %+v", st.Range.Start.Line, st)
			}
		}
	}
}

// [spec feature.rename] [spec diag.glued_logical_operator] [spec diag.named_sql_param_unsupported] [spec diag.doproc_args_not_array_literal] [spec diag.branch_target_label] [spec diag.execfunction_missing_quotes] [spec diag.sql_injection] [spec diag.builtin_excess_arguments]
func TestDecisionPass_Round29CodeBlockTextSafetyInlineMarkersAndDotGluedDiags(t *testing.T) {
	// 1. Defect #1 (P1): builtinBuildsText, markerBuildsName, markerMayBuild, BuiltTextWords,
	//    and StringNames.read must inspect TokenCodeBlock bodies so dynamic lookups/SQL inside
	//    code blocks guard rename, while member/dot-glued calls inside code blocks still allow rename.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"aeval_getbyname", ":DECLARE aCols, nTotal; aCols := {\"nTotal\"}; AEval(aCols, {|sCol| GetByName(sCol)});", true},
			{"eval_isdefined", ":DECLARE sKey, sSuffix, nTotal; sSuffix := \"Total\"; sKey := \"n\" + sSuffix; Eval({|| IsDefined(sKey)});", true},
			{"eval_getbyname_concat", ":DECLARE nTotal; Eval({|| GetByName(\"n\" + \"Total\")});", true},
			{"eval_sqlexecute_marker", ":DECLARE sCol, nTotal; sCol := \"nTotal\"; Eval({|| SQLExecute(\"SELECT ?\" + sCol + \"?\")});", true},
			{"eval_member_getbyname", ":DECLARE oRow, sKey, sSuffix, nTotal; sSuffix := \"Total\"; sKey := \"n\" + sSuffix; Eval({|| oRow:GetByName(sKey)});", false},
			{"eval_dotglued_isdefined", ":DECLARE o, sKey, sSuffix, nTotal; sSuffix := \"Total\"; sKey := \"n\" + sSuffix; Eval({|| o.AND.IsDefined(sKey)});", false},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			if got := BuildsText(toks); got != tc.want {
				t.Errorf("%s: BuildsText = %v, want %v", tc.name, got, tc.want)
			}
		}
		// BuiltTextWords & StringNames.read must inspect code-block strings (`sKey := Eval({|| "n" + "Total"}); GetByName(sKey);`).
		cbStrSrc := ":DECLARE sKey, nTotal;\nsKey := Eval({|| \"n\" + \"Total\"});\nGetByName(sKey);\n:RETURN nTotal;\n"
		cbToks := lexer.NewLexer(cbStrSrc).Tokenize()
		if !StringNamesOf(cbToks).MayName("ntotal") {
			t.Errorf("StringNamesOf missed code-block concatenation \"n\" + \"Total\"")
		}
		if words := BuiltTextWords(cbToks); !words["n"] || !words["total"] {
			t.Errorf("BuiltTextWords missed code-block words: %+v", words)
		}
		cbP := parser.NewParser(cbToks)
		cbAST := cbP.Parse()
		if !RenameNameMayBeBuilt(cbStrSrc, 4, 9, "nSum", cbP.ExtractProcedures(cbAST), cbP.ExtractVariables()) {
			t.Errorf("RenameNameMayBeBuilt missed code-block string concat for nTotal->nSum")
		}
		// markerMayBuild inside code block (`Eval({|| sSql := "select ?nT"});`).
		cbMarkSrc := ":DECLARE sSql, nTotal;\nEval({|| sSql := \"select ?nT\"});\nEval({|| SQLExecute(sSql + \"otal?\")});\n:RETURN nTotal;\n"
		if !markerMayBuild(lexer.NewLexer(cbMarkSrc).Tokenize(), "ntotal") {
			t.Errorf("markerMayBuild missed partial ?nT marker inside code block")
		}
	}

	// 2. Defect #2 (P2): markerBuildsName, markerMayBuild, and StringNames.read must skip
	//    unfetched :BEGININLINECODE bodies (D23) so JS URLs or ?-strings never falsely block rename.
	{
		inlineSrc := strings.Join([]string{
			":PROCEDURE Main;",
			"\t:DECLARE nTotal;",
			"\tnTotal := 1;",
			"\t:BEGININLINECODE ClientJS;",
			"\tvar u = \"https://example.com/api?nTotal\";",
			"\tvar q = \"select ?nT\";",
			"\tStrTran(\"select ?nZ? as x\", \"Z\", \"A\");",
			"\tSQLExecute(\"SELECT ?\" + sCol + \"?\");",
			"\t:ENDINLINECODE;",
			"\t:RETURN nTotal;",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(inlineSrc).Tokenize()
		if BuildsText(toks) {
			t.Errorf("inline ClientJS: BuildsText = true, want false")
		}
		if markerMayBuild(toks, "ntotal") {
			t.Errorf("inline ClientJS: markerMayBuild(ntotal) = true, want false")
		}
		if StringsMayName(toks, "ntotal") {
			t.Errorf("inline ClientJS: StringsMayName(ntotal) = true, want false")
		}
		// Positive controls outside :BEGININLINECODE still detect markers.
		if !BuildsText(lexer.NewLexer(`StrTran("select ?nZ? as x", "Z", "A");`).Tokenize()) {
			t.Errorf("top-level StrTran with ?nZ?: BuildsText = false, want true")
		}
		if !markerMayBuild(lexer.NewLexer(`sSql := "select ?nT";`).Tokenize(), "ntotal") {
			t.Errorf("top-level ?nT: markerMayBuild = false, want true")
		}
	}

	// 3. Minor P3 #1, #2, #3: dot-glued SQLExecute/StrTran rename guards, signed decimal exponent
	//    `o.b.2e+3.5.AND.*`, and sibling diagnostics on dot-glued non-calls.
	{
		gluedMarkerSrc := ":DECLARE o, sCol, nTotal;\no.AND.SQLExecute(\"SELECT ?\" + sCol + \"?\");\no.AND.StrTran(\"select ?nZ? as x\", \"Z\", \"A\");\n"
		if BuildsText(lexer.NewLexer(gluedMarkerSrc).Tokenize()) {
			t.Errorf("dot-glued o.AND.SQLExecute/StrTran: BuildsText = true, want false")
		}
		expSrc := strings.Join([]string{
			":PROCEDURE Caller;",
			"\t:DECLARE o, c, x;",
			"\tc := 1;",
			"\to.b.2e+3.5.AND.DoProc(\"Helper\", {1});",
			"\tx := o.b.2e+3.5.AND.c;",
			":ENDPROC;",
			":PROCEDURE Helper;",
			"\t:PARAMETERS nV;",
			"\t:RETURN nV;",
			":ENDPROC;",
		}, "\n") + "\n"
		expToks := lexer.NewLexer(expSrc).Tokenize()
		expP := parser.NewParser(expToks)
		expAST := expP.Parse()
		expProcs, expVars := expP.ExtractProcedures(expAST), expP.ExtractVariables()
		if sites := ExtractCallSites(expToks); len(sites) != 0 {
			t.Errorf("o.b.2e+3.5.AND.DoProc leaked call sites: %+v", sites)
		}
		expLines := strings.Split(expSrc, "\n")
		andCol := strings.Index(expLines[4], ".AND.") + 2
		if h := GetHover(expSrc, 5, andCol, expProcs, expVars); h != nil {
			t.Errorf("o.b.2e+3.5.AND.c hover on .AND. leaked: %+v", h)
		}
		if h := GetHover(expSrc, 5, strings.LastIndex(expLines[4], "c")+1, expProcs, expVars); h != nil {
			t.Errorf("o.b.2e+3.5.AND.c hover on c leaked: %+v", h)
		}

		diagSrc := strings.Join([]string{
			":PROCEDURE DiagTest;",
			"\t:DECLARE o, s;",
			"\to.AND.LSelect(\"SELECT * FROM T WHERE X = ?s?\");",
			"\to.AND.GetSSLDataset(\"SELECT ?s?\", {}, {});",
			"\to.AND.DoProc(\"Missing\", 123);",
			"\to.AND.Branch(\"NoSuchLabel\");",
			"\to.AND.ExecFunction(Cat.Script);",
			"\to.AND.SQLExecute(\"SELECT * FROM T WHERE X = \" + s);",
			"\to.AND.Left(s, 1, 2, 3);",
			"\tLSelect(\"SELECT * FROM T WHERE X = ?s?\");",
			"\tDoProc(\"Missing\", 123);",
			"\tBranch(\"NoSuchLabel\");",
			"\tExecFunction(Cat.Script);",
			"\tSQLExecute(\"SELECT * FROM T WHERE X = \" + s);",
			"\tLeft(s, 1, 2, 3);",
			":ENDPROC;",
		}, "\n") + "\n"
		diags := GetDiagnostics(diagSrc, DefaultDiagnosticOptions())
		seenValid := map[string]bool{}
		for _, d := range diags {
			switch d.Code {
			case CodeNamedSqlParamUnsupported, CodeDoProcArgsNotArrayLiteral, CodeBranchTargetLabel,
				CodeExecFunctionMissingQuotes, CodeSqlInjection, CodeBuiltinExcessArguments:
				if d.Range.Start.Line >= 2 && d.Range.Start.Line <= 8 {
					t.Errorf("diagnostic %s leaked on dot-glued line %d: %+v", d.Code, d.Range.Start.Line, d)
				}
				if d.Range.Start.Line >= 9 && d.Range.Start.Line <= 14 {
					seenValid[d.Code] = true
				}
			}
		}
		for _, want := range []string{
			CodeNamedSqlParamUnsupported, CodeDoProcArgsNotArrayLiteral, CodeBranchTargetLabel,
			CodeExecFunctionMissingQuotes, CodeSqlInjection, CodeBuiltinExcessArguments,
		} {
			if !seenValid[want] {
				t.Errorf("standalone control missing diagnostic %s", want)
			}
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round30InlineFetchesAndTextCodeRenameSafety(t *testing.T) {
	// 1. Defect #1 (P1): inlineFetches must recurse into TokenCodeBlock bodies and
	//    textCode literal strings (`ExecUdf`, `LimsType`, `LCase`) so GetInlineCode
	//    inside code blocks / ExecUdf refuses split renames, catches body-word
	//    collisions (`listsIntoABodyWord`), and reports cross-file `FetchesInline`.
	{
		for _, tc := range []struct {
			name string
			call string
		}{
			{"codeblock_list", `sOut := Eval({|| GetInlineCode("Tpl", {"nTotal"})});`},
			{"execudf_list", `sOut := ExecUdf("GetInlineCode('Tpl', {'nTotal'})");`},
		} {
			src := strings.Join([]string{
				":DECLARE nTotal, sOut;",
				"nTotal := 42;",
				":BEGININLINECODE Tpl;",
				"result = nTotal;",
				":ENDINLINECODE;",
				tc.call,
			}, "\n") + "\n"
			toks := lexer.NewLexer(src).Tokenize()
			p := parser.NewParser(toks)
			ast := p.Parse()
			procs, vars := p.ExtractProcedures(ast), p.ExtractVariables()
			if reason := RenameSplitsABinding(src, 2, 2, procs, vars); reason == "" {
				t.Errorf("%s: RenameSplitsABinding = empty, want refusal for deferred GetInlineCode", tc.name)
			}
		}

		// Repro 1b: silent substitution collision with existing body word inside code block.
		collSrc := strings.Join([]string{
			":DECLARE nOld, sOut;",
			"nOld := 7;",
			":BEGININLINECODE Tpl;",
			"result = nOther;",
			":ENDINLINECODE;",
			`sOut := Eval({|| GetInlineCode("Tpl", {"nOld"})});`,
		}, "\n") + "\n"
		collToks := lexer.NewLexer(collSrc).Tokenize()
		collP := parser.NewParser(collToks)
		collAST := collP.Parse()
		if !RenameConflicts(collSrc, 2, 2, "nOther", collP.ExtractProcedures(collAST), collP.ExtractVariables()) {
			t.Errorf("Eval({|| GetInlineCode(\"Tpl\", {\"nOld\"})}) nOld->nOther: RenameConflicts = false, want true")
		}

		// Repro 1c: cross-file FetchesInline & InlineFetchesOf see code-block fetch.
		cbFetchToks := lexer.NewLexer(`ExecFunction("Core.A.P"); s := Eval({|| GetInlineCode("Tpl")});`).Tokenize()
		if !FetchesInline(cbFetchToks, map[string]bool{"tpl": true}) {
			t.Errorf("FetchesInline missed Eval({|| GetInlineCode(\"Tpl\")})")
		}
		fetches := InlineFetchesOf(cbFetchToks)
		hasTpl := false
		for _, f := range fetches {
			if f == "tpl" {
				hasTpl = true
			}
		}
		if !hasTpl {
			t.Errorf("InlineFetchesOf = %v, want tpl", fetches)
		}
	}

	// 2. Defect #2 (P1): Dynamic lookups, SQL markers, BuiltTextWords, StringNames,
	//    and RunsPassedCode must recurse into textCode literal strings (`ExecUdf`,
	//    `LCase`, `LimsType`) and TokenCodeBlock inside SQL spans.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"execudf_getbyname", `:DECLARE sKey, nTotal; sKey := "nTotal"; ExecUdf("GetByName(sKey)");`, true},
			{"execudf_concat", `:DECLARE nTotal; ExecUdf("GetByName('n' + 'Total')");`, true},
			{"execudf_sql_marker", `:DECLARE sCol, nTotal; ExecUdf("SQLExecute('SELECT ?' + sCol + '?')");`, true},
			{"lcase_getbyname", `:DECLARE sKey, nTotal; LCase(.T., "GetByName(sKey)", "0");`, true},
			{"limstype_getbyname", `:DECLARE sKey, nTotal; LimsType("GetByName(sKey)");`, true},
			{"sql_span_cb_execudf", `:DECLARE sKey, nTotal; SQLExecute("SELECT ?Eval({|| ExecUdf('GetByName(sKey)')})?");`, true},
			{"execudf_member_ok", `:DECLARE oRow, sKey, nTotal; ExecUdf("oRow:GetByName(sKey)");`, false},
			{"member_execudf_ok", `:DECLARE oRow, sKey, nTotal; oRow:ExecUdf("GetByName(sKey)");`, false},
			{"dotglued_execudf_ok", `:DECLARE o, sKey, nTotal; o.AND.ExecUdf("GetByName(sKey)");`, false},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			if got := BuildsText(toks); got != tc.want {
				t.Errorf("%s: BuildsText = %v, want %v", tc.name, got, tc.want)
			}
		}

		// BuiltTextWords & StringNames.read inside ExecUdf("GetByName('n' + 'Total')").
		concatToks := lexer.NewLexer(`:DECLARE nTotal; ExecUdf("GetByName('n' + 'Total')");`).Tokenize()
		if !StringNamesOf(concatToks).MayName("ntotal") {
			t.Errorf("StringNamesOf missed 'n' + 'Total' inside ExecUdf")
		}
		if words := BuiltTextWords(concatToks); !words["n"] || !words["total"] {
			t.Errorf("BuiltTextWords missed words inside ExecUdf: %+v", words)
		}

		// markerMayBuild inside ExecUdf("sSql := 'select ?nT'").
		if !markerMayBuild(lexer.NewLexer(`ExecUdf("sSql := 'select ?nT'");`).Tokenize(), "ntotal") {
			t.Errorf("markerMayBuild missed ?nT inside ExecUdf")
		}

		// RunsPassedCode inside ExecUdf("Eval(fnBlk)") vs member ExecUdf("oRow:Eval(fnBlk)").
		if !RunsPassedCode(lexer.NewLexer(`:PARAMETERS fnBlk; :RETURN ExecUdf("Eval(fnBlk)");`).Tokenize()) {
			t.Errorf("RunsPassedCode missed ExecUdf(\"Eval(fnBlk)\")")
		}
		if RunsPassedCode(lexer.NewLexer(`:PARAMETERS oRow, fnBlk; :RETURN ExecUdf("oRow:Eval(fnBlk)");`).Tokenize()) {
			t.Errorf("RunsPassedCode falsely flagged ExecUdf(\"oRow:Eval(fnBlk)\")")
		}
		if RunsPassedCode(lexer.NewLexer(`:PARAMETERS oRow, fnBlk; :RETURN oRow:ExecUdf("Eval(fnBlk)");`).Tokenize()) {
			t.Errorf("RunsPassedCode falsely flagged oRow:ExecUdf(\"Eval(fnBlk)\")")
		}
	}

	// 3. Defect #3 (P2): inlineFetches must skip D23 :BEGININLINECODE bodies,
	//    member calls (`o:GetInlineCode`), and dot-glued non-calls (`o.AND.GetInlineCode`).
	{
		for _, tc := range []struct {
			name string
			src  string
		}{
			{
				"inline_body_mention",
				":BEGININLINECODE Doc;\ns := GetInlineCode(\"Doc\");\nx := nTotal;\n:ENDINLINECODE;\n:PROCEDURE Calc;\n\t:DECLARE nTotal;\n\tnTotal := 1;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			{
				"member_getinlinecode",
				":BEGININLINECODE Doc;\nx := nTotal;\n:ENDINLINECODE;\n:PROCEDURE Calc;\n\t:DECLARE o, nTotal;\n\tnTotal := 1;\n\to:GetInlineCode(\"Doc\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			{
				"dotglued_getinlinecode",
				":BEGININLINECODE Doc;\nx := nTotal;\n:ENDINLINECODE;\n:PROCEDURE Calc;\n\t:DECLARE o, nTotal;\n\tnTotal := 1;\n\to.AND.GetInlineCode(\"Doc\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			if len(inlineFetches(toks)) != 0 {
				t.Errorf("%s: inlineFetches = %+v, want empty", tc.name, inlineFetches(toks))
			}
			if FetchesInline(toks, map[string]bool{"doc": true}) {
				t.Errorf("%s: FetchesInline = true, want false", tc.name)
			}
			p := parser.NewParser(toks)
			ast := p.Parse()
			lines := strings.Split(tc.src, "\n")
			retLine := len(lines) - 2 // ":RETURN nTotal;"
			if reason := RenameSplitsABinding(tc.src, retLine, strings.Index(lines[retLine-1], "nTotal")+1, p.ExtractProcedures(ast), p.ExtractVariables()); reason != "" {
				t.Errorf("%s: RenameSplitsABinding falsely refused: %q", tc.name, reason)
			}
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round31MultilineStringsNestedBuiltWordsSQLSpansAndOwnInline(t *testing.T) {
	// 1. Defect #1 (P1): Multi-line closed strings (`[...]`, `"..."`, `'...'`, bare-CR)
	//    must be inspected by textCodeInnerTokens, BuiltTextWords, StringNames.read,
	//    inlineFetchesDepth, and runsPassedCodeDepth.
	{
		for _, tc := range []struct {
			name string
			src  string
		}{
			{"ml_bracket_getbyname", ":DECLARE sKey, nTotal;\nExecUdf([\n\tGetByName(sKey)\n]);\n"},
			{"ml_quote_getbyname", ":DECLARE sKey, nTotal;\nExecUdf(\"\n\tGetByName(sKey)\n\");\n"},
			{"ml_barecr_getbyname", ":DECLARE sKey, nTotal;\nExecUdf(\"x := 1;\rGetByName(sKey)\");\n"},
			{"ml_sqlexecute_marker", ":DECLARE sCol, nTotal;\nExecUdf(\"x := 1;\nSQLExecute('SELECT ?' + sCol + '?')\");\n"},
		} {
			if !BuildsText(lexer.NewLexer(tc.src).Tokenize()) {
				t.Errorf("%s: BuildsText = false, want true", tc.name)
			}
		}
		if !RunsPassedCode(lexer.NewLexer(":PARAMETERS fnBlk;\nExecUdf(\"x := 1;\nEval(fnBlk)\");\n").Tokenize()) {
			t.Errorf("multi-line ExecUdf(\"x := 1;\\nEval(fnBlk)\"): RunsPassedCode = false, want true")
		}
		mlInline := strings.Join([]string{
			":DECLARE nTotal, sOut;",
			"nTotal := 42;",
			":BEGININLINECODE Tpl;",
			"result = nTotal;",
			":ENDINLINECODE;",
			"sOut := ExecUdf([",
			"\tx := 1;",
			"\tGetInlineCode(\"Tpl\", {\"nTotal\"})",
			"]);",
		}, "\n") + "\n"
		mlToks := lexer.NewLexer(mlInline).Tokenize()
		mlP := parser.NewParser(mlToks)
		mlAST := mlP.Parse()
		if reason := RenameSplitsABinding(mlInline, 2, 2, mlP.ExtractProcedures(mlAST), mlP.ExtractVariables()); reason == "" {
			t.Errorf("multi-line ExecUdf GetInlineCode: RenameSplitsABinding = empty, want refusal")
		}
		if !FetchesInline(lexer.NewLexer("ExecUdf(\"x := 1;\nGetInlineCode('Tpl')\");\n").Tokenize(), map[string]bool{"tpl": true}) {
			t.Errorf("multi-line ExecUdf GetInlineCode: FetchesInline = false, want true")
		}
		mlCode := ":DECLARE sCode, nTotal;\nsCode := \"x := 1;\nnTotal + 1\";\nExecUdf(sCode);\n"
		mlCodeToks := lexer.NewLexer(mlCode).Tokenize()
		if !BuiltTextWords(mlCodeToks)["ntotal"] {
			t.Errorf("multi-line sCode: BuiltTextWords missing ntotal")
		}
		if !StringNamesOf(mlCodeToks).MayName("ntotal") {
			t.Errorf("multi-line sCode: StringNamesOf missing ntotal")
		}
	}

	// 2. Defect #2 (P1): BuiltTextWords and StringNames.read must recurse into nested
	//    TokenString and TokenCodeBlock tokens inside strings and :REGION bodies.
	{
		for _, tc := range []struct {
			name string
			src  string
		}{
			{"str_nested_getbyname", ":DECLARE sCode, nTotal;\nsCode := \"GetByName('nTotal')\";\nExecUdf(sCode);\n"},
			{"str_nested_eval_cb", ":DECLARE sCode, nTotal;\nsCode := \"Eval({|| nTotal})\";\nExecUdf(sCode);\n"},
			{"region_nested_getbyname", ":DECLARE nTotal;\n:REGION Code;\nGetByName('nTotal')\n:ENDREGION;\nExecUdf(GetRegion(\"Code\"));\n"},
			{"region_nested_eval_cb", ":DECLARE nTotal;\n:REGION Code;\nEval({|| nTotal})\n:ENDREGION;\nExecUdf(GetRegion(\"Code\"));\n"},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			if !BuiltTextWords(toks)["ntotal"] {
				t.Errorf("%s: BuiltTextWords missing ntotal", tc.name)
			}
			if !StringNamesOf(toks).MayName("ntotal") {
				t.Errorf("%s: StringNamesOf missing ntotal", tc.name)
			}
		}
		concatStr := ":DECLARE sCode, nTotal;\nsCode := \"GetByName('n' + 'Total')\";\nExecUdf(sCode);\n"
		if !StringNamesOf(lexer.NewLexer(concatStr).Tokenize()).MayName("ntotal") {
			t.Errorf("sCode := \"GetByName('n' + 'Total')\": StringNamesOf missing ntotal")
		}
	}

	// 3. Defect #3 (P1): SQL ?...? spans must handle TokenCodeBlock in namesInDepth
	//    (with parameter shadowing), GetInlineCode in inlineFetchesDepth, and passed-code
	//    calls in runsPassedCodeDepth.
	{
		sqlCbSrc := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE nTotal, aRes;",
			"\tnTotal := 1;",
			"\taRes := SQLExecute(\"SELECT ?Eval({|| nTotal})? + ?Eval({|| ExecUdf('nTotal + 1')})? + ?Eval({|| GetByName('nTotal')})?\");",
			"\taRes := SQLExecute(\"SELECT ?Eval({|nTotal| nTotal}, 1)?\");",
			"\t:RETURN nTotal;",
			":ENDPROC;",
		}, "\n") + "\n"
		toks := lexer.NewLexer(sqlCbSrc).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		ren := Rename(sqlCbSrc, 3, 2, "nSum", "file:///r31_sqlcb.ssl", p.ExtractProcedures(ast), p.ExtractVariables())
		if ren == nil {
			t.Fatal("Rename nTotal in SQL code-block span returned nil")
		}
		got := applyProviderEdits(t, sqlCbSrc, ren.Changes["file:///r31_sqlcb.ssl"])
		if !strings.Contains(got, `SQLExecute("SELECT ?Eval({|| nSum})? + ?Eval({|| ExecUdf('nSum + 1')})? + ?Eval({|| GetByName('nSum')})?");`) {
			t.Errorf("SQL code-block spans not renamed:\n%s", got)
		}
		if !strings.Contains(got, `SQLExecute("SELECT ?Eval({|nTotal| nTotal}, 1)?");`) {
			t.Errorf("SQL code-block parameter was wrongly renamed:\n%s", got)
		}
		if names := markerNames("Eval({|nTotal| nTotal}, 1)"); len(names) != 0 {
			t.Errorf("markerNames returned shadowed code-block parameter: %+v", names)
		}

		// SQL span GetInlineCode split & collision & cross-file.
		sqlInline := strings.Join([]string{
			":DECLARE nTotal, aRes;",
			"nTotal := 42;",
			":BEGININLINECODE Tpl;",
			"result = nTotal;",
			":ENDINLINECODE;",
			"aRes := SQLExecute(\"SELECT ?GetInlineCode('Tpl', {'nTotal'})?\");",
		}, "\n") + "\n"
		siToks := lexer.NewLexer(sqlInline).Tokenize()
		siP := parser.NewParser(siToks)
		siAST := siP.Parse()
		if reason := RenameSplitsABinding(sqlInline, 2, 2, siP.ExtractProcedures(siAST), siP.ExtractVariables()); reason == "" {
			t.Errorf("SQL span GetInlineCode: RenameSplitsABinding = empty, want refusal")
		}
		sqlColl := strings.Join([]string{
			":DECLARE nOld, aRes;",
			"nOld := 7;",
			":BEGININLINECODE Tpl;",
			"result = nOther;",
			":ENDINLINECODE;",
			"aRes := SQLExecute(\"SELECT ?GetInlineCode('Tpl', {'nOld'})?\");",
		}, "\n") + "\n"
		scToks := lexer.NewLexer(sqlColl).Tokenize()
		scP := parser.NewParser(scToks)
		scAST := scP.Parse()
		if !RenameConflicts(sqlColl, 2, 2, "nOther", scP.ExtractProcedures(scAST), scP.ExtractVariables()) {
			t.Errorf("SQL span GetInlineCode collision: RenameConflicts = false, want true")
		}
		if !FetchesInline(lexer.NewLexer(`SQLExecute("SELECT ?GetInlineCode('Tpl')?");`).Tokenize(), map[string]bool{"tpl": true}) {
			t.Errorf("SQL span GetInlineCode: FetchesInline = false, want true")
		}
		if !RunsPassedCode(lexer.NewLexer(`:PARAMETERS fnBlk; SQLExecute("SELECT ?Eval(fnBlk)?");`).Tokenize()) {
			t.Errorf("SQL span Eval(fnBlk): RunsPassedCode = false, want true")
		}
		if RunsPassedCode(lexer.NewLexer(`:PARAMETERS fnBlk; SQLExecute("SELECT '?Eval(fnBlk)?'");`).Tokenize()) {
			t.Errorf("quoted SQL span '?Eval(fnBlk)?': RunsPassedCode = true, want false")
		}
		if RunsPassedCode(lexer.NewLexer(`:PARAMETERS oRow, fnBlk; SQLExecute("SELECT ?oRow:Eval(fnBlk)?");`).Tokenize()) {
			t.Errorf("member SQL span ?oRow:Eval(fnBlk)?: RunsPassedCode = true, want false")
		}
	}

	// 4. Defect #4 (P2): ownInlineFetches must clear registered on member calls
	//    `o:GetInlineCode("Tpl")` and property reads `x := o:GetInlineCode` between
	//    `:BEGININLINECODE Tpl;` and `GetInlineCode("Tpl", {"nTotal"})`.
	{
		for _, tc := range []struct {
			name   string
			middle string
			want   bool // true = expect refusal
		}{
			{"member_method_GetInlineCode", "o:GetInlineCode(\"Tpl\");", true},
			{"member_prop_GetInlineCode", "x := o:GetInlineCode;", true},
			{"direct_no_intervening", "", false},
		} {
			src := strings.Join([]string{
				":DECLARE o, x, nTotal, sOut;",
				"nTotal := 42;",
				":BEGININLINECODE Tpl;",
				"result = nTotal;",
				":ENDINLINECODE;",
				tc.middle,
				"sOut := GetInlineCode(\"Tpl\", {\"nTotal\"});",
			}, "\n") + "\n"
			toks := lexer.NewLexer(src).Tokenize()
			p := parser.NewParser(toks)
			ast := p.Parse()
			reason := RenameSplitsABinding(src, 2, 2, p.ExtractProcedures(ast), p.ExtractVariables())
			if (reason != "") != tc.want {
				t.Errorf("%s: RenameSplitsABinding = %q, wantRefusal=%v", tc.name, reason, tc.want)
			}
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round32SQLCaptureJoinedChainMultilineInlineAndDynamicExec(t *testing.T) {
	// 1. Defect #1 (P1): SQL ?...? span code-block parameter capture must refuse
	//    renaming outer nTotal -> nOther while allowing it when nTotal stands outside the block.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool // true = conflict expected
		}{
			{
				"sql_codeblock_capture",
				":PROCEDURE P;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(\"SELECT ?Eval({|nOther| nTotal + nOther}, 1)?\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				true,
			},
			{
				"sql_nested_codeblock_capture",
				":PROCEDURE P;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(\"SELECT ?Eval({|nOther| Eval({|| nTotal + nOther})}, 1)?\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				true,
			},
			{
				"sql_execudf_codeblock_capture",
				":PROCEDURE P;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(\"SELECT ?ExecUdf('Eval({|nOther| nTotal + nOther}, 1)')?\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				true,
			},
			{
				"sql_outside_codeblock_allowed",
				":PROCEDURE P;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(\"SELECT ?Eval({|nOther| nOther}, 1) + nTotal?\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				false,
			},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			p := parser.NewParser(toks)
			ast := p.Parse()
			got := RenameConflicts(tc.src, 3, 2, "nOther", p.ExtractProcedures(ast), p.ExtractVariables())
			if got != tc.want {
				t.Errorf("%s: RenameConflicts(nTotal->nOther) = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 2. Defect #2 (P1): StringNames.read must recurse into nested strings even when the
	//    outer string contains `?`, AND preserve SQL `/* hint */ ?...?` marker scanning.
	{
		for _, tc := range []struct {
			name string
			src  string
			want string
		}{
			{"execudf_question_mark_concat", `ExecUdf("sUrl := 'a?b'; GetByName('n' + 'Total')");`, "ntotal"},
			{"held_code_question_mark_concat", `sCode := "sMsg := 'Done?'; GetByName('n' + 'Total')"; ExecUdf(sCode);`, "ntotal"},
			{"sql_comment_marker_concat", `SQLExecute("SELECT /* hint */ ?IIf(IsDefined('n' + 'Total'), 1, 0)? as x");`, "ntotal"},
		} {
			sn := StringNamesOf(lexer.NewLexer(tc.src).Tokenize())
			if !sn.MayName(tc.want) {
				t.Errorf("%s: StringNames.MayName(%q) = false, want true", tc.name, tc.want)
			}
		}
	}

	// 3. Defect #3 (P1): inlineFetchesDepth and runsPassedCodeDepth must scan joined sqlChain
	//    and :REGION bodies, mapping GetInlineCode list entries to exact document positions.
	{
		joinedSplit := strings.Join([]string{
			":BEGININLINECODE Tpl;",
			"\tnTotal",
			":ENDINLINECODE;",
			":DECLARE nTotal, aRes;",
			"nTotal := 10;",
			`aRes := SQLExecute("SELECT ?GetInlineCode(" + "'Tpl', {'nTotal'})?");`,
		}, "\n") + "\n"
		toks := lexer.NewLexer(joinedSplit).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		if reason := RenameSplitsABinding(joinedSplit, 5, 1, p.ExtractProcedures(ast), p.ExtractVariables()); reason == "" {
			t.Errorf("joined SQL chain ?GetInlineCode(' + 'Tpl', {'nTotal'})?: RenameSplitsABinding = \"\", want refusal")
		}
		joinedExt := strings.Join([]string{
			":DECLARE nTotal, aRes;",
			"nTotal := 10;",
			`aRes := SQLExecute("SELECT ?GetInlineCode(" + "'ExternalTpl', {'nTotal'})?");`,
		}, "\n") + "\n"
		extToks := lexer.NewLexer(joinedExt).Tokenize()
		extP := parser.NewParser(extToks)
		extAST := extP.Parse()
		if reason := RenameSplitsABinding(joinedExt, 2, 1, extP.ExtractProcedures(extAST), extP.ExtractVariables()); reason == "" {
			t.Errorf("joined SQL chain external inline body ?GetInlineCode(' + 'ExternalTpl', {'nTotal'})?: RenameSplitsABinding = \"\", want refusal")
		}
		if !FetchesInline(lexer.NewLexer(`SQLExecute("SELECT ?ExecUdf(GetInlineCode(" + "'Tpl'))?");`).Tokenize(), map[string]bool{"tpl": true}) {
			t.Errorf("joined SQL chain ?ExecUdf(GetInlineCode(' + 'Tpl'))?: FetchesInline = false, want true")
		}
		regionFetch := ":REGION Qry;\nSELECT ?GetInlineCode('Tpl', {'nTotal'})?\n:ENDREGION;\n"
		if !FetchesInline(lexer.NewLexer(regionFetch).Tokenize(), map[string]bool{"tpl": true}) {
			t.Errorf(":REGION SQL span GetInlineCode: FetchesInline = false, want true")
		}
		if !RunsPassedCode(lexer.NewLexer(`:PARAMETERS fnBlk; SQLExecute("SELECT ?Eval(" + "fnBlk)?");`).Tokenize()) {
			t.Errorf("joined SQL chain ?Eval(' + 'fnBlk)?: RunsPassedCode = false, want true")
		}
		if !RunsPassedCode(lexer.NewLexer(":REGION Qry;\nSELECT ?Eval(fnBlk)?\n:ENDREGION;\n").Tokenize()) {
			t.Errorf(":REGION SQL span ?Eval(fnBlk)?: RunsPassedCode = false, want true")
		}
	}

	// 4. Defect #4 (P1): Multi-line closed strings must be analyzed by ExtractLooseTargets,
	//    UnnamedRuns, piecesRun, and callsForeign.
	{
		mlLoose := "ExecUdf(\"\n\tExecFunction('Core.Reader.Read');\n\");\n"
		targets := ExtractLooseTargets(lexer.NewLexer(mlLoose).Tokenize())
		foundReader := false
		for _, lt := range targets {
			if strings.EqualFold(lt.Name, "Core.Reader.Read") {
				foundReader = true
			}
		}
		if !foundReader {
			t.Errorf("multi-line ExecUdf loose targets = %+v, want Core.Reader.Read", targets)
		}

		for _, tc := range []struct {
			name string
			src  string
		}{
			{"multiline_execudf_method", "ExecUdf(\"\n\toObj:DoWork();\n\");\n"},
			{"multiline_sql_method", "SQLExecute(\"SELECT 1\n\tWHERE x = ?oObj:DoWork()?\");\n"},
			{"multiline_var_execudf_dispatch", "sCode := \"x := 1;\nExecFunction('Core.Reader.Read')\";\nExecUdf(sCode);\n"},
			{"multiline_arg_pieces_run", "ExecUdf(\"x := 1;\nExecFunction('Core.Reader.Read')\" + sTail);\n"},
			{"joined_sql_method", "SQLExecute(\"SELECT ?oObj:\" + \"DoWork()?\");\n"},
		} {
			if got := UnnamedRuns(lexer.NewLexer(tc.src).Tokenize()); len(got) == 0 {
				t.Errorf("%s: UnnamedRuns = nil, want non-empty", tc.name)
			}
		}

		// callsForeign on multi-line SQL string via rename refusal when a quote may be mutated.
		mlForeign := strings.Join([]string{
			":DECLARE nTotal, q;",
			"nTotal := 10;",
			"q := \"\";",
			"SQLExecute(\"SELECT 1\n\tWHERE x = ?oObj:Mutate()?\");",
			"SQLExecute(\"select \" + q + \"?nTotal?\" + q);",
		}, "\n") + "\n"
		if !callsForeign(lexer.NewLexer(mlForeign).Tokenize(), map[string]int{}, false) {
			t.Errorf("callsForeign on multi-line SQL ?oObj:Mutate()? = false, want true")
		}
	}

	// 5. Defect #5 (P1): RunsPassedCode must return true for dynamic ExecUdf/LimsType/LCase,
	//    while returning false for literal ExecUdf, member calls, dot-glued calls, and inline code.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"dynamic_execudf_var", "sCode := \"Eval(fnBlk)\";\nExecUdf(sCode);\n", true},
			{"dynamic_execudf_getregion", "ExecUdf(GetRegion(\"Code\"));\n", true},
			{"dynamic_limstype_var", "LimsType(sExpr);\n", true},
			{"dynamic_lcase_var", "LCase(.T., sCode, \"0\");\n", true},
			{"literal_execudf_safe", "ExecUdf(\"x := 1;\");\n", false},
			{"member_execudf_safe", "oObj:ExecUdf(sCode);\n", false},
			{"dot_glued_execudf_safe", "x := o.AND.ExecUdf(sCode);\n", false},
			{"inline_execudf_safe", ":BEGININLINECODE Ign;\nExecUdf(sCode);\n:ENDINLINECODE;\n", false},
		} {
			if got := RunsPassedCode(lexer.NewLexer(tc.src).Tokenize()); got != tc.want {
				t.Errorf("%s: RunsPassedCode = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 6. Defect #6 (P1): BuiltTextWords and InlineBlocksNaming must recurse into TokenCodeBlock
	//    and TokenString inside :BEGININLINECODE bodies.
	{
		for _, tc := range []struct {
			name string
			body string
		}{
			{"inline_codeblock", "Eval({|| nTotal});"},
			{"inline_getbyname_string", `GetByName("nTotal");`},
			{"inline_execudf_string", `ExecUdf("nTotal + 1");`},
		} {
			src := ":BEGININLINECODE Code;\n\t" + tc.body + "\n:ENDINLINECODE;\nExecUdf(GetInlineCode(\"Code\"));\n"
			toks := lexer.NewLexer(src).Tokenize()
			if words := BuiltTextWords(toks); !words["ntotal"] {
				t.Errorf("%s: BuiltTextWords missing ntotal: %+v", tc.name, words)
			}
			blocks, spellings := InlineBlocksNaming(toks, "ntotal")
			hasExact := false
			for _, sp := range spellings {
				if sp == "nTotal" {
					hasExact = true
				}
			}
			if !blocks["code"] || !hasExact {
				t.Errorf("%s: InlineBlocksNaming = (%+v, %+v), want block code + exact spelling nTotal", tc.name, blocks, spellings)
			}
		}
	}

	// 7. Defect #7 (P1): markerBuildsNameDepth must detect spanBuildsText inside variable-held
	//    SQL (`c.call == ""`) and `:REGION` bodies while leaving partial markers (`select ?nT`) false.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"var_held_sql_getbyname", ":DECLARE sSQL, sKey;\nsSQL := \"SELECT ?GetByName(sKey)?\";\n", true},
			{"var_held_joined_sql_getbyname", ":DECLARE sSQL;\nsSQL := \"SELECT ?GetByName(\" + \"'n' + 'Total')?\";\n", true},
			{"region_sql_getbyname", ":REGION Qry;\nSELECT ?GetByName(sKey)?\n:ENDREGION;\n", true},
			{"var_held_partial_marker_positive_control", ":DECLARE sSQL;\nsSQL := \"select ?nT\";\n", false},
			{"runsql_not_sqlexecute_positive_control", ":DECLARE sKey;\nRunSQL(\"SELECT ?GetByName(sKey)?\");\n", false},
		} {
			if got := BuildsText(lexer.NewLexer(tc.src).Tokenize()); got != tc.want {
				t.Errorf("%s: BuildsText = %v, want %v", tc.name, got, tc.want)
			}
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round33NestedChainSQLBlockParamsCommentsInlineAndD23(t *testing.T) {
	// 1. Defect #1 (P1): markChainLiterals must not skip nested SQL ?...? strings inside
	//    opaque expression operands of an outer `+` chain.
	{
		if !BuildsText(lexer.NewLexer(`sSQL := "a?1?" + IIf(.T., "SELECT ?GetByName(sKey)?", "");`).Tokenize()) {
			t.Errorf("nested SQL in IIf inside + chain: BuildsText = false, want true")
		}
		if !markerMayBuild(lexer.NewLexer(`sSQL := "a?1?" + IIf(.T., "select ?nT", "");`).Tokenize(), "ntotal") {
			t.Errorf("nested partial SQL in IIf inside + chain: markerMayBuild = false, want true")
		}
		if !RunsPassedCode(lexer.NewLexer(`sOut := "a?1?" + LimsString(SQLExecute("SELECT ?Eval(fnBlk)?"));`).Tokenize()) {
			t.Errorf("nested SQL Eval(fnBlk) inside + chain: RunsPassedCode = false, want true")
		}
		nestedExt := ":DECLARE nTotal, sOut;\nnTotal := 10;\nsOut := \"a?1?\" + LimsString(SQLExecute(\"SELECT ?GetInlineCode('ExternalTpl', {'nTotal'})?\"));\n"
		ntoks := lexer.NewLexer(nestedExt).Tokenize()
		np := parser.NewParser(ntoks)
		nast := np.Parse()
		if reason := RenameSplitsABinding(nestedExt, 2, 1, np.ExtractProcedures(nast), np.ExtractVariables()); reason == "" {
			t.Errorf("nested SQL GetInlineCode inside + chain: RenameSplitsABinding = \"\", want refusal")
		}
		if got := UnnamedRuns(lexer.NewLexer(`sOut := "a?1?" + LimsString(SQLExecute("SELECT ?oObj:" + "DoWork()?"));`).Tokenize()); len(got) == 0 {
			t.Errorf("nested joined SQL method inside + chain: UnnamedRuns = nil, want non-empty")
		}
		loose := ExtractLooseTargets(lexer.NewLexer(`sOut := "a?1?" + LimsString(SQLExecute("SELECT ?ExecFunction(" + "'Core.Reader.Read')?"));`).Tokenize())
		foundLoose := false
		for _, l := range loose {
			if strings.EqualFold(l.Name, "Core.Reader.Read") {
				foundLoose = true
			}
		}
		if !foundLoose {
			t.Errorf("nested joined SQL ExecFunction inside + chain: ExtractLooseTargets = %+v, want Core.Reader.Read", loose)
		}
	}

	// 2. Defect #2 (P1): BlockParameter & conflictsWith holders must include code-block
	//    parameter declarations inside SQL ?...? and :REGION spans (and skip D23 inline bodies).
	{
		if !BlockParameter(lexer.NewLexer(`SQLExecute("SELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?");`).Tokenize(), "nOther") {
			t.Errorf("SQL span code-block param: BlockParameter = false, want true")
		}
		if !BlockParameter(lexer.NewLexer(":REGION Qry;\nSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDREGION;\n").Tokenize(), "nOther") {
			t.Errorf(":REGION SQL span code-block param: BlockParameter = false, want true")
		}
		if BlockParameter(lexer.NewLexer(":BEGININLINECODE Unused;\nEval({|nOther| nOther});\n:ENDINLINECODE;\n").Tokenize(), "nOther") {
			t.Errorf("unfetched :BEGININLINECODE code-block param: BlockParameter = true, want false (D23)")
		}
		sameFile := ":DECLARE nTotal;\nnTotal := 10;\nSQLExecute(\"SELECT ?Eval({|nOther| DoProc('Reader')}, 99)?\");\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		stoks := lexer.NewLexer(sameFile).Tokenize()
		sp := parser.NewParser(stoks)
		sast := sp.Parse()
		if !RenameConflicts(sameFile, 2, 1, "nOther", sp.ExtractProcedures(sast), sp.ExtractVariables()) {
			t.Errorf("same-file SQL code-block param capturing Reader free read: RenameConflicts = false, want true")
		}
	}

	// 3. Defect #3 (P1): StringNames.read and BuiltTextWords must scan SQL /* ... */
	//    comment-masked ?...? markers in :REGION bodies and nested strings inside ExecUdf.
	{
		regConcat := ":REGION Qry;\nSELECT /* hint */ ?IIf(IsDefined('n' + 'Total'), 1, 0)? as x\n:ENDREGION;\nSQLExecute(GetRegion(\"Qry\"));\n"
		if !StringsMayName(lexer.NewLexer(regConcat).Tokenize(), "ntotal") {
			t.Errorf(":REGION SQL comment concat: StringsMayName = false, want true")
		}
		regWord := ":REGION Qry;\nSELECT /* hint */ ?GetByName(IIf(.T., 'nTotal', 'x'))? as x\n:ENDREGION;\nSQLExecute(GetRegion(\"Qry\"));\n"
		if words := BuiltTextWords(lexer.NewLexer(regWord).Tokenize()); !words["ntotal"] {
			t.Errorf(":REGION SQL comment BuiltTextWords missing ntotal: %+v", words)
		}
		nestedApos := `ExecUdf([sA := "don't"; SQLExecute("SELECT /* hint */ ?IIf(IsDefined('n' + 'Total'), 1, 0)? as x")]);`
		if !StringsMayName(lexer.NewLexer(nestedApos).Tokenize(), "ntotal") {
			t.Errorf("nested ExecUdf string with apostrophe + SQL comment concat: StringsMayName = false, want true")
		}
		nestedWord := `sCode := [sA := "don't"; SQLExecute("SELECT /* hint */ ?GetByName(IIf(.T., 'nTotal', 'x'))?")]; ExecUdf(sCode);`
		if words := BuiltTextWords(lexer.NewLexer(nestedWord).Tokenize()); !words["ntotal"] {
			t.Errorf("nested string BuiltTextWords with SQL comment missing ntotal: %+v", words)
		}
	}

	// 4. Defect #4 (P1): Fetched :BEGININLINECODE bodies holding concatenated names or SQL
	//    comment-masked markers must block renames (old and new names), while unfetched stays D23-clean.
	{
		concatInline := ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Code;\n\tGetByName(\"n\" + \"Total\");\n:ENDINLINECODE;\nExecUdf(GetInlineCode(\"Code\"));\n"
		ctoks := lexer.NewLexer(concatInline).Tokenize()
		cp := parser.NewParser(ctoks)
		cast := cp.Parse()
		if reason := RenameSplitsABinding(concatInline, 2, 1, cp.ExtractProcedures(cast), cp.ExtractVariables()); reason == "" {
			t.Errorf("fetched inline concat old-name: RenameSplitsABinding = \"\", want refusal")
		}
		if blocks, _ := InlineBlocksNaming(ctoks, "ntotal"); !blocks["code"] {
			t.Errorf("InlineBlocksNaming on inline concat = %+v, want block code", blocks)
		}

		newNameInline := ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Code;\n\tGetByName(\"n\" + \"Other\");\n:ENDINLINECODE;\nExecUdf(GetInlineCode(\"Code\"));\n"
		ntoks := lexer.NewLexer(newNameInline).Tokenize()
		np := parser.NewParser(ntoks)
		nast := np.Parse()
		if !RenameConflicts(newNameInline, 2, 1, "nOther", np.ExtractProcedures(nast), np.ExtractVariables()) {
			t.Errorf("fetched inline concat new-name: RenameConflicts = false, want true")
		}

		sqlCommentInline := ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Tpl;\n\tsSQL := \"SELECT /* hint */ ?nTotal?\";\n\tSQLExecute(sSQL);\n:ENDINLINECODE;\nExecUdf(GetInlineCode(\"Tpl\"));\n"
		sctoks := lexer.NewLexer(sqlCommentInline).Tokenize()
		blocks, spellings := InlineBlocksNaming(sctoks, "ntotal")
		hasExact := false
		for _, sp := range spellings {
			if sp == "nTotal" {
				hasExact = true
			}
		}
		if !blocks["tpl"] || !hasExact {
			t.Errorf("InlineBlocksNaming on SQL comment marker inside inline body = (%+v, %+v), want block tpl + exact spelling nTotal", blocks, spellings)
		}
		if words := BuiltTextWords(sctoks); !words["ntotal"] {
			t.Errorf("BuiltTextWords on SQL comment marker inside inline body missing ntotal: %+v", words)
		}
	}

	// 5. Defect #5 (P1): UnnamedRuns / runsUnspelledCode / piecesRun / callsForeign on
	//    non-colon SQL spans, :REGION spans, joined SQL callsForeign, GetInlineCode, and -=.
	{
		for _, tc := range []struct {
			name string
			src  string
		}{
			{"sql_execudf_var", "sCode := \"ExecFunction('Core.Reader.Read')\";\naRes := SQLExecute(\"SELECT ?ExecUdf(sCode)?\");\n"},
			{"sql_execinternal", "aRes := SQLExecute(\"SELECT ?ExecInternal(oObj, 'DoWork')?\");\n"},
			{"region_method", ":REGION Qry;\nSELECT ?oObj:DoWork()?\n:ENDREGION;\nSQLExecute(GetRegion(\"Qry\"));\n"},
			{"inline_execudf_method", ":BEGININLINECODE Code;\n\toObj:DoWork();\n:ENDINLINECODE;\nExecUdf(GetInlineCode(\"Code\"));\n"},
			{"minus_assign_execudf", "sCode := \"\";\nsCode -= \"oObj:DoWork()\";\nExecUdf(sCode);\n"},
		} {
			if got := UnnamedRuns(lexer.NewLexer(tc.src).Tokenize()); len(got) == 0 {
				t.Errorf("%s: UnnamedRuns = nil, want non-empty", tc.name)
			}
		}
		if !runsUnspelledCode(lexer.NewLexer(`sCode := "ExecFunction('Core.Reader.Read')"; aRes := SQLExecute("SELECT ?ExecUdf(sCode)?");`).Tokenize()) {
			t.Errorf("SQL span ?ExecUdf(sCode)?: runsUnspelledCode = false, want true")
		}
		if !callsForeign(lexer.NewLexer(`SQLExecute("SELECT ?oObj:" + "Mutate()?");`).Tokenize(), map[string]int{}, false) {
			t.Errorf("joined SQL ?oObj:' + 'Mutate()?: callsForeign = false, want true")
		}
		if !callsForeign(lexer.NewLexer(":REGION Mut;\nSELECT ?oObj:Mutate()?\n:ENDREGION;\n").Tokenize(), map[string]int{}, false) {
			t.Errorf(":REGION SQL ?oObj:Mutate()?: callsForeign = false, want true")
		}
	}

	// 6. Defect #7 (P1): markerBuildsNameDepth on closed built markers in variable-held SQL.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"var_held_closed_built", `:DECLARE sSQL, sCol; sSQL := "SELECT ?" + sCol + "?";`, true},
			{"var_held_closed_getbyname", `:DECLARE sSQL, sKey; sSQL := "SELECT ?GetByName(" + sKey + ")?";`, true},
			{"message_question_mark_safe", `:DECLARE s; s := "Continue?";`, false},
			{"dot_glued_sqlexecute_safe", `:DECLARE o, sCol; o.AND.SQLExecute("SELECT ?" + sCol + "?");`, false},
		} {
			if got := BuildsText(lexer.NewLexer(tc.src).Tokenize()); got != tc.want {
				t.Errorf("%s: BuildsText = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 7. Defect #8 (P1): runsPassedCodeDepth on concatenated and parenthesized code strings.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"execudf_concat", `ExecUdf("Eval(" + "fnBlk)");`, true},
			{"execudf_paren", `ExecUdf(("Eval(fnBlk)"));`, true},
			{"limstype_concat", `LimsType("Eval(" + "fnBlk)");`, true},
			{"lcase_concat", `LCase(.T., "Eval(" + "fnBlk)", "0");`, true},
			{"execudf_literal_safe", `ExecUdf("x := 1;");`, false},
			{"execudf_nil_safe", `ExecUdf(NIL);`, false},
		} {
			if got := RunsPassedCode(lexer.NewLexer(tc.src).Tokenize()); got != tc.want {
				t.Errorf("%s: RunsPassedCode = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 8. Defect #9 (P2): D23 :BEGININLINECODE isolation & member/dot-glued non-calls must NOT
	//    cause false rename refusals in sides, capturesAFreeRead, runsUnspelledCode, UnnamedRuns.
	{
		for _, tc := range []struct {
			name string
			src  string
		}{
			{"unfetched_inline_sql", ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Unused;\n\tsSQL := \"SELECT ?nTotal?\";\n:ENDINLINECODE;\n:RETURN nTotal;\n"},
			{"unfetched_inline_cb", ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Unused;\n\tEval({|| nTotal});\n:ENDINLINECODE;\n:RETURN nTotal;\n"},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			p := parser.NewParser(toks)
			ast := p.Parse()
			if reason := RenameSplitsABinding(tc.src, 2, 1, p.ExtractProcedures(ast), p.ExtractVariables()); reason != "" {
				t.Errorf("%s: RenameSplitsABinding = %q, want empty (D23)", tc.name, reason)
			}
		}
		capSrc := ":BEGININLINECODE Unused;\n\tEval({|| nOther});\n:ENDINLINECODE;\n:PROCEDURE P;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		capToks := lexer.NewLexer(capSrc).Tokenize()
		capP := parser.NewParser(capToks)
		capAST := capP.Parse()
		if RenameConflicts(capSrc, 6, 2, "nOther", capP.ExtractProcedures(capAST), capP.ExtractVariables()) {
			t.Errorf("unfetched inline Eval({|| nOther}): RenameConflicts = true, want false (D23)")
		}
		for _, tc := range []struct {
			name string
			src  string
		}{
			{"member_execudf", `oObj:ExecUdf(sCode);`},
			{"dot_glued_execudf", `x := o.AND.ExecUdf(sCode);`},
			{"inline_execudf", ":BEGININLINECODE Ign;\nExecUdf(sCode);\n:ENDINLINECODE;\n"},
		} {
			if runsUnspelledCode(lexer.NewLexer(tc.src).Tokenize()) {
				t.Errorf("%s: runsUnspelledCode = true, want false", tc.name)
			}
		}
		if got := UnnamedRuns(lexer.NewLexer(":BEGININLINECODE Doc;\nExecUdf(\"oObj:DoWork()\");\n:ENDINLINECODE;\n").Tokenize()); len(got) != 0 {
			t.Errorf("unfetched inline ExecUdf method: UnnamedRuns = %+v, want empty (D23)", got)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round34InlineExecStoredBlockJoinedSQLDotGluedAndD23(t *testing.T) {
	// 1. P1-2: Single-file SQLExecute(GetInlineCode("Code")) new-name conflict (non-prefix xVal -> nOther)
	//    while plain unfetched / non-executed GetInlineCode("Code") still allows rename.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{
				"sqlexecute_inline_placeholder_newname",
				":DECLARE xVal;\nxVal := 10;\n:BEGININLINECODE Code;\n\tSELECT ?nOther?\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Code\"));\n:RETURN xVal;\n",
				true,
			},
			{
				"sqlexecute_inline_concat_newname",
				":DECLARE xVal;\nxVal := 10;\n:BEGININLINECODE Code;\n\tSELECT ?GetByName(\"n\" + \"Other\")?\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Code\"));\n:RETURN xVal;\n",
				true,
			},
			{
				"plain_text_inline_not_executed_allowed",
				":DECLARE xVal, sOut;\nxVal := 10;\n:BEGININLINECODE Code;\n\tSELECT ?nOther?\n:ENDINLINECODE;\nsOut := GetInlineCode(\"Code\");\n:RETURN xVal;\n",
				false,
			},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			p := parser.NewParser(toks)
			ast := p.Parse()
			if got := RenameConflicts(tc.src, 2, 1, "nOther", p.ExtractProcedures(ast), p.ExtractVariables()); got != tc.want {
				t.Errorf("%s: RenameConflicts(xVal->nOther) = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 2. P1-3: Stored-block capture (r.scope != nil and r.scope == nil), sqlBlockParamDeclsDepth
	//    TokenCodeBlock origin, dynamic DoProc in SQL callGraph, and BlockParameter on fetched
	//    inline / nested SQL-in-ExecUdf-in-SQL / concatenated ExecUdf.
	{
		for _, tc := range []struct {
			name string
			src  string
			line int
			col  int
			want bool
		}{
			{
				"same_proc_stored_block_direct_eval",
				":PROCEDURE Caller;\n\t:DECLARE nTotal, fnR;\n\tnTotal := 10;\n\tfnR := {|| nTotal};\n\tEval({|nOther| Eval(fnR)}, 99);\n\t:RETURN nTotal;\n:ENDPROC;\n",
				3, 2, true,
			},
			{
				"same_proc_stored_block_sql_eval",
				":PROCEDURE Caller;\n\t:DECLARE nTotal, fnR;\n\tnTotal := 10;\n\tfnR := {|| nTotal};\n\tSQLExecute(\"SELECT ?Eval({|nOther| Eval(fnR)}, 99)?\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				3, 2, true,
			},
			{
				"script_level_same_proc_stored_block_sql_eval",
				":DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\t:DECLARE fnR;\n\tfnR := {|| nTotal};\n\tSQLExecute(\"SELECT ?Eval({|nOther| Eval(fnR)}, 99)?\");\n:ENDPROC;\n",
				2, 1, true,
			},
			{
				"codeblock_origin_and_dynamic_doproc_in_sql",
				":PROCEDURE Unrelated;\n\t:RETURN 1;\n:ENDPROC;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\tEval({|| SQLExecute(\"SELECT ?Eval({|nOther| DoProc('Rea' + 'der')}, 99)?\")});\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				5, 1, true,
			},
			{
				"codeblock_origin_direct_doproc_in_sql",
				":PROCEDURE Unrelated;\n\t:RETURN 1;\n:ENDPROC;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\tEval({|| SQLExecute(\"SELECT ?Eval({|nOther| DoProc('Reader')}, 99)?\")});\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				5, 1, true,
			},
			{
				"codeblock_origin_stored_block_in_caller",
				":PROCEDURE Unrelated;\n\t:RETURN 1;\n:ENDPROC;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\t:DECLARE fnR;\n\tfnR := {|| nTotal};\n\tEval({|| SQLExecute(\"SELECT ?Eval({|nOther| Eval(fnR)}, 99)?\")});\n:ENDPROC;\n",
				5, 1, true,
			},
			{
				"codeblock_origin_direct_block_arg_sender_to_runner",
				":PROCEDURE Unrelated;\n\t:RETURN 1;\n:ENDPROC;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Entry;\n\t:DECLARE fnR;\n\tfnR := DoProc(\"Sender\");\n\tDoProc(\"Runner\", {fnR});\n:ENDPROC;\n:PROCEDURE Sender;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\tEval({|| SQLExecute(\"SELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\")});\n:ENDPROC;\n",
				5, 1, true,
			},
			{
				"same_proc_no_deferred_unkept_allowed",
				":PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tEval({|nOther| nOther}, 1);\n\t:RETURN nTotal;\n:ENDPROC;\n",
				3, 2, false,
			},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			p := parser.NewParser(toks)
			ast := p.Parse()
			if got := RenameConflicts(tc.src, tc.line, tc.col, "nOther", p.ExtractProcedures(ast), p.ExtractVariables()); got != tc.want {
				t.Errorf("%s: RenameConflicts = %v, want %v", tc.name, got, tc.want)
			}
		}

		for _, tc := range []struct {
			name string
			src  string
		}{
			{"fetched_inline_block_param", ":BEGININLINECODE Tpl;\n\tEval({|nOther| Eval(fnBlk)}, 99);\n:ENDINLINECODE;\nExecUdf(GetInlineCode(\"Tpl\"));\n"},
			{"nested_sql_in_execudf_in_sql", `SQLExecute([SELECT ?ExecUdf("SQLExecute('SELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?')")?]);`},
			{"concat_execudf_block_param", `ExecUdf("Eval({|nOther|" + " Eval(fnBlk)}, 99)");`},
		} {
			if !BlockParameter(lexer.NewLexer(tc.src).Tokenize(), "nOther") {
				t.Errorf("%s: BlockParameter(nOther) = false, want true", tc.name)
			}
		}
	}

	// 3. P1-4: UnnamedRuns joined SQL inside code blocks & ExecUdf; callsForeign fetched inline SQL.
	{
		for _, tc := range []struct {
			name string
			src  string
		}{
			{"codeblock_joined_sql_method", `Eval({|| SQLExecute("SELECT ?oObj:" + "DoWork()?")});`},
			{"execudf_joined_sql_method", `ExecUdf([SQLExecute("SELECT ?oObj:" + "DoWork()?")]);`},
		} {
			if got := UnnamedRuns(lexer.NewLexer(tc.src).Tokenize()); len(got) == 0 {
				t.Errorf("%s: UnnamedRuns = nil, want non-empty", tc.name)
			}
		}
		fetchedMut := ":BEGININLINECODE Mut;\n\tSELECT ?oObj:Mutate()?\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Mut\"));\n"
		if !callsForeign(lexer.NewLexer(fetchedMut).Tokenize(), map[string]int{}, false) {
			t.Errorf("callsForeign on fetched inline SQL ?oObj:Mutate()? = false, want true")
		}
		unfetchedMut := ":BEGININLINECODE Unused;\n\tSELECT ?oObj:Mutate()?\n:ENDINLINECODE;\nSQLExecute(\"SELECT 1\");\n"
		if callsForeign(lexer.NewLexer(unfetchedMut).Tokenize(), map[string]int{}, false) {
			t.Errorf("callsForeign on unfetched inline SQL = true, want false (D23)")
		}
	}

	// 4. P1-6: StringNames.read on split concatenated names in joined SQL chain with /* hint */.
	{
		src := `SQLExecute("SELECT /* hint */ ?IIf(IsDefined('n' + " + "'Total'), 1, 0)?");`
		if !StringsMayName(lexer.NewLexer(src).Tokenize(), "ntotal") {
			t.Errorf("joined SQL /* hint */ split concat: StringsMayName(ntotal) = false, want true")
		}
	}

	// 5. P2-1, P2-2, P2-3: VariableLines D23, runsUnnamed/callsForeign IsDotGluedName, piecesRun D23.
	{
		if lines := VariableLines(":BEGININLINECODE Unused;\n\tx := nOther;\n:ENDINLINECODE;\n", "nOther"); len(lines) != 0 {
			t.Errorf("VariableLines on unfetched inline body = %v, want empty (D23)", lines)
		}
		if got := UnnamedRuns(lexer.NewLexer("sCode := \"ExecFunction('Core.Reader.Read')\";\nx := o.AND.ExecUdf(sCode);\n").Tokenize()); len(got) != 0 {
			t.Errorf("dot-glued o.AND.ExecUdf(sCode): UnnamedRuns = %v, want empty", got)
		}
		if callsForeign(lexer.NewLexer("x := o.AND.ExecFunction(\"Core.Reader.Read\");\n").Tokenize(), map[string]int{}, false) {
			t.Errorf("dot-glued o.AND.ExecFunction: callsForeign = true, want false")
		}
		inlineAssign := ":BEGININLINECODE Unused;\n\tsCode := \"oObj:DoWork()\";\n:ENDINLINECODE;\nsCode := \"1 + 1\";\nExecUdf(sCode);\n"
		if got := UnnamedRuns(lexer.NewLexer(inlineAssign).Tokenize()); len(got) != 0 {
			t.Errorf("piecesRun on unfetched inline sCode assignment: UnnamedRuns = %v, want empty (D23)", got)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round35InlineSQLCrossFileDynamicCallGraphAndCallsForeign(t *testing.T) {
	// 1. P1-A: UnnamedRuns scans fetched :BEGININLINECODE SQL ?oObj:DoWork()? and ?ExecInternal(...)?
	//    while unfetched :BEGININLINECODE Unused returns empty (D23).
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{
				"fetched_inline_sql_method",
				":BEGININLINECODE Qry;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Qry\"));\n",
				true,
			},
			{
				"fetched_inline_sql_execinternal",
				":BEGININLINECODE Qry;\n\tSELECT ?ExecInternal(oObj, 'DoWork')?\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Qry\"));\n",
				true,
			},
			{
				"unfetched_inline_sql_method",
				":BEGININLINECODE Unused;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\nSQLExecute(\"SELECT 1\");\n",
				false,
			},
		} {
			got := UnnamedRuns(lexer.NewLexer(tc.src).Tokenize())
			if (len(got) > 0) != tc.want {
				t.Errorf("%s: UnnamedRuns = %+v, want non-empty=%v", tc.name, got, tc.want)
			}
		}
	}

	// 2. P1-B: InlineBlocksNaming scans SQL /* hint */ comment-masked ?...? markers inside :BEGININLINECODE.
	{
		inlineSrc := ":DECLARE xVal;\nxVal := 10;\n:BEGININLINECODE Code;\n\tSELECT /* hint */ ?nOther? FROM T;\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Code\"));\n:RETURN xVal;\n"
		toks := lexer.NewLexer(inlineSrc).Tokenize()
		blocks, exact := InlineBlocksNaming(toks, "nother")
		if !blocks["code"] || len(exact) != 1 || exact[0] != "nOther" {
			t.Errorf("InlineBlocksNaming(/* hint */ ?nOther?) = (%v, %v), want (code=true, [nOther])", blocks, exact)
		}
		p := parser.NewParser(toks)
		ast := p.Parse()
		if !RenameConflicts(inlineSrc, 2, 1, "nOther", p.ExtractProcedures(ast), p.ExtractVariables()) {
			t.Errorf("RenameConflicts(xVal->nOther) on /* hint */ ?nOther? inline SQL = false, want true")
		}

		splitSrc := ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Code;\n\tSELECT /* hint */ ?nTotal? FROM T;\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Code\"));\n:RETURN nTotal;\n"
		p2 := parser.NewParser(lexer.NewLexer(splitSrc).Tokenize())
		ast2 := p2.Parse()
		if RenameSplitsABinding(splitSrc, 2, 1, p2.ExtractProcedures(ast2), p2.ExtractVariables()) == "" {
			t.Errorf("RenameSplitsABinding(nTotal) on /* hint */ ?nTotal? inline SQL = empty, want refusal reason")
		}
	}

	// 3. P1-C: UnboundNames and BuildsText scan fetched :BEGININLINECODE SQL bodies (and skip unfetched D23).
	{
		fetchedUnbound := ":BEGININLINECODE Tpl;\n\tSELECT ?nTotal?\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:RETURN SQLExecute(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n"
		toks := lexer.NewLexer(fetchedUnbound).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		out, _ := UnboundNames(toks, p.ExtractProcedures(ast), p.ExtractVariables())
		if out["ntotal"]&UnboundRead == 0 {
			t.Errorf("UnboundNames on fetched inline SQL ?nTotal? = %v, want UnboundRead", out)
		}

		unfetchedUnbound := ":BEGININLINECODE Unused;\n\tSELECT ?nTotal?\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:RETURN SQLExecute(\"SELECT 1\");\n:ENDPROC;\n"
		toksU := lexer.NewLexer(unfetchedUnbound).Tokenize()
		pU := parser.NewParser(toksU)
		astU := pU.Parse()
		if outU, _ := UnboundNames(toksU, pU.ExtractProcedures(astU), pU.ExtractVariables()); outU["ntotal"] != 0 {
			t.Errorf("UnboundNames on unfetched inline SQL = %v, want 0 (D23)", outU)
		}

		fetchedDyn := ":BEGININLINECODE Dyn;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Dyn\"));\n"
		if !BuildsText(lexer.NewLexer(fetchedDyn).Tokenize()) {
			t.Errorf("BuildsText on fetched inline SQL ?GetByName(sKey)? = false, want true")
		}
		unfetchedDyn := ":BEGININLINECODE Unused;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\nSQLExecute(\"SELECT 1\");\n"
		if BuildsText(lexer.NewLexer(unfetchedDyn).Tokenize()) {
			t.Errorf("BuildsText on unfetched inline SQL = true, want false (D23)")
		}
	}

	// 4. P1-D: StringNamesOf / StringsMayName scan fetched :BEGININLINECODE bodies (plain & comment-masked SQL).
	{
		fetchedPlain := ":BEGININLINECODE Tpl;\n\tGetByName(\"n\" + \"Total\");\n:ENDINLINECODE;\nExecUdf(GetInlineCode(\"Tpl\"));\n"
		if !StringsMayName(lexer.NewLexer(fetchedPlain).Tokenize(), "ntotal") {
			t.Errorf("StringsMayName on fetched inline GetByName concat = false, want true")
		}
		fetchedSQLComment := ":BEGININLINECODE Tpl;\n\tSELECT /* hint */ ?GetByName(\"n\" + \"Total\")?\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"Tpl\"));\n"
		if !StringsMayName(lexer.NewLexer(fetchedSQLComment).Tokenize(), "ntotal") {
			t.Errorf("StringsMayName on fetched inline SQL /* hint */ concat = false, want true")
		}
		unfetchedPlain := ":BEGININLINECODE Unused;\n\tGetByName(\"n\" + \"Total\");\n:ENDINLINECODE;\nExecUdf(\"1 + 1\");\n"
		if StringsMayName(lexer.NewLexer(unfetchedPlain).Tokenize(), "ntotal") {
			t.Errorf("StringsMayName on unfetched inline GetByName concat = true, want false (D23)")
		}
	}

	// 5. P1-E: Script-level (r.scope == nil) deferred code-block capture across procedures.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{
				"script_level_sender_direct_to_runner",
				":DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Sender;\n\tDoProc(\"Runner\", {{|| nTotal}});\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n",
				true,
			},
			{
				"script_level_sender_stored_to_runner",
				":DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Sender;\n\t:DECLARE fnR;\n\tfnR := {|| nTotal};\n\tDoProc(\"Runner\", {fnR});\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n",
				true,
			},
			{
				"script_level_sibling_entry_join",
				":DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Entry;\n\t:DECLARE fnR;\n\tfnR := DoProc(\"Sender\");\n\tDoProc(\"Runner\", {fnR});\n:ENDPROC;\n:PROCEDURE Sender;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n",
				true,
			},
			{
				"script_level_unrelated_no_call_edge_allowed",
				":DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Sender;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n",
				false,
			},
		} {
			toks := lexer.NewLexer(tc.src).Tokenize()
			p := parser.NewParser(toks)
			ast := p.Parse()
			if got := RenameConflicts(tc.src, 2, 1, "nOther", p.ExtractProcedures(ast), p.ExtractVariables()); got != tc.want {
				t.Errorf("%s: RenameConflicts(nTotal->nOther) = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 6. P1-F: callGraph recurses into single-string ExecUdf("DoProc('Rea' + 'der')") and joined SQL literal chains.
	{
		execUdfSplit := ":PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(\"DoProc('Rea' + 'der')\");\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		p1 := parser.NewParser(lexer.NewLexer(execUdfSplit).Tokenize())
		ast1 := p1.Parse()
		if RenameSplitsABinding(execUdfSplit, 3, 2, p1.ExtractProcedures(ast1), p1.ExtractVariables()) == "" {
			t.Errorf("P1-F ExecUdf dynamic DoProc: RenameSplitsABinding = empty, want refusal reason")
		}

		execUdfConflict := ":DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\tEval({|nOther| ExecUdf(\"DoProc('Rea' + 'der')\")}, 99);\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		p2 := parser.NewParser(lexer.NewLexer(execUdfConflict).Tokenize())
		ast2 := p2.Parse()
		if !RenameConflicts(execUdfConflict, 2, 1, "nOther", p2.ExtractProcedures(ast2), p2.ExtractVariables()) {
			t.Errorf("P1-F ExecUdf dynamic DoProc: RenameConflicts = false, want true")
		}

		joinedSQLSplit := ":PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(\"SELECT ?DoProc('Rea' + \" + \"'der')?\");\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		p3 := parser.NewParser(lexer.NewLexer(joinedSQLSplit).Tokenize())
		ast3 := p3.Parse()
		if RenameSplitsABinding(joinedSQLSplit, 3, 2, p3.ExtractProcedures(ast3), p3.ExtractVariables()) == "" {
			t.Errorf("P1-F joined SQL dynamic DoProc: RenameSplitsABinding = empty, want refusal reason")
		}

		joinedSQLConflict := ":PROCEDURE Unrelated;\n\t:RETURN 1;\n:ENDPROC;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\tEval({|| SQLExecute(\"SELECT ?Eval({|nOther| DoProc('Rea' + \" + \"'der')}, 99)?\")});\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		p4 := parser.NewParser(lexer.NewLexer(joinedSQLConflict).Tokenize())
		ast4 := p4.Parse()
		if !RenameConflicts(joinedSQLConflict, 5, 1, "nOther", p4.ExtractProcedures(ast4), p4.ExtractVariables()) {
			t.Errorf("P1-F joined SQL dynamic DoProc: RenameConflicts = false, want true")
		}
	}

	// 7. P1-G: callsForeign retains file-level :BEGININLINECODE blocks inside code blocks.
	{
		fetched := ":BEGININLINECODE Mut;\n\tSELECT ?oObj:Mutate()?\n:ENDINLINECODE;\nEval({|| SQLExecute(GetInlineCode(\"Mut\"))});\n"
		if !callsForeign(lexer.NewLexer(fetched).Tokenize(), map[string]int{}, false) {
			t.Errorf("P1-G callsForeign on Eval({|| SQLExecute(GetInlineCode(\"Mut\"))}) = false, want true")
		}
		unfetched := ":BEGININLINECODE Unused;\n\tSELECT ?oObj:Mutate()?\n:ENDINLINECODE;\nEval({|| SQLExecute(\"SELECT 1\")});\n"
		if callsForeign(lexer.NewLexer(unfetched).Tokenize(), map[string]int{}, false) {
			t.Errorf("P1-G callsForeign on unfetched inline SQL inside code block = true, want false (D23)")
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round36InlineTemplateCallGraphTopLevelBlockParamAndSQLForeign(t *testing.T) {
	// 1. P1-1: Template script returning GetInlineCode(...) records UnboundPassed (SQL) and StringNames (SSL),
	//    while unfetched :BEGININLINECODE stays isolated (D23).
	{
		sqlTpl := ":BEGININLINECODE PendingQry;\n\tSELECT * FROM Samples WHERE Status = ?sStatus?\n:ENDINLINECODE;\n:PROCEDURE GetPendingSQL;\n\t:RETURN GetInlineCode(\"PendingQry\");\n:ENDPROC;\n"
		toks := lexer.NewLexer(sqlTpl).Tokenize()
		p := parser.NewParser(toks)
		ast := p.Parse()
		out, _ := UnboundNames(toks, p.ExtractProcedures(ast), p.ExtractVariables())
		if out["sstatus"]&UnboundPassed == 0 {
			t.Errorf("P1-1 UnboundNames on returned inline SQL template = %v, want UnboundPassed", out)
		}

		unfetchedSQL := ":BEGININLINECODE Unused;\n\tSELECT * FROM Samples WHERE Status = ?sStatus?\n:ENDINLINECODE;\n:PROCEDURE GetPendingSQL;\n\t:RETURN \"SELECT 1\";\n:ENDPROC;\n"
		toksU := lexer.NewLexer(unfetchedSQL).Tokenize()
		pU := parser.NewParser(toksU)
		astU := pU.Parse()
		if outU, _ := UnboundNames(toksU, pU.ExtractProcedures(astU), pU.ExtractVariables()); outU["sstatus"] != 0 {
			t.Errorf("P1-1 unfetched inline SQL template: UnboundNames = %v, want 0 (D23)", outU)
		}

		sslTpl := ":BEGININLINECODE Code;\n\t:RETURN nTotal + 1;\n:ENDINLINECODE;\n:PROCEDURE GetCode;\n\t:RETURN GetInlineCode(\"Code\");\n:ENDPROC;\n"
		if !StringsMayName(lexer.NewLexer(sslTpl).Tokenize(), "ntotal") {
			t.Errorf("P1-1 StringNamesOf on returned inline SSL template: StringsMayName(ntotal) = false, want true")
		}
		unfetchedSSL := ":BEGININLINECODE Unused;\n\t:RETURN nTotal + 1;\n:ENDINLINECODE;\n:PROCEDURE GetCode;\n\t:RETURN \"1\";\n:ENDPROC;\n"
		if StringsMayName(lexer.NewLexer(unfetchedSSL).Tokenize(), "ntotal") {
			t.Errorf("P1-1 unfetched inline SSL template: StringsMayName(ntotal) = true, want false (D23)")
		}
	}

	// 2. P1-2: callGraph scans fetched :BEGININLINECODE SQL, :REGION SQL, and top-level SQL strings
	//    when a procedure executes passed SQL, while ignoring unfetched :BEGININLINECODE (D23).
	{
		for _, tc := range []struct {
			name string
			src  string
			line int
			col  int
			want bool
		}{
			{
				"ADV2a_fetched_inline_sql_doproc",
				":BEGININLINECODE CallInline;\n\tSELECT ?DoProc('Reader')?\n:ENDINLINECODE;\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(GetInlineCode(\"CallInline\"));\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, 2, true,
			},
			{
				"ADV2b_fetched_inline_sql_dynamic_doproc",
				":BEGININLINECODE CallInline;\n\tSELECT ?DoProc('Rea' + 'der')?\n:ENDINLINECODE;\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(GetInlineCode(\"CallInline\"));\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, 2, true,
			},
			{
				"ADV2c_region_sql_doproc",
				":REGION CallReg;\nSELECT ?DoProc('Reader')?\n:ENDREGION;\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(GetRegion(\"CallReg\"));\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, 2, true,
			},
			{
				"ADV13b_top_level_sql_var_passed",
				":DECLARE sSQL;\nsSQL := \"SELECT ?DoProc('Reader')?\";\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				5, 2, true,
			},
			{
				"D23_unfetched_inline_sql_doproc_allowed",
				":BEGININLINECODE Unused;\n\tSELECT ?DoProc('Reader')?\n:ENDINLINECODE;\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, 2, false,
			},
		} {
			p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
			ast := p.Parse()
			got := RenameSplitsABinding(tc.src, tc.line, tc.col, p.ExtractProcedures(ast), p.ExtractVariables()) != ""
			if got != tc.want {
				t.Errorf("%s: RenameSplitsABinding = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 3. P1-3: Code-block parameters inside fetched :BEGININLINECODE SQL (plain & comment-masked) and plain SSL.
	{
		for _, tc := range []struct {
			name string
			src  string
			line int
			col  int
			want bool
		}{
			{
				"ADV12c_same_file_fetched_inline_sql_block_param",
				":BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"Runner\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				6, 2, true,
			},
			{
				"ADV2d_script_level_fetched_inline_sql_block_param_doproc",
				":BEGININLINECODE CallInline;\n\tSELECT ?Eval({|nOther| DoProc('Reader')}, 99)?\n:ENDINLINECODE;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\tSQLExecute(GetInlineCode(\"CallInline\"));\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				5, 1, true,
			},
			{
				"same_file_fetched_inline_plain_ssl_block_param",
				":BEGININLINECODE Code;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"Runner\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN ExecUdf(GetInlineCode(\"Code\"));\n:ENDPROC;\n",
				6, 2, true,
			},
			{
				"innocent_inline_block_param_no_deferred_allowed",
				":BEGININLINECODE Code;\n\t:RETURN Eval({|nOther| 5}, 5);\n:ENDINLINECODE;\n:DECLARE xVal;\nxVal := 10;\nExecUdf(GetInlineCode(\"Code\"));\n:RETURN xVal;\n",
				5, 1, false,
			},
		} {
			p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
			ast := p.Parse()
			if got := RenameConflicts(tc.src, tc.line, tc.col, "nOther", p.ExtractProcedures(ast), p.ExtractVariables()); got != tc.want {
				t.Errorf("%s: RenameConflicts(->nOther) = %v, want %v", tc.name, got, tc.want)
			}
		}

		adv12aRunner := ":BEGININLINECODE Qry;\n\tSELECT /* hint */ ?Eval({|nOther| Eval(fnBlk)}, 99)? FROM T;\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n"
		if !BlockParameter(lexer.NewLexer(adv12aRunner).Tokenize(), "nOther") {
			t.Errorf("ADV12a comment-masked fetched inline SQL: BlockParameter(nOther) = false, want true")
		}
		adv12aUnfetched := ":BEGININLINECODE Unused;\n\tSELECT /* hint */ ?Eval({|nOther| Eval(fnBlk)}, 99)? FROM T;\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n"
		if BlockParameter(lexer.NewLexer(adv12aUnfetched).Tokenize(), "nOther") {
			t.Errorf("ADV12a unfetched inline SQL: BlockParameter(nOther) = true, want false (D23)")
		}
	}

	// 4. P1-4: Script-level top-level orchestrator calling Sender and Runner joins them in callGraph (ADV1).
	{
		adv1 := ":DECLARE nTotal, fnR;\nnTotal := 10;\nfnR := DoProc(\"Sender\");\nDoProc(\"Runner\", {fnR});\n:PROCEDURE Sender;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n"
		p := parser.NewParser(lexer.NewLexer(adv1).Tokenize())
		ast := p.Parse()
		if !RenameConflicts(adv1, 2, 1, "nOther", p.ExtractProcedures(ast), p.ExtractVariables()) {
			t.Errorf("ADV1 top-level orchestrator: RenameConflicts(nTotal->nOther) = false, want true")
		}
	}

	// 5. P1-6: InlineBlocksWithUnnamedRuns and InlineBlocksBuildingText helpers.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"sql_method", ":BEGININLINECODE Qry;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n", true},
			{"ssl_method", ":BEGININLINECODE Qry;\n\toObj:DoWork();\n:ENDINLINECODE;\n", true},
			{"ssl_static_execfunction", ":BEGININLINECODE Qry;\n\tExecFunction(\"Core.Reader.Read\");\n:ENDINLINECODE;\n", true},
			{"pure_sql_placeholder", ":BEGININLINECODE Qry;\n\tSELECT ?nA?\n:ENDINLINECODE;\n", false},
		} {
			got := InlineBlocksWithUnnamedRuns(lexer.NewLexer(tc.src).Tokenize())["qry"]
			if got != tc.want {
				t.Errorf("InlineBlocksWithUnnamedRuns(%s) = %v, want %v", tc.name, got, tc.want)
			}
		}
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"sql_getbyname", ":BEGININLINECODE Qry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n", true},
			{"sql_comment_getbyname", ":BEGININLINECODE Qry;\n\tSELECT /* hint */ ?GetByName(sKey)? FROM T;\n:ENDINLINECODE;\n", true},
			{"ssl_getbyname", ":BEGININLINECODE Qry;\n\tGetByName(sKey);\n:ENDINLINECODE;\n", true},
			{"pure_sql_placeholder", ":BEGININLINECODE Qry;\n\tSELECT ?nA?\n:ENDINLINECODE;\n", false},
		} {
			got := InlineBlocksBuildingText(lexer.NewLexer(tc.src).Tokenize())["qry"]
			if got != tc.want {
				t.Errorf("InlineBlocksBuildingText(%s) = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 6. P2-1: callsForeign / inlineCodeCallsForeign scans SQL ?...? spans inside TokenCodeBlock (ADV6).
	{
		adv6 := ":BEGININLINECODE Mut;\n\tSELECT ?oObj:Mutate()?\n:ENDINLINECODE;\nEval({|| SQLExecute(\"SELECT ?SQLExecute(GetInlineCode('Mut'))?\")});\n"
		if !callsForeign(lexer.NewLexer(adv6).Tokenize(), map[string]int{}, false) {
			t.Errorf("ADV6 callsForeign on Eval({|| SQLExecute(\"SELECT ?SQLExecute(GetInlineCode('Mut'))?\")}) = false, want true")
		}
		adv6Unfetched := ":BEGININLINECODE Unused;\n\tSELECT ?oObj:Mutate()?\n:ENDINLINECODE;\nEval({|| SQLExecute(\"SELECT 1\")});\n"
		if callsForeign(lexer.NewLexer(adv6Unfetched).Tokenize(), map[string]int{}, false) {
			t.Errorf("ADV6 unfetched inline SQL: callsForeign = true, want false (D23)")
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round37CallGraphCoalesceDeferredCapturesAndInlineExecUdf(t *testing.T) {
	// 1. P1-1: callGraph coalesces contiguous top-level token slices so dynamic top-level DoProc,
	//    top-level GetRegion (topRegions), and top-level GetInlineCode (topFetched) all fire.
	{
		dynTopLevel := ":DECLARE nTotal, fnR;\nnTotal := 10;\nfnR := DoProc(\"Sen\" + \"der\");\nDoProc(\"Runner\", {fnR});\n:PROCEDURE Sender;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n"
		p := parser.NewParser(lexer.NewLexer(dynTopLevel).Tokenize())
		ast := p.Parse()
		if !RenameConflicts(dynTopLevel, 2, 1, "nOther", p.ExtractProcedures(ast), p.ExtractVariables()) {
			t.Errorf("P1-1 dynamic top-level DoProc(\"Sen\" + \"der\"): RenameConflicts = false, want true")
		}

		for _, tc := range []struct {
			name string
			src  string
			line int
		}{
			{
				"R37_2e_top_level_getregion",
				":REGION CallReg;\nSELECT ?DoProc('Reader')?\n:ENDREGION;\n:DECLARE sSQL;\nsSQL := GetRegion(\"CallReg\");\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				8,
			},
			{
				"R37_2f_top_level_getinlinecode",
				":BEGININLINECODE CallInline;\n\tSELECT ?DoProc('Reader')?\n:ENDINLINECODE;\n:DECLARE sSQL;\nsSQL := GetInlineCode(\"CallInline\");\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				8,
			},
		} {
			p2 := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
			ast2 := p2.Parse()
			if RenameSplitsABinding(tc.src, tc.line, 2, p2.ExtractProcedures(ast2), p2.ExtractVariables()) == "" {
				t.Errorf("%s: RenameSplitsABinding = empty, want refusal reason", tc.name)
			}
		}
	}

	// 2. P1-2: capturesAFreeRead checks common-caller (top-level & sibling Entry) joins,
	//    while unrelated procedures without a common caller remain allowed.
	{
		for _, tc := range []struct {
			name string
			src  string
			line int
			want bool
		}{
			{
				"R37_1a_toplevel_orchestrator_codeblock",
				":DECLARE nOther, fnR;\nnOther := 1;\nfnR := DoProc(\"Sender\");\nDoProc(\"Runner\", {fnR});\n:PROCEDURE Sender;\n\t:RETURN {|| nOther};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:DECLARE xVal;\n\txVal := 99;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n",
				11, true,
			},
			{
				"R37_1b_entry_orchestrator_codeblock",
				":DECLARE nOther;\nnOther := 1;\n:PROCEDURE Entry;\n\t:DECLARE fnR;\n\tfnR := DoProc(\"Sender\");\n\t:RETURN DoProc(\"Runner\", {fnR});\n:ENDPROC;\n:PROCEDURE Sender;\n\t:RETURN {|| nOther};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:DECLARE xVal;\n\txVal := 99;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n",
				14, true,
			},
			{
				"R37_1c_toplevel_orchestrator_sql",
				":DECLARE nOther, sSQL;\nnOther := 1;\nsSQL := DoProc(\"Sender\");\nDoProc(\"Runner\", {sSQL});\n:PROCEDURE Sender;\n\t:RETURN \"SELECT ?nOther?\";\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS sSQL;\n\t:DECLARE xVal;\n\txVal := 99;\n\t:RETURN SQLExecute(sSQL);\n:ENDPROC;\n",
				11, true,
			},
			{
				"R37_1_unrelated_no_common_caller_allowed",
				":DECLARE nOther;\nnOther := 1;\n:PROCEDURE Sender;\n\t:RETURN {|| nOther};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:DECLARE xVal;\n\txVal := 99;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n",
				9, false,
			},
		} {
			p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
			ast := p.Parse()
			if got := RenameConflicts(tc.src, tc.line, 2, "nOther", p.ExtractProcedures(ast), p.ExtractVariables()); got != tc.want {
				t.Errorf("%s: RenameConflicts(xVal->nOther) = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 3. P1-4: callGraph propagates SQL / GetInlineCode / GetRegion returned by another procedure
	//    into joined passedProcs (R37_2a..d), while !RunsPassedCode Caller stays allowed (R37_2h).
	{
		for _, tc := range []struct {
			name string
			src  string
			line int
			want bool
		}{
			{
				"R37_2a_entry_getsql_caller",
				":PROCEDURE Entry;\n\t:DECLARE sSQL;\n\tsSQL := DoProc(\"GetSQL\");\n\tDoProc(\"Caller\", {sSQL});\n:ENDPROC;\n:PROCEDURE GetSQL;\n\t:RETURN \"SELECT ?DoProc('Reader')?\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sSQL;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				12, true,
			},
			{
				"R37_2b_toplevel_getsql_caller",
				":DECLARE sSQL;\nsSQL := DoProc(\"GetSQL\");\nDoProc(\"Caller\", {sSQL});\n:PROCEDURE GetSQL;\n\t:RETURN \"SELECT ?DoProc('Reader')?\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sSQL;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				10, true,
			},
			{
				"R37_2c_direct_caller_getsql_declares_same_name",
				":PROCEDURE GetSQL;\n\t:DECLARE nTotal;\n\tnTotal := 999;\n\t:RETURN \"SELECT ?DoProc('Reader')?\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:DECLARE nTotal, sSQL;\n\tnTotal := 10;\n\tsSQL := DoProc(\"GetSQL\");\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				8, true,
			},
			{
				"R37_2d_entry_getsql_inlinecode_caller",
				":BEGININLINECODE CallInline;\n\tSELECT ?DoProc('Reader')?\n:ENDINLINECODE;\n:PROCEDURE Entry;\n\t:DECLARE sSQL;\n\tsSQL := DoProc(\"GetSQL\");\n\tDoProc(\"Caller\", {sSQL});\n:ENDPROC;\n:PROCEDURE GetSQL;\n\t:RETURN GetInlineCode(\"CallInline\");\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sSQL;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				15, true,
			},
			{
				"R37_2h_caller_does_not_run_passed_sql_allowed",
				":PROCEDURE Entry;\n\t:DECLARE sSQL;\n\tsSQL := DoProc(\"GetSQL\");\n\tDoProc(\"Caller\", {sSQL});\n:ENDPROC;\n:PROCEDURE GetSQL;\n\t:RETURN \"SELECT ?DoProc('Reader')?\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sSQL;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				12, false,
			},
		} {
			p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
			ast := p.Parse()
			got := RenameSplitsABinding(tc.src, tc.line, 2, p.ExtractProcedures(ast), p.ExtractVariables()) != ""
			if got != tc.want {
				t.Errorf("%s: RenameSplitsABinding = %v, want %v", tc.name, got, tc.want)
			}
		}
	}

	// 4. P1-3 (R37_3g): InlineBlocksWithUnnamedRuns detects non-literal ?ExecUdf(sCode)? in inline SQL
	//    (including SQL /* hint */ comment-masked markers) while leaving pure ?GetByName(sKey)? alone (R37_3l).
	{
		if !InlineBlocksWithUnnamedRuns(lexer.NewLexer(":BEGININLINECODE Qry;\n\tSELECT ?ExecUdf(sCode)?\n:ENDINLINECODE;\n").Tokenize())["qry"] {
			t.Errorf("R37_3g InlineBlocksWithUnnamedRuns(?ExecUdf(sCode)?) = false, want true")
		}
		if !InlineBlocksWithUnnamedRuns(lexer.NewLexer(":BEGININLINECODE Qry;\n\tSELECT /* hint */ ?ExecUdf(sCode)? FROM T;\n:ENDINLINECODE;\n").Tokenize())["qry"] {
			t.Errorf("R37_3g InlineBlocksWithUnnamedRuns(/* hint */ ?ExecUdf(sCode)?) = false, want true")
		}
		if InlineBlocksWithUnnamedRuns(lexer.NewLexer(":BEGININLINECODE Qry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n").Tokenize())["qry"] {
			t.Errorf("R37_3l InlineBlocksWithUnnamedRuns(?GetByName(sKey)?) = true, want false")
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round38LimsTypeLCaseScanInlineAndInlineBlockParam(t *testing.T) {
	// 1. P1-1: callGraph & scriptCalls handle non-literal LimsType/LCase, and callGraph
	//    scans plain-SSL fetched :BEGININLINECODE bodies (scanInlineBody, not skipped by scanDepth==1).
	{
		for _, tc := range []struct {
			name string
			src  string
			line int
			want bool
		}{
			{
				"ADV_1a_toplevel_inline_ssl_execudf",
				":BEGININLINECODE CallInline;\n\tDoProc(\"Reader\");\n:ENDINLINECODE;\n:DECLARE sCode;\nsCode := GetInlineCode(\"CallInline\");\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				8, true,
			},
			{
				"ADV_1a_toplevel_inline_ssl_limstype",
				":BEGININLINECODE CallInline;\n\tDoProc(\"Reader\");\n:ENDINLINECODE;\n:DECLARE sCode;\nsCode := GetInlineCode(\"CallInline\");\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLimsType(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				8, true,
			},
			{
				"ADV_1b_entry_getcode_lcase_arg1",
				":PROCEDURE Entry;\n\t:DECLARE sCode;\n\tsCode := DoProc(\"GetCode\");\n\tDoProc(\"Caller\", {sCode});\n:ENDPROC;\n:PROCEDURE GetCode;\n\t:RETURN \"DoProc('Reader')\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sCode;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLCase(.T., sCode, \"\");\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				12, true,
			},
			{
				"ADV_1c_entry_getcode_limstype",
				":PROCEDURE Entry;\n\t:DECLARE sCode;\n\tsCode := DoProc(\"GetCode\");\n\tDoProc(\"Caller\", {sCode});\n:ENDPROC;\n:PROCEDURE GetCode;\n\t:RETURN \"DoProc('Reader')\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sCode;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLimsType(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				12, true,
			},
			{
				"ADV_1d_entry_getcode_lcase_arg2",
				":PROCEDURE Entry;\n\t:DECLARE sCode;\n\tsCode := DoProc(\"GetCode\");\n\tDoProc(\"Caller\", {sCode});\n:ENDPROC;\n:PROCEDURE GetCode;\n\t:RETURN \"DoProc('Reader')\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sCode;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLCase(.F., \"1\", sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				12, true,
			},
			{
				"ADV_1j_toplevel_str_limstype",
				":DECLARE sCode;\nsCode := \"DoProc('Reader')\";\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLimsType(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				5, true,
			},
			{
				"CTRL_1o_lcase_literals_only_allowed",
				":PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLCase(.T., \"1\", \"2\");\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				3, false,
			},
		} {
			p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
			ast := p.Parse()
			got := RenameSplitsABinding(tc.src, tc.line, 2, p.ExtractProcedures(ast), p.ExtractVariables()) != ""
			if got != tc.want {
				t.Errorf("%s: RenameSplitsABinding = %v, want %v", tc.name, got, tc.want)
			}
		}

		// ADV_1n: scriptCalls detects top-level LimsType(sCode) and LCase(.T., sCode, "") before :DECLARE.
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{
				"ADV_1n_limstype",
				":PARAMETERS sCode;\nLimsType(sCode);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Inner;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				true,
			},
			{
				"ADV_1n_lcase",
				":PARAMETERS sCode;\nLCase(.T., sCode, \"\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Inner;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				true,
			},
			{
				"CTRL_1n_lcase_literals",
				":PARAMETERS sCode;\nLCase(.T., \"1\", \"2\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Inner;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				false,
			},
		} {
			p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
			ast := p.Parse()
			_, top := RenameUnboundReads(tc.src, 6, 10, p.ExtractProcedures(ast), p.ExtractVariables())
			if top != tc.want {
				t.Errorf("%s: RenameUnboundReads top = %v, want %v", tc.name, top, tc.want)
			}
		}
	}

	// 2. P1-4: InlineBlocksWithBlockParam detects plain SSL, SQL, and comment-masked SQL block parameters.
	{
		for _, tc := range []struct {
			name string
			src  string
			want bool
		}{
			{"plain_ssl", ":BEGININLINECODE Qry;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDINLINECODE;\n", true},
			{"plain_sql", ":BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n", true},
			{"comment_sql", ":BEGININLINECODE Qry;\n\tSELECT /* hint */ ?Eval({|nOther| Eval(fnBlk)}, 99)? FROM T;\n:ENDINLINECODE;\n", true},
			{"no_block_param", ":BEGININLINECODE Qry;\n\tSELECT ?nOther?\n:ENDINLINECODE;\n", false},
		} {
			got := InlineBlocksWithBlockParam(lexer.NewLexer(tc.src).Tokenize(), "nOther")["qry"]
			if got != tc.want {
				t.Errorf("InlineBlocksWithBlockParam(%s) = %v, want %v", tc.name, got, tc.want)
			}
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round39ScriptCallsNestedD23AndMemberGuards(t *testing.T) {
	// 1. P1-4, P2-1 (D23), and P3-1 in scriptCalls (top-level calls before :DECLARE nTotal).
	{
		for _, tc := range []struct {
			name string
			src  string
			line int
			want bool
		}{
			{
				"P1A_execudf_nested_doproc",
				":PARAMETERS sP;\nExecUdf(\"DoProc(sP)\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, true,
			},
			{
				"P1A_limstype_nested_doproc",
				":PARAMETERS sP;\nLimsType(\"DoProc(sP)\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, true,
			},
			{
				"P1A_lcase_nested_doproc",
				":PARAMETERS sP;\nLCase(.T., \"DoProc(sP)\", \"1\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, true,
			},
			{
				"P1A_sqlexecute_dynamic_doproc",
				":PARAMETERS sP;\nSQLExecute(\"SELECT ?DoProc(sP)?\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, true,
			},
			{
				"P1A_sqlexecute_region_doproc",
				":REGION R1;\nSELECT ?DoProc(\"Read\")?\n:ENDREGION;\nSQLExecute(GetRegion(\"R1\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				8, true,
			},
			{
				"G3_2_bottom_inline_fetched_top",
				"SQLExecute(GetInlineCode(\"RunIt\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n",
				5, true,
			},
			{
				"G3_1_d23_unfetched_inline_above_declare_allowed",
				":BEGININLINECODE Unused;\n\tDoProc(\"Read\");\n:ENDINLINECODE;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				7, false,
			},
			{
				"P3_1_scriptCalls_member_limstype_allowed",
				":PARAMETERS oObj, sX;\noObj:LimsType(sX);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				6, false,
			},
		} {
			p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
			ast := p.Parse()
			_, top := RenameUnboundReads(tc.src, tc.line, 10, p.ExtractProcedures(ast), p.ExtractVariables())
			if top != tc.want {
				t.Errorf("%s: RenameUnboundReads top = %v, want %v", tc.name, top, tc.want)
			}
		}
	}

	// 2. P3-1: callGraph ignores member & dot-glued LimsType/LCase calls.
	{
		for _, tc := range []struct {
			name string
			call string
		}{
			{"member_limstype", "oObj:LimsType(sX);"},
			{"member_lcase", "oObj:LCase(.T., sX, \"1\");"},
			{"dotglued_limstype", "oObj.AND.LimsType(sX);"},
		} {
			src := ":PROCEDURE Caller;\n\t:DECLARE nTotal, oObj, sX;\n\tnTotal := 10;\n\t" + tc.call + "\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n"
			p := parser.NewParser(lexer.NewLexer(src).Tokenize())
			ast := p.Parse()
			if reason := RenameSplitsABinding(src, 3, 2, p.ExtractProcedures(ast), p.ExtractVariables()); reason != "" {
				t.Errorf("P3-1 %s: RenameSplitsABinding = %q, want empty", tc.name, reason)
			}
		}
	}
}

// TestDecisionPass_Round40ScriptCallsMultiTokenCodeBlockAndPassedSQL verifies
// the Round 40 provider fixes in scriptCallsDepth:
//   - Defect 1: multi-token DoProc/ExecFunction/ExecUdf targets before :DECLARE;
//   - Defect 2: TokenCodeBlock preserves fileTokens for GetRegion/GetInlineCode;
//   - Defect 3: top-level passed SQL/code-block execution and external GetInlineCode.
func TestDecisionPass_Round40ScriptCallsMultiTokenCodeBlockAndPassedSQL(t *testing.T) {
	for _, tc := range []struct {
		name string
		src  string
		line int
		want bool
	}{
		// Defect 1: multi-token targets before :DECLARE.
		{
			"A1a_doproc_concat",
			"DoProc(\"Re\" + \"ad\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			5, true,
		},
		{
			"A19_doproc_concat_var",
			":PARAMETERS sEnd;\nDoProc(\"Re\" + sEnd);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			6, true,
		},
		{
			"A1b_execudf_concat",
			":PARAMETERS sP;\nExecUdf(\"DoProc(\" + \"sP)\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			6, true,
		},
		{
			"A1c_execfunction_split",
			"ExecFunction(\"Core.Inner.Re\" + \"ad\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			5, true,
		},
		{
			"A20_ctrl_doproc_single_literal_allowed",
			"DoProc(\"Safe\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Safe;\n\t:RETURN 1;\n:ENDPROC;\n",
			5, false,
		},
		// Defect 2: TokenCodeBlock retains fileTokens for :REGION / :BEGININLINECODE.
		{
			"A2a_block_getregion",
			":REGION R1;\nSELECT ?DoProc(\"Read\")?\n:ENDREGION;\nEval({|| SQLExecute(GetRegion(\"R1\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A2b_block_getinlinecode",
			"Eval({|| SQLExecute(GetInlineCode(\"RunIt\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n",
			5, true,
		},
		{
			"A2_ctrl_block_safe_region_allowed",
			":REGION SafeR;\nSELECT 1\n:ENDREGION;\nEval({|| SQLExecute(GetRegion(\"SafeR\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, false,
		},
		{
			"A2_d24_block_nested_inline_refused",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|| SQLExecute(GetInlineCode(\"LocalSafe\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		// Defect 3: external GetInlineCode and passed SQL/code-block execution before :DECLARE.
		{
			"A12_external_inline_block",
			"SQLExecute(GetInlineCode(\"RunIt\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			5, true,
		},
		{
			"A12_bottom_safe_inline_external_shadow",
			"SQLExecute(GetInlineCode(\"RunIt\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n",
			5, true,
		},
		{
			"A12_ctrl_top_own_safe_inline_allowed",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"LocalSafe\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, false,
		},
		{
			"A16a_sqlexecute_param",
			":PARAMETERS sSql;\nSQLExecute(sSql);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			6, true,
		},
		{
			"A16b_eval_param",
			":PARAMETERS fnBlk;\nEval(fnBlk);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			6, true,
		},
		{
			"A16_ctrl_sqlexecute_static_literal_allowed",
			"SQLExecute(\"SELECT 1\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			5, false,
		},
		{
			"A16_ctrl_member_sqlexecute_allowed",
			":PARAMETERS oObj, sSql;\noObj:SQLExecute(sSql);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			6, false,
		},
	} {
		p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
		ast := p.Parse()
		_, top := RenameUnboundReads(tc.src, tc.line, 10, p.ExtractProcedures(ast), p.ExtractVariables())
		if top != tc.want {
			t.Errorf("%s: RenameUnboundReads top = %v, want %v", tc.name, top, tc.want)
		}
	}

	// ExtractLooseTargets preserves file-level heldTargets inside SQL ?...? spans,
	// code blocks, and ExecUdf strings (sibling same-file sTarget := "Core.Reader.Run").
	for _, tc := range []struct {
		name string
		src  string
	}{
		{"sql_held_target", ":DECLARE sTarget, sSql;\nsTarget := \"Core.Reader.Run\";\nsSql := \"SELECT ?ExecFunction(sTarget)?\";\n"},
		{"block_held_target", ":DECLARE sTarget, fnBlk;\nsTarget := \"Core.Reader.Run\";\nfnBlk := {|| ExecFunction(sTarget)};\n"},
		{"execudf_held_target", ":DECLARE sTarget;\nsTarget := \"Core.Reader.Run\";\nExecUdf(\"ExecFunction(sTarget)\");\n"},
	} {
		toks := lexer.NewLexer(tc.src).Tokenize()
		targets := ExtractLooseTargets(toks)
		found := false
		for _, lt := range targets {
			if lt.Kind == CallDispatch && lt.Name == "Core.Reader.Run" {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("%s: ExtractLooseTargets = %+v, want Core.Reader.Run", tc.name, targets)
		}
	}
}

// TestDecisionPass_Round41HeldTargetsGivenInFileAndInlineClobber verifies
// Round 41 provider fixes:
//   - Defect 1: heldTargets/givenInFile recurse into ExecUdf/LimsType/LCase strings & code blocks;
//   - Defect 2: scriptCallsDepth (depth > 0) & scriptCallsBlockRefs use inlineRegisteredAt + hasClobberBefore;
//   - Defect 6 (D23): heldTargets & givenInFile ignore unfetched :BEGININLINECODE bodies.
func TestDecisionPass_Round41HeldTargetsGivenInFileAndInlineClobber(t *testing.T) {
	// 1. Defect 1: ExtractLooseTargets finds inner/block/split held targets.
	for _, tc := range []struct {
		name string
		src  string
		want string
	}{
		{"D1a_execudf_inner_held", "ExecUdf(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\");\n", "Core.Reader.Run"},
		{"N1c_limstype_inner_held", "LimsType(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\");\n", "Core.Reader.Run"},
		{"N1d_lcase_inner_held", "LCase(.T., \"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\", \"1\");\n", "Core.Reader.Run"},
		{"N1g_outer_plus_inner_held", ":DECLARE sTarget;\nsTarget := \"Core.Reader.\";\nExecUdf(\"sTarget += 'Run'; ExecFunction(sTarget);\");\n", "Core.Reader.Run"},
		{"D1c_block_assign_outer_exec", ":DECLARE sTarget;\nEval({|x| sTarget := \"Core.Reader.Run\"}, 1);\nExecFunction(sTarget);\n", "Core.Reader.Run"},
	} {
		targets := ExtractLooseTargets(lexer.NewLexer(tc.src).Tokenize())
		found := false
		for _, lt := range targets {
			if lt.Kind == CallDispatch && lt.Name == tc.want {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("%s: ExtractLooseTargets = %+v, want %q", tc.name, targets, tc.want)
		}
	}

	// 2. Defect 1 (D1d): UnnamedRuns sees AAdd inside ExecUdf code string via givenInFile.
	{
		src := "ExecUdf(\"aT := {}; AAdd(aT, 'Core.Reader.Run'); ExecFunction(aT[1]);\");\n"
		if lines := UnnamedRuns(lexer.NewLexer(src).Tokenize()); len(lines) == 0 {
			t.Errorf("D1d_execudf_aadd_unnamed: UnnamedRuns = %v, want non-empty", lines)
		}
	}

	// 3. Defect 6 (D23): Unfetched :BEGININLINECODE must not leak into heldTargets or givenInFile.
	{
		srcHeld := ":BEGININLINECODE UnusedDoc;\n\tsTarget := \"Core.Reader.Run\";\n:ENDINLINECODE;\n:PROCEDURE Worker;\n\t:PARAMETERS sTarget;\n\tExecFunction(sTarget);\n:ENDPROC;\n"
		if targets := ExtractLooseTargets(lexer.NewLexer(srcHeld).Tokenize()); len(targets) != 0 {
			t.Errorf("D6a_d23_unfetched_held: ExtractLooseTargets = %+v, want empty", targets)
		}
		srcGiven := ":BEGININLINECODE UnusedDoc;\n\tAAdd(sTarget, \"Core.Reader.Run\");\n:ENDINLINECODE;\n:PROCEDURE Worker;\n\t:PARAMETERS sTarget;\n\tExecFunction(sTarget);\n:ENDPROC;\n"
		if lines := UnnamedRuns(lexer.NewLexer(srcGiven).Tokenize()); len(lines) != 0 {
			t.Errorf("D6b_d23_unfetched_given: UnnamedRuns = %v, want empty", lines)
		}
	}

	// 4. Defect 2: scriptCallsDepth (depth > 0) & scriptCallsBlockRefs check exact inlineRegisteredAt + hasClobberBefore.
	for _, tc := range []struct {
		name string
		src  string
		line int
		want bool
	}{
		{
			"D2a_if_false_inline_before_eval",
			":IF .F.;\n\t:BEGININLINECODE RunIt;\n\t\tSELECT 1\n\t:ENDINLINECODE;\n:ENDIF;\nEval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, 1);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			10, true,
		},
		{
			"D2b_proc_inline_before_eval",
			":PROCEDURE Unused;\n\t:BEGININLINECODE RunIt;\n\t\tSELECT 1\n\t:ENDINLINECODE;\n:ENDPROC;\nEval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, 1);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			10, true,
		},
		{
			"D2c_clobbered_top_inline_before_eval",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecFunction(\"Core.Templates.Init\");\nEval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, 1);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			9, true,
		},
		{
			"N2h_clobber_inside_block_before_getinlinecode",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|x| ExecFunction(\"Core.Templates.Init\"); SQLExecute(GetInlineCode(\"RunIt\"))}, 1);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"D2d_execudf_bottom_inline",
			"ExecUdf(\"SQLExecute(GetInlineCode('RunIt'));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n",
			5, true,
		},
		{
			"D2e_sqlexecute_marker_bottom_inline",
			"SQLExecute(\"SELECT ?SQLExecute(GetInlineCode('RunIt'))?\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n",
			5, true,
		},
		{
			"N2f_clobbered_top_inline_before_execudf",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecFunction(\"Core.Templates.Init\");\nExecUdf(\"SQLExecute(GetInlineCode('RunIt'));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			9, true,
		},
		{
			"N2g_region_marker_bottom_inline",
			":REGION R1;\nSELECT ?SQLExecute(GetInlineCode('RunIt'))?\n:ENDREGION;\nSQLExecute(GetRegion(\"R1\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n",
			8, true,
		},
		{
			"N2_d24_nested_inline_in_execudf_refused",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\"SQLExecute(GetInlineCode('LocalSafe'));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
	} {
		p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
		ast := p.Parse()
		_, top := RenameUnboundReads(tc.src, tc.line, 10, p.ExtractProcedures(ast), p.ExtractVariables())
		if top != tc.want {
			t.Errorf("%s: RenameUnboundReads top = %v, want %v", tc.name, top, tc.want)
		}
	}
}

// TestDecisionPass_Round42ClobberTrackingAndNestedHeldTargets verifies Round 42
// provider fixes:
//   - Defect 2: sequential SQL marker clobber propagation, trailing call args,
//     :FOR/:WHILE loop back-edge clobbers, and SQL ?oObj:Prop? property clobbers;
//   - Defect 3: outer held shadowing in looseTargetsWith, plus SQL ?...? spans,
//     concatenated ExecUdf, and fetched :BEGININLINECODE in heldTargets/givenInFile.
func TestDecisionPass_Round42ClobberTrackingAndNestedHeldTargets(t *testing.T) {
	// 1. Defect 2: scriptCallsDepth / inlineRegisteredAt / literalSQLWithoutCalls.
	for _, tc := range []struct {
		name string
		src  string
		line int
		want bool
	}{
		{
			"P2a_sequential_sql_marker_clobber",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(\"SELECT ?ExecFunction('Core.Templates.Init')?, ?SQLExecute(GetInlineCode('RunIt'))?\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"P2h_region_sequential_marker_clobber",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n:REGION R1;\nSELECT ?ExecFunction('Core.Templates.Init')?, ?SQLExecute(GetInlineCode('RunIt'))?\n:ENDREGION;\nSQLExecute(GetRegion(\"R1\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			11, true,
		},
		{
			"P2b_eval_trailing_arg_clobber",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, ExecFunction(\"Core.Templates.Init\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"P2c_execudf_trailing_arg_clobber",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\"SQLExecute(GetInlineCode('RunIt'));\", {ExecFunction(\"Core.Templates.Init\")});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"P2g_sqlexecute_trailing_arg_clobber",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(\"SELECT ?SQLExecute(GetInlineCode('RunIt'))?\", ExecFunction(\"Core.Templates.Init\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"P2d_for_loop_backedge_execudf_clobber",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n:DECLARE i;\n:FOR i := 1 :TO 2;\n\tExecUdf(\"SQLExecute(GetInlineCode('RunIt'));\");\n\tExecFunction(\"Core.Templates.Init\");\n:NEXT;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			12, true,
		},
		{
			"P2e_for_loop_backedge_eval_clobber",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n:DECLARE i;\n:FOR i := 1 :TO 2;\n\tEval({|| SQLExecute(GetInlineCode(\"RunIt\"))});\n\tExecFunction(\"Core.Templates.Init\");\n:NEXT;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			12, true,
		},
		{
			"P2j_while_loop_backedge_clobber",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n:PARAMETERS bGo;\n:WHILE bGo;\n\tExecUdf(\"SQLExecute(GetInlineCode('RunIt'));\");\n\tExecFunction(\"Core.Templates.Init\");\n:ENDWHILE;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			12, true,
		},
		{
			"P2f_sql_property_clobber_execudf",
			":PARAMETERS oObj;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(\"SELECT ?oObj:Trigger?\");\nExecUdf(\"SQLExecute(GetInlineCode('RunIt'));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			10, true,
		},
		{
			"P2f_direct_sql_property_clobber",
			":PARAMETERS oObj;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(\"SELECT ?oObj:Trigger?\");\nSQLExecute(GetInlineCode(\"RunIt\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			10, true,
		},
		{
			"P2m_d24_nested_inline_in_if_execudf_refused",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\n:IF .T.;\n\tExecUdf(\"SQLExecute(GetInlineCode('LocalSafe'));\");\n:ENDIF;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			10, true,
		},
	} {
		p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
		ast := p.Parse()
		_, top := RenameUnboundReads(tc.src, tc.line, 10, p.ExtractProcedures(ast), p.ExtractVariables())
		if top != tc.want {
			t.Errorf("%s: RenameUnboundReads top = %v, want %v", tc.name, top, tc.want)
		}
	}

	// 2. Defect 3: looseTargetsWith inner merge + heldTargets / givenInFile nested code.
	for _, tc := range []struct {
		name string
		src  string
		want string
	}{
		{"P1a_outer_shadow_sql_execudf", ":DECLARE sTarget;\nsTarget := \"Core.Safe.Run\";\nSQLExecute([SELECT ?ExecUdf(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\")?]);\n", "Core.Reader.Run"},
		{"P1a_unspelled_outer_shadow_scode", ":DECLARE sTarget, sCode;\nsTarget := \"Core.Safe.Run\";\nsCode := \"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\";\nExecUdf(sCode);\n", "Core.Reader.Run"},
		{"P1a_block_unspelled_outer_shadow", ":DECLARE sTarget;\nsTarget := \"Core.Safe.Run\";\nEval({|| sCode := \"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\"; ExecUdf(sCode)});\n", "Core.Reader.Run"},
		{"P1h_outer_shadow_region_execudf", ":REGION R1;\nSELECT ?ExecUdf(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\")?\n:ENDREGION;\n:DECLARE sTarget;\nsTarget := \"Core.Safe.Run\";\nSQLExecute(GetRegion(\"R1\"));\n", "Core.Reader.Run"},
		{"P1b_sql_execudf_assign_outer_exec", ":DECLARE sTarget;\nSQLExecute([SELECT ?ExecUdf(\"sTarget := 'Core.Reader.Run';\")?]);\nExecFunction(sTarget);\n", "Core.Reader.Run"},
		{"P1d_concat_execudf_assign_outer_exec", ":DECLARE sTarget;\nExecUdf(\"sTarget := \" + \"'Core.Reader.Run';\");\nExecFunction(sTarget);\n", "Core.Reader.Run"},
		{"P1e_fetched_inline_assign_outer_exec", ":BEGININLINECODE SetTarget;\n\tsTarget := \"Core.Reader.Run\";\n:ENDINLINECODE;\n:DECLARE sTarget;\nExecUdf(GetInlineCode(\"SetTarget\"));\nExecFunction(sTarget);\n", "Core.Reader.Run"},
	} {
		targets := ExtractLooseTargets(lexer.NewLexer(tc.src).Tokenize())
		found := false
		for _, lt := range targets {
			if lt.Kind == CallDispatch && lt.Name == tc.want {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("%s: ExtractLooseTargets = %+v, want %q", tc.name, targets, tc.want)
		}
	}
	for _, tc := range []struct {
		name string
		src  string
	}{
		{"P1c_sql_aadd_unnamed", ":PARAMETERS aT;\nSQLExecute(\"SELECT ?AAdd(aT, 'Core.Reader.Run')?\");\nExecFunction(aT[1]);\n"},
		{"P1c2_sql_execudf_aadd_unnamed", "SQLExecute([SELECT ?ExecUdf(\"aT := {}; AAdd(aT, 'Core.Reader.Run'); ExecFunction(aT[1]);\")?]);\n"},
	} {
		if lines := UnnamedRuns(lexer.NewLexer(tc.src).Tokenize()); len(lines) == 0 {
			t.Errorf("%s: UnnamedRuns = %v, want non-empty", tc.name, lines)
		}
	}
}

// TestDecisionPass_Round43NestedClobbersMutatedTargetsAndConcat verifies Round 43
// provider fixes:
//   - Defect 1: GetInlineCode own-argument clobbers in ownInlineFetches & nestedClobberedAt,
//     plus nested :FOR/:WHILE back-edges and nested trailing call arguments;
//   - Defect 2: UnnamedRuns AAdd/SetByName mutation check even when held(arg) is non-empty,
//     parenthesized & '-' trim-concat in concatStringLiterals, and runsUnspelledCode
//     :REGION / string-assigned code in eachNestedCodeTokens (while preserving D23);
//   - Defect 4 helper: InlineBlocksMayName for literal & built keys inside unfetched inline blocks.
func TestDecisionPass_Round43NestedClobbersMutatedTargetsAndConcat(t *testing.T) {
	// 1. Defect 1: ownInlineFetches & nestedClobberedAt.
	for _, tc := range []struct {
		name string
		src  string
		line int
		want bool
	}{
		{
			"A1a_top_getinlinecode_arg_execfunction",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"RunIt\", {ExecFunction(\"Core.Templates.Init\")}));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A1b_top_getinlinecode_arg_property",
			":PARAMETERS oObj;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"RunIt\", {oObj:Trigger}));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			9, true,
		},
		{
			"A1c_nested_execudf_getinlinecode_arg",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\"SQLExecute(GetInlineCode('RunIt', {ExecFunction('Core.Templates.Init')}));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A1_ctrl_getinlinecode_clean_args_allowed",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"LocalSafe\", {\"nOther\"}));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, false,
		},
		{
			"A2a_nested_execudf_for_backedge",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\":DECLARE i; :FOR i := 1 :TO 2; SQLExecute(GetInlineCode('RunIt')); ExecFunction('Core.Templates.Init'); :NEXT;\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A2b_nested_execudf_while_backedge",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\":PARAMETERS bGo; :WHILE bGo; SQLExecute(GetInlineCode('RunIt')); ExecFunction('Core.Templates.Init'); :ENDWHILE;\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A2_d24_nested_for_inline_refused",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\":DECLARE i; :FOR i := 1 :TO 2; SQLExecute(GetInlineCode('LocalSafe')); :NEXT;\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A3a_nested_eval_eval_trailing_arg",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|| Eval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, ExecFunction(\"Core.Templates.Init\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A3b_nested_execudf_eval_trailing_arg",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\"Eval({|x| SQLExecute(GetInlineCode('RunIt'))}, ExecFunction('Core.Templates.Init'));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A3c_nested_eval_sqlexecute_trailing_arg",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|| SQLExecute(\"SELECT ?SQLExecute(GetInlineCode('RunIt'))?\", ExecFunction(\"Core.Templates.Init\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A3d_nested_execudf_execudf_trailing_arg",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\"ExecUdf('SQLExecute(GetInlineCode([RunIt]));', {ExecFunction('Core.Templates.Init')});\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A3_d24_nested_eval_inline_refused",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|| Eval({|x| SQLExecute(GetInlineCode(\"LocalSafe\"))}, 123)});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
	} {
		p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
		ast := p.Parse()
		_, top := RenameUnboundReads(tc.src, tc.line, 10, p.ExtractProcedures(ast), p.ExtractVariables())
		if top != tc.want {
			t.Errorf("%s: RenameUnboundReads top = %v, want %v", tc.name, top, tc.want)
		}
	}
	// A1d: FetchesInline must NOT treat GetInlineCode("RunIt", {ExecFunction(...)}) as self-owned.
	{
		src := ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nGetInlineCode(\"RunIt\", {ExecFunction(\"Core.Templates.Init\")});\n"
		if !FetchesInline(lexer.NewLexer(src).Tokenize(), map[string]bool{"runit": true}) {
			t.Errorf("A1d_fetchesInline_arg_clobber: FetchesInline = false, want true")
		}
		ctrl := ":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nGetInlineCode(\"LocalSafe\", {\"nOther\"});\n"
		if FetchesInline(lexer.NewLexer(ctrl).Tokenize(), map[string]bool{"localsafe": true}) {
			t.Errorf("A1d_ctrl_clean_args: FetchesInline = true, want false")
		}
	}

	// 2. Defect 2: UnnamedRuns mutated targets + concatStringLiterals + eachNestedCodeTokens.
	for _, tc := range []struct {
		name string
		src  string
		want bool
	}{
		{"B1a_aadd_with_initial_literal", "aT := {\"Core.Safe.Run\"};\nAAdd(aT, \"Core.Reader.Run\");\nExecFunction(aT[2]);\n", true},
		{"B1b_sql_aadd_with_initial_literal", "aT := {\"Core.Safe.Run\"};\nSQLExecute(\"SELECT ?AAdd(aT, 'Core.Reader.Run')?\");\nExecFunction(aT[2]);\n", true},
		{"B1c_setbyname_with_initial_literal", "sTarget := \"Core.Safe.Run\";\nSetByName(\"sTarget\", \"Core.Reader.Run\");\nExecFunction(sTarget);\n", true},
		{"B1a_alias_of_mutated_array", "aT := {\"Core.Safe.Run\"};\nAAdd(aT, \"Core.Reader.Run\");\nsTarget := aT[2];\nExecFunction(sTarget);\n", true},
		{"B1a_ctrl_initial_literal_no_aadd", "aT := {\"Core.Safe.Run\"};\nExecFunction(aT[1]);\n", false},
	} {
		got := len(UnnamedRuns(lexer.NewLexer(tc.src).Tokenize())) > 0
		if got != tc.want {
			t.Errorf("%s: UnnamedRuns non-empty = %v, want %v", tc.name, got, tc.want)
		}
	}
	for _, tc := range []struct {
		name string
		src  string
		want string
	}{
		{"B2a_parenthesized_execudf", ":DECLARE sTarget;\nExecUdf((\"sTarget := 'Core.Reader.Run';\"));\nExecFunction(sTarget);\n", "Core.Reader.Run"},
		{"B2b_dash_concat_execudf", ":DECLARE sTarget;\nExecUdf(\"sTarget := \" - \"'Core.Reader.Run';\");\nExecFunction(sTarget);\n", "Core.Reader.Run"},
		{"B3a_unspelled_scode_assign", ":DECLARE sCode, sTarget;\nsCode := \"sTarget := 'Core.Reader.Run';\";\nExecUdf(sCode);\nExecFunction(sTarget);\n", "Core.Reader.Run"},
		{"B3a_unspelled_scode_pluseq", ":DECLARE sCode, sTarget;\nsCode := \"sTarget := \";\nsCode += \"'Core.Reader.Run';\";\nExecUdf(sCode);\nExecFunction(sTarget);\n", "Core.Reader.Run"},
		{"B3b_region_execudf_assign", ":REGION SetTarget;\n\tsTarget := \"Core.Reader.Run\";\n:ENDREGION;\n:DECLARE sTarget;\nExecUdf(GetRegion(\"SetTarget\"));\nExecFunction(sTarget);\n", "Core.Reader.Run"},
	} {
		targets := ExtractLooseTargets(lexer.NewLexer(tc.src).Tokenize())
		found := false
		for _, lt := range targets {
			if lt.Kind == CallDispatch && lt.Name == tc.want {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("%s: ExtractLooseTargets = %+v, want %q", tc.name, targets, tc.want)
		}
	}
	// D23 control even when runsUnspelledCode is true: unfetched inline block still skipped.
	{
		src := ":BEGININLINECODE Unused;\n\tsTarget := \"Core.Reader.Run\";\n:ENDINLINECODE;\n:PARAMETERS sCode, sTarget;\nExecUdf(sCode);\nExecFunction(sTarget);\n"
		if targets := ExtractLooseTargets(lexer.NewLexer(src).Tokenize()); len(targets) != 0 {
			t.Errorf("B3_d23_unfetched_inline_still_skipped: ExtractLooseTargets = %+v, want empty", targets)
		}
	}
}

// TestDecisionPass_Round44DashConcatNonLiteralMutatorsAndDeferredInline verifies
// Round 44 provider fixes:
//   - Defect 2: '-' / '-=' in foldWith & heldTargets, non-literal AAdd & dynamic
//     SetByName(sVar, ...) in collectGivenInFile/UnnamedRuns, and unfoldable
//     file-constructed string built-ins (StrTran) after an initial literal;
//   - Defect 3: stored/deferred top-level and nested TokenCodeBlock & SQL TokenString
//     containing GetInlineCode are not treated as self-owned in inlineRegisteredAt /
//     nestedClobberedAt.
func TestDecisionPass_Round44DashConcatNonLiteralMutatorsAndDeferredInline(t *testing.T) {
	// 1. Defect 2A: '-' and '-=' in foldWith and heldTargets.
	for _, tc := range []struct {
		name       string
		src        string
		wantName   string
		wantPrefix bool
	}{
		{"B_P3d_dash_execfunction", "ExecFunction(\"Core.Reader.\" - \"Run\");\n", "Core.Reader.Run", false},
		{"B_P3e_dash_createudobject", "oObj := CreateUdObject(\"Core.\" - \"MyCls\");\n", "Core.MyCls", false},
		{"B_P3f_dash_prefix_execfunction", ":PARAMETERS sRest;\nExecFunction(\"Core.\" - sRest);\n", "Core.", true},
		{"B_P3a_dash_reassign_after_safe", ":DECLARE sTarget;\nsTarget := \"Core.Safe.Run\";\nsTarget := \"Core.Reader.\" - \"Run\";\nExecFunction(sTarget);\n", "Core.Reader.Run", false},
		{"B_P3b_minuseq_trim_concat", ":DECLARE sTarget;\nsTarget := \"Core.Reader. \";\nsTarget -= \"Run\";\nExecFunction(sTarget);\n", "Core.Reader.Run", true},
		{"B_P3b_self_dash_trim_concat", ":DECLARE sTarget;\nsTarget := \"Core.Reader. \";\nsTarget := sTarget - \"Run\";\nExecFunction(sTarget);\n", "Core.Reader.Run", true},
	} {
		targets := ExtractLooseTargets(lexer.NewLexer(tc.src).Tokenize())
		found := false
		for _, lt := range targets {
			if lt.Kind == CallDispatch && lt.Name == tc.wantName && lt.Prefix == tc.wantPrefix {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("%s: ExtractLooseTargets = %+v, want {Name:%q Prefix:%v}", tc.name, targets, tc.wantName, tc.wantPrefix)
		}
	}

	// 2. Defect 2B & 2C: non-literal AAdd, dynamic SetByName, and unfoldable StrTran RHS.
	for _, tc := range []struct {
		name string
		src  string
		want bool
	}{
		{"B_P1a_aadd_var", "aT := {\"Core.Safe.Run\"};\nsNext := \"Core.Reader.Run\";\nAAdd(aT, sNext);\nExecFunction(aT[2]);\n", true},
		{"B_P1b_aadd_paren_lit", "aT := {\"Core.Safe.Run\"};\nAAdd(aT, (\"Core.Reader.Run\"));\nExecFunction(aT[2]);\n", true},
		{"B_P1c_aadd_upper_lit", "aT := {\"Core.Safe.Run\"};\nAAdd(aT, Upper(\"Core.Reader.Run\"));\nExecFunction(aT[2]);\n", true},
		{"B_P1d_sql_aadd_var", "aT := {\"Core.Safe.Run\"};\nsNext := \"Core.Reader.Run\";\nSQLExecute(\"SELECT ?AAdd(aT, sNext)?\");\nExecFunction(aT[2]);\n", true},
		{"B_P2_dynamic_setbyname", "sTarget := \"Core.Safe.Run\";\nsVar := \"sTarget\";\nSetByName(sVar, \"Core.Reader.Run\");\nExecFunction(sTarget);\n", true},
		{"B_P2b_dynamic_setbyname_alias", "sTarget := \"Core.Safe.Run\";\nsVar := \"sTarget\";\nSetByName(sVar, \"Core.Reader.Run\");\nsAlias := sTarget;\nExecFunction(sAlias);\n", true},
		{"B_P3c_strtran_after_safe", "sTarget := \"Core.Safe.Run\";\nsTarget := StrTran(\"Core.X.Run\", \"X\", \"Reader\");\nExecFunction(sTarget);\n", true},
		{"B_P3c_direct_strtran", "ExecFunction(StrTran(\"Core.X.Run\", \"X\", \"Reader\"));\n", true},
		{"B_ctrl_clean_upper_foldable", "sTarget := Upper(\"Core.Safe.Run\");\nExecFunction(sTarget);\n", false},
		{"B_ctrl_clean_array_no_aadd", "aT := {\"Core.Safe.Run\"};\nExecFunction(aT[1]);\n", false},
		{"B_ctrl_external_row_field", "s := oRow:Field(\"NAME\");\nExecFunction(s);\n", false},
	} {
		got := len(UnnamedRuns(lexer.NewLexer(tc.src).Tokenize())) > 0
		if got != tc.want {
			t.Errorf("%s: UnnamedRuns non-empty = %v, want %v", tc.name, got, tc.want)
		}
	}

	// 3. Defect 3: stored/deferred top-level & nested code blocks and SQL strings with GetInlineCode.
	for _, tc := range []struct {
		name string
		src  string
		line int
		want bool
	}{
		{
			"A_P1_stored_block_execfunction",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nfnRun := {|| SQLExecute(GetInlineCode(\"RunIt\"))};\nExecFunction(\"Core.Templates.Init\", {fnRun});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			9, true,
		},
		{
			"A_P1b_stored_block_doproc",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nfnRun := {|| SQLExecute(GetInlineCode(\"RunIt\"))};\nDoProc(\"RunWithInit\", {fnRun});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE RunWithInit;\n\t:PARAMETERS fnCb;\n\tExecFunction(\"Core.Templates.Init\");\n\t:RETURN Eval(fnCb);\n:ENDPROC;\n",
			9, true,
		},
		{
			"A_P2_stored_sql_execfunction",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nsSql := \"SELECT ?SQLExecute(GetInlineCode('RunIt'))?\";\nExecFunction(\"Core.Templates.Init\", {sSql});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			9, true,
		},
		{
			"A_P1_nested_execudf_stored_block",
			":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\"fnRun := {|| SQLExecute(GetInlineCode('RunIt'))}; ExecFunction('Core.Templates.Init', {fnRun});\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A_d24_nested_eval_inline_refused",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|| SQLExecute(GetInlineCode(\"LocalSafe\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A_d24_nested_aeval_inline_refused",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nAEval({\"a\"}, {|| SQLExecute(GetInlineCode(\"LocalSafe\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A_d24_nested_sqlexecute_inline_refused",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(\"SELECT ?SQLExecute(GetInlineCode('LocalSafe'))?\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, true,
		},
		{
			"A_ctrl_top_direct_own_inline_allowed",
			":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"LocalSafe\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, false,
		},
	} {
		p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
		ast := p.Parse()
		_, top := RenameUnboundReads(tc.src, tc.line, 10, p.ExtractProcedures(ast), p.ExtractVariables())
		if top != tc.want {
			t.Errorf("%s: RenameUnboundReads top = %v, want %v", tc.name, top, tc.want)
		}
	}
}

// TestDecisionPass_Round45D24SimplificationAndFinalFixes verifies:
//   - P2 false-refusal fix: member/dot-glued oDict:SetByName & oList:AAdd ignored in collectGivenInFile;
//   - StringNames.read supports '-', '+=', '-=' (including trailing-space trim on '-');
//   - crossfile.go: parenthesized (sTarget) - "Run" / (sTarget) + "Run" in heldTargets,
//     ArrayNew(0) + AAdd(aT, sNext) with file-given sNext vs external sExternal,
//     mixed foldable+unfoldable array literals & IIf, Left(sFull, 15) vs Left(sExternal, 15),
//     and "" + StrTran(...);
//   - D24 nested GetInlineCode conservative refusal including deferred :REGION/:BEGININLINECODE wrappers.
func TestDecisionPass_Round45D24SimplificationAndFinalFixes(t *testing.T) {
	// 1. StringNames.read '-', '+=', '-=' support.
	for _, tc := range []struct {
		name string
		src  string
		want bool
	}{
		{"dash_concat_key", `sKey := "nTo" - "tal";`, true},
		{"dash_trim_spaces_key", `sKey := "nTo  " - "tal";`, true},
		{"dash_trim_spaces_var_suffix", `sKey := "nTo  " - sSuffix;`, true},
		{"pluseq_key", "sKey := \"nTo\";\nsKey += \"tal\";\n", true},
		{"minuseq_key", "sKey := \"nTo  \";\nsKey -= \"tal\";\n", true},
		{"ctrl_unrelated_dash", `sKey := "sOth  " - "er";`, false},
	} {
		got := StringsMayName(lexer.NewLexer(tc.src).Tokenize(), "ntotal")
		if got != tc.want {
			t.Errorf("%s: StringsMayName(ntotal) = %v, want %v", tc.name, got, tc.want)
		}
	}

	// 2. Parenthesized self-concatenation in heldTargets: (sTarget) - "Run" and (sTarget) + "Run".
	for _, tc := range []struct {
		name string
		src  string
	}{
		{"paren_dash_self_concat", ":DECLARE sTarget;\nsTarget := \"Core.Reader.  \";\nsTarget := (sTarget) - \"Run\";\nExecFunction(sTarget);\n"},
		{"paren_plus_self_concat", ":DECLARE sTarget;\nsTarget := \"Core.Reader.\";\nsTarget := (sTarget) + \"Run\";\nExecFunction(sTarget);\n"},
		{"outer_paren_dash_self_concat", ":DECLARE sTarget;\nsTarget := \"Core.Reader.  \";\nsTarget := (sTarget - \"Run\");\nExecFunction(sTarget);\n"},
	} {
		targets := ExtractLooseTargets(lexer.NewLexer(tc.src).Tokenize())
		found := false
		for _, lt := range targets {
			if lt.Kind == CallDispatch && lt.Name == "Core.Reader.Run" && lt.Prefix {
				found = true
				break
			}
		}
		if !found {
			t.Errorf("%s: ExtractLooseTargets = %+v, want {Name:\"Core.Reader.Run\" Prefix:true}", tc.name, targets)
		}
	}

	// 3. collectGivenInFile member guards, ArrayNew+AAdd, mixed array/IIf, Left(sFull), ""+StrTran.
	for _, tc := range []struct {
		name string
		src  string
		want bool
	}{
		{"p2_ctrl_member_setbyname_allowed", "sTarget := \"Core.Safe.Run\";\noDict:SetByName(sKey, 1);\nExecFunction(sTarget);\n", false},
		{"p2_ctrl_member_aadd_allowed", "aT := {\"Core.Safe.Run\"};\noList:AAdd(aT, \"Core.Reader.Run\");\nExecFunction(aT[1]);\n", false},
		{"p2_ctrl_dot_setbyname_allowed", "sTarget := \"Core.Safe.Run\";\noDict.SetByName(sKey, 1);\nExecFunction(sTarget);\n", false},
		{"mixed_array_var_strtran", "aT := {\"Core.Safe.Run\", StrTran(\"Core.X.Run\", \"X\", \"Reader\")};\nExecFunction(aT[2]);\n", true},
		{"mixed_array_direct_strtran", "ExecFunction({\"Core.Safe.Run\", StrTran(\"Core.X.Run\", \"X\", \"Reader\")}[2]);\n", true},
		{"mixed_iif_var_strtran", "sTarget := IIf(bCond, \"Core.Safe.Run\", StrTran(\"Core.X.Run\", \"X\", \"Reader\"));\nExecFunction(sTarget);\n", true},
		{"mixed_iif_direct_strtran", "ExecFunction(IIf(bCond, \"Core.Safe.Run\", StrTran(\"Core.X.Run\", \"X\", \"Reader\")));\n", true},
		{"left_file_given_var_assigned", "sFull := \"Core.Reader.Run_EXTRA\";\nsTarget := Left(sFull, 15);\nExecFunction(sTarget);\n", true},
		{"left_file_given_var_direct", "sFull := \"Core.Reader.Run_EXTRA\";\nExecFunction(Left(sFull, 15));\n", true},
		{"empty_plus_strtran_assigned", "sTarget := \"Core.Safe.Run\";\nsTarget := \"\" + StrTran(\"Core.X.Run\", \"X\", \"Reader\");\nExecFunction(sTarget);\n", true},
		{"empty_plus_strtran_direct", "ExecFunction(\"\" + StrTran(\"Core.X.Run\", \"X\", \"Reader\"));\n", true},
		{"spaces_dash_left_direct", "sFull := \"Core.Reader.Run_EXTRA\";\nExecFunction(\"   \" - Left(sFull, 15));\n", true},
		{"ctrl_prefix_dash_left_allowed", "sFull := \"Run_EXTRA\";\nExecFunction(\"Core.Safe.\" - Left(sFull, 3));\n", false},
		{"arraynew_aadd_file_given_var", "aT := ArrayNew(0);\nsNext := \"Core.Reader.Run\";\nAAdd(aT, sNext);\nExecFunction(aT[1]);\n", true},
		{"arraynew_aadd_reverse_order", "aT := ArrayNew(0);\nAAdd(aT, sNext);\nsNext := \"Core.Reader.Run\";\nExecFunction(aT[1]);\n", true},
		{"ctrl_arraynew_aadd_external_allowed", ":PARAMETERS sExternal;\naT := ArrayNew(0);\nAAdd(aT, sExternal);\nExecFunction(aT[1]);\n", false},
		{"ctrl_arraynew_aadd_row_field_allowed", "aT := ArrayNew(0);\nAAdd(aT, oRow:Field(\"NAME\"));\nExecFunction(aT[1]);\n", false},
		{"ctrl_left_external_var_allowed", ":PARAMETERS sExternal;\nsTarget := Left(sExternal, 15);\nExecFunction(sTarget);\n", false},
		{"ctrl_left_external_direct_allowed", ":PARAMETERS sExternal;\nExecFunction(Left(sExternal, 15));\n", false},
		{"ctrl_mixed_iif_external_allowed", ":PARAMETERS bCond, sExternal;\nExecFunction(IIf(bCond, \"Core.Safe.Run\", sExternal));\n", false},
		{"ctrl_mixed_array_external_allowed", ":PARAMETERS sExternal;\naT := {\"Core.Safe.Run\", sExternal};\nExecFunction(aT[2]);\n", false},
		{"ctrl_mixed_iif_foldable_upper_allowed", ":PARAMETERS bCond;\nExecFunction(IIf(bCond, \"Core.Safe.Run\", Upper(\"Core.Other.Run\")));\n", false},
	} {
		got := len(UnnamedRuns(lexer.NewLexer(tc.src).Tokenize())) > 0
		if got != tc.want {
			t.Errorf("%s: UnnamedRuns non-empty = %v, want %v", tc.name, got, tc.want)
		}
	}

	// 4. D24: deferred :REGION / :BEGININLINECODE wrapper containing nested GetInlineCode refused.
	for _, tc := range []struct {
		name string
		src  string
		line int
		want bool
	}{
		{
			"d24_region_wrapper_nested_inline_refused",
			":BEGININLINECODE SafeSql;\n\tSELECT 1\n:ENDINLINECODE;\n:REGION WrapSql;\nSELECT ?GetInlineCode(\"SafeSql\")?\n:ENDREGION;\nSQLExecute(GetRegion(\"WrapSql\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			11, true,
		},
		{
			"d24_inline_wrapper_nested_inline_refused",
			":BEGININLINECODE SafeSql;\n\tSELECT 1\n:ENDINLINECODE;\n:BEGININLINECODE WrapSql;\n\tSELECT ?GetInlineCode(\"SafeSql\")?\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"WrapSql\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			11, true,
		},
		{
			"d24_stored_inline_wrapper_nested_inline_refused",
			":BEGININLINECODE SafeSql;\n\tSELECT 1\n:ENDINLINECODE;\n:BEGININLINECODE WrapSql;\n\tSELECT ?GetInlineCode(\"SafeSql\")?\n:ENDINLINECODE;\nsQ := GetInlineCode(\"WrapSql\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			11, true,
		},
		{
			"d24_ctrl_top_direct_own_inline_allowed",
			":BEGININLINECODE SafeSql;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"SafeSql\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			8, false,
		},
	} {
		p := parser.NewParser(lexer.NewLexer(tc.src).Tokenize())
		ast := p.Parse()
		_, top := RenameUnboundReads(tc.src, tc.line, 10, p.ExtractProcedures(ast), p.ExtractVariables())
		if top != tc.want {
			t.Errorf("%s: RenameUnboundReads top = %v, want %v", tc.name, top, tc.want)
		}
	}
}

func TestHolisticQA_UnterminatedInlineCodeActionsAndLargeFileScaling(t *testing.T) {
	// C2: an unterminated `:BEGININLINECODE Broken` header (missing `;`) must
	// recover instead of swallowing the rest of the file and dropping quick
	// fixes and source.fixAll.
	src := ":BEGININLINECODE Broken\n:PROCEDURE Run;\n\t:DECLARE bFlag;\n\tbFlag := .T.;\n\t:if bFlag AND .T.;\n\t\t:RETURN 1;\n\t:endif;\n:ENDPROC;\n"
	tokens := lexer.NewLexer(src).Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	procs := p.ExtractProcedures(ast)
	diags := GetDiagnosticsFromTokens(tokens, ast, DefaultDiagnosticOptions())

	var quickCount, fixAllCount int
	actions := GetCodeActions(src, tokens, ast, procs, diags, Range{
		Start: Position{Line: 4, Character: 0},
		End:   Position{Line: 4, Character: 20},
	}, CodeActionContext{}, false)
	for _, a := range actions {
		switch a.Kind {
		case CodeActionKindQuickFix:
			if strings.Contains(a.Title, ":IF") || strings.Contains(a.Title, ".AND.") {
				quickCount++
			}
		case CodeActionKindSourceFixAll:
			if len(a.Edits) >= 2 {
				fixAllCount++
			}
		}
	}
	if quickCount < 2 {
		t.Errorf("C2: expected quick fixes for :if and AND after unterminated :BEGININLINECODE header, got %d (%+v)", quickCount, actions)
	}
	if fixAllCount == 0 {
		t.Errorf("C2: expected source.fixAll edits after unterminated :BEGININLINECODE header, got %+v", actions)
	}

	// S1-S3: realistic multi-procedure SSL file with SQL queries and `?sStatus?`
	// in every procedure must format, rename locals, and build symbols/tokens
	// accurately without quadratic blowup.
	var sb strings.Builder
	const numProcs = 120
	for i := 0; i < numProcs; i++ {
		fmt.Fprintf(&sb, ":PROCEDURE OrderWorker%d;\n", i)
		sb.WriteString("\t:PARAMETERS sOrderId;\n")
		sb.WriteString("\t:DECLARE sStatus, sSql, aRows;\n")
		sb.WriteString("\tsStatus := \"OPEN\";\n")
		sb.WriteString("\tsSql := \"select id, status from orders where status = ?sStatus? and order_id = ?sOrderId?\";\n")
		sb.WriteString("\taRows := SQLExecute(sSql);\n")
		sb.WriteString("\t:RETURN aRows;\n")
		sb.WriteString(":ENDPROC;\n\n")
	}
	big := sb.String()
	bigToks := lexShared(big)
	bigParser := parser.NewParser(bigToks)
	bigAST := bigParser.Parse()
	bigProcs := bigParser.ExtractProcedures(bigAST)
	bigVars := bigParser.ExtractVariables()

	if edits := FormatDocument(big, DefaultFormattingOptions()); len(edits) == 0 {
		t.Errorf("S2: expected formatting edits on large SQL-using file")
	}
	if res := Rename(big, 4, 3, "sOrderStatus", "file:///big.ssl", bigProcs, bigVars); res == nil || len(res.Changes["file:///big.ssl"]) != 3 {
		t.Errorf("S1: local rename on 120-procedure SQL file = %+v, want 3 edits in OrderWorker0", res)
	}
	if syms := GetDocumentSymbolsFromTokens(bigToks, bigAST); len(syms) != numProcs {
		t.Errorf("S3: document symbols = %d, want %d", len(syms), numProcs)
	}
	if sem := GetSemanticTokens(big, bigToks, bigAST, SemanticTokenOptions{}); len(sem) == 0 {
		t.Errorf("S3: expected non-empty semantic tokens on 120-procedure file")
	}
}

func BenchmarkLargeFile_FormatAndRename(b *testing.B) {
	var sb strings.Builder
	sb.WriteString("/* Synthetic realistic SSL module;\n:DECLARE nGlobalCount, sModuleName;\nsModuleName := \"SyntheticMod\";\nnGlobalCount := 0;\n\n")
	for p := 0; p < 550; p++ {
		fmt.Fprintf(&sb, ":PROCEDURE ProcessItem%d;\n", p)
		sb.WriteString("\t:PARAMETERS sOrderId, nLimit;\n\t:DEFAULT nLimit, 100;\n\t:DECLARE nTotal, nIdx, aRows, sSql, bOk, oRec;\n\tnTotal := 0;\n\tbOk := .T.;\n")
		sb.WriteString("\tsSql := \"SELECT OrderID, Qty, Price FROM Orders WHERE OrderID = ?sOrderId? AND Qty <= ?nLimit?\";\n\taRows := SQLExecute(sSql);\n")
		sb.WriteString("\t:IF Len(aRows) > 0 .AND. bOk;\n\t\t:FOR nIdx := 1 :TO Len(aRows);\n\t\t\tnTotal += nIdx;\n\t\t:NEXT;\n\t:ENDIF;\n")
		if p%5 == 0 {
			sb.WriteString("\tAEval(aRows, {|r| nTotal += Val(LimsString(r))});\n")
		}
		sb.WriteString("\t:RETURN nTotal;\n:ENDPROC;\n\n")
	}
	src := sb.String()
	toks := lexShared(src)
	p := parser.NewParser(toks)
	ast := p.Parse()
	procs := p.ExtractProcedures(ast)
	vars := p.ExtractVariables()

	b.Run("Format", func(b *testing.B) {
		for i := 0; i < b.N; i++ {
			FormatDocument(src, DefaultFormattingOptions())
		}
	})
	b.Run("RenameSplitsABinding", func(b *testing.B) {
		for i := 0; i < b.N; i++ {
			RenameSplitsABinding(src, 7, 16, procs, vars)
		}
	})
	b.Run("Rename", func(b *testing.B) {
		for i := 0; i < b.N; i++ {
			Rename(src, 7, 16, "sOrderKey", "file:///big.ssl", procs, vars)
		}
	})
}
