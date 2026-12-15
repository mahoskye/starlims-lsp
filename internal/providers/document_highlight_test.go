package providers

import (
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

func highlightsAt(src string, line, col int) []DocumentHighlight {
	tokens := lexer.NewLexer(src).Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	return GetDocumentHighlights(src, line, col, "file:///test.ssl", tokens, p.ExtractProcedures(ast), p.ExtractVariables())
}

// [spec feature.document_highlight/A2]
func TestDocumentHighlight_LocalScopeAndReadWriteKinds(t *testing.T) {
	src := strings.Join([]string{
		":PROCEDURE First;",
		":PARAMETERS nVal;",
		":DECLARE nSum, nI;",
		"nSum := nVal;",
		"nSum += 1;",
		"nSum++;",
		":FOR nI := 1 :TO nSum;",
		"    nVal := nI;",
		":NEXT;",
		":RETURN nSum;",
		":ENDPROC;",
		"",
		":PROCEDURE Second;",
		":DECLARE nSum;",
		"nSum := 99;",
		":RETURN nSum;",
		":ENDPROC;",
		"",
	}, "\n")

	// Cursor on nSum in First (line 4, col 1: `nSum := nVal;`)
	hs := highlightsAt(src, 4, 1)
	if len(hs) != 6 {
		t.Fatalf("expected 6 occurrences of nSum inside First (none from Second), got %d: %+v", len(hs), hs)
	}
	wantByLine := map[int]DocumentHighlightKind{
		2: DocumentHighlightWrite, // :DECLARE nSum
		3: DocumentHighlightWrite, // nSum := nVal
		4: DocumentHighlightWrite, // nSum += 1
		5: DocumentHighlightWrite, // nSum++
		6: DocumentHighlightRead,  // :FOR nI := 1 :TO nSum
		9: DocumentHighlightRead,  // :RETURN nSum
	}
	for _, h := range hs {
		want, ok := wantByLine[h.Range.Start.Line]
		if !ok {
			t.Fatalf("unexpected highlight on line %d: %+v", h.Range.Start.Line, h)
		}
		if h.Kind != want {
			t.Errorf("line %d: got kind %d, want %d", h.Range.Start.Line, h.Kind, want)
		}
		delete(wantByLine, h.Range.Start.Line)
	}
	if len(wantByLine) != 0 {
		t.Fatalf("missing highlights for lines: %+v", wantByLine)
	}

	// Cursor on :FOR loop variable nI (line 7, col 6) -> Write on :DECLARE (line 2), Write on :FOR (line 6), Read on line 7.
	nIHs := highlightsAt(src, 7, 6)
	if len(nIHs) != 3 {
		t.Fatalf("expected 3 occurrences of nI, got %+v", nIHs)
	}
	if nIHs[0].Kind != DocumentHighlightWrite || nIHs[1].Kind != DocumentHighlightWrite || nIHs[2].Kind != DocumentHighlightRead {
		t.Fatalf("unexpected Read/Write classification for :FOR var nI: %+v", nIHs)
	}
}

// [spec feature.document_highlight/A3]
func TestDocumentHighlight_GlobalShadowingSkipsShadowingProc(t *testing.T) {
	src := strings.Join([]string{
		":PUBLIC gFlag;",
		"gFlag := .T.;",
		"",
		":PROCEDURE UsesGlobal;",
		":IF gFlag;",
		"    gFlag := .F.;",
		":ENDIF;",
		":ENDPROC;",
		"",
		":PROCEDURE ShadowsGlobal;",
		":DECLARE gFlag;",
		"gFlag := .T.;",
		":RETURN gFlag;",
		":ENDPROC;",
		"",
	}, "\n")

	// Cursor on top-level gFlag (line 2, col 1)
	hs := highlightsAt(src, 2, 1)
	if len(hs) != 4 {
		t.Fatalf("expected 4 occurrences of file-wide gFlag (skipping ShadowsGlobal), got %d: %+v", len(hs), hs)
	}
	for _, h := range hs {
		if h.Range.Start.Line >= 9 {
			t.Fatalf("file-wide highlight leaked into shadowing procedure at line %d: %+v", h.Range.Start.Line, h)
		}
	}
	// Line 0 (:PUBLIC) Write, Line 1 (:=) Write, Line 4 (:IF) Read, Line 5 (:=) Write.
	if hs[0].Kind != DocumentHighlightWrite || hs[1].Kind != DocumentHighlightWrite ||
		hs[2].Kind != DocumentHighlightRead || hs[3].Kind != DocumentHighlightWrite {
		t.Fatalf("unexpected Read/Write kinds for global gFlag: %+v", hs)
	}
}

// [spec feature.document_highlight/A4]
func TestDocumentHighlight_ProcedureAndDispatchExcludesVariablesAndMembers(t *testing.T) {
	src := strings.Join([]string{
		":DECLARE Worker, oObj;",
		"Worker := 1;",
		"oObj := CreateUdObject();",
		"oObj:Worker := Worker;",
		"DoProc(\"Worker\");",
		"",
		":PROCEDURE Worker;",
		"DoProc(\"Worker\");",
		":ENDPROC;",
		"",
	}, "\n")

	// 1. Cursor on :PROCEDURE Worker (line 7, col 13)
	fromDecl := highlightsAt(src, 7, 13)
	if len(fromDecl) != 3 {
		t.Fatalf("expected 3 procedure highlights (decl + 2 DoProc calls), got %d: %+v", len(fromDecl), fromDecl)
	}
	// Line 4 DoProc Read, Line 6 :PROCEDURE Write, Line 7 DoProc Read
	wantLines := []struct {
		line int
		kind DocumentHighlightKind
	}{
		{4, DocumentHighlightRead},
		{6, DocumentHighlightWrite},
		{7, DocumentHighlightRead},
	}
	for i, w := range wantLines {
		if fromDecl[i].Range.Start.Line != w.line || fromDecl[i].Kind != w.kind {
			t.Errorf("fromDecl[%d] = line %d kind %d, want line %d kind %d", i, fromDecl[i].Range.Start.Line, fromDecl[i].Kind, w.line, w.kind)
		}
	}

	// 2. Cursor inside DoProc("Worker") dispatch string (line 5, col 10)
	fromCall := highlightsAt(src, 5, 10)
	if len(fromCall) != 3 {
		t.Fatalf("expected 3 procedure highlights from dispatch string (no variable/member leaks), got %d: %+v", len(fromCall), fromCall)
	}
	for i, w := range wantLines {
		if fromCall[i].Range.Start.Line != w.line || fromCall[i].Kind != w.kind {
			t.Errorf("fromCall[%d] = line %d kind %d, want line %d kind %d", i, fromCall[i].Range.Start.Line, fromCall[i].Kind, w.line, w.kind)
		}
	}
}

// [spec feature.document_highlight/A5]
func TestDocumentHighlight_SilenceRules(t *testing.T) {
	src := strings.Join([]string{
		":DECLARE sName, oObj, bFlag;",
		"/* sName inside comment ;",
		"sName := \"sName\";",
		"oObj:sName := 1;",
		"bFlag := .T. .AND. .NOT. .F.;",
		"DoProc(\"Cat.Script.sName\");",
		"",
	}, "\n")

	cases := []struct {
		name      string
		line, col int
	}{
		{"inside_comment", 2, 5},
		{"inside_plain_string", 3, 12},
		{"member_after_colon", 4, 7},
		{"member_end_boundary", 4, 11},
		{"dotted_true", 5, 11},
		{"dotted_and", 5, 16},
		{"dotted_not", 5, 22},
		{"dotted_false", 5, 27},
		{"keyword_declare", 1, 3},
		{"cross_file_dispatch_string", 6, 21},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if got := highlightsAt(src, tc.line, tc.col); len(got) != 0 {
				t.Fatalf("expected silence for %s at (%d,%d), got %+v", tc.name, tc.line, tc.col, got)
			}
		})
	}
}

// [spec feature.document_highlight/A2]
// [spec feature.document_highlight/A4]
// [spec feature.document_highlight/A5]
func TestDocumentHighlight_EdgeCasesDispatchBoundaryDefaultsAndCase(t *testing.T) {
	t.Run("doproc_with_local_same_name_in_caller", func(t *testing.T) {
		src := strings.Join([]string{
			":PROCEDURE Main;",
			":DECLARE Helper;",
			"Helper := 1;",
			"DoProc(\"Helper\");",
			":ENDPROC;",
			"",
			":PROCEDURE Helper;",
			":ENDPROC;",
			"",
		}, "\n")
		fromDecl := highlightsAt(src, 7, 12)
		fromCall := highlightsAt(src, 4, 10)
		if len(fromDecl) != 2 || len(fromCall) != 2 {
			t.Fatalf("expected 2 highlights from both sites: decl=%+v call=%+v", fromDecl, fromCall)
		}
		for i := range fromDecl {
			if fromDecl[i] != fromCall[i] {
				t.Fatalf("asymmetric highlights: decl[%d]=%+v vs call[%d]=%+v", i, fromDecl[i], i, fromCall[i])
			}
		}
		if fromCall[0].Range.Start.Line != 3 || fromCall[0].Kind != DocumentHighlightRead ||
			fromCall[1].Range.Start.Line != 6 || fromCall[1].Kind != DocumentHighlightWrite {
			t.Fatalf("unexpected highlights: %+v", fromCall)
		}
	})

	t.Run("procedure_decl_and_direct_call_symmetric_with_same_named_local", func(t *testing.T) {
		// Case A: local `:DECLARE Helper;` inside `:PROCEDURE Helper;` itself.
		srcA := strings.Join([]string{
			":PROCEDURE Main;",
			"DoProc(\"Helper\");",
			":ENDPROC;",
			":PROCEDURE Helper;",
			":DECLARE Helper;",
			"Helper := 1;",
			":ENDPROC;",
			"",
		}, "\n")
		fromDeclA := highlightsAt(srcA, 4, 12)
		fromCallA := highlightsAt(srcA, 2, 10)
		if len(fromDeclA) != 2 || len(fromCallA) != 2 {
			t.Fatalf("Case A: expected 2 highlights from both sites: decl=%+v call=%+v", fromDeclA, fromCallA)
		}
		for i := range fromDeclA {
			if fromDeclA[i] != fromCallA[i] {
				t.Fatalf("Case A asymmetric: decl[%d]=%+v vs call[%d]=%+v", i, fromDeclA[i], i, fromCallA[i])
			}
		}

		// Case B: direct call `Helper()` in `:PROCEDURE Main;` with local `:DECLARE Helper;`.
		srcB := strings.Join([]string{
			":PROCEDURE Main;",
			":DECLARE Helper;",
			"Helper();",
			":ENDPROC;",
			":PROCEDURE Helper;",
			":ENDPROC;",
			"",
		}, "\n")
		fromDeclB := highlightsAt(srcB, 5, 12)
		fromCallB := highlightsAt(srcB, 3, 2)
		if len(fromDeclB) != 2 || len(fromCallB) != 2 {
			t.Fatalf("Case B: expected 2 highlights from both sites: decl=%+v call=%+v", fromDeclB, fromCallB)
		}
		for i := range fromDeclB {
			if fromDeclB[i] != fromCallB[i] {
				t.Fatalf("Case B asymmetric: decl[%d]=%+v vs call[%d]=%+v", i, fromDeclB[i], i, fromCallB[i])
			}
		}

		// Case C: same-named :REGION Helper; must never leak into procedure highlights.
		srcC := strings.Join([]string{
			":REGION Helper;",
			"hello",
			":ENDREGION;",
			":PROCEDURE Main;",
			"DoProc(\"Helper\");",
			"Helper();",
			":ENDPROC;",
			":PROCEDURE Helper;",
			":ENDPROC;",
			"",
		}, "\n")
		fromDeclC := highlightsAt(srcC, 8, 12)
		fromDirectC := highlightsAt(srcC, 6, 2)
		fromDispatchC := highlightsAt(srcC, 5, 10)
		if len(fromDeclC) != 3 || len(fromDirectC) != 3 || len(fromDispatchC) != 3 {
			t.Fatalf("Case C: expected 3 procedure highlights (no :REGION leak): decl=%+v direct=%+v dispatch=%+v", fromDeclC, fromDirectC, fromDispatchC)
		}
		for i := range fromDeclC {
			if fromDeclC[i] != fromDirectC[i] || fromDeclC[i] != fromDispatchC[i] {
				t.Fatalf("Case C asymmetric at %d: decl=%+v direct=%+v dispatch=%+v", i, fromDeclC[i], fromDirectC[i], fromDispatchC[i])
			}
			if fromDeclC[i].Range.Start.Line == 0 {
				t.Fatalf("Case C leaked :REGION Helper; on line 0: %+v", fromDeclC[i])
			}
		}

		// Case D: same-named :CLASS Helper; must never leak into procedure highlights.
		srcD := strings.Join([]string{
			":CLASS Helper;",
			":PROCEDURE Helper;",
			":ENDPROC;",
			":PROCEDURE Run;",
			"DoProc(\"Helper\");",
			":ENDPROC;",
			"",
		}, "\n")
		fromDeclD := highlightsAt(srcD, 2, 12)
		fromDispatchD := highlightsAt(srcD, 5, 10)
		if len(fromDeclD) != 2 || len(fromDispatchD) != 2 {
			t.Fatalf("Case D: expected 2 procedure highlights (no :CLASS leak): decl=%+v dispatch=%+v", fromDeclD, fromDispatchD)
		}
		for i := range fromDeclD {
			if fromDeclD[i] != fromDispatchD[i] || fromDeclD[i].Range.Start.Line == 0 {
				t.Fatalf("Case D mismatch or :CLASS leak at %d: decl=%+v dispatch=%+v", i, fromDeclD[i], fromDispatchD[i])
			}
		}
	})

	t.Run("end_of_word_boundary_does_not_leak_roles", func(t *testing.T) {
		src := strings.Join([]string{
			":DECLARE Foo, oObj;",
			"Foo := 1;",
			"oObj:Foo := 2;",
			":PROCEDURE Foo;",
			":ENDPROC;",
			"",
		}, "\n")
		// Cursor at start (col 1), middle (col 2), and right after end (col 4: `Foo| := 1;`)
		for _, col := range []int{1, 2, 4} {
			hs := highlightsAt(src, 2, col)
			if len(hs) != 2 {
				t.Fatalf("col %d: expected only 2 variable highlights (no :member or :PROCEDURE leak), got %+v", col, hs)
			}
			if hs[0].Range.Start.Line != 0 || hs[1].Range.Start.Line != 1 {
				t.Fatalf("col %d: leaked non-variable line: %+v", col, hs)
			}
		}
	})

	t.Run("parameters_inline_defaults_default_prefix_and_case_insensitive", func(t *testing.T) {
		src := strings.Join([]string{
			":PROCEDURE Demo;",
			":PARAMETERS sA := NIL, sB;",
			":DECLARE sFallback, nCnt;",
			":DEFAULT sB, sFallback;",
			"sA := SB + sFallback;",
			"++nCnt;",
			"--NCNT;",
			":RETURN nCnt;",
			":ENDPROC;",
			"",
		}, "\n")
		// sB: line 1 Write (after NIL), line 3 Write (:DEFAULT target), line 4 Read (SB case-insensitive)
		sbHs := highlightsAt(src, 2, 24)
		if len(sbHs) != 3 {
			t.Fatalf("expected 3 highlights for sB, got %+v", sbHs)
		}
		if sbHs[0].Kind != DocumentHighlightWrite || sbHs[1].Kind != DocumentHighlightWrite || sbHs[2].Kind != DocumentHighlightRead {
			t.Fatalf("unexpected Read/Write for sB (after NIL / :DEFAULT / case-insensitive): %+v", sbHs)
		}
		// sFallback: line 2 Write (:DECLARE), line 3 Read (2nd arg to :DEFAULT), line 4 Read
		sfHs := highlightsAt(src, 4, 15)
		if len(sfHs) != 3 || sfHs[0].Kind != DocumentHighlightWrite || sfHs[1].Kind != DocumentHighlightRead || sfHs[2].Kind != DocumentHighlightRead {
			t.Fatalf("unexpected Read/Write for :DEFAULT 2nd arg sFallback: %+v", sfHs)
		}
		// Prefix ++/-- and case-insensitive NCNT
		cntHs := highlightsAt(src, 6, 3)
		if len(cntHs) != 4 || cntHs[0].Kind != DocumentHighlightWrite || cntHs[1].Kind != DocumentHighlightWrite ||
			cntHs[2].Kind != DocumentHighlightWrite || cntHs[3].Kind != DocumentHighlightRead {
			t.Fatalf("unexpected Read/Write for prefix ++/-- nCnt: %+v", cntHs)
		}

		// Nested call inside :PARAMETERS inline default: `:PARAMETERS sA := Right(1, sB), sC;`
		nestedSrc := ":PARAMETERS sA := Right(1, sB), sC;\nsA := sB + sC;\n"
		nestedSB := highlightsAt(nestedSrc, 1, 28)
		if len(nestedSB) != 2 || nestedSB[0].Kind != DocumentHighlightRead || nestedSB[1].Kind != DocumentHighlightRead {
			t.Fatalf("identifier inside :PARAMETERS default call must be Read, got %+v", nestedSB)
		}
		nestedSC := highlightsAt(nestedSrc, 1, 33)
		if len(nestedSC) != 2 || nestedSC[0].Kind != DocumentHighlightWrite || nestedSC[1].Kind != DocumentHighlightRead {
			t.Fatalf("parameter after nested call default must be Write, got %+v", nestedSC)
		}
	})
}
