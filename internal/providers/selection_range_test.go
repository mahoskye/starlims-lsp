package providers

import (
	"strings"
	"testing"
)

func flattenSelectionRanges(sr SelectionRange) []Range {
	var out []Range
	for cur := &sr; cur != nil; cur = cur.Parent {
		out = append(out, cur.Range)
	}
	return out
}

func assertStrictlyNested(t *testing.T, ranges []Range) {
	t.Helper()
	if len(ranges) == 0 {
		t.Fatal("selection range chain must not be empty")
	}
	for i := 0; i < len(ranges); i++ {
		if comparePositions(ranges[i].Start, ranges[i].End) > 0 {
			t.Fatalf("invalid inverted range at %d: %+v", i, ranges[i])
		}
		if i > 0 {
			child, parent := ranges[i-1], ranges[i]
			if child == parent {
				t.Fatalf("duplicate adjacent ranges at %d: %+v", i, child)
			}
			if comparePositions(parent.Start, child.Start) > 0 || comparePositions(child.End, parent.End) > 0 {
				t.Fatalf("parent %+v does not strictly enclose child %+v", parent, child)
			}
		}
	}
}

// [spec feature.selection_range/A2]
func TestSelectionRange_MultiPositionOrderingAndStrictNesting(t *testing.T) {
	src := strings.Join([]string{
		":PROCEDURE Demo;",
		":DECLARE nVal;",
		":IF nVal > 0;",
		"    nVal := nVal + 1;",
		":ENDIF;",
		":ENDPROC;",
		"",
	}, "\n")

	positions := []Position{
		{Line: 1, Character: 10}, // nVal in :DECLARE
		{Line: 3, Character: 5},  // nVal in assignment
		{Line: 2, Character: 1},  // :IF header
	}
	got := GetSelectionRanges(src, nil, nil, positions)
	if len(got) != len(positions) {
		t.Fatalf("got %d selection ranges, want %d", len(got), len(positions))
	}
	for i, sr := range got {
		chain := flattenSelectionRanges(sr)
		assertStrictlyNested(t, chain)
		if !rangeContainsPosition(chain[0], positions[i]) {
			t.Errorf("position %d (%+v) not inside innermost range %+v", i, positions[i], chain[0])
		}
	}
	// Verify matching order: position 0 starts on line 1, position 1 on line 3, position 2 on line 2.
	if got[0].Range.Start.Line != 1 || got[1].Range.Start.Line != 3 || got[2].Range.Start.Line != 2 {
		t.Fatalf("unexpected ordering of multi-position selection ranges: %+v", got)
	}
}

// [spec feature.selection_range/A3]
func TestSelectionRange_TokenStatementBranchBlockProcedureDocument(t *testing.T) {
	src := strings.Join([]string{
		":DECLARE nTop;",
		"nTop := 0;",
		"",
		":PROCEDURE Compute;",
		":DECLARE nVal;",
		":IF nVal > 0;",
		"    nVal := nVal + 1;",
		":ENDIF;",
		":ENDPROC;",
		"",
	}, "\n")

	// Cursor on `nVal` on line 6 (`    nVal := nVal + 1;`).
	pos := Position{Line: 6, Character: 5}
	got := GetSelectionRanges(src, nil, nil, []Position{pos})
	if len(got) != 1 {
		t.Fatalf("expected 1 chain, got %d", len(got))
	}
	chain := flattenSelectionRanges(got[0])
	assertStrictlyNested(t, chain)

	// Innermost: identifier `nVal` (line 6, chars 4..8)
	if chain[0] != (Range{Start: Position{Line: 6, Character: 4}, End: Position{Line: 6, Character: 8}}) {
		t.Fatalf("innermost range = %+v, want token nVal (6:4-6:8)", chain[0])
	}

	// Must progress through single-line statement (line 6), :IF block (lines 5..7),
	// :PROCEDURE block (lines 3..8), and full document (lines 0..9).
	hasStmt := false
	hasIf := false
	hasProc := false
	for _, r := range chain {
		if r.Start.Line == 6 && r.End.Line == 6 && r.End.Character >= 20 {
			hasStmt = true
		}
		if r.Start.Line == 5 && r.End.Line == 7 {
			hasIf = true
		}
		if r.Start.Line == 3 && r.End.Line == 8 {
			hasProc = true
		}
	}
	if !hasStmt || !hasIf || !hasProc {
		t.Fatalf("missing expected hierarchy (stmt=%v if=%v proc=%v) in chain: %+v", hasStmt, hasIf, hasProc, chain)
	}
	last := chain[len(chain)-1]
	if last.Start.Line != 0 || last.End.Line != 9 {
		t.Fatalf("outermost range = %+v, want full document (0..9)", last)
	}
}

// [spec feature.selection_range/A4]
func TestSelectionRange_StringInnerContentBeforeQuotedLiteral(t *testing.T) {
	src := ":DECLARE sSql;\nsSql := \"SELECT 1\";\n"
	// Cursor inside `SELECT 1` on line 1, col 11 (`E` in SELECT).
	pos := Position{Line: 1, Character: 11}
	got := GetSelectionRanges(src, nil, nil, []Position{pos})
	chain := flattenSelectionRanges(got[0])
	assertStrictlyNested(t, chain)

	if len(chain) < 3 {
		t.Fatalf("expected at least inner string -> quoted literal -> statement/doc, got %+v", chain)
	}
	wantInner := Range{Start: Position{Line: 1, Character: 9}, End: Position{Line: 1, Character: 17}}
	wantQuoted := Range{Start: Position{Line: 1, Character: 8}, End: Position{Line: 1, Character: 18}}
	if chain[0] != wantInner {
		t.Fatalf("innermost = %+v, want inner string %+v", chain[0], wantInner)
	}
	if chain[1] != wantQuoted {
		t.Fatalf("second = %+v, want full quoted string %+v", chain[1], wantQuoted)
	}
}

// [spec feature.selection_range/A5]
func TestSelectionRange_EdgeCasesNoPanic(t *testing.T) {
	cases := []struct {
		name string
		src  string
		pos  Position
	}{
		{"empty_doc", "", Position{Line: 0, Character: 0}},
		{"comment", "/* a note ;\n:DECLARE nX;\n", Position{Line: 0, Character: 4}},
		{"blank_line", ":PROCEDURE P;\n\n:ENDPROC;\n", Position{Line: 1, Character: 0}},
		{"past_eof", ":DECLARE nX;\n", Position{Line: 99, Character: 50}},
		{"unclosed_if", ":PROCEDURE P;\n:IF .T.;\n    nX := 1;\n", Position{Line: 2, Character: 5}},
		{"unterminated_string", "sA := \"unclosed\n", Position{Line: 0, Character: 9}},
		{"empty_double_string", "sA := \"\";\n", Position{Line: 0, Character: 7}},
		{"empty_single_string", "sA := '';\n", Position{Line: 0, Character: 7}},
		{"empty_bracket_string", "sA := [];\n", Position{Line: 0, Character: 7}},
		{"multiline_string", "sA := \"line1\nline2\";\n", Position{Line: 1, Character: 2}},
		{"crlf_doc", ":PROCEDURE P;\r\n:DECLARE nX;\r\nnX := 1;\r\n:ENDPROC;\r\n", Position{Line: 2, Character: 1}},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			got := GetSelectionRanges(tc.src, nil, nil, []Position{tc.pos})
			if len(got) != 1 {
				t.Fatalf("expected 1 chain, got %d", len(got))
			}
			assertStrictlyNested(t, flattenSelectionRanges(got[0]))
		})
	}

	// Unterminated nested bracket string `[[abc]` must NOT strip the inner `]`,
	// whereas properly closed `[[abc]]` MUST emit inner `[abc]` before `[[abc]]`.
	unterm := "s := [[abc]"
	untermChain := flattenSelectionRanges(GetSelectionRanges(unterm, nil, nil, []Position{{Line: 0, Character: 8}})[0])
	assertStrictlyNested(t, untermChain)
	if untermChain[0] != (Range{Start: Position{Line: 0, Character: 5}, End: Position{Line: 0, Character: 11}}) {
		t.Fatalf("unterminated [[abc] must start at full token (0:5..0:11), got %+v", untermChain)
	}

	closed := "s := [[abc]]"
	closedChain := flattenSelectionRanges(GetSelectionRanges(closed, nil, nil, []Position{{Line: 0, Character: 8}})[0])
	assertStrictlyNested(t, closedChain)
	if closedChain[0] != (Range{Start: Position{Line: 0, Character: 6}, End: Position{Line: 0, Character: 11}}) {
		t.Fatalf("closed [[abc]] innermost must be inner [abc] (0:6..0:11), got %+v", closedChain)
	}
}
