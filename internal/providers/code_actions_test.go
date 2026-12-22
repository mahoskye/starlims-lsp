package providers

import (
	"sort"
	"strings"
	"testing"
	"unicode/utf8"
)

// applyProviderEdits applies non-overlapping provider-coordinate (0-based line,
// rune column) edits to text in reverse offset order, verifying no edits overlap.
func applyProviderEdits(t *testing.T, text string, edits []TextEdit) string {
	t.Helper()
	lines := strings.Split(text, "\n")
	lineStarts := computeLineRuneStarts(lines)
	runes := []rune(text)

	type runeEdit struct {
		start, end int
		newText    string
	}
	re := make([]runeEdit, 0, len(edits))
	for _, ed := range edits {
		s := posToRuneOffset(ed.Range.Start, lineStarts, lines)
		e := posToRuneOffset(ed.Range.End, lineStarts, lines)
		if s < 0 || e < s || e > len(runes) {
			t.Fatalf("invalid edit range %+v (offsets %d..%d, len %d)", ed.Range, s, e, len(runes))
		}
		re = append(re, runeEdit{start: s, end: e, newText: ed.NewText})
	}
	sort.Slice(re, func(i, j int) bool {
		if re[i].start != re[j].start {
			return re[i].start < re[j].start
		}
		return re[i].end < re[j].end
	})
	for i := 1; i < len(re); i++ {
		if re[i].start < re[i-1].end || (re[i].start == re[i-1].start && re[i].start == re[i-1].end && re[i].end == re[i].start) {
			t.Fatalf("overlapping edits returned: %+v and %+v", re[i-1], re[i])
		}
	}
	for i := len(re) - 1; i >= 0; i-- {
		ed := re[i]
		replacement := []rune(ed.newText)
		next := make([]rune, 0, len(runes)-(ed.end-ed.start)+len(replacement))
		next = append(next, runes[:ed.start]...)
		next = append(next, replacement...)
		next = append(next, runes[ed.end:]...)
		runes = next
	}
	return string(runes)
}

func diagWithCode(t *testing.T, text string, opts DiagnosticOptions, code string) (Diagnostic, []Diagnostic) {
	t.Helper()
	diags := GetDiagnostics(text, opts)
	for _, d := range diags {
		if d.Code == code {
			return d, diags
		}
	}
	t.Fatalf("expected diagnostic %q in:\n%s\ngot diagnostics: %+v", code, text, diags)
	return Diagnostic{}, nil
}

func hasDiagCode(diags []Diagnostic, code string) bool {
	for _, d := range diags {
		if d.Code == code {
			return true
		}
	}
	return false
}

func findPreferredQuickFix(actions []CodeAction) (CodeAction, bool) {
	for _, a := range actions {
		if a.Kind == CodeActionKindQuickFix && a.IsPreferred {
			return a, true
		}
	}
	return CodeAction{}, false
}

// [spec feature.code_actions/A2]
func TestCodeActions_SafeMechanicalFixes(t *testing.T) {
	cases := []struct {
		name         string
		code         string
		src          string
		wantContains string
		opts         func(*DiagnosticOptions)
	}{
		{
			name:         "keyword_uppercase",
			code:         CodeKeywordUppercase,
			src:          ":DECLARE bOk;\nbOk := .T.;\n:if bOk;\n    bOk := .F.;\n:ENDIF;\n",
			wantContains: ":IF bOk;",
		},
		{
			name:         "bare_logical_operator_AND",
			code:         CodeBareLogicalOperator,
			src:          ":DECLARE bA, bB, bC;\nbA := .T.;\nbB := .F.;\nbC := bA AND bB;\n",
			wantContains: "bA .AND. bB",
		},
		{
			name:         "bare_logical_operator_OR",
			code:         CodeBareLogicalOperator,
			src:          ":DECLARE bA, bB, bC;\nbA := .T.;\nbB := .F.;\nbC := bA OR bB;\n",
			wantContains: "bA .OR. bB",
		},
		{
			name:         "bare_logical_operator_NOT",
			code:         CodeBareLogicalOperator,
			src:          ":DECLARE bA, bB;\nbA := .T.;\nbB := NOT bA;\n",
			wantContains: ".NOT. bA",
		},
		{
			name:         "endfor_invalid",
			code:         CodeEndForInvalid,
			src:          ":DECLARE nI;\n:FOR nI := 1 :TO 5;\n    nI := nI;\n:ENDFOR;\n",
			wantContains: ":NEXT;",
		},
		{
			name:         "dot_property_access",
			code:         CodeDotPropertyAccess,
			src:          ":DECLARE oObj, sVal;\noObj := CreateUdObject();\nsVal := oObj.Prop;\n",
			wantContains: "oObj:Prop;",
		},
		{
			name:         "not_preferred_operator_angle",
			code:         CodeNotPreferredOperator,
			src:          ":DECLARE nA, nB, bDiff;\nnA := 1;\nnB := 2;\nbDiff := nA <> nB;\n",
			wantContains: "nA != nB;",
		},
		{
			name:         "not_preferred_operator_hash",
			code:         CodeNotPreferredOperator,
			src:          ":DECLARE nA, nB, bDiff;\nnA := 1;\nnB := 2;\nbDiff := nA # nB;\n",
			wantContains: "nA != nB;",
		},
		{
			name:         "c_style_comment_closer",
			code:         CodeCStyleCommentCloser,
			src:          "/* header comment */;\n:DECLARE nA;\nnA := 1;\n",
			wantContains: "/* header comment;",
		},
		{
			name:         "c_style_comment_closer_repeated",
			code:         CodeCStyleCommentCloser,
			src:          "/* foo */*/;\n:DECLARE nA;\nnA := 1;\n",
			wantContains: "/* foo;",
		},
		{
			name:         "spaced_skip_commas",
			code:         CodeSpacedSkipCommas,
			src:          ":DECLARE aList;\naList := {1, , 3};\n",
			wantContains: "{1,, 3};",
		},
		{
			name:         "trailing_skip_commas",
			code:         CodeTrailingSkipCommas,
			src:          ":DECLARE sOut;\nsOut := LimsString(1, , );\n",
			wantContains: "LimsString(1);",
		},
	}

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			opts := DefaultDiagnosticOptions()
			opts.IncludeInfoDiagnostics = true
			if tc.opts != nil {
				tc.opts(&opts)
			}
			targetDiag, allDiags := diagWithCode(t, tc.src, opts, tc.code)
			actions := GetCodeActions(tc.src, nil, nil, nil, allDiags, targetDiag.Range, CodeActionContext{
				Only: []string{CodeActionKindQuickFix},
			}, false)

			fix, ok := findPreferredQuickFix(actions)
			if !ok {
				t.Fatalf("expected preferred quickfix for %s, got actions: %+v", tc.code, actions)
			}
			updated := applyProviderEdits(t, tc.src, fix.Edits)
			if !strings.Contains(updated, tc.wantContains) {
				t.Fatalf("expected updated text to contain %q, got:\n%s", tc.wantContains, updated)
			}
			afterDiags := GetDiagnostics(updated, opts)
			if hasDiagCode(afterDiags, tc.code) {
				t.Fatalf("diagnostic %s persisted after applying quickfix!\nupdated:\n%s\ndiags: %+v", tc.code, updated, afterDiags)
			}
		})
	}
}

// [spec feature.code_actions/A3]
func TestCodeActions_StructuralSafeFixes(t *testing.T) {
	cases := []struct {
		name         string
		code         string
		src          string
		wantContains string
	}{
		{
			name:         "class_instantiation_curly",
			code:         CodeClassInstantiationCurly,
			src:          ":DECLARE oMail;\noMail := Email();\n",
			wantContains: "oMail := Email{};",
		},
		{
			name:         "createudobject_builtin_misuse_no_args",
			code:         CodeCreateUdObjectBuiltinMisuse,
			src:          ":DECLARE oMail;\noMail := CreateUdObject(\"Email\");\n",
			wantContains: "oMail := Email{};",
		},
		{
			name:         "createudobject_builtin_misuse_array_args",
			code:         CodeCreateUdObjectBuiltinMisuse,
			src:          ":DECLARE oMail;\noMail := CreateUdObject(\"email\", {\"a@b.test\"});\n",
			wantContains: `oMail := Email{"a@b.test"};`,
		},
		{
			name:         "createudobject_builtin_misuse_whitespace_padded",
			code:         CodeCreateUdObjectBuiltinMisuse,
			src:          ":DECLARE oMail;\noMail := CreateUdObject(\" Email \");\n",
			wantContains: `oMail := Email{};`,
		},
		{
			name:         "direct_procedure_call_with_args",
			code:         CodeDirectProcedureCall,
			src:          ":DECLARE nRes;\nnRes := AddOne(41);\n\n:PROCEDURE AddOne;\n:PARAMETERS nX;\n:RETURN nX + 1;\n:ENDPROC;\n",
			wantContains: `nRes := DoProc("AddOne", {41});`,
		},
		{
			name:         "direct_procedure_call_no_args",
			code:         CodeDirectProcedureCall,
			src:          ":DECLARE nRes;\nnRes := GetFlag();\n\n:PROCEDURE GetFlag;\n:RETURN .T.;\n:ENDPROC;\n",
			wantContains: `nRes := DoProc("GetFlag");`,
		},
		{
			name:         "doproc_in_class_no_args",
			code:         CodeDoProcInClass,
			src:          ":CLASS Demo;\n\n:PROCEDURE Run;\n    DoProc(\"Helper\");\n:ENDPROC;\n\n:PROCEDURE Helper;\n:ENDPROC;\n",
			wantContains: "Me:Helper();",
		},
		{
			name:         "doproc_in_class_single_quotes",
			code:         CodeDoProcInClass,
			src:          ":CLASS Demo;\n\n:PROCEDURE Run;\n    DoProc('Helper');\n:ENDPROC;\n\n:PROCEDURE Helper;\n:ENDPROC;\n",
			wantContains: "Me:Helper();",
		},
		{
			name:         "doproc_in_class_with_array_args",
			code:         CodeDoProcInClass,
			src:          ":CLASS Demo;\n\n:PROCEDURE Run;\n    DoProc(\"Helper\", {1, 2});\n:ENDPROC;\n\n:PROCEDURE Helper;\n:PARAMETERS nA, nB;\n:ENDPROC;\n",
			wantContains: "Me:Helper(1, 2);",
		},
	}

	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			opts := DefaultDiagnosticOptions()
			opts.IncludeInfoDiagnostics = true
			targetDiag, allDiags := diagWithCode(t, tc.src, opts, tc.code)
			actions := GetCodeActions(tc.src, nil, nil, nil, allDiags, targetDiag.Range, CodeActionContext{
				Only: []string{CodeActionKindQuickFix},
			}, false)

			fix, ok := findPreferredQuickFix(actions)
			if !ok {
				t.Fatalf("expected preferred quickfix for %s, got actions: %+v", tc.code, actions)
			}
			updated := applyProviderEdits(t, tc.src, fix.Edits)
			if !strings.Contains(updated, tc.wantContains) {
				t.Fatalf("expected updated text to contain %q, got:\n%s", tc.wantContains, updated)
			}
			afterDiags := GetDiagnostics(updated, opts)
			if hasDiagCode(afterDiags, tc.code) {
				t.Fatalf("diagnostic %s persisted after applying quickfix!\nupdated:\n%s\ndiags: %+v", tc.code, updated, afterDiags)
			}
		})
	}
}

// [spec feature.code_actions/A4]
func TestCodeActions_EqualsVsStrictEqualsIsNonPreferredAndExcludedFromFixAll(t *testing.T) {
	src := ":DECLARE sA, bMatch;\nsA := \"abc\";\nbMatch := sA = \"ab\";\n"
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	targetDiag, allDiags := diagWithCode(t, src, opts, CodeEqualsVsStrictEquals)

	actions := GetCodeActions(src, nil, nil, nil, allDiags, targetDiag.Range, CodeActionContext{}, false)

	var eqFix *CodeAction
	for i := range actions {
		a := &actions[i]
		if a.Kind == CodeActionKindSourceFixAll {
			t.Fatalf("equals_vs_strict_equals must NOT produce a source.fixAll action, got: %+v", a)
		}
		if a.Kind == CodeActionKindQuickFix && strings.Contains(a.Title, "==") {
			eqFix = a
		}
	}
	if eqFix == nil {
		t.Fatalf("expected explicit-intent == quickfix, got: %+v", actions)
	}
	if eqFix.IsPreferred {
		t.Fatalf("equals_vs_strict_equals fix must NOT be marked IsPreferred")
	}

	updated := applyProviderEdits(t, src, eqFix.Edits)
	if !strings.Contains(updated, `sA == "ab";`) {
		t.Fatalf("expected == replacement, got:\n%s", updated)
	}
	if hasDiagCode(GetDiagnostics(updated, opts), CodeEqualsVsStrictEquals) {
		t.Fatalf("equals_vs_strict_equals persisted after applying == quickfix:\n%s", updated)
	}
}

// [spec feature.code_actions/A5]
func TestCodeActions_SuppressionInsertMergeAndNoDuplicate(t *testing.T) {
	src := ":DECLARE nX;\nnX := 1;\n:IF nX == 1;\n    :DECLARE nUnused;\n:ENDIF;\n"
	opts := DefaultDiagnosticOptions()
	opts.CheckUnusedVars = true
	opts.IncludeInfoDiagnostics = true

	// Find unused_variable on line 3 (`    :DECLARE nUnused;`).
	targetDiag, allDiags := diagWithCode(t, src, opts, CodeUnusedVariable)
	actions := GetCodeActions(src, nil, nil, nil, allDiags, targetDiag.Range, CodeActionContext{}, false)

	var sup *CodeAction
	for i := range actions {
		if actions[i].Kind == CodeActionKindQuickFix && strings.Contains(actions[i].Title, "Suppress") {
			sup = &actions[i]
		}
		if actions[i].Kind == CodeActionKindSourceFixAll {
			t.Fatalf("suppression must never be included in source.fixAll")
		}
	}
	if sup == nil {
		t.Fatalf("expected suppression action, got: %+v", actions)
	}
	if sup.IsPreferred {
		t.Fatalf("suppression action must NOT be preferred")
	}

	updated := applyProviderEdits(t, src, sup.Edits)
	wantComment := "    /* @ssl-disable-next-line unused_variable;"
	if !strings.Contains(updated, wantComment) {
		t.Fatalf("expected indented suppression comment %q, got:\n%s", wantComment, updated)
	}
	if hasDiagCode(GetDiagnostics(updated, opts), CodeUnusedVariable) {
		t.Fatalf("suppression comment failed to suppress unused_variable:\n%s", updated)
	}

	// Merge case: existing @ssl-disable-next-line comment directly above a line
	// with another diagnostic appends `, <code>` without creating a second line.
	mergeSrc := ":DECLARE sA, bM;\nsA := \"x\";\n/* @ssl-disable-next-line unused_variable;\nbM := sA = \"y\";\n"
	eqDiag, mergeDiags := diagWithCode(t, mergeSrc, opts, CodeEqualsVsStrictEquals)
	mergeActions := GetCodeActions(mergeSrc, nil, nil, nil, mergeDiags, eqDiag.Range, CodeActionContext{
		Only: []string{CodeActionKindQuickFix},
	}, false)
	var mergeSup *CodeAction
	for i := range mergeActions {
		if strings.Contains(mergeActions[i].Title, "Suppress") {
			mergeSup = &mergeActions[i]
		}
	}
	if mergeSup == nil {
		t.Fatalf("expected merge suppression action, got: %+v", mergeActions)
	}
	merged := applyProviderEdits(t, mergeSrc, mergeSup.Edits)
	if !strings.Contains(merged, "/* @ssl-disable-next-line unused_variable, equals_vs_strict_equals;") {
		t.Fatalf("expected merged suppression comment, got:\n%s", merged)
	}
	if strings.Count(merged, "@ssl-disable-next-line") != 1 {
		t.Fatalf("expected a single @ssl-disable-next-line directive, got:\n%s", merged)
	}
	if hasDiagCode(GetDiagnostics(merged, opts), CodeEqualsVsStrictEquals) {
		t.Fatalf("merged suppression failed to suppress equals_vs_strict_equals:\n%s", merged)
	}

	// No-duplicate guard: if the directive already lists the code, do not emit
	// a duplicate suppression action (synthetic diagnostic check).
	dupLineSrc := "/* @ssl-disable-next-line unused_variable ;\n:DECLARE nUnused;\n"
	synthetic := []Diagnostic{{
		Range: Range{Start: Position{Line: 1, Character: 9}, End: Position{Line: 1, Character: 16}},
		Code:  CodeUnusedVariable,
	}}
	dupActions := GetCodeActions(dupLineSrc, nil, nil, nil, synthetic, synthetic[0].Range, CodeActionContext{
		Only: []string{CodeActionKindQuickFix},
	}, false)
	for _, a := range dupActions {
		if strings.Contains(a.Title, "Suppress") {
			t.Fatalf("expected no duplicate suppression action when code already listed, got: %+v", a)
		}
	}

	// internal_error must NEVER get a suppression action.
	internalDiag := []Diagnostic{{
		Range: Range{Start: Position{Line: 0, Character: 0}, End: Position{Line: 0, Character: 5}},
		Code:  CodeInternalError,
	}}
	internalActions := GetCodeActions(":DECLARE nA;\n", nil, nil, nil, internalDiag, internalDiag[0].Range, CodeActionContext{}, false)
	if len(internalActions) != 0 {
		t.Fatalf("expected no actions for internal_error, got: %+v", internalActions)
	}
}

// [spec feature.code_actions/A6]
func TestCodeActions_SourceFixAllAtomicAndExcludesNonPreferred(t *testing.T) {
	src := strings.Join([]string{
		":DECLARE bA, bB, sX, oObj, sVal;",
		"bA := .T.;",
		"bB := .F.;",
		":if bA AND bB;",
		"    sX := \"ok\";",
		":ENDIF;",
		"oObj := CreateUdObject();",
		"sVal := oObj.Prop;",
		"bA := sX = \"o\";",
		"bB := sX <> \"z\";",
		"",
	}, "\n")

	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	diags := GetDiagnostics(src, opts)

	actions := GetCodeActions(src, nil, nil, nil, diags, Range{}, CodeActionContext{
		Only: []string{CodeActionKindSourceFixAll},
	}, false)
	if len(actions) != 1 || actions[0].Kind != CodeActionKindSourceFixAll {
		t.Fatalf("expected exactly one source.fixAll action, got: %+v", actions)
	}

	updated := applyProviderEdits(t, src, actions[0].Edits)
	for _, want := range []string{":IF bA .AND. bB;", "oObj:Prop;", `sX != "z";`, `bA := sX = "o";`} {
		if !strings.Contains(updated, want) {
			t.Fatalf("expected updated text to contain %q, got:\n%s", want, updated)
		}
	}
	after := GetDiagnostics(updated, opts)
	for _, cleared := range []string{CodeKeywordUppercase, CodeBareLogicalOperator, CodeDotPropertyAccess, CodeNotPreferredOperator} {
		if hasDiagCode(after, cleared) {
			t.Fatalf("expected %s to be cleared by source.fixAll, remaining:\n%s\ndiags: %+v", cleared, updated, after)
		}
	}
	if !hasDiagCode(after, CodeEqualsVsStrictEquals) {
		t.Fatalf("expected non-preferred equals_vs_strict_equals to remain untouched by source.fixAll")
	}

	// Clean document with no safe fixes returns empty for source.fixAll.
	clean := ":DECLARE nX;\nnX := 1;\n"
	cleanDiags := GetDiagnostics(clean, opts)
	cleanActions := GetCodeActions(clean, nil, nil, nil, cleanDiags, Range{}, CodeActionContext{
		Only: []string{CodeActionKindSourceFixAll},
	}, false)
	if len(cleanActions) != 0 {
		t.Fatalf("expected no source.fixAll on clean doc, got: %+v", cleanActions)
	}
}

// [spec feature.code_actions/A6]
func TestCodeActions_SourceFixAllDropsOverlappingEdits(t *testing.T) {
	// Two synthetic preferred diagnostics pointing to the exact same token range.
	src := ":if .T.;\n:ENDIF;\n"
	diags := []Diagnostic{
		{
			Range: Range{Start: Position{Line: 0, Character: 0}, End: Position{Line: 0, Character: 3}},
			Code:  CodeKeywordUppercase,
		},
		{
			Range: Range{Start: Position{Line: 0, Character: 0}, End: Position{Line: 0, Character: 3}},
			Code:  CodeKeywordUppercase,
		},
	}
	actions := GetCodeActions(src, nil, nil, nil, diags, Range{}, CodeActionContext{
		Only: []string{CodeActionKindSourceFixAll},
	}, false)
	if len(actions) != 1 {
		t.Fatalf("expected 1 source.fixAll action, got %+v", actions)
	}
	if len(actions[0].Edits) != 1 {
		t.Fatalf("expected overlapping second edit to be dropped, got %d edits: %+v", len(actions[0].Edits), actions[0].Edits)
	}
	updated := applyProviderEdits(t, src, actions[0].Edits)
	if !strings.HasPrefix(updated, ":IF .T.;") {
		t.Fatalf("unexpected edit result: %q", updated)
	}
}

// [spec feature.code_actions/A7]
func TestCodeActions_KindFilteringAndRangeOverlap(t *testing.T) {
	src := ":DECLARE nA, nB;\n:if .T.;\n    nA := 1;\n:ENDIF;\nnB := nA <> 2;\n"
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	diags := GetDiagnostics(src, opts)

	// Request quickfix only on line 1 (`:if .T.;`) — must NOT return line 4's `<>` quickfix
	// and must NOT return source.fixAll.
	line1 := Range{Start: Position{Line: 1, Character: 0}, End: Position{Line: 1, Character: 3}}
	qfOnly := GetCodeActions(src, nil, nil, nil, diags, line1, CodeActionContext{Only: []string{CodeActionKindQuickFix}}, false)
	if len(qfOnly) == 0 {
		t.Fatalf("expected quickfix actions on line 1")
	}
	for _, a := range qfOnly {
		if a.Kind != CodeActionKindQuickFix {
			t.Fatalf("expected only quickfix kind, got %q", a.Kind)
		}
		for _, d := range a.Diagnostics {
			if d.Range.Start.Line != 1 {
				t.Fatalf("returned quickfix for non-overlapping line %d: %+v", d.Range.Start.Line, a)
			}
		}
	}

	// Prefix filter "source" matches "source.fixAll" and omits "quickfix".
	sourcePrefix := GetCodeActions(src, nil, nil, nil, diags, line1, CodeActionContext{Only: []string{"source"}}, false)
	if len(sourcePrefix) != 1 || sourcePrefix[0].Kind != CodeActionKindSourceFixAll {
		t.Fatalf("expected prefix 'source' to match only source.fixAll, got: %+v", sourcePrefix)
	}
}

// [spec feature.code_actions/A8]
func TestCodeActions_PlainSQLDataSourceSilentAndAstralOffsets(t *testing.T) {
	sqlDS := "SELECT t.ID FROM ORDERS t WHERE t.STATUS = 'OPEN'\n"
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	diags := GetDiagnostics(sqlDS, opts)
	actions := GetCodeActions(sqlDS, nil, nil, nil, diags, Range{
		Start: Position{Line: 0, Character: 0},
		End:   Position{Line: 0, Character: len(sqlDS)},
	}, CodeActionContext{}, true)
	if len(actions) != 0 {
		t.Fatalf("expected no SSL code actions for plain SQL data source, got: %+v", actions)
	}

	// Astral emoji before `<>` on the same line: provider edits must align in runes.
	src := ":DECLARE sE, bD;\nsE := \"\U0001F600\"; bD := sE <> \"x\";\n"
	sslOpts := DefaultDiagnosticOptions()
	sslOpts.IncludeInfoDiagnostics = true
	neDiag, allDiags := diagWithCode(t, src, sslOpts, CodeNotPreferredOperator)
	neActions := GetCodeActions(src, nil, nil, nil, allDiags, neDiag.Range, CodeActionContext{
		Only: []string{CodeActionKindQuickFix},
	}, false)
	fix, ok := findPreferredQuickFix(neActions)
	if !ok {
		t.Fatalf("expected preferred fix after astral emoji, got: %+v", neActions)
	}
	if fix.Edits[0].Range.End.Character-fix.Edits[0].Range.Start.Character != utf8.RuneCountInString("<>") {
		t.Fatalf("expected 2-rune edit span, got %+v", fix.Edits[0].Range)
	}
	updated := applyProviderEdits(t, src, fix.Edits)
	if !strings.Contains(updated, "sE != \"x\";") {
		t.Fatalf("astral edit misaligned:\n%s", updated)
	}
}

// [spec feature.code_actions/A9]
func TestCodeActions_UnsafeRewritesRefused(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true

	t.Run("direct_procedure_call_unknown_callee", func(t *testing.T) {
		src := ":DECLARE nX;\nnX := UnknownLocalProc(1);\n"
		diags := GetDiagnostics(src, opts)
		// Even if a direct_procedure_call diagnostic exists (or synthetic), no rewrite is offered.
		diags = append(diags, Diagnostic{
			Range: Range{Start: Position{Line: 1, Character: 6}, End: Position{Line: 1, Character: 22}},
			Code:  CodeDirectProcedureCall,
		})
		actions := GetCodeActions(src, nil, nil, nil, diags, diags[len(diags)-1].Range, CodeActionContext{
			Only: []string{CodeActionKindQuickFix},
		}, false)
		if fix, ok := findPreferredQuickFix(actions); ok {
			t.Fatalf("must NOT offer direct_procedure_call rewrite for unknown procedure, got: %+v", fix)
		}
	})

	t.Run("direct_procedure_call_inside_class_method", func(t *testing.T) {
		src := ":CLASS Demo;\n\n:PROCEDURE Run;\n    Helper();\n:ENDPROC;\n\n:PROCEDURE Helper;\n:ENDPROC;\n"
		diags := []Diagnostic{{
			Range: Range{Start: Position{Line: 3, Character: 4}, End: Position{Line: 3, Character: 10}},
			Code:  CodeDirectProcedureCall,
		}}
		actions := GetCodeActions(src, nil, nil, nil, diags, diags[0].Range, CodeActionContext{
			Only: []string{CodeActionKindQuickFix},
		}, false)
		if fix, ok := findPreferredQuickFix(actions); ok {
			t.Fatalf("must NOT rewrite direct_procedure_call to DoProc inside a :CLASS file, got: %+v", fix)
		}
	})

	t.Run("createudobject_non_array_second_arg", func(t *testing.T) {
		src := ":DECLARE aArgs, oMail;\naArgs := {};\noMail := CreateUdObject(\"Email\", aArgs);\n"
		targetDiag, allDiags := diagWithCode(t, src, opts, CodeCreateUdObjectBuiltinMisuse)
		actions := GetCodeActions(src, nil, nil, nil, allDiags, targetDiag.Range, CodeActionContext{
			Only: []string{CodeActionKindQuickFix},
		}, false)
		if fix, ok := findPreferredQuickFix(actions); ok {
			t.Fatalf("must NOT rewrite CreateUdObject with non-array-literal 2nd arg, got: %+v", fix)
		}
	})

	t.Run("direct_procedure_call_self_call_warning_refused", func(t *testing.T) {
		src := ":PROCEDURE LegacyWrap;\n:PARAMETERS x;\n:RETURN LegacyWrap(x);\n:ENDPROC;\n"
		targetDiag, allDiags := diagWithCode(t, src, opts, CodeDirectProcedureCall)
		if targetDiag.Severity != SeverityWarning {
			t.Fatalf("expected self-call to be SeverityWarning, got %d", targetDiag.Severity)
		}
		actions := GetCodeActions(src, nil, nil, nil, allDiags, targetDiag.Range, CodeActionContext{}, false)
		for _, a := range actions {
			if a.IsPreferred || a.Kind == CodeActionKindSourceFixAll {
				t.Fatalf("self-call direct_procedure_call must NEVER be preferred or in source.fixAll, got: %+v", a)
			}
		}

		// Even when ssl.diagnostics.rules upgrades direct_procedure_call to "error",
		// self-call rewrite MUST still be refused (prevents infinite recursion).
		overrideOpts := opts
		overrideOpts.RuleOverrides = map[string]string{CodeDirectProcedureCall: "error"}
		errDiag, errDiags := diagWithCode(t, src, overrideOpts, CodeDirectProcedureCall)
		if errDiag.Severity != SeverityError {
			t.Fatalf("expected overridden self-call to be SeverityError, got %d", errDiag.Severity)
		}
		overrideActions := GetCodeActions(src, nil, nil, nil, errDiags, errDiag.Range, CodeActionContext{}, false)
		for _, a := range overrideActions {
			if a.IsPreferred || a.Kind == CodeActionKindSourceFixAll {
				t.Fatalf("self-call direct_procedure_call under error override must NEVER be preferred or in source.fixAll, got: %+v", a)
			}
		}
	})

	t.Run("c_style_comment_closer_minimal_opener_not_corrupted", func(t *testing.T) {
		src := "/*/; \n:DECLARE nA;\nnA := 1;\n"
		diags := GetDiagnostics(src, opts)
		actions := GetCodeActions(src, nil, nil, nil, diags, Range{
			Start: Position{Line: 0, Character: 0},
			End:   Position{Line: 0, Character: 4},
		}, CodeActionContext{}, false)
		if fix, ok := findPreferredQuickFix(actions); ok {
			t.Fatalf("must NOT corrupt /*/; into /;, got: %+v", fix)
		}
	})

	t.Run("trailing_skip_commas_preserves_inline_comment", func(t *testing.T) {
		src := ":DECLARE sOut;\nsOut := LimsString(1, /* keep; , );\n"
		targetDiag, allDiags := diagWithCode(t, src, opts, CodeTrailingSkipCommas)
		actions := GetCodeActions(src, nil, nil, nil, allDiags, targetDiag.Range, CodeActionContext{
			Only: []string{CodeActionKindQuickFix},
		}, false)
		if fix, ok := findPreferredQuickFix(actions); ok {
			t.Fatalf("must NOT delete comment inside trailing skip-commas, got: %+v", fix)
		}
	})

	t.Run("spaced_skip_commas_preserves_inline_comment", func(t *testing.T) {
		src := ":DECLARE aList;\naList := {1, /* keep; , 3};\n"
		// Defense-in-depth: even if a spaced_skip_commas diagnostic spans an inline
		// comment, the quickfix must refuse rather than deleting the comment.
		diags := []Diagnostic{{
			Range: Range{Start: Position{Line: 1, Character: 11}, End: Position{Line: 1, Character: 23}},
			Code:  CodeSpacedSkipCommas,
		}}
		actions := GetCodeActions(src, nil, nil, nil, diags, diags[0].Range, CodeActionContext{
			Only: []string{CodeActionKindQuickFix},
		}, false)
		if fix, ok := findPreferredQuickFix(actions); ok {
			t.Fatalf("must NOT delete comment inside spaced skip-commas, got: %+v", fix)
		}
	})

	t.Run("doproc_in_class_dotted_cross_file_refused", func(t *testing.T) {
		src := ":CLASS Demo;\n:PROCEDURE Run;\n    DoProc(\"Cat.Script.Helper\");\n:ENDPROC;\n"
		diags := []Diagnostic{{
			Range: Range{Start: Position{Line: 2, Character: 4}, End: Position{Line: 2, Character: 10}},
			Code:  CodeDoProcInClass,
		}}
		actions := GetCodeActions(src, nil, nil, nil, diags, diags[0].Range, CodeActionContext{
			Only: []string{CodeActionKindQuickFix},
		}, false)
		if fix, ok := findPreferredQuickFix(actions); ok {
			t.Fatalf("must NOT rewrite dotted cross-file DoProc to Me:, got: %+v", fix)
		}
	})
}

// [spec feature.code_actions/A5]
// [spec feature.code_actions/A8]
func TestCodeActions_SuppressionMergeFormattingCRLFAndHybridDS(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true

	// 1. Merge with reason separators (`--`, `—`, `:`), trailing comma, and multi-line comment.
	mergeCases := []struct {
		name    string
		comment string
		want    string
	}{
		{"reason_double_dash", "/* @ssl-disable-next-line unused_variable -- intentional;", "/* @ssl-disable-next-line unused_variable, equals_vs_strict_equals -- intentional;"},
		{"reason_em_dash", "/* @ssl-disable-next-line unused_variable — intentional;", "/* @ssl-disable-next-line unused_variable, equals_vs_strict_equals — intentional;"},
		{"reason_colon", "/* @ssl-disable-next-line unused_variable : intentional;", "/* @ssl-disable-next-line unused_variable, equals_vs_strict_equals : intentional;"},
		{"trailing_comma", "/* @ssl-disable-next-line unused_variable, ;", "/* @ssl-disable-next-line unused_variable, equals_vs_strict_equals ;"},
		{"multiline_crlf", "/* @ssl-disable-next-line unused_variable\r\n;", "/* @ssl-disable-next-line unused_variable, equals_vs_strict_equals\r\n;"},
	}
	for _, mc := range mergeCases {
		t.Run(mc.name, func(t *testing.T) {
			src := ":DECLARE sA, bM;\nsA := \"x\";\n" + mc.comment + "\nbM := sA = \"y\";\n"
			eqDiag, allDiags := diagWithCode(t, src, opts, CodeEqualsVsStrictEquals)
			actions := GetCodeActions(src, nil, nil, nil, allDiags, eqDiag.Range, CodeActionContext{
				Only: []string{CodeActionKindQuickFix},
			}, false)
			var sup *CodeAction
			for i := range actions {
				if strings.Contains(actions[i].Title, "Suppress") {
					sup = &actions[i]
				}
			}
			if sup == nil {
				t.Fatalf("expected merge suppression action, got %+v", actions)
			}
			updated := applyProviderEdits(t, src, sup.Edits)
			if !strings.Contains(updated, mc.want) {
				t.Fatalf("got:\n%q\nwant substring:\n%q", updated, mc.want)
			}
			if hasDiagCode(GetDiagnostics(updated, opts), CodeEqualsVsStrictEquals) {
				t.Fatalf("merged suppression failed to silence diagnostic:\n%s", updated)
			}
		})
	}

	// 2. CRLF preservation on last line without trailing newline.
	crlfSrc := ":DECLARE bA;\r\nbA := .T.;\r\n:if bA;"
	kwDiag, crlfDiags := diagWithCode(t, crlfSrc, opts, CodeKeywordUppercase)
	crlfActions := GetCodeActions(crlfSrc, nil, nil, nil, crlfDiags, kwDiag.Range, CodeActionContext{
		Only: []string{CodeActionKindQuickFix},
	}, false)
	var crlfSup *CodeAction
	for i := range crlfActions {
		if strings.Contains(crlfActions[i].Title, "Suppress") {
			crlfSup = &crlfActions[i]
		}
	}
	if crlfSup == nil || !strings.HasSuffix(crlfSup.Edits[0].NewText, "\r\n") {
		t.Fatalf("expected CRLF suppression edit on last line without trailing newline, got: %+v", crlfSup)
	}

	// 3. Hybrid .ds with leading SQL /* ... */ banner: header quickfix works and no broken SSL suppression is offered.
	hybridBanner := "/* Header comment */\n:parameters sID;\nSELECT * FROM Samples WHERE ID = @sID\n"
	dsOpts := opts
	dsOpts.IsDataSourceFile = true
	hDiag, hAll := diagWithCode(t, hybridBanner, dsOpts, CodeKeywordUppercase)
	hActions := GetCodeActions(hybridBanner, nil, nil, nil, hAll, hDiag.Range, CodeActionContext{
		Only: []string{CodeActionKindQuickFix},
	}, true)
	fix, ok := findPreferredQuickFix(hActions)
	if !ok {
		t.Fatalf("expected preferred :PARAMETERS quickfix in hybrid .ds after leading SQL banner, got %+v", hActions)
	}
	for _, a := range hActions {
		if strings.Contains(a.Title, "Suppress") {
			t.Fatalf("must NOT emit broken @ssl-disable-next-line suppression in SQL-mode .ds header, got %+v", a)
		}
	}
	fixedHybrid := applyProviderEdits(t, hybridBanner, fix.Edits)
	if !strings.Contains(fixedHybrid, ":PARAMETERS sID;") {
		t.Fatalf("expected :PARAMETERS sID;, got:\n%s", fixedHybrid)
	}
	if hasDiagCode(GetDiagnostics(fixedHybrid, dsOpts), CodeKeywordUppercase) {
		t.Fatalf("keyword_uppercase persisted in hybrid .ds:\n%s", fixedHybrid)
	}

	// 4. Header-only SQL-mode .ds WITHOUT trailing newline must still fix the last/only line.
	for _, tc := range []struct {
		name string
		src  string
	}{
		{"single_line_no_nl", ":parameters sID;"},
		{"two_line_no_nl", ":DSN := \"LIMS\";\n:parameters sID;"},
		{"banner_no_nl", "/* Banner */\n:parameters sID;"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			d, all := diagWithCode(t, tc.src, dsOpts, CodeKeywordUppercase)
			acts := GetCodeActions(tc.src, nil, nil, nil, all, d.Range, CodeActionContext{}, true)
			qf, ok := findPreferredQuickFix(acts)
			if !ok {
				t.Fatalf("expected preferred :PARAMETERS quickfix for %s, got %+v", tc.name, acts)
			}
			hasFixAll := false
			for _, a := range acts {
				if a.Kind == CodeActionKindSourceFixAll {
					hasFixAll = true
				}
			}
			if !hasFixAll {
				t.Fatalf("expected source.fixAll for %s, got %+v", tc.name, acts)
			}
			fixed := applyProviderEdits(t, tc.src, qf.Edits)
			if !strings.Contains(fixed, ":PARAMETERS sID;") {
				t.Fatalf("expected :PARAMETERS sID; for %s, got:\n%s", tc.name, fixed)
			}
		})
	}

	// 5. Multi-line string literal interior diagnostic (e.g. udobject_array_in_clause on line 3)
	// must NOT emit an `@ssl-disable-next-line` suppression that would corrupt the string literal.
	multiSQL := ":DECLARE oUser, aRows;\noUser := CreateUdObject();\naRows := SQLExecute(\"SELECT ID FROM Users\nWHERE ID IN (?oUser:IDs?)\");\n"
	sqlDiag, sqlAll := diagWithCode(t, multiSQL, opts, CodeUdObjectArrayInClause)
	sqlActions := GetCodeActions(multiSQL, nil, nil, nil, sqlAll, sqlDiag.Range, CodeActionContext{
		Only: []string{CodeActionKindQuickFix},
	}, false)
	fileForm := false
	for _, a := range sqlActions {
		if strings.Contains(a.Title, "on this line") {
			t.Fatalf("must NOT inject @ssl-disable-next-line inside multi-line string literal, got: %+v", a)
		}
		fileForm = fileForm || strings.Contains(a.Title, "in this file")
	}
	// The diagnostic keeps a suppression: the form for the whole file (A5).
	if !fileForm {
		t.Fatalf("no file-wide suppression inside a multi-line string literal: %+v", sqlActions)
	}

	// 6. :REGION closer (`:endregion;`) with non-empty body (including blank lines or
	// indentation) must NOT receive an `@ssl-disable-next-line` suppression (would
	// mutate runtime GetRegion payload), while preferred `:ENDREGION` fix IS offered;
	// opening `:region` on line 0 MAY still be suppressed.
	for _, rc := range []struct {
		name string
		src  string
	}{
		{"region_closer_nonempty", ":REGION Foo;\nhello\n:endregion;\n"},
		{"region_closer_blank_line", ":REGION Foo;\nhello\n\n:endregion;\n"},
		{"region_closer_indented", ":REGION Foo;\nhello\n    :endregion;\n"},
	} {
		t.Run(rc.name, func(t *testing.T) {
			rDiag, rAll := diagWithCode(t, rc.src, opts, CodeKeywordUppercase)
			rActs := GetCodeActions(rc.src, nil, nil, nil, rAll, rDiag.Range, CodeActionContext{
				Only: []string{CodeActionKindQuickFix},
			}, false)
			if _, ok := findPreferredQuickFix(rActs); !ok {
				t.Fatalf("%s: expected preferred :ENDREGION quickfix, got %+v", rc.name, rActs)
			}
			for _, a := range rActs {
				if strings.Contains(a.Title, "on this line") {
					t.Fatalf("%s: must NOT inject suppression inside :REGION body before :endregion;, got %+v", rc.name, a)
				}
			}
		})
	}
	openRegion := ":region Foo;\nhello\n:ENDREGION;\n"
	openDiag, openAll := diagWithCode(t, openRegion, opts, CodeKeywordUppercase)
	openActs := GetCodeActions(openRegion, nil, nil, nil, openAll, openDiag.Range, CodeActionContext{
		Only: []string{CodeActionKindQuickFix},
	}, false)
	hasOpenSup := false
	for _, a := range openActs {
		if strings.Contains(a.Title, "Suppress") {
			hasOpenSup = true
		}
	}
	if !hasOpenSup {
		t.Fatalf("opening :region line 0 should still allow suppression, got %+v", openActs)
	}
}

// TestCodeActions_NegativeSafety_NeverEditsCommentsSQLStringsCodeBlocksOrRegions
// verifies that quickfix and source.fixAll never modify SSL comments, SQL strings
// (double-quoted, single-quoted, or bracket-delimited, single- or multi-line),
// :REGION raw payloads, {|...|...} codeblock literals, identifier/member slots
// named And/Or/Not, or plain/hybrid .ds SQL bodies — both when those regions
// appear alone and alongside a real fixable SSL diagnostic in the same file.
// [spec feature.code_actions/A8] [spec feature.code_actions/A9]
func TestCodeActions_NegativeSafety_NeverEditsCommentsSQLStringsCodeBlocksOrRegions(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IncludeInfoDiagnostics = true
	dsOpts := opts
	dsOpts.IsDataSourceFile = true

	fullRange := func(src string) Range {
		lines := strings.Split(src, "\n")
		return Range{
			Start: Position{Line: 0, Character: 0},
			End:   Position{Line: len(lines), Character: 0},
		}
	}

	assertNoPreferredFixes := func(t *testing.T, src string, o DiagnosticOptions) {
		t.Helper()
		diags := GetDiagnostics(src, o)
		acts := GetCodeActions(src, nil, nil, nil, diags, fullRange(src), CodeActionContext{}, o.IsDataSourceFile)
		for _, a := range acts {
			if a.IsPreferred || a.Kind == CodeActionKindSourceFixAll {
				t.Fatalf("unexpected auto-fix action %q (kind=%s) on protected code:\n%s\nedits: %+v", a.Title, a.Kind, src, a.Edits)
			}
		}
	}

	// An inline-code body is text the code reads: GetInlineCode returns
	// it, and a data source's builder takes a `:PARAMETERS` there for its
	// own (the SSL runner: RunDS gives 1, then "Expected ;, found :=" once
	// the body's `:parameters` is made upper case).
	t.Run("inline_code_bodies", func(t *testing.T) {
		assertNoPreferredFixes(t, ":DECLARE s, x;\n:BEGININLINECODE Snip;\n:if x == 1 AND x;\n:endif;\n:ENDINLINECODE;\ns := GetInlineCode(\"Snip\");\n:RETURN s;\n", opts)
		assertNoPreferredFixes(t, ":BEGININLINECODE I;\n:parameters w := 9;\n:ENDINLINECODE;\n:PARAMETERS nA := 1;\n:RETURN nA;\n", dsOpts)
	})

	t.Run("comments_with_ssl_like_keywords_and_operators", func(t *testing.T) {
		src := strings.Join([]string{
			":PROCEDURE CheckComments;",
			"/* :if a AND b OR NOT c <> d # e :ENDFOR oObj.Prop Email() CreateUdObject(\"Email\") ;",
			"/* multi-line comment:",
			"   SELECT * FROM ORDERS WHERE STATUS <> 'X' AND ACTIVE = 1 OR NOT DELETED = 1",
			"   oObj.Prop := Email() ;",
			":DECLARE nCount;",
			"nCount := 1;",
			":RETURN nCount;",
			":ENDPROC;",
			"",
		}, "\n")
		assertNoPreferredFixes(t, src, opts)
	})

	t.Run("sql_strings_all_three_quote_styles_and_multiline", func(t *testing.T) {
		src := strings.Join([]string{
			":PROCEDURE RunQueries;",
			":DECLARE sSql1, sSql2, sSql3, sMulti, aRows;",
			"sSql1 := \"SELECT t.ID, t.NAME FROM SAMPLES t WHERE t.STATUS <> 'X' AND t.ACTIVE = 1 OR NOT t.FLAG = 0\";",
			"sSql2 := 'SELECT o.ID FROM ORDERS o WHERE o.CODE <> \"A\" AND o.QTY # 0 AND Email() = 1';",
			"sSql3 := [SELECT a.ID FROM ASSAYS a WHERE a.KIND <> 'B' AND (:if 1 OR NOT 0) :ENDFOR];",
			"sMulti := \"SELECT t.ID",
			"FROM SAMPLES t",
			"WHERE t.STATUS <> 'X'",
			"  AND t.ACTIVE = 1",
			"  OR NOT t.FLAG = 0\";",
			"aRows := SQLExecute(sSql1);",
			":RETURN aRows;",
			":ENDPROC;",
			"",
		}, "\n")
		assertNoPreferredFixes(t, src, opts)
	})

	t.Run("region_raw_sql_and_html_payloads_plus_codeblock_literals", func(t *testing.T) {
		src := strings.Join([]string{
			":REGION SqlTemplate;",
			"SELECT t.SAMPLEID, t.STATUS",
			"FROM SAMPLES t",
			"WHERE t.STATUS <> 'CANCELLED'",
			"  AND t.ACTIVE = 1",
			"  OR NOT t.ARCHIVED = 1",
			":ENDREGION;",
			":REGION HtmlSnippet;",
			"<div onclick=\"if (a != null && b != null) obj.Prop();\">AND OR NOT</div>",
			":ENDREGION;",
			":PROCEDURE RunTemplate;",
			":DECLARE sSql, bBlock;",
			"sSql := GetRegion(\"SqlTemplate\");",
			"bBlock := {|a, b| a <> b AND oObj.Prop};",
			":RETURN sSql;",
			":ENDPROC;",
			"",
		}, "\n")
		assertNoPreferredFixes(t, src, opts)
	})

	t.Run("object_members_and_identifiers_named_And_Or_Not_untouched", func(t *testing.T) {
		src := strings.Join([]string{
			":PROCEDURE CallProxy;",
			":DECLARE oProxy, sVal;",
			"oProxy := CreateUdObject();",
			"sVal := oProxy:And;",
			"sVal := oProxy:Or;",
			"sVal := oProxy:Not;",
			":RETURN sVal;",
			":ENDPROC;",
			"",
		}, "\n")
		assertNoPreferredFixes(t, src, opts)
	})

	t.Run("plain_sql_datasource_untouched", func(t *testing.T) {
		src := strings.Join([]string{
			"/* SQL data source query */",
			"SELECT t.SAMPLEID, t.STATUS",
			"FROM SAMPLES t",
			"WHERE t.STATUS <> 'X'",
			"  AND t.ACTIVE = 1",
			"  OR NOT t.FLAG = 0",
			"-- comment with :if AND oObj.Prop Email()",
			"",
		}, "\n")
		assertNoPreferredFixes(t, src, dsOpts)
	})

	t.Run("fixAll_in_mixed_script_fixes_only_real_ssl_and_preserves_comments_sql_regions_and_codeblocks_byte_for_byte", func(t *testing.T) {
		commentLine := "/* keep :if a AND b <> c oObj.Prop Email() ;"
		sqlLine := "sSql := \"SELECT t.ID FROM SAMPLES t WHERE t.STATUS <> 'X' AND t.ACTIVE = 1 OR NOT t.FLAG = 0\";"
		regionBlock := ":REGION QuerySql;\nSELECT t.ID FROM SAMPLES t WHERE t.STATUS <> 'X' AND t.ACTIVE = 1 OR NOT t.FLAG = 0\n:ENDREGION;"
		codeBlockLine := "bEval := {|x| x <> 0 AND obj.Prop};"
		src := strings.Join([]string{
			regionBlock,
			":PROCEDURE MixedSafety;",
			commentLine,
			":DECLARE bOk, sSql, bEval;",
			"bOk := .T.;",
			sqlLine,
			codeBlockLine,
			":if bOk AND .T.;",
			":ENDIF;",
			":RETURN sSql;",
			":ENDPROC;",
			"",
		}, "\n")

		diags := GetDiagnostics(src, opts)
		acts := GetCodeActions(src, nil, nil, nil, diags, fullRange(src), CodeActionContext{
			Only: []string{CodeActionKindSourceFixAll},
		}, false)
		var fixAll *CodeAction
		for i := range acts {
			if acts[i].Kind == CodeActionKindSourceFixAll {
				fixAll = &acts[i]
				break
			}
		}
		if fixAll == nil {
			t.Fatalf("expected source.fixAll for real :if / AND line, got none (diags=%+v)", diags)
		}
		fixed := applyProviderEdits(t, src, fixAll.Edits)
		if !strings.Contains(fixed, ":IF bOk .AND. .T.;") {
			t.Fatalf("expected real SSL line to be fixed to ':IF bOk .AND. .T.;', got:\n%s", fixed)
		}
		for label, want := range map[string]string{
			"SSL comment":       commentLine,
			"SQL string":        sqlLine,
			"REGION SQL body":   regionBlock,
			"codeblock literal": codeBlockLine,
		} {
			if !strings.Contains(fixed, want) {
				t.Fatalf("source.fixAll modified protected %s!\nwant substring:\n%s\ngot:\n%s", label, want, fixed)
			}
		}
	})

	t.Run("hybrid_ds_fixAll_fixes_header_only_and_preserves_sql_body_byte_for_byte", func(t *testing.T) {
		sqlBody := strings.Join([]string{
			"SELECT t.SAMPLEID, t.STATUS",
			"FROM SAMPLES t",
			"WHERE t.SAMPLEID = ?sID?",
			"  AND t.STATUS <> 'X'",
			"  OR NOT t.ACTIVE = 0",
			"-- :if AND oObj.Prop Email()",
			"",
		}, "\n")
		src := ":parameters sID;\n" + sqlBody
		diags := GetDiagnostics(src, dsOpts)
		acts := GetCodeActions(src, nil, nil, nil, diags, fullRange(src), CodeActionContext{
			Only: []string{CodeActionKindSourceFixAll},
		}, true)
		var fixAll *CodeAction
		for i := range acts {
			if acts[i].Kind == CodeActionKindSourceFixAll {
				fixAll = &acts[i]
				break
			}
		}
		if fixAll == nil {
			t.Fatalf("expected source.fixAll for hybrid .ds header, got none (diags=%+v)", diags)
		}
		fixed := applyProviderEdits(t, src, fixAll.Edits)
		want := ":PARAMETERS sID;\n" + sqlBody
		if fixed != want {
			t.Fatalf("hybrid .ds source.fixAll touched SQL body!\nwant:\n%s\ngot:\n%s", want, fixed)
		}
	})
}

// [spec diag.bare_logical_operator] [spec feature.code_actions] — after a
// member written with a dot, a bare AND or OR is the operator misspelt and
// the bracket after it a string, as after any operand: one Fix All gives
// `o:p .AND. [x AND y] == s`, the string as written (the SSL runner: .T.;
// with the string rewritten, .F.), and `AND (b)` is no call of AND.
func TestCodeActions_ABareOperatorAfterADottedMember(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	for src, want := range map[string]string{
		":DECLARE x, o, s;\ns := \"x AND y\";\nx := o.p AND [x AND y] == s;\n": "x := o:p .AND. [x AND y] == s;",
		":DECLARE x, o, s;\nx := o.p AND [a;b] == s;\n":                        "x := o:p .AND. [a;b] == s;",
		":DECLARE x, o, s;\nx := o.p OR [0] == s;\n":                           "x := o:p .OR. [0] == s;",
		":DECLARE x, o, b;\nx := o.p AND (b);\n":                               "x := o:p .AND. (b);",
	} {
		diags := GetDiagnostics(src, opts)
		if hasDiagCode(diags, CodeUnclosedDelimiter) || hasDiagCode(diags, CodeDirectProcedureCall) {
			t.Errorf("%q: unclosed_delimiter %+v", src, diags)
		}
		actions := GetCodeActions(src, nil, nil, nil, diags, Range{}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
		if len(actions) != 1 {
			t.Fatalf("%q: %+v, want one Fix All", src, actions)
		}
		if got := applyProviderEdits(t, src, actions[0].Edits); !strings.Contains(got, want) {
			t.Errorf("%q: Fix All gave\n%s\nwant %q", src, got, want)
		}
	}
}

// [spec diag.dot_property_access] [spec diag.unexpected_token] — a dotted
// chain continued on the next line is property access at each dot, so one
// Fix All gives `o:p⏎:q` (the SSL runner: 5); `.AND` with no closing dot
// before an operand is the operator misspelt, with no fix that writes
// `:AND` ("Unexpected character '.'" in the runner either way).
func TestCodeActions_DotsAcrossLinesAndAnUnclosedWordOperator(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	for _, src := range []string{":DECLARE x, o;\nx := o.p\n.q;\n", ":DECLARE x, o;\nx := o.p /* c;\n.q;\n", ":DECLARE x, o;\nx := o\n.p\n.q;\n"} {
		diags := GetDiagnostics(src, opts)
		actions := GetCodeActions(src, nil, nil, nil, diags, Range{}, CodeActionContext{Only: []string{CodeActionKindSourceFixAll}}, false)
		if len(actions) != 1 {
			t.Fatalf("%q: %+v, want one Fix All", src, actions)
		}
		if after := GetDiagnostics(applyProviderEdits(t, src, actions[0].Edits), opts); len(after) != 0 {
			t.Errorf("%q: after one Fix All %+v", src, after)
		}
	}
	for _, src := range []string{":DECLARE x, b;\nx := b .AND b;\n", ":DECLARE x, b;\nx := b.AND .T.;\n", ":DECLARE x, o, b;\nx := o:p.AND b;\n"} {
		diags := GetDiagnostics(src, opts)
		if !hasDiagCode(diags, CodeUnexpectedToken) || hasDiagCode(diags, CodeDotPropertyAccess) {
			t.Errorf("%q: %+v, want unexpected_token alone", src, diags)
		}
		for _, a := range GetCodeActions(src, nil, nil, nil, diags, Range{}, CodeActionContext{}, false) {
			if a.IsPreferred || a.Kind == CodeActionKindSourceFixAll {
				t.Errorf("%q: fix %q", src, a.Title)
			}
		}
	}
}

// [spec feature.code_actions] — after `.OR.` written against `.NOT.`
// (`o.b.OR..NOT.b`) the dots run together; a fix that writes `.NOT.`
// leaves `..` standing, so none is offered there. `o.b.NOT.b` keeps its.
func TestCodeActions_NoOperatorFixAfterARunOfDots(t *testing.T) {
	fixes := func(src string) []string {
		diags := GetDiagnostics(src, DefaultDiagnosticOptions())
		var titles []string
		for _, a := range GetCodeActions(src, nil, nil, nil, diags, Range{End: Position{Line: 3}}, CodeActionContext{}, false) {
			if strings.HasPrefix(a.Title, "Replace 'NOT.'") {
				titles = append(titles, a.Title)
			}
		}
		return titles
	}
	if got := fixes(":DECLARE x, o, b;\nx := o.b.OR..NOT.b;\n"); len(got) != 0 {
		t.Errorf("after '..': %v", got)
	}
	if got := fixes(":DECLARE x, o, b;\nx := o:b .OR. NOT.b;\n"); len(got) != 1 {
		t.Errorf("after a spaced operator: %v, want the fix", got)
	}
}
