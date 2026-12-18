package providers

import (
	"strconv"
	"strings"
	"testing"
)

func assignmentInConditionAt(script string) []string {
	var got []string
	for _, d := range GetDiagnostics(script, DefaultDiagnosticOptions()) {
		if d.Code == CodeAssignmentInCondition {
			got = append(got, strings.TrimSpace(strings.Split(script, "\n")[d.Range.Start.Line])+" @"+strconv.Itoa(d.Range.Start.Character))
		}
	}
	return got
}

// [spec diag.assignment_in_condition] A condition that is missing its `;`
// runs, as text, to the `;` of the next statement. That statement's `:=` is
// not in the condition: unexpected_token reports the missing `;`, once, and
// this rule says nothing more (QA round before v0.36).
func TestAssignmentInCondition_MissingSemicolonIsOneProblem(t *testing.T) {
	wrap := func(body string) string {
		return ":PROCEDURE Demo;\n:PARAMETERS nX;\n:DECLARE nY, i;\n" + body + "\n:RETURN nY;\n:ENDPROC;\n"
	}
	for _, body := range []string{
		":IF nX > 1\n\tnY := 2;\n:ENDIF;",
		":IF nX > 1\r\n\tnY := 2;\r\n:ENDIF;",
		":WHILE nX > 1\n\tnY := 2;\n\tnX -= 1;\n:ENDWHILE;",
		":BEGINCASE;\n:CASE nX > 1\n\tnY := 2;\n\t:EXITCASE;\n:OTHERWISE;\n\tnY := 1;\n\t:EXITCASE;\n:ENDCASE;",
		":IF nX > 1\n\t:FOR i := 1 :TO 3;\n\t\tnY += i;\n\t:NEXT;\n:ENDIF;",
		":IF nX > 1 nY := 2;\n:ENDIF;",
		":IF Len(\"\U0001F9EA\") > nX\n\tnY := 2;\n:ENDIF;",
	} {
		script := wrap(body)
		if got := assignmentInConditionAt(script); len(got) != 0 {
			t.Errorf("%q: assignment_in_condition at %v, want none", body, got)
		}
		unexpected := 0
		for _, d := range GetDiagnostics(script, DefaultDiagnosticOptions()) {
			if d.Code == CodeUnexpectedToken {
				unexpected++
			}
		}
		if unexpected != 1 {
			t.Errorf("%q: %d unexpected_token findings, want the one for the missing ';'", body, unexpected)
		}
	}

	// An assignment that is in the condition is still reported, with or
	// without the `;`, and the next statement's is not.
	for body, want := range map[string]string{
		":IF nX := 1\n\tnY := 2;\n:ENDIF;":       ":IF nX := 1 @7",
		":IF nX := 1;\n\tnY := 2;\n:ENDIF;":      ":IF nX := 1; @7",
		":WHILE nX := 1\n\tnY := 2;\n:ENDWHILE;": ":WHILE nX := 1 @10",
		// A mistake another rule reports does not end the condition.
		":IF nX > 1 AND nY := 2;\n:ENDIF;":        ":IF nX > 1 AND nY := 2; @18",
		":IF nX.Size > 1 .AND. nY := 2;\n:ENDIF;": ":IF nX.Size > 1 .AND. nY := 2; @25",
		":IF nX === 1 .AND. nY := 2;\n:ENDIF;":    ":IF nX === 1 .AND. nY := 2; @22",
	} {
		got := assignmentInConditionAt(wrap(body))
		if len(got) != 1 || got[0] != want {
			t.Errorf("%q: got %v, want [%s]", body, got, want)
		}
	}
}
