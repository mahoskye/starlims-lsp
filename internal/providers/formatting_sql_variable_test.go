package providers

import (
	"strings"
	"testing"
)

const heldQuery = `"select ordno, custid, logdate, status from orders where status = ?sStatus? order by logdate desc"`

// heldQueryLaidOut is how the query reads once the SQL formatter has laid
// it out.
const heldQueryLaidOut = "SELECT ordno, custid, logdate, status\n"

// [spec feature.formatting/A21] By default a query held in a variable is
// laid out when the code shows it is one: the variable is declared in the
// procedure, gets one string literal once, and is then only ever the SQL
// argument of a SQL function.
func TestFormatDocument_QueryInAVariableIsFollowedToItsSQLFunction(t *testing.T) {
	for _, tc := range []struct{ name, in string }{
		{"in a procedure",
			":PROCEDURE Load;\n:PARAMETERS sStatus;\n:DECLARE sSQL, aRows;\nsSQL := " + heldQuery + ";\naRows := SQLExecute(sSQL);\n:RETURN aRows;\n:ENDPROC;\n"},
		{"at the top of a script",
			":PARAMETERS sStatus;\n:DECLARE sSQL;\nsSQL := " + heldQuery + ";\n:RETURN SQLExecute(sSQL, \"orders\");\n"},
		{"used by two SQL functions",
			":PROCEDURE Load;\n:PARAMETERS sStatus;\n:DECLARE sSQL, aRows, oData;\nsSQL := " + heldQuery + ";\naRows := SQLExecute(sSQL);\noData := GetDataSet( sSQL , \"orders\");\n:RETURN aRows;\n:ENDPROC;\n"},
		{"written in another letter case",
			":PROCEDURE Load;\n:PARAMETERS sStatus;\n:DECLARE sSQL, aRows;\nsSql := " + heldQuery + ";\naRows := sqlexecute(SSQL);\n:RETURN aRows;\n:ENDPROC;\n"},
		{"with the same name in another procedure, which declares its own",
			":PROCEDURE Load;\n:PARAMETERS sStatus;\n:DECLARE sSQL, aRows;\nsSQL := " + heldQuery + ";\naRows := SQLExecute(sSQL);\n:RETURN aRows;\n:ENDPROC;\n\n" +
				":PROCEDURE Other;\n:DECLARE sSQL;\nsSQL := \"x\";\n:RETURN sSQL;\n:ENDPROC;\n"},
		{"with CR LF",
			":PROCEDURE Load;\r\n:PARAMETERS sStatus;\r\n:DECLARE sSQL, aRows;\r\nsSQL := " + heldQuery + ";\r\naRows := SQLExecute(sSQL);\r\n:RETURN aRows;\r\n:ENDPROC;\r\n"},
		{"in a class method",
			":CLASS Orders;\n:PROCEDURE Load;\n:PARAMETERS sStatus;\n:DECLARE sSQL, aRows;\nsSQL := " + heldQuery + ";\naRows := SQLExecute(sSQL);\n:RETURN aRows;\n:ENDPROC;\n"},
		{"over two lines, and short",
			":PROCEDURE Load;\n:DECLARE sSQL;\nsSQL := \"select ordno, custid, logdate, status\nfrom orders\";\n:RETURN SQLExecute(sSQL);\n:ENDPROC;\n"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			out := formatsStable(t, tc.in, DefaultFormattingOptions())
			if !strings.Contains(out, ":= \"\n") || !strings.Contains(out, heldQueryLaidOut) {
				t.Errorf("the query was not laid out:\n%s", out)
			}
			rangeOnEachLineChangesNothing(t, out, DefaultFormattingOptions())
		})
	}
}

// [spec feature.formatting/A21] Anything else the variable is, gets or is
// used for leaves the string as written: it is then not known to be only a
// query. formatting A17 stands for every such string.
func TestFormatDocument_QueryInAVariableIsLeftAloneWhenInDoubt(t *testing.T) {
	proc := func(declare, body string) string {
		return ":PROCEDURE Load;\n\t:PARAMETERS sStatus;\n\t:DECLARE " + declare + ";\n\n" + body + ":ENDPROC;\n"
	}
	assign := "\tsSQL := " + heldQuery + ";\n"
	use := "\taRows := SQLExecute(sSQL);\n"
	for _, tc := range []struct{ name, in string }{
		{"never passed to a SQL function", proc("sSQL", assign+"\tInfoMes(sSQL);\n")},
		{"assigned twice", proc("sSQL, aRows", assign+use+"\tsSQL := \"select 1\";\n"+use)},
		{"assigned once and added to", proc("sSQL, aRows", assign+"\tsSQL += \" and 1 = 1\";\n"+use)},
		{"also shown", proc("sSQL, aRows", assign+use+"\tInfoMes(sSQL);\n")},
		{"also returned", proc("sSQL, aRows", assign+use+"\t:RETURN sSQL;\n")},
		{"also tested", proc("sSQL, aRows", assign+"\t:IF !Empty(sSQL);\n\t"+use+"\t:ENDIF;\n")},
		{"joined to more text where it is used", proc("sSQL, aRows", assign+"\taRows := SQLExecute(sSQL + \" and 1 = 1\");\n")},
		{"the second argument of the SQL function", proc("sSQL, aRows", assign+"\taRows := SQLExecute(\"select 1\", sSQL);\n")},
		{"an argument of a call inside the SQL function's", proc("sSQL, aRows", assign+"\taRows := SQLExecute(Upper(sSQL));\n")},
		{"passed to a method of that name", proc("sSQL, aRows, oDb", assign+"\taRows := oDb:SQLExecute(sSQL);\n")},
		{"built from a literal and more", proc("sSQL, aRows", "\tsSQL := "+heldQuery+" + \"\";\n"+use)},
		{"not declared in the procedure", proc("aRows", assign+use)},
		{"a parameter", ":PROCEDURE Load;\n\t:PARAMETERS sStatus, sSQL;\n\t:DECLARE aRows;\n\n" + assign + use + ":ENDPROC;\n"},
		{"public", ":PROCEDURE Load;\n\t:PARAMETERS sStatus;\n\t:DECLARE aRows, sSQL;\n\t:PUBLIC sSQL;\n\n" + assign + use + ":ENDPROC;\n"},
		{"named in a code block", proc("sSQL, aRows, bCode", assign+use+"\tbCode := {|| sSQL};\n")},
		{"named in another string", proc("sSQL, aRows", assign+use+"\taRows := SQLExecute(\"select 1 from t where a = ?sSQL?\");\n")},
		{"read by another procedure that does not declare it",
			proc("sSQL, aRows", assign+use) + "\n:PROCEDURE Other;\n\tInfoMes(sSQL);\n:ENDPROC;\n"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			out := formatsStable(t, tc.in, DefaultFormattingOptions())
			if !strings.Contains(out, heldQuery) {
				t.Errorf("the string was changed:\n%s", out)
			}
		})
	}
}

// [spec feature.formatting/A21] A query that fits its line stays as it is,
// as it does where a SQL function takes it.
func TestFormatDocument_ShortQueryInAVariableIsLeftAsWritten(t *testing.T) {
	in := ":PROCEDURE Load;\n\t:DECLARE sSQL;\n\n\tsSQL := \"select ordno from orders\";\n\n\t:RETURN SQLExecute(sSQL);\n:ENDPROC;\n"
	if out := formatsStable(t, in, DefaultFormattingOptions()); out != in {
		t.Errorf("got:\n%s\nwant it unchanged", out)
	}
}

// [spec feature.formatting/A21] Format Selection on the assignment alone
// lays the query out as Format Document does: what the variable is used
// for is read from the whole document.
func TestFormatDocumentRange_QueryInAVariableIsFollowed(t *testing.T) {
	doc := ":PROCEDURE Load;\n\t:PARAMETERS sStatus;\n\t:DECLARE sSQL, sNote, aRows;\n\n\tsNote := " + heldQuery + ";\n\tsSQL := " + heldQuery + ";\n\taRows := SQLExecute(sSQL);\n\tInfoMes(sNote);\n\n\t:RETURN aRows;\n:ENDPROC;\n"
	full := formatsStable(t, doc, DefaultFormattingOptions())
	if strings.Count(full, heldQueryLaidOut) != 1 || !strings.Contains(full, "sNote := "+heldQuery) {
		t.Fatalf("a full format lays out the query that is used as one, and only that:\n%s", full)
	}
	if got := applyRange(t, doc, 5, 5, DefaultFormattingOptions()); got != full {
		t.Errorf("a range on the assignment:\n%s\nwant what a full format gives:\n%s", got, full)
	}
	if got := applyRange(t, doc, 4, 4, DefaultFormattingOptions()); got != doc {
		t.Errorf("a range on the other string's line changed it:\n%s", got)
	}
	if got := applyRange(t, doc, 4, 7, DefaultFormattingOptions()); got != full {
		t.Errorf("a range on both lines:\n%s\nwant what a full format gives:\n%s", got, full)
	}
}
