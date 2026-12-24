package providers

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// sqlConnectionFunctions are the SQL functions that take a connection name
// before the values of the statement, where an array of values is easily
// written one argument too early: GetDataSet does take them second.
var sqlConnectionFunctions = map[string]bool{
	"runsql": true, "lselect": true, "lselect1": true, "lselectc": true, "lsearch": true,
	"getdatasetex": true, "getnetdataset": true, "getdatasetxmlfromselect": true, "sqlexecute": true,
}

// checkSQLValuesMisplaced flags an array literal in an argument of a SQL
// function that takes a string or a boolean, or in the field list no
// function reads (diag.sql_values_misplaced, issue #402). Each raises when
// the call runs. Only a literal is judged: what a variable holds is not
// known here.
func checkSQLValuesMisplaced(tokens []lexer.Token, calls []parser.CallSite) []Diagnostic {
	var diagnostics []Diagnostic
	for _, call := range calls {
		lower := strings.ToLower(call.Name)
		if call.Qualified() || !sqlConnectionFunctions[lower] {
			continue
		}
		if call.Call != nil && IsDotGluedName(tokens, call.Call.Start) {
			continue
		}
		sig, known := constants.SSLFunctionSignatures[lower]
		if !known {
			continue
		}
		for i, arg := range call.Args {
			if i >= len(sig.Parameters) {
				break
			}
			if a := stripGroups(arg); a == nil || a.Kind != parser.ExprArrayLiteral {
				continue
			}
			param := sig.Parameters[i]
			var why string
			switch {
			case param.Name == "aFieldList":
				why = "is not implemented: any array there raises when the call runs"
			case param.Type == "string" || param.Type == "boolean":
				why = fmt.Sprintf("is a %s: an array there raises when the call runs", param.Type)
			default:
				continue
			}
			r, ok := exprRange(tokens, arg)
			if !ok {
				continue
			}
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    r,
				Message:  fmt.Sprintf("Argument %d of '%s' (%s) %s. %s", i+1, sig.Name, param.Name, why, sqlValuesPlace(sig)),
				Code:     CodeSQLValuesMisplaced,
			})
		}
	}
	return diagnostics
}

// sqlValuesPlace says where a SQL function takes the values of its `?`
// placeholders.
func sqlValuesPlace(sig constants.FunctionSignature) string {
	var call strings.Builder
	call.WriteString(sig.Name + "(sSQL")
	for i, param := range sig.Parameters[1:] {
		call.WriteString(",")
		if param.Name == "aValues" || param.Name == "aArrayOfValues" {
			return fmt.Sprintf("The values for '?' are argument %d: %s {...})", i+2, call.String())
		}
		if param.Type == "any" {
			call.WriteString(" " + param.Name)
		}
	}
	return fmt.Sprintf("'%s' takes no positional values: name a variable in the SQL (?sName?), or call a function that takes them (RunSQL, LSelect1)", sig.Name)
}
