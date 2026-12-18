package providers

import (
	"strings"
	"testing"
)

// sqlCased formats one query passed to SQLExecute and returns the result.
func sqlCased(t *testing.T, query string, opts FormattingOptions) string {
	t.Helper()
	return formatsStable(t, ":PROCEDURE Load;\n\t:DECLARE aRows;\n\n\taRows := SQLExecute(\""+query+"\");\n\n\t:RETURN aRows;\n:ENDPROC;\n", opts)
}

// [spec fmt.sql_in_strings] A column, alias or table spelled like a SQL
// word is a name: with identifierCase preserve it keeps the casing it was
// written in. The words used to be upper-cased wherever they stood.
func TestSQLFormatting_NamesSpelledLikeSQLWordsKeepCasing(t *testing.T) {
	for _, tc := range []struct {
		name, query string
		want        []string
	}{
		{"columns in every clause",
			"select Count, Year, Level, Month, Key, First, Date from Summary where Year = 2026 and Level > 1 and Count < 5 group by Count, Year, Level order by Year desc, Count",
			[]string{"SELECT Count, Year, Level, Month, Key, First, Date\n", "WHERE Year = 2026\n", "AND Level > 1\n", "AND Count < 5\n", "GROUP BY Count, Year, Level\n", "ORDER BY Year DESC, Count\n"}},
		{"a column and a call of the same word",
			"select Count, count(*), Year, year(LogDate), Max from Summary where Count > 0 group by Count, Year, year(LogDate), Max having count(*) > 1",
			[]string{"SELECT Count, COUNT(*), Year, YEAR(LogDate), Max\n", "GROUP BY Count, Year, YEAR(LogDate), Max\n", "HAVING COUNT(*) > 1\n"}},
		{"aliases without AS",
			"select sum(qty) Count, max(lvl) Level, min(x) as First, o.amount Year from orders o where o.status = 'A' and o.amount > 100 and o.qty < 5000",
			[]string{"SELECT SUM(qty) Count, MAX(lvl) Level, MIN(x) AS First, o.amount Year\n"}},
		{"an INSERT's column list",
			"insert into Summary (Year, Level, Count, Key, Date, First, Last) values (?nYear?, ?nLevel?, 0, ?sKey?, sysdate, 1, 2)",
			[]string{"Year, Level, Count, Key, Date, First, Last\n", "?nYear?, ?nLevel?, 0, ?sKey?, SYSDATE, 1, 2\n"}},
		{"an UPDATE's assignments",
			"update Summary set Level = 2, Count = Count + 1, Key = ?sKey?, Date = sysdate where Year = 2026 and Month in (1, 2, 3) and Level is not null",
			[]string{"Level = 2,\n", "Count = Count + 1,\n", "Key = ?sKey?,\n", "Date = SYSDATE\n", "WHERE Year = 2026\n", "AND Month IN (1, 2, 3)\n", "AND Level IS NOT NULL\n"}},
		{"either side of a comparison, and in a calculation",
			"select ordno from Summary where 2026 = Year and Range > Limit and Offset = Sequence and Count + 1 < Level * 2 and Date between ?dFrom? and ?dTo?",
			[]string{"WHERE 2026 = Year\n", "AND Range > Limit\n", "AND Offset = Sequence\n", "AND Count + 1 < Level * 2\n", "AND Date BETWEEN ?dFrom? AND ?dTo?\n"}},
		{"a table",
			"select s.ordno, s.status, s.logdate, s.custid from Sequence s inner join Level on Level.id = s.id where s.status = 'A'",
			[]string{"FROM Sequence s\n", "INNER JOIN Level\n"}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			out := sqlCased(t, tc.query, DefaultFormattingOptions())
			for _, want := range tc.want {
				if !strings.Contains(out, want) {
					t.Errorf("want %q in:\n%s", want, out)
				}
			}
		})
	}
}

// [spec fmt.sql_in_strings] The same words used as a keyword, a type, a
// date part or a function that is called are cased by keywordCase, as they
// were.
func TestSQLFormatting_SQLWordsUsedAsKeywordsAreStillCased(t *testing.T) {
	for _, tc := range []struct {
		name, query string
		want        []string
	}{
		{"calls, types, date parts and literals",
			"select count(*) as Total, year(LogDate) as LogYear, dateadd(day, 1, LogDate), cast(x as date), convert(date, LogDate), datediff(month, a, b) from Log where LogDate > date '2026-01-01' and LogDate < sysdate - interval '1' year and rownum <= 5 order by LogDate nulls first",
			[]string{"COUNT(*) AS Total", "YEAR(LogDate) AS LogYear", "DATEADD(DAY, 1, LogDate)", "CAST(x AS DATE)", "CONVERT(DATE,", "DATEDIFF(MONTH, a, b)",
				"DATE '2026-01-01'", "SYSDATE - INTERVAL '1' YEAR", "ROWNUM <= 5", "NULLS FIRST"}},
		{"a hierarchical query",
			"select level, empid, connect_by_root empid from emp start with mgr is null connect by prior empid = mgr and level <= 5 order siblings by empid",
			[]string{"SELECT LEVEL, empid, CONNECT_BY_ROOT empid\n", "START WITH mgr IS NULL\n", "CONNECT BY PRIOR empid = mgr\n", "AND LEVEL <= 5\n"}},
		{"row limits and KEEP",
			"select ordno, max(logdate) keep (dense_rank first order by logdate) from orders group by ordno order by ordno offset 5 rows fetch next 10 rows only",
			[]string{"KEEP (DENSE_RANK FIRST ORDER BY logdate)", "OFFSET 5 ROWS FETCH NEXT 10 ROWS ONLY"}},
		{"a window frame",
			"select s.yr, sum(s.cnt) over (partition by s.lvl order by s.yr rows between unbounded preceding and current row) from summary s where s.yr > 2000",
			[]string{"PARTITION BY s.lvl", "ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW"}},
		{"a table definition",
			"create table summary (id int primary key, d date, n number(10), lvl int default 0, constraint fk foreign key (id) references other (id))",
			[]string{"PRIMARY KEY,", "d DATE,", "n NUMBER", "FOREIGN KEY (id)"}},
		{"TOP with PERCENT",
			"select top 5 percent ordno, status, custid, logdate from orders where status = 'A' and custid = ?sCust? order by logdate desc, ordno",
			[]string{"SELECT TOP 5 PERCENT ordno,"}},
	} {
		t.Run(tc.name, func(t *testing.T) {
			out := sqlCased(t, tc.query, DefaultFormattingOptions())
			for _, want := range tc.want {
				if !strings.Contains(out, want) {
					t.Errorf("want %q in:\n%s", want, out)
				}
			}
		})
	}
}

// [spec fmt.sql_in_strings] Being names, the words follow identifierCase
// and not keywordCase.
func TestSQLFormatting_NamesSpelledLikeSQLWordsFollowIdentifierCase(t *testing.T) {
	query := "select Count, count(*), Year from Summary where Level > 1 and Year = 2026 and Count < 5 group by Count, Year order by Year desc, Count"
	opts := DefaultFormattingOptions()
	opts.SQL.IdentifierCase = "lower"
	if out := sqlCased(t, query, opts); !strings.Contains(out, "SELECT count, COUNT(*), year\n") || !strings.Contains(out, "WHERE level > 1\n") {
		t.Errorf("identifierCase lower:\n%s", out)
	}
	opts.SQL.IdentifierCase = "upper"
	opts.SQL.KeywordCase = "lower"
	if out := sqlCased(t, query, opts); !strings.Contains(out, "select COUNT, count(*), YEAR\n") || !strings.Contains(out, "where LEVEL > 1\n") {
		t.Errorf("identifierCase upper, keywordCase lower:\n%s", out)
	}
}
