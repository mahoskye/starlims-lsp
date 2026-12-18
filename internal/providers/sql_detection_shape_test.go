package providers

import (
	"strings"
	"testing"
)

// Everyday messages that start with a SQL verb, written for this test.
// None is a query; with ssl.format.sql.detectSQLStrings on each must be
// left as written, on one line and broken over two.
var everydayMessages = []string{
	// Long: on one line they run past the limit.
	"Select Sample, Test, Result from the grid and click Export to send them to the customer by e-mail today",
	"Select the samples from the rack and update the status column before continuing with the run",
	"Select a customer from the list on the left, then choose the orders you want to invoice this month",
	"Select date from calendar and time from the clock control before you schedule the instrument run",
	"Select month and year from the two lists, then press Refresh to load the results for that period",
	"Select all results where the value is out of range and send them back to the analyst for review",
	"Select one or more tests from the catalogue, set the priority, and assign them to an analyst",
	"Select from the list below the reason for rejecting this sample, or type a new reason in the box",
	"Select count, unit and container from the order line and confirm that they match the delivery note",
	"Select Yes to keep the results, or No to discard them and return to the previous step of the wizard",
	"Select status = Released in the filter and order by due date to see what has to go out today",
	"Select a value between 1 and 10 for the dilution and enter the volume in the field to the right",
	"Select the report where it says Template and set the language; update the footer in the last step",
	"Select name, lot and expiry from the label and compare them with the certificate where one exists",
	"Select 3 vials from each batch and keep them in the retention store for as long as the study runs",
	"Insert the sample into the rack, close the lid and wait until the instrument has finished warming up",
	"Insert into the tray only vials with a printed label; values without a barcode are rejected by the reader",
	"Insert into rack A the samples for today and into rack B the controls, then start the sequence",
	"Insert a new row for each aliquot and set the volume, or the totals at the bottom will not add up",
	"Insert into slot 1 (left) the blank and into slot 2 the standard, then select Start from the menu",
	"Update the status of the order to Released when all tests are approved and the report is signed",
	"Update sample set status and priority before you save, otherwise the planner keeps the old values",
	"Update your password where prompted and set a reminder, because it expires again in ninety days",
	"Update the instrument log, set the next calibration date and sign the entry with your initials",
	"Update stock set = 12 vials per box; where the box is opened, count the vials that are left in it",
	"Delete from this list only the tests that were added by mistake; approved tests cannot be removed",
	"Delete the selected rows from the worksheet? Results entered for these rows are lost for good",
	"Delete entries from the audit view where they are older than the retention period set by the lab",
	"Delete draft orders from last year where no sample was received, or archive them with the wizard",
	"Delete from favourites where you no longer need them; the reports themselves are not removed",
	"Create a table of results for each customer and attach it to the report before it is released",
	"Create table rows for every sample in the batch, then fill in the dilution factor and the analyst",
	"Create index cards for the reference standards and store them in the cabinet next to the balance",
	"Create view of all open orders by customer, or switch to the calendar to plan the coming week",
	"Drop the files here or click Browse to attach the certificate of analysis to this sample record",
	"Drop table reservations that were not confirmed by Friday so the instrument is free for others",
	"Alter the method only after the change request is approved and all open runs have been closed",
	"Alter table settings on the Layout tab if the columns do not fit on the printed page of the report",
	"Call the laboratory on extension 4410 when the freezer alarm sounds and nobody has acknowledged it",
	"Call support and have the order number ready; the team is available from eight to five on weekdays",
	"Execute the method again with a fresh blank if the first run fails the system suitability test",
	"Execute now or schedule the job for tonight, when the instrument is idle and the queue is empty",
	"Grant access to the new analyst only after the training record has been signed by the supervisor",
	"Grant all users in the group permission to view results, and revoke it again when the study ends",
	"Revoke the certificate from the instrument and take it out of service until the repair is complete",
	"Merge the two samples into one container only when both carry the same lot number and due date",
	"Merge into the main order all tests that were logged separately, using the customer reference",
	"With this option the results are sent to the customer as soon as the last test has been approved",
	"With samples as the starting point (select them first), the wizard creates one order per customer",
	"Truncate table names that are longer than thirty characters, or the export to the old system fails",
	// Short: only a line break in them makes the formatter look.
	"Select date from calendar and press OK",
	"Select a sample first",
	"Select the type of report, then click Next",
	"Select date and time",
	"Select month and year from the lists",
	"Select all, then press Delete",
	"Select from the list",
	"Select Yes or No",
	"Select 3 samples and press OK",
	"Select one from each group",
	"Select a printer from the list.",
	"Select unit from list, or type it",
	"Select date from calendar.",
	"Select name from list, then OK",
	"Select status from menu to filter",
	"Select day, month and year",
	"Select first or last result",
	"Select one from the list",
	"Select printer from the list",
	"Select your site from this list",
	"Select reason from these options",
	"Delete from the list",
	"Delete from your favourites",
	"Delete item from the list",
	"Insert the vial into the rack",
	"Insert into rack and close the lid",
	"Insert into the tray, values up",
	"Insert a row first",
	"Insert into slot 3 (top row)",
	"Update the status and set the date",
	"Update sample set first",
	"Update all rows where needed",
	"Update failed, set the date first",
	"Update list set = selection",
	"Delete from cart?",
	"Delete rows from table and save",
	"Delete the draft from the list",
	"Delete entries from the log",
	"Delete from here on",
	"Delete sample from rack and scan",
	"Create a table for the results",
	"Create table of contents",
	"Create index cards for each sample",
	"Create view for this customer",
	"Drop the file here",
	"Drop table rows here",
	"Drop index tabs into the folder",
	"Alter the method with care",
	"Alter table layout in Settings",
	"Call the lab for results",
	"Call support now",
	"Execute the script again",
	"Execute now or later",
	"Grant access to the user",
	"Grant all users access",
	"Revoke access from the group",
	"Merge the samples into one",
	"Merge into one order using Combine",
	"With this option you can select more",
	"With care, select the oldest sample",
	"Truncate table names over 30 characters",
}

// Queries written for this test, in the dialects STARLIMS runs on. With
// ssl.format.sql.detectSQLStrings on each must still be found when a
// variable holds it.
var realQueries = []string{
	"select ordno, custid, logdate, status from orders where status = ?sStatus? order by logdate desc",
	"SELECT o.ordno, c.name, COUNT(*) AS tests FROM orders o INNER JOIN customers c ON c.custid = o.custid WHERE o.status IN ('A', 'B') GROUP BY o.ordno, c.name HAVING COUNT(*) > 1 ORDER BY c.name",
	"select distinct t.testcode, t.descr from tests t left outer join methods m on m.methodid = t.methodid where m.active = 'Y' and t.dept = ?sDept?",
	"select top 10 sampleid, received from samples where received >= ?dFrom? and received < ?dTo? order by received desc",
	"SELECT s.sampleid, (SELECT MAX(r.entered) FROM results r WHERE r.sampleid = s.sampleid) AS lastresult FROM samples s WHERE s.status <> 'X'",
	"select a.analyte, a.units, r.value from analytes a, results r where a.analyte = r.analyte and r.sampleid = ?nSample? and r.value is not null",
	"select count(*) from ordtask where ordno = ? and status not in ('Done', 'Cancelled') and duedate between ? and ?",
	"select case when status = 'A' then 'Active' else 'Closed' end as label, ordno from orders where custid = ?nCust? and logdate > ?dSince?",
	"insert into auditlog (logid, username, action, logdate) values (?nId?, ?sUser?, ?sAction?, ?dNow?)",
	"insert into archive_orders (ordno, custid, closed) select ordno, custid, closed from orders where closed < ?dCutoff? and status = 'C'",
	"insert into worklist values (?nId?, ?sUser?, 'Draft')",
	"update samples set status = 'R', released = ?dNow?, releasedby = ?sUser? where sampleid = ?nSample? and status = 'A'",
	"update o set o.status = 'C' from orders o inner join customers c on c.custid = o.custid where c.closed = 1 and o.status <> 'C'",
	"update samples set status = 'R' where sampleid in (select sampleid from results where flag = 'OK')",
	"delete from worklist where analyst = ?sUser? and created < ?dCutoff? and status in ('Draft', 'Empty')",
	"delete w from worklist w inner join analysts a on a.analystid = w.analystid where a.active = 0 and w.status = 'Draft'",
	"delete from stage_results",
	"with recent as (select ordno, logdate from orders where logdate > ?dSince?) select r.ordno, t.testcode from recent r inner join ordtask t on t.ordno = r.ordno",
	"merge into stock tgt using deliveries src on (tgt.itemid = src.itemid) when matched then update set tgt.qty = tgt.qty + src.qty when not matched then insert (itemid, qty) values (src.itemid, src.qty)",
	"select sampleid, value from results where analyte like ?sPattern? and value > (select avg(value) from results where analyte = ?sAnalyte?)",
	"select ordno from orders where exists (select 1 from ordtask t where t.ordno = orders.ordno and t.status = 'Open') and custid = ?nCust?",
	"select dept, sum(amount) as total from invoices where invdate >= ?dFrom? group by dept order by total desc, dept asc",
	"select ordno, status from orders where custid = ?nCust? union all select ordno, status from archive_orders where custid = ?nCust?",
	"create table #results (sampleid int not null, analyte varchar(20) not null, value decimal(18, 6) null, entered datetime null)",
	"alter table samples add released datetime null, releasedby varchar(30) null, releasenote varchar(200) null",
	"drop table #results",
	"truncate table stage_results",
	"create index ix_results_sample on results (sampleid, analyte)",
	"exec dbo.CloseOrder @ordno = ?nOrd?, @user = ?sUser?, @note = 'closed by the nightly job', @force = 1, @stamp = ?dNow?",
	"select * from dbo.orders with (nolock) where custid = ?nCust? and status = 'A' and logdate > ?dSince? order by ordno",
	"select o.ordno, t.testcode from orders o cross join testcatalog t where o.ordno = ?nOrd? and t.active = 'Y' and t.dept = ?sDept?",
	"select sampleid, row_number() over (partition by custid order by received desc) as rn from samples where received > ?dSince?",
	"select date, key, level from calendar_days where date between ?dFrom? and ?dTo? order by date",
	"select name, value from settings where section = ?sSection? and name not like 'tmp%' order by name",
	"select ordno from orders where custid = ?nCust? and (status = 'A' or status = 'B') and logdate is not null for update",
	"select nvl(max(seq), 0) + 1 from ordtask where ordno = ?sOrdNo?",
	"select getdate()",
	"select 1",
	"SELECT ordno FROM orders WHERE custid = ?nCust? ORDER BY logdate DESC OFFSET 0 ROWS FETCH NEXT 20 ROWS ONLY",
	"select level, lpad(' ', level * 2) || name as label from departments start with parent is null connect by prior deptid = parent",
	"grant select, insert on results to labuser",
	"revoke update on results from labuser",
	"call close_order(?nOrd?, ?sUser?)",
	"select ordno, status from orders where status = 'A' and custid = ",
	"select ordno, status from orders_",
	"select x.sampleid from (select sampleid, max(entered) as last from results group by sampleid) x where x.last < ?dCutoff?",
	"select {fn ifnull(sc.owner, '')} as owner, {fn convert(sc.itemid, SQL_VARCHAR)} itemid from sourcecontrol sc where sc.owner = ?sUser?",
	"SELECT a.ordno FROM orders a LEFT JOIN customers b ON a.custid = b.custid AND b.active = 1 WHERE b.custid IS NULL",
	"select sampleid from samples where upper(matrix) = 'WATER' and substr(sampleid, 1, 2) = ?sPrefix?",
	"select ordno from orders where status = 'A'; select testcode from ordtask where status = 'Open'",
	"select s.sampleid, r.value from samples s inner join results r on r.sampleid = s.sampleid and r.analyte = ?sAnalyte? where s.matrix in (?aMatrix?)",
	"select t.Key, t.lvl as Level, emp# from tests t inner join #tmp o on o.[Line-No] = t.lvl where t.id = @id and calc(qty => 1) = 0x1F",
	"with recent_orders as (select ordno from orders where logdate > ?dSince?), open_tasks as (select ordno, testcode from ordtask where status = 'Open') select ro.ordno, ot.testcode from recent_orders ro inner join open_tasks ot on ot.ordno = ro.ordno",
	"select t1.ordno, t2.cust_name, t1.log_date from orders t1 inner join customers t2 on t2.custid = t1.custid where t1.log_date > ?dSince?",
	"delete w1 from worklist w1 where w1.status = 'Draft' and w1.created < ?dCutoff? and w1.analyst = ?sUser?",
	"select sample_id descr_text, lot_no from sample_log where lot_no = ?sLot? and sample_id not in (select sample_id from sample_hold)",
	"select ordno from orders where custid = ?nCust? and status = 'A' limit 20 offset 40",
	"update stock set qty = qty - ?nUsed?, last_used = ?dNow? where itemid = ?nItem? returning qty",
	"select max(logdate) from orders where custid = ?nCust? and status in ('A', 'B') and not exists (select 1 from holds h where h.ordno = orders.ordno)",
	"select ordno, case when duedate < ?dNow? and status <> 'C' then 'late' when status = 'C' then 'done' else 'open' end from orders where custid = ?nCust?",
}

// overTwoLines breaks text at the space nearest its middle.
func overTwoLines(text string) string {
	mid := len(text) / 2
	for d := 0; d < len(text); d++ {
		for _, i := range []int{mid - d, mid + d} {
			if i > 0 && i < len(text) && text[i] == ' ' {
				return text[:i] + "\n" + text[i+1:]
			}
		}
	}
	return text
}

// [spec feature.formatting/A20] With detection on, a string no SQL
// function takes is laid out as SQL only when it has the shape of a
// statement. A message that starts with a SQL verb does not.
func TestDetectSQLStrings_EverydayMessagesAreLeftAlone(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.SQL.DetectSQLStrings = true
	changed := 0
	for _, msg := range everydayMessages {
		for form, text := range map[string]string{"on one line": msg, "over two lines": overTwoLines(msg)} {
			lit := `"` + text + `"`
			in := ":PROCEDURE Tell;\n\t:DECLARE sMsg;\n\n\tsMsg := " + lit + ";\n\tInfoMes(" + lit + ");\n\n\t:RETURN sMsg;\n:ENDPROC;\n"
			out := formatAll(in, opts)
			if strings.Count(out, lit) != 2 {
				changed++
				t.Errorf("%s, the message was rewritten: %q\n%s", form, text, out)
			}
		}
	}
	if changed > 0 {
		t.Logf("%d of %d forms rewritten", changed, 2*len(everydayMessages))
	}
}

// [spec feature.formatting/A20] The shape test must not cost the queries:
// held in a variable, each is laid out exactly as where a SQL function
// takes it, which reads it without the shape test.
func TestDetectSQLStrings_RealQueriesAreStillFound(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.SQL.DetectSQLStrings = true
	literal := func(out string) string {
		return out[strings.Index(out, `"`) : strings.LastIndex(out, `"`)+1]
	}
	laidOut := 0
	for _, q := range realQueries {
		for form, text := range map[string]string{"on one line": q, "over two lines": overTwoLines(q)} {
			if !HasSQLStatementShape(text, false) {
				t.Errorf("%s, not read as a statement: %q", form, text)
			}
			// The two prefixes are as wide as each other, so the same
			// query fits or overflows in both.
			held := formatsStable(t, ":PROCEDURE Ask;\n\t:DECLARE sQueryForTheJob;\n\n\tsQueryForTheJob := \""+text+"\";\n:ENDPROC;\n", opts)
			taken := formatsStable(t, ":PROCEDURE Ask;\n\t:DECLARE aRow;\n\n\taRow := SQLExecute(\""+text+"\");\n:ENDPROC;\n", opts)
			if literal(held) != literal(taken) {
				t.Errorf("%s, the query is laid out otherwise in a variable:\n%s\nthan where a SQL function takes it:\n%s", form, held, taken)
			}
			if strings.Contains(literal(held), "\"\n") {
				laidOut++
			}
		}
	}
	if laidOut < len(realQueries) {
		t.Errorf("only %d of %d forms were laid out: the test no longer tells a query that is found from one that is not", laidOut, 2*len(realQueries))
	}
}

// A file that ends in an open string gets no edit (issue #87), also when
// the string reads as a query from its first word to the end of the file:
// laid out as SQL it would be given the closing quote its author has not
// typed. The scenario that held this has an open string that takes the
// statements after it with it, which no longer reads as a query.
func TestFormatDocument_OpenStringThatReadsAsAQueryGetsNoEdit(t *testing.T) {
	query := "select ordno, custid, logdate, status, owner from orders where status = 'A' and owner = 2 and custid > 100\n"
	for name, doc := range map[string]string{
		"in a variable, with detection on": ":PROCEDURE Load;\n\t:DECLARE sSQL;\n\tsSQL := [" + query,
		"in a SQL function":                ":PROCEDURE Load;\n\t:DECLARE aRows;\n\taRows := SQLExecute(\"" + query,
	} {
		t.Run(name, func(t *testing.T) {
			if edits := FormatDocument(doc, sqlDetecting()); len(edits) != 0 {
				t.Errorf("want no edit, got:\n%s", edits[0].NewText)
			}
			if edits := FormatDocumentRange(doc, 2, 0, 2, 5, sqlDetecting()); len(edits) != 0 {
				t.Errorf("a range on the line: want no edit, got:\n%s", edits[0].NewText)
			}
		})
	}
}
