module main

fn C.sqlite3_complete(&char) int

fn sql_complete(statement string) bool {
	return C.sqlite3_complete(&char(statement.str)) == 1
}
