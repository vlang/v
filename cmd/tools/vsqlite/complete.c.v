module main

fn C.sqlite3_complete(&char) int

fn sql_complete(statement string) bool {
	// Newer SQLite versions take a trailing `-- comment` without a newline for unfinished input.
	terminated := statement + '\n'
	return C.sqlite3_complete(&char(terminated.str)) == 1
}
