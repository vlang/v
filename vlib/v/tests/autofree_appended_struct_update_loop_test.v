// vtest vflags: -autofree -gc none
import os

struct Column {
	name string
	typ  string
}

fn resolve(s string) !string {
	return s + '!'
}

fn renamed(columns []Column) []Column {
	mut out := []Column{cap: columns.len}
	for column in columns {
		out << Column{
			...column
			typ: column.typ + '!'
		}
	}
	return out
}

fn renamed_fallible(columns []Column) ![]Column {
	mut out := []Column{cap: columns.len}
	for column in columns {
		out << Column{
			...column
			typ: resolve(column.typ)!
		}
	}
	return out
}

fn test_appended_struct_update_loop() {
	cs := [Column{'a'.repeat(os.args.len + 3), 'b'.repeat(os.args.len + 3)}]
	r := renamed(cs)
	assert r.len == 1
	assert r[0].typ == 'b'.repeat(os.args.len + 3) + '!'
	rf := renamed_fallible(cs)!
	assert rf.len == 1
	assert rf[0].typ == 'b'.repeat(os.args.len + 3) + '!'
}
