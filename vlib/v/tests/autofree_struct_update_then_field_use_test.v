// vtest vflags: -autofree -gc none
import os

struct Column {
	name string
	typ  string
}

fn test_struct_update_then_field_use() {
	n := os.args.len + 5
	columns := [Column{'a'.repeat(n), 'b'.repeat(n)}]
	mut out := []Column{}
	for column in columns {
		out << Column{
			...column
			typ: 'q'
		}
		out << Column{
			name: column.name
			typ:  'z'
		}
	}
	assert out.len == 2
	assert out[0].name == 'a'.repeat(n)
	assert out[1].name == 'a'.repeat(n)
}
