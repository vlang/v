struct Row {
mut:
	a int
	b int
}

fn test_captured_reflected_field_write() {
	row := &Row{1, 2}
	$for field in Row.fields {
		inc := fn [row, field] () {
			(*row).$(field.name) += 1
		}
		inc()
	}
	assert row.a == 2
	assert row.b == 3
}
