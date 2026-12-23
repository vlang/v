struct Item {
	code int
}

struct Row {
	item Item
}

fn inspect[T](row T) {
	assert typeof(row.item.code).name == 'int'
	$if row.item.code is int {
		assert row.item.code == 42
	} $else {
		assert false
	}
}

fn test_generic_nested_field_type() {
	inspect(Row{Item{42}})
}
