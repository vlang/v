fn show(x int) int {
	struct Local {
		inside int
	}

	mut count := 0
	$for field in Local.fields {
		assert field.name == 'inside'
		count++
	}
	assert Local{}.inside == 0
	assert x == 1
	return count
}

fn show_generic[T](x T) int {
	struct Box {
		value int
		label string
	}

	mut names := []string{}
	$for field in Box.fields {
		names << field.name
	}
	assert names == ['value', 'label']
	assert Box{}.value == 0
	_ = x
	return names.len
}

struct Local {
	outer int
	other int
}

fn show_shadowing() int {
	struct Local {
		inside int
	}

	mut names := []string{}
	$for field in Local.fields {
		names << field.name
	}
	assert names == ['inside']
	assert Local{}.inside == 0
	return names.len
}

fn show_in_block() []string {
	{
		struct Inner {
			a int
			b string
		}
		mut names := []string{}
		$for field in Inner.fields {
			names << field.name
		}
		assert Inner{}.a == 0
		return names
	}
	return []
}

fn test_comptime_for_fields_of_local_struct() {
	assert show(1) == 1
	assert show_generic(2) == 2
	assert show_shadowing() == 1
	assert show_in_block() == ['a', 'b']
}
