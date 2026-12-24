struct Row {
mut:
	n ?int
}

fn bump[T](mut x T) {
	$if T is int {
		x += 2
	}
}

fn test_reflected_mut_option_argument() {
	mut row := Row{ n: 5 }
	$for field in Row.fields {
		$if field.typ is $option {
			bump(mut row.$(field.name)?)
		}
	}
	assert row.n? == 7
}
