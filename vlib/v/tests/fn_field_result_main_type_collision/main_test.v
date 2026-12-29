import box

// https://github.com/vlang/v/issues/37820
// A function field's result in an imported module's generic method must keep
// the main module's type identity when that module declares a same-named type.
struct Loop {
	id   string
	text string
}

fn items() []Loop {
	return [Loop{'a', 'one'}, Loop{'b', 'two'}]
}

fn test_fn_field_result_keeps_main_type_identity() {
	p := box.bound(items)
	assert p.get()[0].text == 'one'
	assert p.get()[1].text == 'two'
	list, n := p.both()
	assert n == 1
	assert list[0].text == 'one'
}
