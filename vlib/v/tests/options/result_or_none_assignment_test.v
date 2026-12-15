struct ResultOptionItem {
	value int
}

struct ResultOptionHolder {
mut:
	item ?ResultOptionItem
}

fn result_option_number(fail bool) !int {
	if fail {
		return error('cannot build')
	}
	return 7
}

fn result_option_item(fail bool) !ResultOptionItem {
	if fail {
		return error('cannot build item')
	}
	return ResultOptionItem{ value: 11 }
}

fn result_option_assignment_in_result(fail bool) !int {
	mut value := ?int(99)
	value = result_option_number(fail) or { none }
	if number := value {
		return number
	}
	return -1
}

fn result_option_assignment_in_option(fail bool) ?int {
	mut value := ?int(99)
	value = result_option_number(fail) or { none }
	if number := value {
		return number
	}
	return -1
}

fn test_result_or_none_assignment_keeps_enclosing_function_running() {
	assert (result_option_assignment_in_result(false) or { panic(err) }) == 7
	assert (result_option_assignment_in_result(true) or { panic(err) }) == -1
	assert (result_option_assignment_in_option(false) or { panic('unexpected none') }) == 7
	assert (result_option_assignment_in_option(true) or { panic('unexpected none') }) == -1
}

fn test_result_or_none_assignment_in_void_function() {
	mut value := ?int(99)
	value = result_option_number(true) or { none }
	assert value == none
	value = result_option_number(false) or { none }
	assert (value or { -1 }) == 7
}

fn test_result_or_none_assignment_to_struct_field() ! {
	mut holder := ResultOptionHolder{}
	holder.item = result_option_item(false) or { none }
	assert (holder.item or { panic('missing item') }).value == 11
	holder.item = result_option_item(true) or { none }
	assert holder.item == none
}

fn test_result_or_optional_fallback_assignment() ! {
	mut value := ?int(none)
	value = result_option_number(true) or { ?int(13) }
	assert (value or { -1 }) == 13
	value = result_option_number(false) or { ?int(13) }
	assert (value or { -1 }) == 7
}

fn test_result_or_none_after_fallback_statements() ! {
	mut value := ?int(99)
	mut handled := false
	value = result_option_number(true) or {
		assert err.msg() == 'cannot build'
		handled = true
		none
	}
	assert handled
	assert value == none
}
