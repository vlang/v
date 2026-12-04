import os

interface Named {
	name() string
}

struct Record {
	label string
}

type RecordAlias = Record

fn (r &Record) name() string { return r.label }

fn recover_record(item Named) ?&Record {
	return if item is Record { item } else { none }
}

fn recover_record_alias(item Named) ?&RecordAlias {
	return if item is RecordAlias { item } else { none }
}

fn recover_record_match(item Named) ?&Record {
	match item {
		Record { return item }
		else { return none }
	}
}

fn recover_record_match_expression(item Named) ?&Record {
	return match item {
		Record { item }
		else { none }
	}
}

fn copy_record_match(item Named) Record {
	match item {
		Record { return *item }
		else { return Record{} }
	}
}

fn value_record_match(item Named) Record {
	match item {
		Record { return item }
		else { return Record{} }
	}
}

fn value_record_if(item Named) Record {
	if item is Record {
		return item
	}
	return Record{}
}

fn value_record_match_expression(item Named) Record {
	return match item {
		Record { item }
		else { Record{} }
	}
}

fn value_record_if_expression(item Named) Record {
	return if item is Record { item } else { Record{} }
}

fn optional_value_record_if(item Named) ?Record {
	return if item is Record { item } else { none }
}

fn optional_value_record_match(item Named) ?Record {
	return match item {
		Record { item }
		else { none }
	}
}

fn result_value_record_if(item Named) !Record {
	return if item is Record { item } else { error('missing record') }
}

fn result_value_record_match(item Named) !Record {
	return match item {
		Record { item }
		else { error('missing record') }
	}
}

struct OtherRecord {}

fn (_ OtherRecord) name() string {
	return 'other'
}

fn test_interface_struct_smartcast_copies_wrapped_values() {
	for item in [Named(&Record{ label: 'pointer' }), Named(Record{ label: 'value' })] {
		if item is Record {
			assert item == item
		}
		assert optional_value_record_if(item)?.label == item.name()
		assert optional_value_record_match(item)?.label == item.name()
		assert result_value_record_if(item)!.label == item.name()
		assert result_value_record_match(item)!.label == item.name()
	}
	other := Named(OtherRecord{})
	assert optional_value_record_if(other) == none
	assert optional_value_record_match(other) == none
	if _ := result_value_record_if(other) {
		assert false
	} else {
		assert err.msg() == 'missing record'
	}
	if _ := result_value_record_match(other) {
		assert false
	} else {
		assert err.msg() == 'missing record'
	}
	alias_item := Named(RecordAlias(Record{ label: 'alias' }))
	assert recover_record_alias(alias_item)?.label == 'alias'
}

fn test_interface_struct_smartcast_retains_object_reference() {
	for item in [Named(&Record{ label: 'pointer' }), Named(Record{ label: 'value' })] {
		if item is Record {
			copy := *item
			assert copy.label == item.label
		} else {
			assert false
		}
		recovered := recover_record(item) or { panic('missing record') }
		assert recovered.name() == item.name()
		matched := recover_record_match(item) or { panic('missing matched record') }
		assert matched == recovered
		matched_expression := recover_record_match_expression(item) or { panic('missing match result') }
		assert matched_expression == recovered
		assert copy_record_match(item).label == recovered.label
		assert value_record_match(item).label == recovered.label
		assert value_record_if(item).label == recovered.label
		assert value_record_match_expression(item).label == recovered.label
		assert value_record_if_expression(item).label == recovered.label
	}
}

fn wrapped_pointer_return_cases() ([]string, map[int]string) {
	mut lines := 'struct Item {}
interface WrappedNamed { name() string }
struct WrappedRecord {}
fn (_ &WrappedRecord) name() string { return "record" }'.split_into_lines()
	cases := [
		[
			'(flag bool) Item { return if flag { &Item{} } else { &Item{} } }',
			'(flag bool) Item { return match flag { true { &Item{} } else { &Item{} } } }',
		],
		[
			'(flag bool) ?Item { return match flag { true { &Item{} } else { none } } }',
			"(flag bool) !Item { return if flag { &Item{} } else { error('missing') } }",
			"(flag bool) !Item { return match flag { true { &Item{} } else { error('missing') } } }",
		],
		[
			'(item WrappedNamed) WrappedRecord { if item is &WrappedRecord { return item } return WrappedRecord{} }',
			'(item WrappedNamed) WrappedRecord { return if item is &WrappedRecord { item } else { WrappedRecord{} } }',
		],
	]
	mut expected := map[int]string{}
	for group, functions in cases {
		message := if group == 1 { '&Item' } else { 'non reference type' }
		for i, body in functions {
			lines << 'fn invalid_${group}_${i}${body}'
			expected[lines.len] = message
		}
	}
	return lines, expected
}

fn test_explicit_pointer_patterns_require_dereferencing_for_value_returns() {
	path := os.join_path(os.vtmp_dir(), 'interface_pointer_pattern_return_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	preamble := 'interface Named { name() string }
struct Record { label string }
fn (r &Record) name() string { return r.label }
struct Holder { item Named }'.split_into_lines()
	mut functions := [][]string{len: 3}
	for body in [
		'Record { if item is PATTERN { return VALUE }; return Record{} }',
		'Record { return if item is PATTERN { VALUE } else { Record{} } }',
		'?Record { if item is PATTERN { return VALUE }; return none }',
		"!Record { if item is PATTERN { return VALUE }; return error('missing') }",
		'?Record { return if item is PATTERN { VALUE } else { none } }',
		"!Record { return if item is PATTERN { VALUE } else { error('missing') } }",
		'Record { if item is PATTERN { return match flag { true { VALUE } else { Record{} } } }; return Record{} }',
		'?Record { if item is PATTERN { return match flag { true { VALUE } else { none } } }; return none }',
		"!Record { if item is PATTERN { return match flag { true { VALUE } else { error('missing') } } }; return error('missing') }",
		'Record { assert item is PATTERN; return VALUE }',
		'Record { for flag { assert item is PATTERN; return VALUE }; return Record{} }',
		'Record { for _ in [flag] { assert item is PATTERN; return VALUE }; return Record{} }',
		'Record { select { else { assert item is PATTERN; return VALUE } }; return Record{} }',
		'Record { if item !is PATTERN { return Record{} }; return VALUE }',
		'Record { if item !is PATTERN { return Record{} } else { return VALUE } }',
		'Record { for item is PATTERN { return VALUE }; return Record{} }',
		'Record { if item is PATTERN && flag { return VALUE }; return Record{} }',
		'Record { is_record := item is PATTERN; if is_record { return VALUE }; return Record{} }',
		'Record { if item !is PATTERN || !flag { return Record{} }; return VALUE }',
		'Record { if item is PATTERN { if flag { return VALUE } }; return Record{} }',
		'Record { if item is PATTERN { reader := fn [item] () Record { return VALUE }; return reader() }; return Record{} }',
		'Record { assert item is PATTERN; reader := fn [item] () Record { return VALUE }; return reader() }',
		'Record { is_record := item is PATTERN; if is_record { reader := fn [item] () Record { return VALUE }; return reader() }; return Record{} }',
		'Record { if item !is PATTERN { return Record{} }; reader := fn [item] () Record { return VALUE }; return reader() }',
		'Record { if item is PATTERN { reader := fn [item] () Record { nested := fn [item] () Record { return VALUE }; return nested() }; return reader() }; return Record{} }',
	] {
		for mode in 0 .. 3 {
			pattern := if mode == 2 { 'Record' } else { '&Record' }
			value := if mode == 1 { '*item' } else { 'item' }
			functions[mode] << 'fn value(item Named, flag bool) ${body.replace('PATTERN', pattern).replace('VALUE', value)}'
		}
	}
	for receiver in ['holder.item', 'items[0]'] {
		capture := receiver.all_before('.').all_before('[')
		for tail in [
			'if ${receiver} is PATTERN { return VALUE }; return Record{}',
			'if ${receiver} is PATTERN { reader := fn [${capture}] () Record { return VALUE }; return reader() }; return Record{}',
		] {
			for mode in 0 .. 3 {
				pattern := if mode == 2 { 'Record' } else { '&Record' }
				value := if mode == 1 { '*${receiver}' } else { receiver }
				functions[mode] << 'fn value(item Named) Record { holder := Holder{item}\nitems := [item]\n${tail.replace('PATTERN', pattern).replace('VALUE', value)} }'
			}
		}
	}
	// Explicit dereferences and implicit value patterns must both compile.
	mut valid := functions[1].clone()
	valid << functions[2]
	mut accepted_lines := preamble.clone()
	append_pointer_return_functions(mut accepted_lines, valid)
	accepted_lines << 'fn main() {}'
	os.write_file(path, accepted_lines.join('\n') + '\n')!
	accepted := os.exec([@VEXE, '-message-limit', '1000', '-check', path])
	assert accepted.exit_code == 0, accepted.output

	mut rejected_lines, wrapped_errors := wrapped_pointer_return_cases()
	rejected_lines << preamble
	mut first_lines := append_pointer_return_functions(mut rejected_lines, functions[0])
	first_lines << rejected_lines.len + 1
	rejected_lines << 'fn main() { _ = invalid_0_0(true); _ = invalid_0_1(true) }'
	os.write_file(path, rejected_lines.join('\n') + '\n')!
	result := os.exec([@VEXE, '-message-limit', '1000', '-check', path])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	for line, message in wrapped_errors {
		location := '${os.file_name(path)}:${line}:'
		assert diagnostics.any(it.contains(location) && it.contains(message)), result.output
	}
	mut error_lines := []int{}
	for diagnostic in diagnostics {
		if diagnostic.contains('&Record')
			&& (diagnostic.contains('non reference type')
				|| diagnostic.contains('return type mismatch') || diagnostic.contains('cannot use')) {
			location := diagnostic.all_before(': error: ').split(':')
			error_lines << location[location.len - 2].int()
		}
	}
	for i, function in functions[0] {
		assert error_lines.any(it >= first_lines[i] && it < first_lines[i + 1]), '${function}\n${result.output}'
	}
}

fn append_pointer_return_functions(mut lines []string, functions []string) []int {
	mut first_lines := []int{cap: functions.len}
	for i, function in functions {
		first_lines << lines.len + 1
		lines << function.replace_once('fn value(', 'fn value_${i}(').split_into_lines()
	}
	return first_lines
}
