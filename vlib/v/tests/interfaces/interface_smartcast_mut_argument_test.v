import os

interface SmartcastStorage {
	label string
}

struct SmartcastCell {
mut:
	label string
}

fn update_smartcast_cell(mut cell SmartcastCell) {
	cell.label = 'updated'
}

fn rebind_smartcast_cell(mut cell &SmartcastCell) {
	cell = &SmartcastCell{ label: 'replacement' }
}

fn recover_smartcast_cell(item SmartcastStorage) ?&SmartcastCell {
	return if item is SmartcastCell { item } else { none }
}

fn test_mut_interface_smartcast_argument_keeps_boxed_storage() {
	mut items := [SmartcastStorage(SmartcastCell{ label: 'value' })]
	mut item := items[0]
	alias := recover_smartcast_cell(item) or { panic('missing cell') }
	if mut item is SmartcastCell {
		update_smartcast_cell(mut item)
		assert item.label == 'updated'
	} else {
		assert false
	}
	assert alias.label == 'updated'
	assert items[0].label == 'updated'
}

fn test_mut_interface_smartcast_argument_keeps_pointer_storage() {
	mut original := &SmartcastCell{ label: 'pointer' }
	mut item := SmartcastStorage(original)
	alias := recover_smartcast_cell(item) or { panic('missing cell') }
	if mut item is SmartcastCell {
		update_smartcast_cell(mut item)
		assert item.label == 'updated'
	} else {
		assert false
	}
	assert alias == original
	assert original.label == 'updated'
	assert alias.label == 'updated'
}

fn test_mut_explicit_interface_pointer_smartcast_argument_keeps_storage() {
	mut original := &SmartcastCell{ label: 'pointer' }
	mut item := SmartcastStorage(original)
	if mut item is &SmartcastCell {
		update_smartcast_cell(mut item)
	} else {
		assert false
	}
	assert original.label == 'updated'
}

fn test_mut_pointer_parameter_still_rebinds_an_actual_pointer_slot() {
	mut original := &SmartcastCell{ label: 'original' }
	alias := original
	rebind_smartcast_cell(mut original)
	assert original.label == 'replacement'
	assert alias.label == 'original'
}

fn test_mut_interface_smartcast_is_not_a_rebindable_pointer_slot() {
	tmp := os.join_path(os.vtmp_dir(), 'interface_smartcast_mut_pointer_${os.getpid()}')
	os.mkdir_all(tmp)!
	defer { os.rmdir_all(tmp) or {} }
	source := os.join_path(tmp, 'main.v')
	mut lines := 'interface Storage { label string }
struct Cell { label string }
fn replace(mut cell &Cell) { cell = &Cell{ label: "replacement" } }
fn main() {'.split_into_lines()
	mut call_lines := []int{}
	for pattern in ['Cell', '&Cell'] {
		lines << ['\t{', '\t\tmut item := Storage(&Cell{ label: "original" })']
		call_lines << lines.len + 1
		lines << ['\t\tif mut item is ${pattern} { replace(mut item) }', '\t}']
	}
	lines << '}'
	os.write_file(source, lines.join('\n') + '\n')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-check', source])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains('error: '))
	for line in call_lines {
		location := 'main.v:${line}:'
		assert diagnostics.any(it.contains(location) && it.contains('cannot use')
			&& it.contains('argument 1 to `replace`')), result.output
	}
}
