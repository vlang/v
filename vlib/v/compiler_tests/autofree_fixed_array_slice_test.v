import os

const autofree_fixed_array_slice_source = '
import encoding.binary

fn full_slice() []u8 {
	mut b := [4]u8{}
	b[0] = 1
	return b[..]
}

fn offset_slice() []int {
	values := [10, 20, 30, 40]!
	return values[1..3]
}

fn gated_slice() []int {
	values := [10, 20, 30, 40]!
	return values#[-2..]
}

fn empty_slice() []int {
	values := [10, 20]!
	return values[1..1]
}

fn pointer_slice(values &[4]u8) []u8 {
	return values[1..3]
}

fn words_slice(text string) []string {
	values := [text.clone(), text.clone()]!
	result := values[1..]
	assert values[0] == text
	assert values[1] == text
	return result
}

fn make_words() [2]string {
	return ["first".clone(), "second".clone()]!
}

fn temporary_slice() []string {
	return make_words()[1..]
}

fn use_full_slice() {
	value := full_slice()
	assert value.len == 4
	assert value[0] == 1
}

fn use_binary_slice() {
	value := binary.big_endian_get_u32(0x01020304)
	assert value.len == 4
	assert value[0] == 1
	assert value[1] == 2
	assert value[2] == 3
	assert value[3] == 4
}

fn use_offset_slices() {
	value := offset_slice()
	assert value.len == 2
	assert value[0] == 20
	assert value[1] == 30
	gated := gated_slice()
	assert gated.len == 2
	assert gated[0] == 30
	assert gated[1] == 40
	empty := empty_slice()
	assert empty.len == 0
}

fn use_pointer_slice() {
	mut values := [u8(1), 2, 3, 4]!
	value := pointer_slice(&values)
	values[1] = 99
	assert value.len == 2
	assert value[0] == 2
	assert value[1] == 3
}

fn use_words_slice() {
	words := words_slice("word")
	assert words.len == 1
	assert words[0] == "word"
}

fn use_temporary_slice() {
	words := temporary_slice()
	assert words.len == 1
	assert words[0] == "second"
}

fn main() {
	eprintln("BEGIN full")
	use_full_slice()
	eprintln("END full")
	eprintln("BEGIN binary")
	use_binary_slice()
	eprintln("END binary")
	eprintln("BEGIN offset")
	use_offset_slices()
	eprintln("END offset")
	eprintln("BEGIN pointer")
	use_pointer_slice()
	eprintln("END pointer")
	eprintln("BEGIN words")
	use_words_slice()
	eprintln("END words")
	eprintln("BEGIN temporary")
	use_temporary_slice()
	eprintln("END temporary")
}
'

fn test_autofree_fixed_array_slice_transfers_owned_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fixed_array_slice_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fixed_array_slice_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'full':      1
			'binary':    1
			'offset':    2
			'pointer':   1
			'words':     4
			'temporary': 4
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			if region != 'pointer' {
				// There must be no abandoned heap copy before the final slice clone.
				assert trace.count(' total ') == expected, '${mode} ${region}: ${out.output}'
			}
		}
	}
}
