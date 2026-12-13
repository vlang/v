import os

const autofree_owned_field_read_source = r"struct Plain {
mut:
	values []string
}

struct Optional {
mut:
	values ?[]string
}

fn plain_read(n int) {
	mut holder := Plain{
		values: []string{cap: 4}
	}
	holder.values << 'a'.repeat(n)
	values := holder.values
	holder.values << 'b'.repeat(n)
	assert values == ['aa']
	assert holder.values == ['aa', 'bb']
}

fn optional_read(n int) ! {
	mut holder := Optional{
		values: []string{cap: 4}
	}
	holder.values or { return error('none') } << 'c'.repeat(n)
	values := holder.values or { return error('none') }
	holder.values or { return error('none') } << 'd'.repeat(n)
	assert values == ['cc']
	assert holder.values or { return error('none') } == ['cc', 'dd']
}

fn branch_read(n int, flag bool) {
	mut holder := Plain{
		values: []string{cap: 4}
	}
	holder.values << 'e'.repeat(n)
	values := if flag { holder.values } else { ['f'.repeat(n)] }
	holder.values << 'g'.repeat(n)
	assert values == if flag { ['ee'] } else { ['ff'] }
	assert holder.values == ['ee', 'gg']
}

fn main() {
	plain_read(2)
	optional_read(2) or { panic(err) }
	branch_read(2, true)
	branch_read(2, false)
	println('done')
}
"

fn test_autofree_clones_owned_field_reads_of_live_aggregates() {
	root := os.join_path(os.vtmp_dir(), 'autofree_owned_field_read_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_owned_field_read_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'done', '${mode}: ${out.output}'
	}
}
