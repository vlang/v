import os

// A struct update copies its base if the base or the result changes later.
const autofree_struct_update_later_assign_source = "struct Holder {
mut:
	items []string
	name  string
}

struct Wrap {
mut:
	holder Holder
}

fn holder(n int) Holder {
	return Holder{
		items: ['item \${n}']
		name:  'name \${n}'
	}
}

fn base_changes(n int) {
	mut h := holder(n)
	other := Holder{
		...h
	}
	h.items = ['new \${n}']
	h.name = 'none'
	assert other.items[0] == 'item \${n}'
	assert other.name == 'name \${n}'
	assert h.items[0] == 'new \${n}'
}

fn base_grows(n int) {
	mut h := holder(n)
	other := Holder{
		...h
	}
	h.items << 'b \${n}'
	h.items << 'c \${n}'
	assert other.items[0] == 'item \${n}'
	assert h.items.len == 3
}

fn result_changes(n int) {
	h := holder(n)
	mut other := Holder{
		...h
	}
	other.items = []
	other.name = ''
	assert h.items[0] == 'item \${n}'
	assert h.name == 'name \${n}'
}

fn stored(n int) {
	mut h := holder(n)
	mut w := Wrap{}
	w.holder = Holder{
		...h
	}
	h.items = []
	assert w.holder.items[0] == 'item \${n}'
}

fn main() {
	for n in 0 .. 3 {
		eprintln('BEGIN base')
		base_changes(3)
		eprintln('END base')
		eprintln('BEGIN result')
		result_changes(3)
		stored(3)
		eprintln('END result')
		base_grows(n)
		// This reuses storage that was freed by mistake.
		other := ['x'.repeat(6), 'y'.repeat(6)]
		assert other.len + n < 5
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_struct_update_later_assign() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_update_later_assign_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_update_later_assign_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['base', 'result'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
