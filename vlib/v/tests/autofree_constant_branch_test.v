import os

// An `if` or a `match` that can give a constant or a value of the caller copies both.
const autofree_constant_branch_source = "const fallback = 'fallback'
const names = ['first', 'second']

struct Item {
	name string
}

fn double(text string) string {
	return text.repeat(2)
}

fn joined(name string) string {
	text := if name == '' { fallback } else { name }
	return text + '!'
}

fn use_if(name string) {
	text := if name == '' { fallback } else { name }
	assert text == if name == '' { 'fallback' } else { 'aa' }
	kept := text
	assert kept.len == text.len
	reversed := if name != '' { name } else { fallback }
	assert reversed == text
	assert joined(name) == text + '!'
}

fn use_match(name string) {
	text := match name {
		'' { fallback }
		'zz' { 'literal' }
		else { name }
	}
	assert text == if name == '' { 'fallback' } else { 'aa' }
	nested := if name.len < 3 {
		if name == '' { fallback } else { name }
	} else {
		'literal'
	}
	assert nested == text
}

fn use_assignment(name string) {
	mut text := fallback
	text = if name == '' { fallback } else { name }
	assert text == if name == '' { 'fallback' } else { 'aa' }
}

fn use_list(name string, list []string) {
	texts := if name == '' { names } else { list }
	assert texts.len == if name == '' { 2 } else { 1 }
	for item in list {
		text := if item == '' { fallback } else { item }
		assert text == 'll'
	}
}

fn main() {
	name := double('a')
	list := [double('l')]
	eprintln('BEGIN if')
	use_if(name)
	use_if('')
	use_if(name)
	eprintln('END if')
	eprintln('BEGIN match')
	use_match(name)
	use_match('')
	use_match(name)
	eprintln('END match')
	eprintln('BEGIN assignment')
	use_assignment(name)
	use_assignment('')
	use_assignment(name)
	eprintln('END assignment')
	eprintln('BEGIN list')
	use_list(name, list)
	use_list('', list)
	use_list(name, list)
	eprintln('END list')
	assert name == 'aa'
	assert list == ['ll']
	assert fallback == 'fallback'
	assert names == ['first', 'second']
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_constant_branch() {
	root := os.join_path(os.vtmp_dir(), 'autofree_constant_branch_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_constant_branch_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['if', 'match', 'assignment', 'list'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
