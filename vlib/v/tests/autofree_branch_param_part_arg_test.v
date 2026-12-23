import os

// With -autofree, an `if` or `match` argument that gives a part of the
// parameter in one branch, and another string in the other, is only read
// when the callee only reads its argument. So the caller frees the struct
// that it passed.
const autofree_branch_param_part_arg_source = "module main

struct Id {
	catalog string
	entity  string
}

fn copy_of(s string) string {
	return s.clone()
}

fn resolve_if(id Id, current string) Id {
	return Id{
		catalog: copy_of(if id.catalog == '' { current } else { id.catalog })
		entity:  copy_of(id.entity)
	}
}

fn resolve_match(id Id, current string) Id {
	return Id{
		catalog: copy_of(match id.catalog.len {
			0 { current }
			else { id.catalog }
		})
		entity:  copy_of(id.entity)
	}
}

fn len_if(id Id) int {
	r := resolve_if(id, 'cur')
	return r.catalog.len + r.entity.len
}

fn len_match(id Id) int {
	r := resolve_match(id, 'cur')
	return r.catalog.len + r.entity.len
}

fn make_id(i int) Id {
	return Id{
		entity: 'x'.repeat(i + 1)
	}
}

fn main() {
	mut total := 0
	eprintln('BEGIN if')
	for i in 0 .. 3 {
		total += len_if(make_id(i))
	}
	eprintln('END if')
	eprintln('BEGIN match')
	for i in 0 .. 3 {
		total += len_match(make_id(i))
	}
	eprintln('END match')
	println(if total == 30 { 'ok' } else { total.str() })
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_branch_param_part_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_branch_param_part_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_branch_param_part_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['if', 'match'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
