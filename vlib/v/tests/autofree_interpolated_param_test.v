import os

// With -autofree, a struct argument that the callee only interpolates (`'table ${name}'`,
// formatted by the struct's own `str` method) is freed after the call.
const autofree_interpolated_param_source = "module main

struct Name {
	schema string
	entity string
}

fn (n Name) str() string {
	return '\${n.schema}.\${n.entity}'
}

struct Table {
	name Name
	cols int
}

fn make_table(name Name, cols int) !Table {
	if cols == 0 {
		return error('table \${name} has no columns')
	}
	return Table{
		name: Name{
			schema: name.schema.clone()
			entity: name.entity.clone()
		}
		cols: cols
	}
}

fn describe(name Name, n int) string {
	return 'table \${name} #\${n}'
}

fn load(schema string, entity string, cols int) !Table {
	return make_table(Name{
		schema: schema.repeat(2)
		entity: entity.repeat(2)
	}, cols)!
}

fn main() {
	mut total := 0
	eprintln('BEGIN error')
	for i in 0 .. 3 {
		t := load('s', 'e', i + 1) or { panic(err) }
		total += t.cols + t.name.entity.len
	}
	eprintln('END error')
	eprintln('BEGIN interp')
	for i in 0 .. 3 {
		text := describe(Name{
			schema: 'x'.repeat(i + 1)
			entity: 'y'.repeat(i + 1)
		}, i)
		total += text.len
	}
	eprintln('END interp')
	assert total == 2 + 3 + 4 + 6 + 11 + 13 + 15
	println(total)
	println('ok')
}
"

// `Outer` has no `str` of its own. Its generated `str` also calls `Logged.str`, which keeps
// a view of its receiver, so the argument must outlive the call.
const autofree_interpolated_embedded_source = "module main

struct Keep {
mut:
	views []string
}

__global keep = &Keep(unsafe { nil })

struct Name {
	s string
}

fn (n Name) str() string {
	return 'name \${n.s}'
}

struct Logged {
	s string
}

fn (l Logged) str() string {
	mut k := unsafe { keep }
	k.views << unsafe { tos(l.s.str, l.s.len) }
	return 'logged'
}

struct Outer {
	Name
	l Logged
}

fn describe(o Outer) string {
	return 'table \${o} end'
}

fn main() {
	keep = &Keep{}
	for i in 0 .. 3 {
		text := describe(Outer{
			Name: Name{
				s: 'x'.repeat(i + 40)
			}
			l: Logged{
				s: 'y'.repeat(i + 40)
			}
		})
		assert text.contains('logged')
	}
	mut junk := []string{}
	for i in 0 .. 9 {
		junk << 'z'.repeat(40 + i % 3)
	}
	for v in keep.views {
		println('view \${v}')
	}
	println(junk.len)
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_interpolated_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interpolated_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interpolated_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['error', 'interp'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_interpolated_param_with_promoted_str() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interpolated_embedded_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interpolated_embedded_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-enable-globals', '-autofree', '-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		for i in 0 .. 3 {
			assert out.output.contains('view ${'y'.repeat(i + 40)}\n'), '${jobs}: ${out.output}'
		}
	}
}
