import os

// With -autofree, `args.any(...)` and `args.all(...)` only read the elements of
// the parameter, so a function that also stores a clone of `args` still borrows
// it, and the caller frees the array literal that it passes.
const autofree_array_any_all_param_source = "module main

struct Expr {
	op string
}

struct Holder {
	args []Expr
	flag bool
}

fn keep_any(args []Expr) Holder {
	return Holder{
		args: args
		flag: args.any(it.op.len > 2)
	}
}

fn keep_all(args []Expr) Holder {
	return Holder{
		args: args
		flag: args.all(it.op.len > 0)
	}
}

fn with_any(i int) int {
	l := Expr{
		op: 'l'.repeat(i + 1)
	}
	r := Expr{
		op: 'r'.repeat(i + 1)
	}
	h := keep_any([l, r])
	return h.args[1].op.len + l.op.len + int(h.flag)
}

fn with_all(i int) int {
	l := Expr{
		op: 'l'.repeat(i + 1)
	}
	r := Expr{
		op: 'r'.repeat(i + 1)
	}
	h := keep_all([l, r])
	return h.args[0].op.len + r.op.len + int(h.flag)
}

fn main() {
	mut total := 0
	eprintln('BEGIN any')
	for i in 0 .. 3 {
		total += with_any(i)
	}
	eprintln('END any')
	eprintln('BEGIN all')
	for i in 0 .. 3 {
		total += with_all(i)
	}
	eprintln('END all')
	println(if total == 28 { 'ok' } else { total.str() })
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_array_any_all_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_any_all_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_any_all_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['any', 'all'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

// A method that a program declares on an array alias, or on the array type itself, is
// not the builtin method of the same name. These return or store a reference to an
// element, so the caller must not free the array that it passes.
const autofree_user_array_method_source = "module main

struct Expr {
	op string
}

type Exprs = []Expr
type Wrapped = Exprs
type Names = []string

@[heap]
struct Keep {
mut:
	p &Expr = unsafe { nil }
}

fn (e Exprs) any(n int) &Expr {
	return &e[n]
}

fn (e Exprs) all(mut k Keep) bool {
	k.p = &e[0]
	return true
}

fn (e Exprs) map(n int) &Expr {
	return &e[n]
}

fn (n Names) map(s string) &string {
	return &n[s.len - 1]
}

fn (e []Expr) all(n int) &Expr {
	return &e[n]
}

struct Query {
	exprs   Exprs
	wrapped Wrapped
	direct  []Expr
	names   Names
}

struct Res {
	p &Expr
}

struct NameRes {
	p &string
}

fn wrap_any(q Query) Res {
	return Res{
		p: q.exprs.any(0)
	}
}

fn wrap_map(q Query) Res {
	return Res{
		p: q.exprs.map(0)
	}
}

fn wrap_inherited(q Query) Res {
	return Res{
		p: q.wrapped.any(0)
	}
}

fn wrap_direct(q Query) Res {
	return Res{
		p: q.direct.all(0)
	}
}

fn wrap_names(q Query) NameRes {
	it := 'x'
	return NameRes{
		p: q.names.map(it.clone())
	}
}

fn store_all(q Query, mut k Keep) bool {
	return q.exprs.all(mut k)
}

fn mk(n int) []Expr {
	return [Expr{
		op: 'a'.repeat(n)
	}, Expr{
		op: 'b'.repeat(n)
	}]
}

fn use(name string, s string) {
	eprintln('USE \${name} \${voidptr(s.str)}')
	println('\${name} \${s}')
}

fn main() {
	for n in 3 .. 5 {
		mut k := &Keep{}
		store_all(Query{ exprs: mk(n) }, mut k)
		use('all', k.p.op)
		a := wrap_any(Query{ exprs: mk(n) })
		use('any', a.p.op)
		m := wrap_map(Query{ exprs: mk(n) })
		use('map', m.p.op)
		i := wrap_inherited(Query{ wrapped: mk(n) })
		use('inherited', i.p.op)
		d := wrap_direct(Query{ direct: mk(n) })
		use('direct', d.p.op)
		s := wrap_names(Query{ names: ['a'.repeat(n), 'b'.repeat(n)] })
		use('names', *s.p)
	}
}
"

fn test_autofree_user_methods_named_as_builtin_array_methods() {
	root := os.join_path(os.vtmp_dir(), 'autofree_user_array_method_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_user_array_method_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		// `builtin_free_nop` keeps freed blocks, so no address is used twice.
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'builtin_free_nop', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		mut freed := map[string]bool{}
		mut uses := 0
		for line in out.output.split_into_lines() {
			address := line.all_after_last(' ').to_lower().trim_string_left('0x').trim_left('0')
			if line.starts_with('free ptr:') {
				freed[address] = true
			} else if line.starts_with('USE ') {
				uses++
				assert address !in freed, '${jobs} ${line}: ${out.output}'
			}
		}
		assert uses == 12, out.output
		for name in ['all', 'any', 'map', 'inherited', 'direct', 'names'] {
			assert out.output.contains('${name} aaa\n'), out.output
			assert out.output.contains('${name} aaaa\n'), out.output
		}
	}
}
