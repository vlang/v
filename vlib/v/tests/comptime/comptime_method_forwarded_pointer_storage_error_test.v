import os

const forwarded_pointer_error_prelude = 'module main

struct Context {
mut:
	value int
}

struct App {}

fn (_ App) index(mut ctx &Context) {
	ctx.value++
}

'

struct ForwardedPointerErrorCase {
	name   string
	source string
}

fn test_reflected_mut_pointer_storage_through_generic_forwarders() {
	root := os.join_path(os.vtmp_dir(), 'reflected_forwarded_pointer_storage_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := [
		ForwardedPointerErrorCase{
			name:   'direct'
			source: 'fn OUTER[A](app A, mut ctx Context) {
	INNER[A](app, mut ctx)
}

fn ENTRY() {
	mut ctx := Context{}
	OUTER(App{}, mut ctx)
}
'
		},
		ForwardedPointerErrorCase{
			name:   'deep'
			source: 'fn middle[A](apps A, mut ctx Context) {
	INNER(apps[0], mut ctx)
}

fn OUTER[A](app A, mut ctx Context) {
	middle[[]A]([app], mut ctx)
}

fn ENTRY() {
	mut ctx := Context{}
	OUTER(App{}, mut ctx)
}
'
		},
		ForwardedPointerErrorCase{
			name:   'recursive'
			source: 'fn OUTER[A](app A, mut ctx Context, depth int) {
	if depth > 0 {
		OUTER[A](app, mut ctx, depth - 1)
	} else {
		INNER[A](app, mut ctx)
	}
}

fn ENTRY() {
	mut ctx := Context{}
	OUTER(App{}, mut ctx, 3)
}
'
		},
		ForwardedPointerErrorCase{
			name:   'generic_method'
			source: 'struct ForwardingApp {}

fn (_ ForwardingApp) index(mut ctx &Context) {
	ctx.value++
}

fn (app ForwardingApp) forward[X](mut ctx Context) {
	INNER[ForwardingApp](app, mut ctx)
}

fn OUTER[A](app A, mut ctx Context) {
	app.forward[int](mut ctx)
}

struct HealthyApp {}

fn (_ HealthyApp) forward[X](mut ctx Context) {
	ctx.value++
}

fn ENTRY() {
	mut ctx := Context{}
	OUTER(HealthyApp{}, mut ctx)
	OUTER(ForwardingApp{}, mut ctx)
}
'
		},
	]
	mut lines := forwarded_pointer_error_prelude.split_into_lines()
	mut calls := []string{}
	mut expected_lines := []int{}
	for case in cases {
		// Give each case a separate generic instantiation and diagnostic location.
		inner := 'inner_${case.name}'
		entry := 'check_${case.name}'
		lines << [
			'fn ${inner}[A](app A, mut user_context Context) {',
			'\t\$for method in A.methods {',
			"\t\t\$if method.name == 'index' {",
		]
		expected_lines << lines.len + 1
		lines << ['\t\t\tapp.\$method(mut user_context)', '\t\t}', '\t}', '}']
		lines << case.source.replace_each(['INNER', inner, 'OUTER', 'outer_${case.name}', 'ENTRY',
			entry]).split_into_lines()
		calls << '\t${entry}()'
	}
	lines << 'fn main() {'
	lines << calls
	lines << '}'
	path := os.join_path(root, 'forwarded_pointer_errors.v')
	os.write_file(path, lines.join('\n') + '\n')!
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-cc', 'clang', '-check', path])
	assert result.exit_code == 1, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
	assert diagnostics.len == cases.len, result.output
	for line in expected_lines {
		location := '${os.file_name(path)}:${line}:'
		assert diagnostics.any(it.contains(location)
			&& it.contains('method `index` parameter `ctx` is `mut ctx &Context`')
			&& it.contains('pass `mut` of a `&Context` variable')), result.output
	}
}
