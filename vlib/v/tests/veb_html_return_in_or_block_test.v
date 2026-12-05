module main

import os
import veb

struct Context {
	veb.Context
mut:
	called string
}

struct App {
mut:
	continued bool
}

struct Order {}

fn get_order(valid bool) !Order {
	if valid {
		return Order{}
	}
	return error('missing order')
}

fn should_return_early() bool {
	return true
}

fn (mut app App) index(mut ctx Context) veb.Result {
	record := get_order(false) or {
		ctx.res.set_status(.not_found)
		return $veb.html('templates/veb_html_return_in_or_block_test.html')
	}
	_ = record
	app.continued = true
	return ctx.text('continued')
}

fn (mut app App) if_return(mut ctx Context) veb.Result {
	if should_return_early() {
		ctx.res.set_status(.not_found)
		return $veb.html('templates/veb_html_return_in_or_block_test.html')
	}
	app.continued = true
	return $veb.html('templates/veb_html_return_in_or_block_test.html')
}

fn test_veb_html_return_in_or_block_does_not_continue() {
	mut app := App{}
	mut ctx := Context{}
	_ = app.index(mut ctx)
	assert !app.continued
	assert ctx.res.status_code == 404
	assert ctx.res.body.trim_space() == 'Order not found!'
}

fn test_veb_html_return_in_if_block_does_not_continue() {
	mut app := App{}
	mut ctx := Context{}
	_ = app.if_return(mut ctx)
	assert !app.continued
	assert ctx.res.status_code == 404
	assert ctx.res.body.trim_space() == 'Order not found!'
}

struct ImplicitContextApp {}

fn (app &ImplicitContextApp) index() veb.Result {
	ctx.called = 'index'
	return veb.no_result()
}

fn (app &ImplicitContextApp) route(mut ctx Context, value string) veb.Result {
	ctx.called = value
	return veb.no_result()
}

fn dispatch_implicit_context[A](app &A, mut ctx Context, name string, args []string) {
	$for method in A.methods {
		if method.name == name {
			if method.args.len > 1 {
				app.$method(mut ctx, ...args)
			} else {
				app.$method(mut ctx)
			}
		}
	}
}

fn test_runtime_method_dispatch_uses_implicit_veb_context() {
	app := &ImplicitContextApp{}
	mut ctx := Context{}
	dispatch_implicit_context(app, mut ctx, 'index', [])
	assert ctx.called == 'index'
	dispatch_implicit_context(app, mut ctx, 'route', ['route'])
	assert ctx.called == 'route'
}

fn test_reflected_method_argument_diagnostics() {
	root := os.join_path(os.vtmp_dir(), 'runtime_method_arity_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'arity.v')
	mut lines := ['type MaybeInt = ?int', 'type NestedMaybeInt = MaybeInt']
	mut expected := map[int]string{}
	mut calls := []string{}
	for i, parameter in ['MaybeInt', 'NestedMaybeInt'] {
		counter_type := '${parameter}Counter'
		lines << '
struct ${counter_type} {
mut:
  hits int
}
fn (mut counter ${counter_type}) touch(value ${parameter}) { _ = value; counter.hits++ }
fn call_alias_${i}() {
  mut counter := ${counter_type}{}
  \$for method in ${counter_type}.methods {'.split_into_lines()
		expected[lines.len + 1] = 'expected 1 arguments to method ${counter_type}.touch, but got 0'
		lines << '    counter.\$method()
  }
  assert counter.hits == 1
}'.split_into_lines()
		calls << '  call_alias_${i}()'
	}

	lines << ['struct App {}', 'fn (app App) zero() int { return 1 }']
	for i, condition in ['', 'if method.name == "zero"', 'if app.\$method() == 1',
		'if app.\$(method.name)() == 1'] {
		call := 'app.\$method(1)'
		body := if condition == '' { call } else { '${condition} { ${call} }' }
		lines << ['fn invalid_call_${i}() {', '  app := App{}', '  \$for method in App.methods {']
		expected[lines.len + 1] = 'expected 0 arguments to method App.zero, but got 1'
		lines << ['    ${body}', '  }', '}']
	}
	lines << 'struct BranchApp {}
fn (app BranchApp) zero() int { return 1 }
fn (app BranchApp) one(value int) int { return value }
fn check_always_selected() {
  app := BranchApp{}
  enabled := false
  \$for method in BranchApp.methods {
    if method.name == "zero" || enabled {'.split_into_lines()
	expected[lines.len + 1] = 'expected 0 arguments to method BranchApp.zero, but got 1'
	lines << ['      app.\$method(1)', '    }', '  }', '}']

	lines << 'struct Counter { value int }
struct PointerApp {}
fn (app PointerApp) change(mut pointer &Counter) {}'.split_into_lines()
	for i, argument in ['mut value', 'pointer'] {
		lines << 'fn invalid_pointer_${i}(app PointerApp, enabled bool) {
  mut value := Counter{}
  mut pointer := &value
  \$for method in PointerApp.methods {
    if method.name == "change" && enabled {'.split_into_lines()
		expected[lines.len + 1] = 'method `change` parameter `pointer` is `mut'
		lines << ['      app.\$method(${argument})', '    }', '  }', '}']
	}
	os.write_file(os.join_path(root, 'context.v'), 'import veb
struct Context {}
struct VebApp {}
fn (app VebApp) index() veb.Result { return veb.no_result() }
fn missing_mut(app VebApp) {
  mut ctx := Context{}
  \$for method in VebApp.methods {
    \$if method.name == "index" {
      app.\$method(ctx)
    }
  }
}
fn wrong_type(app VebApp) {
  mut number := 1
  \$for method in VebApp.methods {
    \$if method.name == "index" {
      app.\$method(mut number)
    }
  }
}
')!
	lines << 'fn main() {'
	lines << calls
	lines << '  check_always_selected()
  invalid_pointer_0(PointerApp{}, true)
  invalid_pointer_1(PointerApp{}, true)
  missing_mut(VebApp{})
  wrong_type(VebApp{})
}'.split_into_lines()
	os.write_file(path, lines.join('\n') + '\n')!
	result := os.exec([@VEXE, '-check', root])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains('error: '))
	for line, message in expected {
		assert diagnostics.any(it.contains('arity.v:${line}:') && it.contains(message)), result.output
	}
	assert diagnostics.any(it.contains('context.v:9:') && it.contains('method `index` parameter `ctx` is `mut')), result.output
	assert diagnostics.any(it.contains('context.v:17:') && it.contains('cannot use `int`') && it.contains('in argument 1 to `VebApp.index`')), result.output
}
