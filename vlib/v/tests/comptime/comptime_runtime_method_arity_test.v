import os

struct DispatchContext {
mut:
	called []string
}

struct DispatchApp {}

fn (app &DispatchApp) one(mut ctx DispatchContext) {
	ctx.called << 'one'
}

fn (app &DispatchApp) many(mut ctx DispatchContext, value string) {
	ctx.called << value
}

fn dispatch_by_arity[A](app &A, mut ctx DispatchContext, enabled bool, args []string) {
	$for method in A.methods {
		if method.args.len > 1 && enabled {
			app.$method(mut ctx, ...args)
		} else {
			app.$method(mut ctx)
		}
	}
}

fn dispatch_by_reversed_arity(app &DispatchApp, mut ctx DispatchContext, enabled bool,
	args []string) {
	$for method in DispatchApp.methods {
		if enabled && method.params.len > 1 {
			app.$method(mut ctx, ...args)
		} else {
			app.$method(mut ctx)
		}
	}
}

fn test_runtime_method_arity_guards() {
	app := &DispatchApp{}
	mut ctx := DispatchContext{}
	dispatch_by_arity(app, mut ctx, true, ['many'])
	assert ctx.called == ['one', 'many']
	ctx.called.clear()
	dispatch_by_arity(app, mut ctx, false, ['many'])
	assert ctx.called == ['one']
	ctx.called.clear()
	dispatch_by_reversed_arity(app, mut ctx, true, ['many'])
	assert ctx.called == ['one', 'many']
	ctx.called.clear()
	dispatch_by_reversed_arity(app, mut ctx, false, ['many'])
	assert ctx.called == ['one']
}

struct OptionalApp {}

fn (app OptionalApp) optional(value ?string) string {
	return value or { 'optional' }
}

fn test_reflected_method_omits_optional_argument() {
	$for method in OptionalApp.methods {
		assert OptionalApp{}.$method() == 'optional'
	}
}

fn test_reflected_method_requires_optional_alias_argument() {
	root := os.join_path(os.vtmp_dir(), 'optional_alias_method_arity_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'arity.v')
	parameters := ['MaybeInt', 'NestedMaybeInt']
	mut source := 'type MaybeInt = ?int
type NestedMaybeInt = MaybeInt
'
	for i, parameter in parameters {
		counter_type := '${parameter}Counter'
		source += '
struct ${counter_type} {
mut:
  hits int
}
fn (mut counter ${counter_type}) touch(value ${parameter}) { _ = value; counter.hits++ }
fn call_alias_${i}() {
  mut counter := ${counter_type}{}
  \$for method in ${counter_type}.methods {
    counter.\$method()
  }
  assert counter.hits == 1
}
'
	}
	source += 'fn main() {
  call_alias_0()
  call_alias_1()
}
'
	os.write_file(path, source)!
	result := os.exec([@VEXE, '-check', path])
	assert result.exit_code != 0, result.output
	for parameter in parameters {
		assert result.output.contains('expected 1 arguments to method ${parameter}Counter.touch, but got 0'), result.output
	}
	os.write_file(path, source.replace('counter.\$method()', 'counter.\$method(?int(7))'))!
	control := os.exec([@VEXE, '-gc', 'none', 'run', path])
	assert control.exit_code == 0, control.output
}

fn test_runtime_dispatch_keeps_invalid_reflected_call_diagnostics() {
	root := os.join_path(os.vtmp_dir(), 'runtime_method_arity_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut lines := ['struct App {}', 'fn (app App) zero() int { return 1 }']
	mut expected := map[int]string{}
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
	lines << 'fn main() {
  check_always_selected()
  invalid_pointer_0(PointerApp{}, true)
  invalid_pointer_1(PointerApp{}, true)
}'.split_into_lines()
	path := os.join_path(root, 'arity.v')
	os.write_file(path, lines.join('\n') + '\n')!
	result := os.exec([@VEXE, '-check', path])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines()
	for line, message in expected {
		assert diagnostics.any(it.contains('arity.v:${line}:') && it.contains(message)), result.output
	}
}
