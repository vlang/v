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

type MaybeInt = ?int

type NestedMaybeInt = MaybeInt

struct MaybeIntCounter {
mut:
	hits int
}

fn (mut counter MaybeIntCounter) touch(value MaybeInt) {
	_ = value
	counter.hits++
}

struct NestedMaybeIntCounter {
mut:
	hits int
}

fn (mut counter NestedMaybeIntCounter) touch(value NestedMaybeInt) {
	_ = value
	counter.hits++
}

fn test_reflected_methods_accept_explicit_aliased_option_arguments() {
	mut direct := MaybeIntCounter{}
	$for method in MaybeIntCounter.methods {
		direct.$method(?int(7))
	}
	assert direct.hits == 1

	mut nested := NestedMaybeIntCounter{}
	$for method in NestedMaybeIntCounter.methods {
		nested.$method(?int(7))
	}
	assert nested.hits == 1
}
