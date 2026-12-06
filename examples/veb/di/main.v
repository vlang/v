// Dependency injection with veb: one request scope per HTTP request.
//
// Run from this directory with `v run main.v`, then open
// http://localhost:8080/ and http://localhost:8080/users/bob
//
// `Logger` and `UserService` are singletons shared by all requests,
// while `RequestState` is `request` scoped, so every request observes
// its own isolated instance.
module main

import di
import veb

struct Logger {
pub mut:
	prefix string = 'app'
}

fn (l &Logger) log(msg string) string {
	return '[${l.prefix}] ${msg}'
}

struct UserService {
pub mut:
	logger &Logger @[inject]
}

fn (s &UserService) greet(name string) string {
	return s.logger.log('hello, ${name}!')
}

// RequestState is request scoped: each HTTP request gets its own copy.
struct RequestState {
pub mut:
	visits int
}

pub struct Context {
	veb.Context
}

pub struct App {
pub mut:
	container &di.Container
}

@['/']
pub fn (app &App) index(mut ctx Context) veb.Result {
	return app.serve(mut ctx, 'world')
}

@['/users/:name']
pub fn (app &App) user(mut ctx Context, name string) veb.Result {
	return app.serve(mut ctx, name)
}

// serve creates a child scope for the current request, resolves the
// controller dependencies from it, and disposes the scope afterwards.
// Singletons come from the shared parent container, while `request`
// services are created fresh and cached only inside this scope.
fn (app &App) serve(mut ctx Context, name string) veb.Result {
	mut scope := app.container.create_scope()
	defer {
		scope.dispose() or {}
	}
	mut svc := scope.resolve[UserService]() or { return ctx.server_error(err.msg()) }
	mut state := scope.resolve[RequestState]() or { return ctx.server_error(err.msg()) }
	state.visits++
	return ctx.text('${svc.greet(name)} (visit #${state.visits} of this request)')
}

fn main() {
	mut container := di.new_container()
	container.register[Logger](.singleton)!
	container.register[UserService](.singleton)!
	container.register[RequestState](.request)!
	// Warm up the singletons (and run `on_start` hooks) before serving,
	// so request handlers only perform reads on the shared container.
	container.start()!
	mut app := &App{
		container: container
	}
	veb.run[App, Context](mut app, 8080)
}
