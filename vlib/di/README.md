# di

Attribute-based dependency injection and service container for V,
inspired by NestJS, Go's Fx/Dig/Wire, and existing V work (Vest, West).

```v
import di

struct Logger {
pub mut:
	prefix string = 'app'
}

struct UserService {
pub mut:
	logger &Logger @[inject]
}

struct UserController {
pub mut:
	users  &UserService @[inject]
	logger &Logger      @[inject: 'app_logger']
}

fn main() {
	mut c := di.new_container()
	c.register[Logger](.singleton)!
	c.register_named[Logger]('app_logger', .singleton)!
	c.register[UserService](.singleton)!
	c.register[UserController](.singleton)!
	ctrl := c.resolve[UserController]()!
	println(ctrl.users.logger.prefix)
	c.start()!
	c.dispose()!
}
```

Generic providers use the full type name, including qualified arguments such as
`Box[time.Time]`. Plain types keep their short tokens. Use explicit names for plain
types with the same name from different modules.

`@[inject]` resolves by field type name. `@[inject: 'token']`
resolves by named token. `@[inject: optional]` and `?&T` tolerate
missing providers (`?&T` becomes `none`, `optional` on `&T` is skipped).

Automatic providers preserve field defaults. A reference field without `@[inject]`
needs a non-nil default or an explicit factory.

Typed registrations check the requested type before resolving or injecting a service.
A type mismatch returns an error even for optional fields. With raw factories or
`use_instance`, the caller must supply a pointer to the exact type that consumers expect.

Only `&T` and `?&T` fields can be auto-wired. Value fields with
`@[inject]` return an error. Interface fields (`Repo`) cannot be
rebuilt from a `voidptr`, so they return a guidance error; wire them
with an explicit factory instead:

```v oksyntax
c.register_factory('ctrl', .singleton, fn (mut cc di.Container) !voidptr {
	mut ctrl := &Ctrl{}
	ctrl.repo = cc.resolve_by_token[SqlRepo]('repo')!
	return voidptr(ctrl)
})!
```

## API

- `new_container() &Container` creates an empty root container.
- `register[T](lifetime)` registers `T` under its type name.
- `register_named[T](token, lifetime)` registers `T` under a token.
- `register_factory(token, lifetime, factory)` registers a factory.
- `register_with_hooks(token, lifetime, factory, start, stop)` adds hooks.
- `use_instance(token, instance)` pre-registers an existing pointer.
- `resolve[T]() !&T` resolves by type name.
- `resolve_by_token[T](token) !&T` resolves a named token as `&T`.
- `resolve_ptr(token) !voidptr` resolves a token to a raw pointer.
- `inject[T](mut instance)` fills `@[inject]` fields on a value.
- `create_scope() &Container` creates a request-scoped child container.
- `start() !` boots singletons and calls `on_start` in creation order. On a request
  scope, it also starts request services already resolved in that scope.
- `dispose() !` runs `on_stop` in reverse creation order and clears the cache.
  If a hook fails, disposal continues through all remaining hooks and returns
  the first error after clearing the cache.

## Lifetimes

- `singleton` shares one instance with child scopes. Registering the same token
  in a child scope creates a separate binding that the child owns and disposes.
- `transient`: a new instance on every resolve, never cached.
- `request`: cached per scope; behaves as transient on the root.

```v oksyntax
mut scope := c.create_scope()
svc := scope.resolve[UserService]()!
```

## Lifecycle

```v oksyntax
pub interface Initializable {
mut:
	on_init() !
}
```

`register[T]` auto-wires `on_init`, `on_start` and `on_stop` via
comptime checks. Manual factories should call `on_init` themselves
or use `register_with_hooks` for start/stop behaviour.

## Modules

Group providers, control visibility with exports/imports, and build
one root container from a graph:

```v oksyntax
import di

mut users := di.new_module('users')
users.provide[UserService](.singleton)!
users.export('UserService')!
mut app := di.new_module('app')
app.provide[UserController](.singleton)!
app.import_module('users')
mut c := di.build_container([users, app])!
```

Non-exported providers are invisible to other modules during nested
resolves; globals (`set_global`) are visible everywhere. Top-level
resolves stay permissive for tests. Duplicate tokens, duplicate
modules, and unknown imports are build errors.

## Circular dependencies

A resolution stack tracks the active chain. Cycles return an error
such as `di: circular dependency detected: CycleA -> CycleB -> CycleA`.
Keep graphs acyclic; where a cycle is unavoidable, break it with a
factory and lazy `resolve_ptr` inside the method, not the constructor.

## Web scoping

`di` does not depend on `veb`. Create one scope per request and inject
controllers from it. See `examples/veb/di/` for a runnable app:

```v oksyntax
mut scope := app.container.create_scope()
defer {
	scope.dispose() or {}
}
mut svc := scope.resolve[UserService]()!
```

Singletons stay shared while `request` services stay isolated per scope.
Warm up singletons with `container.start()` before serving: warmed lookups
only read the shared container, while creating new singletons while serving
is not synchronized (`Container` performs no internal locking).

## Trade-offs

- Field injection uses comptime `$for field in T.fields` plus runtime
  token maps. There is no full runtime reflection on resolve.
- Named tokens are strings; typos fail at resolve time, not compile time.
- `request` on the root behaves as transient by design.
- Module privacy is enforced on nested resolves only.