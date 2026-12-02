# Dependency injection with veb

A minimal veb app showing per-request dependency injection scopes with
the `di` module: singletons (`Logger`, `UserService`) are shared by all
requests, while `RequestState` is `request` scoped, so every request gets
its own isolated instance.

## Quick Start

Run from this directory with

```bash
v run main.v
```

then open `http://localhost:8080/` and `http://localhost:8080/users/bob`.

Reloading `/users/bob` always reports `visit #1 of this request`,
proving the `request` service is never shared between requests.

## How it works

`main` builds one root `di.Container` and warms up its singletons with
`container.start()` before serving. Each handler creates a child scope
with `container.create_scope()`, resolves its dependencies from that
scope, and disposes it with `defer`:

```v oksyntax
mut scope := app.container.create_scope()
defer {
	scope.dispose() or {}
}
mut svc := scope.resolve[UserService]()!
```

`Container` performs no internal locking, so warm up all singletons
before calling `veb.run`: request handlers then only read the shared
container, while `request` instances live and die inside their own
scope. See `vlib/di/README.md` and the `Dependency Injection` section
of `doc/docs.md` for the full module documentation.
