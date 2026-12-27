// Copyright (c) 2026 vlang/v. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// The `di` module provides a small dependency injection and service
// container inspired by NestJS, Go's Fx/Dig and Wire. Services are
// registered by type or by named token, wired with `@[inject]`
// attributes, and resolved with singleton, transient or request
// lifetimes plus optional lifecycle hooks.
module di

// Lifetime controls how the container caches instances.
pub enum Lifetime {
	singleton
	transient
	request
}

// Initializable is called after injection, before the service is used.
pub interface Initializable {
mut:
	on_init() !
}

// Startable is called by `Container.start` after the container is built.
pub interface Startable {
mut:
	on_start() !
}

// Stoppable is called by `Container.dispose` in reverse creation order.
pub interface Stoppable {
mut:
	on_stop() !
}

// Provider describes one registered token.
pub struct Provider {
pub:
	token     string
	type_name string
	lifetime  Lifetime
pub mut:
	factory  fn (mut c Container) !voidptr = unsafe { nil }
	start_fn ?fn (voidptr) !
	stop_fn  ?fn (voidptr) !
}

// Container holds providers and cached instances.
pub struct Container {
pub mut:
	providers        map[string]Provider
	instances        map[string]voidptr
	parent           ?&Container
	resolution_stack []string
	creation_order   []string
	// module metadata, populated by `build_container`
	provider_module map[string]string
	module_exports  map[string][]string
	module_imports  map[string][]string
	global_modules  []string
}

// new_container creates an empty root container.
pub fn new_container() &Container {
	return &Container{}
}

// default_token returns the registration token for `T`.
fn default_token[T]() string {
	return type_token(typeof[T]().name)
}

fn type_token(name string) string {
	// Keep qualified arguments intact and preserve existing short tokens for plain types.
	return if name.contains('[') { name } else { name.all_after_last('.') }
}

// type_name_of returns the readable name of a value, used to derive
// injection tokens from field types.
fn type_name_of[T](_ T) string {
	return typeof[T]().name
}

// cast_ptr converts a stored `voidptr` back to the field type `T`.
// The caller guarantees the pointer really is a `T`.
fn cast_ptr[T](ptr voidptr, _ T) T {
	unsafe {
		return T(ptr)
	}
}

struct Injection {
	enabled bool
	token   string
}

// inject_token parses `@[inject]` style field attributes.
// It returns whether the field is an injection point and the optional
// token (`''` means resolve by type, `'optional'` means optional).
fn inject_token(attrs []string) Injection {
	for attr in attrs {
		t := attr.trim_space()
		if t == 'inject' {
			return Injection{ enabled: true }
		}
		if t.starts_with('inject:') {
			val := t['inject:'.len..].trim_space().trim('\'"')
			return Injection{ enabled: true, token: val }
		}
		if t.starts_with('inject') {
			rest := t['inject'.len..].trim_space()
			if rest.starts_with(':') {
				return Injection{ enabled: true, token: rest[1..].trim_space().trim('\'"') }
			}
		}
	}
	return Injection{}
}

// Strip one reference while preserving the module and any nested pointer.
fn injected_type_name(full string) !string {
	if full.starts_with('?&') {
		return full[2..]
	}
	if full.starts_with('&') {
		return full[1..]
	}
	return error('di: `@[inject]` requires a reference field, got `${full}`')
}

// find_provider looks up a provider in this container or its parents.
fn (c &Container) find_provider(token string) ?Provider {
	if token in c.providers {
		return c.providers[token] or { none }
	}
	if p := c.parent {
		return p.find_provider(token)
	}
	return none
}

// is_scope reports whether this container is a child scope.
fn (c &Container) is_scope() bool {
	return c.parent != none
}

// is_visible checks module visibility for nested resolutions.
// Top-level and unscoped (manually registered) tokens are always visible.
fn (c &Container) is_visible(requester_token string, dep_token string) bool {
	if c.provider_module.len == 0 {
		return true
	}
	requester_mod := c.provider_module[requester_token] or { return true }
	dep_mod := c.provider_module[dep_token] or { return true }
	if requester_mod == '' || dep_mod == '' {
		return true
	}
	if requester_mod == dep_mod {
		return true
	}
	if dep_mod in c.global_modules {
		return true
	}
	exports := c.module_exports[dep_mod] or { return false }
	if dep_token !in exports {
		return false
	}
	imports := c.module_imports[requester_mod] or { return false }
	return dep_mod in imports
}

// register_factory registers a named provider with an explicit factory.
pub fn (mut c Container) register_factory(token string, lifetime Lifetime, factory fn (mut c Container) !voidptr) ! {
	if token in c.providers {
		return error('di: provider `${token}` is already registered')
	}
	c.providers[token] = Provider{
		token:    token
		lifetime: lifetime
		factory:  factory
	}
}

// register_with_hooks registers a factory plus optional lifecycle hooks.
// It is used by `register` and can be used directly for factories that
// need `on_start` or `on_stop` behaviour.
pub fn (mut c Container) register_with_hooks(token string, lifetime Lifetime, factory fn (mut c Container) !voidptr, start_fn ?fn (voidptr) !, stop_fn ?fn (voidptr) !) ! {
	if token in c.providers {
		return error('di: provider `${token}` is already registered')
	}
	c.providers[token] = Provider{
		token:    token
		lifetime: lifetime
		factory:  factory
		start_fn: start_fn
		stop_fn:  stop_fn
	}
}

// The heap slot preserves T's field defaults while injection fills references.
struct ProviderSlot[T] {
mut:
	value T
}

fn (mut c Container) new_injected[T]() !&T {
	mut slot := &ProviderSlot[T]{}
	$for field in T.fields {
		$if field.typ is $pointer {
			if !inject_token(field.attrs).enabled && isnil(slot.value.$(field.name)) {
				return error('di: reference field `${typeof[T]().name}.${field.name}` needs a default or an explicit factory')
			}
		}
	}
	c.inject(mut slot.value)!
	return &slot.value
}

// register registers type `T` under its default token (the type name).
// The generated factory preserves field defaults, injects `@[inject]` fields and
// calls `on_init` when `T` implements `Initializable`.
pub fn (mut c Container) register[T](lifetime Lifetime) ! {
	token := default_token[T]()
	if token in c.providers {
		return error('di: provider `${token}` is already registered')
	}
	start_fn := fn (ptr voidptr) ! {
		$if T is Startable {
			mut inst := unsafe { &T(ptr) }
			inst.on_start()!
		}
	}
	stop_fn := fn (ptr voidptr) ! {
		$if T is Stoppable {
			mut inst := unsafe { &T(ptr) }
			inst.on_stop()!
		}
	}
	c.providers[token] = Provider{
		token:     token
		lifetime:  lifetime
		type_name: typeof[T]().name
		factory:   fn (mut cc Container) !voidptr {
			mut inst := cc.new_injected[T]()!
			$if T is Initializable {
				inst.on_init()!
			}
			return voidptr(inst)
		}
		start_fn:  start_fn
		stop_fn:   stop_fn
	}
}

// register_named registers type `T` under a custom token. It behaves
// like `register` but allows multiple named instances of the same type.
pub fn (mut c Container) register_named[T](token string, lifetime Lifetime) ! {
	if token in c.providers {
		return error('di: provider `${token}` is already registered')
	}
	start_fn := fn (ptr voidptr) ! {
		$if T is Startable {
			mut inst := unsafe { &T(ptr) }
			inst.on_start()!
		}
	}
	stop_fn := fn (ptr voidptr) ! {
		$if T is Stoppable {
			mut inst := unsafe { &T(ptr) }
			inst.on_stop()!
		}
	}
	c.providers[token] = Provider{
		token:     token
		lifetime:  lifetime
		type_name: typeof[T]().name
		factory:   fn (mut cc Container) !voidptr {
			mut inst := cc.new_injected[T]()!
			$if T is Initializable {
				inst.on_init()!
			}
			return voidptr(inst)
		}
		start_fn:  start_fn
		stop_fn:   stop_fn
	}
}

// use_instance pre-registers an existing instance under `token`.
// Future resolves reuse the same pointer. It errors when the token is
// already taken by a cached instance.
pub fn (mut c Container) use_instance(token string, instance voidptr) ! {
	if token in c.instances {
		return error('di: instance `${token}` is already registered')
	}
	if token !in c.providers {
		c.providers[token] = Provider{
			token:    token
			lifetime: .singleton
			factory:  fn [instance] (mut _ Container) !voidptr {
				return instance
			}
		}
	}
	c.instances[token] = instance
	if token !in c.creation_order {
		c.creation_order << token
	}
}

// resolve_ptr resolves a token to a raw pointer, applying lifetimes,
// request scoping, circular detection and module visibility.
//
// Cached lookups return without touching the resolution stack, so resolving
// warmed singletons from concurrent scopes only reads the shared container
// and never mutates it.
pub fn (mut c Container) resolve_ptr(token string) !voidptr {
	if token in c.instances {
		// A nested resolve runs while its requester is still on the stack,
		// so cached providers stay hidden from modules that may not see
		// them. Top-level resolves stay permissive by design.
		if c.resolution_stack.len > 0 {
			requester := c.resolution_stack.last()
			if !c.is_visible(requester, token) {
				return error('di: provider `${token}` is not exported to `${requester}` (missing export or import)')
			}
		}
		return c.instances[token] or { return error('di: corrupt instance for `${token}`') }
	}
	if token in c.resolution_stack {
		mut chain := c.resolution_stack.clone()
		chain << token
		return error('di: circular dependency detected: ' + chain.join(' -> '))
	}
	c.resolution_stack << token
	defer {
		c.resolution_stack.delete_last()
	}
	// Module visibility for nested resolutions covers own and inherited
	// providers alike: delegating to the parent re-enters resolve_ptr with
	// an empty chain there, so the edge is checked here beforehand.
	if c.resolution_stack.len >= 2 {
		requester := c.resolution_stack[c.resolution_stack.len - 2]
		if !c.is_visible(requester, token) {
			return error('di: provider `${token}` is not exported to `${requester}` (missing export or import)')
		}
	}
	if token in c.providers {
		p := c.providers[token] or { return error('di: corrupt provider for `${token}`') }
		match p.lifetime {
			.singleton {
				// A local registration shadows the parent. Only inherited
				// singletons delegate to the container that registered them.
				ptr := p.factory(mut c)!
				c.instances[token] = ptr
				if token !in c.creation_order {
					c.creation_order << token
				}
				return ptr
			}
			.transient {
				return p.factory(mut c)!
			}
			.request {
				if c.is_scope() {
					ptr := p.factory(mut c)!
					c.instances[token] = ptr
					if token !in c.creation_order {
						c.creation_order << token
					}
					return ptr
				}
				return p.factory(mut c)!
			}
		}
	}
	if mut par := c.parent {
		if _ := par.find_provider(token) {
			p := par.find_provider(token) or { return error('di: corrupt provider for `${token}`') }
			match p.lifetime {
				.singleton {
					return par.resolve_ptr(token)
				}
				.transient, .request {
					ptr := p.factory(mut c)!
					if p.lifetime == .request && c.is_scope() {
						c.instances[token] = ptr
						if token !in c.creation_order {
							c.creation_order << token
						}
					}
					return ptr
				}
			}
		}
	}
	return error('di: no provider registered for token `${token}`')
}

// Check the registration before invoking a factory or casting a cached pointer.
// Raw factories and use_instance rely on the caller for type safety.
fn (mut c Container) resolve_typed(token string, expected string) !voidptr {
	if provider := c.find_provider(token) {
		if provider.type_name != '' && provider.type_name != expected {
			return error('di: provider `${token}` has type `${provider.type_name}`, expected `${expected}`')
		}
	}
	return c.resolve_ptr(token)
}

// resolve resolves type `T` by its default token.
pub fn (mut c Container) resolve[T]() !&T {
	return c.resolve_by_token[T](default_token[T]())
}

// resolve_by_token resolves a named token and casts it to `&T`.
// It is the typed companion of `resolve_ptr` for `@[inject: 'name']`.
pub fn (mut c Container) resolve_by_token[T](token string) !&T {
	ptr := c.resolve_typed(token, typeof[T]().name)!
	unsafe {
		return &T(ptr)
	}
}

// inject fills `@[inject]` fields on an existing instance.
// `@[inject]` resolves by field type name, `@[inject: 'token']` by
// named token, `@[inject: optional]` and `?&T` tolerate missing
// providers. Interface fields (`Repo`) cannot be auto-wired from a
// `voidptr` and produce a descriptive error; wire them with an
// explicit factory instead.
pub fn (mut c Container) inject[T](mut instance T) ! {
	$for field in T.fields {
		injection := inject_token(field.attrs)
		$if field.typ is $interface {
			if injection.enabled {
				return error('di: cannot auto-inject interface field `${typeof[T]().name}.${field.name}`; register a factory for `${typeof[T]().name}` that assigns it from `resolve_by_token[Concrete](token)!`')
			}
		} $else $if field.typ is $pointer {
			if injection.enabled {
				expected := injected_type_name(type_name_of(instance.$(field.name)))!
				mut token := injection.token
				is_optional := token == 'optional'
				if token == '' || is_optional {
					token = type_token(expected)
				}
				if is_optional {
					if _ := c.find_provider(token) {
						ptr := c.resolve_typed(token, expected)!
						instance.$(field.name) = cast_ptr(ptr, instance.$(field.name))
					}
				} else {
					ptr := c.resolve_typed(token, expected)!
					instance.$(field.name) = cast_ptr(ptr, instance.$(field.name))
				}
			}
		} $else $if field.typ is $option {
			if injection.enabled {
				expected := injected_type_name(type_name_of(instance.$(field.name)))!
				mut token := injection.token
				if token == '' || token == 'optional' {
					token = type_token(expected)
				}
				if _ := c.find_provider(token) {
					ptr := c.resolve_typed(token, expected)!
					instance.$(field.name) = cast_ptr(ptr, instance.$(field.name))
				} else {
					instance.$(field.name) = none
				}
			}
		} $else {
			if injection.enabled {
				return error('di: `@[inject]` is only supported on `&T` and `?&T` fields (`${typeof[T]().name}.${field.name}`)')
			}
		}
	}
}

// create_scope creates a child container for request scoping.
// Singletons are shared with the parent, `request` instances are
// cached per scope, transients are never cached. It takes an immutable
// receiver so scopes can be created from shared references, e.g. inside
// web handlers that only have `&App`. The scope shares the root module
// metadata so nested resolves enforce the same visibility rules.
pub fn (c &Container) create_scope() &Container {
	return &Container{
		parent:          c
		provider_module: c.provider_module
		module_exports:  c.module_exports
		module_imports:  c.module_imports
		global_modules:  c.global_modules
	}
}

// start instantiates registered singletons and calls `on_start` in creation order
// for instances owned by this container, including already resolved request services.
// Call it after registering and pre-resolving the services that must boot.
pub fn (mut c Container) start() ! {
	// instantiate any singletons that were registered but not yet resolved
	singletons := c.providers.keys()
	for token in singletons {
		p := c.providers[token] or { continue }
		if p.lifetime == .singleton && token !in c.instances {
			_ := c.resolve_ptr(token)!
		}
	}
	for token in c.creation_order {
		if token in c.instances {
			p := c.find_provider(token) or { continue }
			if f := p.start_fn {
				ptr := c.instances[token] or { continue }
				f(ptr)!
			}
		}
	}
}

// dispose calls `on_stop` in reverse creation order and clears the
// cached instances of this container (scopes only clear their own).
// If hooks fail, dispose finishes cleanup and returns the first error.
pub fn (mut c Container) dispose() ! {
	mut first_err := IError(none)
	for i := c.creation_order.len - 1; i >= 0; i-- {
		token := c.creation_order[i]
		if token in c.instances {
			// Request instances are owned by the scope but their providers
			// are usually registered on an ancestor, so look the provider
			// up through the scope chain to find its stop hook.
			p := c.find_provider(token) or { continue }
			if f := p.stop_fn {
				ptr := c.instances[token] or { continue }
				f(ptr) or {
					if first_err is none {
						first_err = err
					}
				}
			}
		}
	}
	c.instances.clear()
	c.creation_order.clear()
	c.resolution_stack.clear()
	if first_err !is none {
		return first_err
	}
}
