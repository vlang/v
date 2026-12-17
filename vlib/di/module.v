// Copyright (c) 2026 vlang/v. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Module systems for `di`: group providers, declare exports and
// imports, and build one root container from a module graph.
module di

// Module groups related providers. Only `exports` (plus globals) are
// visible to other modules; anything else stays module-private.
pub struct Module {
pub:
	name string
pub mut:
	providers map[string]Provider
	exports   []string
	imports   []string
	is_global bool
}

// new_module creates an empty module with the given name.
pub fn new_module(name string) &Module {
	return &Module{
		name: name
	}
}

// provide registers type `T` inside the module.
pub fn (mut m Module) provide[T](lifetime Lifetime) ! {
	token := default_token[T]()
	if token in m.providers {
		return error('di: provider `${token}` is already registered in module `${m.name}`')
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
	m.providers[token] = Provider{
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

// provide_factory registers a named factory inside the module.
pub fn (mut m Module) provide_factory(token string, lifetime Lifetime, factory fn (mut c Container) !voidptr) ! {
	if token in m.providers {
		return error('di: provider `${token}` is already registered in module `${m.name}`')
	}
	m.providers[token] = Provider{
		token:    token
		lifetime: lifetime
		factory:  factory
	}
}

// provide_named registers type `T` under a custom token inside the module.
pub fn (mut m Module) provide_named[T](token string, lifetime Lifetime) ! {
	if token in m.providers {
		return error('di: provider `${token}` is already registered in module `${m.name}`')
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
	m.providers[token] = Provider{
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

// export marks a provider token as visible to importing modules.
pub fn (mut m Module) export(token string) ! {
	if token !in m.providers {
		return error('di: cannot export unknown provider `${token}` from module `${m.name}`')
	}
	if token !in m.exports {
		m.exports << token
	}
}

// import_module declares a dependency on another module by name.
// Visibility is checked at resolve time: a nested dependency must be
// exported by its module and the requester must import that module
// (or the dependency must be global).
pub fn (mut m Module) import_module(name string) {
	if name !in m.imports {
		m.imports << name
	}
}

// set_global marks the whole module as globally visible.
pub fn (mut m Module) set_global() {
	m.is_global = true
}

// build_container merges modules into one root container.
// It errors on duplicate tokens and on imports of unknown modules.
pub fn build_container(modules []&Module) !&Container {
	mut c := new_container()
	mut seen_modules := map[string]bool{}
	for m in modules {
		if m.name in seen_modules {
			return error('di: duplicate module `${m.name}`')
		}
		seen_modules[m.name] = true
	}
	for m in modules {
		for imp in m.imports {
			if imp !in seen_modules {
				return error('di: module `${m.name}` imports unknown module `${imp}`')
			}
		}
	}
	for m in modules {
		for token, p in m.providers {
			if token in c.providers {
				return error('di: duplicate provider `${token}` (module `${m.name}`)')
			}
			c.providers[token] = p
			c.provider_module[token] = m.name
		}
		c.module_exports[m.name] = m.exports.clone()
		c.module_imports[m.name] = m.imports.clone()
		if m.is_global {
			c.global_modules << m.name
		}
	}
	return c
}
