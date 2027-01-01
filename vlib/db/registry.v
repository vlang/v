@[has_globals]
module db

import sync

// The registry is process-global, like Go's sql.Register. Factories stay
// registered for the lifetime of the process: there is no unregister, because
// a pool may still hold a factory reference after a driver stops being useful.
// Registration normally happens during startup, but it is safe to call it
// concurrently with lookups or other registrations - both sides take the same
// read/write lock, so the map is never read while it is being written.
__global (
	driver_registry_mutex &sync.RwMutex
	driver_registry       map[string]DriverFactory
)

fn init() {
	driver_registry_mutex = sync.new_rwmutex()
}

// register makes factory available to open_named under name.
//
// Names are process-global and must be non-empty and unique. Registering an
// existing name returns an error instead of silently replacing the factory
// that pools may already be using. register is safe for concurrent use: it
// blocks on driver_registry_mutex.lock until the write lock is acquired, with
// no timeout or bounded try_ variant.
pub fn register(name string, factory DriverFactory) ! {
	if name == '' {
		return error('db: driver name must not be empty')
	}
	driver_registry_mutex.lock()
	defer { driver_registry_mutex.unlock() }
	if name in driver_registry {
		return error('db: driver `${name}` is already registered')
	}
	driver_registry[name] = factory
}

fn driver_factory(name string) !DriverFactory {
	driver_registry_mutex.rlock()
	defer { driver_registry_mutex.runlock() }
	return driver_registry[name] or {
		return error('db: driver `${name}` is not registered')
	}
}

// open_named constructs a lazily connected pool for a factory registered with
// register. An unknown name is reported immediately; connection errors are
// reported when a connection is first acquired, like open_pooled.
// It blocks on driver_registry_mutex.rlock until the read lock is acquired,
// with no timeout or bounded try_ variant; it performs no network IO itself.
pub fn open_named(name string, cfg PoolConfig) !&DB {
	factory := driver_factory(name)!
	return &DB{ pool: new_pool(factory, cfg) }
}
