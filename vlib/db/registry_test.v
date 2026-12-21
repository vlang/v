module db

import os
import sync
import time

@[heap]
struct RegistryTestState {
mut:
	mu       &sync.Mutex = sync.new_mutex()
	connects int
}

struct RegistryTestFactory {
	state &RegistryTestState
	path  string
}

fn (factory RegistryTestFactory) connect() !&Driver {
	mut state := factory.state
	state.mu.lock()
	state.connects++
	state.mu.unlock()
	return open(DriverConfig{ kind: .sqlite, path: factory.path })!
}

struct RegistryStatelessFactory {
	path string
}

fn (factory RegistryStatelessFactory) connect() !&Driver {
	return open(DriverConfig{ kind: .sqlite, path: factory.path })!
}

fn registry_test_path() string {
	return os.join_path(os.vtmp_dir(), 'db_registry_${os.getpid()}_${time.now().unix_nano()}.db')
}

fn test_register_and_open_named_uses_registered_factory() {
	path := registry_test_path()
	defer { os.rm(path) or {} }
	mut state := &RegistryTestState{}
	register('test_sqlite_named', RegistryTestFactory{
		state: state
		path:  path
	})!
	mut database := open_named('test_sqlite_named', max_open_conns: 1, max_idle_conns: 1)!
	defer { database.close() or {} }
	database.exec('create table users (name text)')!
	database.exec_param_many('insert into users (name) values (?)', ['alice'])!
	assert database.exec_one('select name from users')!.val(0) == 'alice'
	assert state.connects == 1
}

fn test_register_rejects_duplicate_and_empty_names() {
	register('test_sqlite_duplicate', RegistryStatelessFactory{ path: ':memory:' })!
	if _ := register('test_sqlite_duplicate', RegistryStatelessFactory{ path: ':memory:' }) {
		assert false, 'duplicate registration must fail'
	} else {
		assert err.msg() == 'db: driver `test_sqlite_duplicate` is already registered'
	}
	if _ := register('', RegistryStatelessFactory{ path: ':memory:' }) {
		assert false, 'empty registration must fail'
	} else {
		assert err.msg() == 'db: driver name must not be empty'
	}
}

fn test_open_named_rejects_unknown_driver() {
	if _ := open_named('test_sqlite_missing', max_open_conns: 1) {
		assert false, 'unknown driver must fail'
	} else {
		assert err.msg() == 'db: driver `test_sqlite_missing` is not registered'
	}
}

fn test_open_direct_returns_a_working_single_connection() {
	path := registry_test_path()
	defer { os.rm(path) or {} }
	mut conn := open_direct(DriverConfig{ kind: .sqlite, path: path })!
	defer { conn.close() or {} }
	conn.exec('create table numbers (n integer)')!
	conn.exec('insert into numbers (n) values (7)')!
	assert conn.exec_one('select n from numbers')!.val(0) == '7'
}

fn registry_open_worker(name string, result chan string) {
	mut database := open_named(name, max_open_conns: 2) or {
		result <- err.msg()
		return
	}
	defer { database.close() or {} }
	row := database.exec_one('select 1') or {
		result <- err.msg()
		return
	}
	result <- row.val(0)
}

fn test_open_named_is_safe_for_concurrent_lookups() {
	mut state := &RegistryTestState{}
	register('test_sqlite_concurrent', RegistryTestFactory{
		state: state
		path:  ':memory:'
	})!
	result := chan string{cap: 4}
	mut workers := []thread{}
	for _ in 0 .. 4 {
		workers << spawn registry_open_worker('test_sqlite_concurrent', result)
	}
	for _ in 0 .. 4 {
		value := <-result
		assert value == '1'
	}
	for worker in workers {
		worker.wait()
	}
	assert state.connects == 4
}
