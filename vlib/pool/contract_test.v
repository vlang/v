module pool

import time

struct ContractConn {
mut:
	healthy bool
}

fn (mut c ContractConn) validate() !bool {
	return c.healthy
}

fn (mut c ContractConn) close() ! {}

fn (mut c ContractConn) reset() ! {}

fn create_contract_factory(mut arr []&ConnectionPoolable) fn () !&ConnectionPoolable {
	return fn [mut arr] () !&ConnectionPoolable {
		conn := &ContractConn{ healthy: true }
		arr << conn
		return conn
	}
}

fn test_try_get_uses_the_same_lease_state_as_get() {
	mut test_conns := []&ConnectionPoolable{}
	factory := create_contract_factory(mut test_conns)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      2
		min_idle_conns: 1
		idle_timeout:   5 * time.minute
		max_lifetime:   10 * time.minute
		get_timeout:    10 * time.millisecond
	})!
	defer {
		p.close()
	}
	first := p.try_get() or { panic('one idle connection was configured') }
	assert p.stats().active_conns == 1
	// No idle connection is available and creation is at capacity.
	assert p.try_get() == none
	assert p.stats().active_conns == 1
	second := p.get()!
	assert p.stats().active_conns == 2
	p.put(second)!
	p.put(first)!
	assert p.stats().active_conns == 0
}

fn test_try_get_is_non_blocking_under_contention() {
	mut test_conns := []&ConnectionPoolable{}
	factory := create_contract_factory(mut test_conns)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      2
		min_idle_conns: 1
		idle_timeout:   5 * time.minute
		max_lifetime:   10 * time.minute
		get_timeout:    10 * time.millisecond
	})!
	defer {
		p.close()
	}
	done_ch := chan bool{cap: 4}
	for _ in 0 .. 4 {
		spawn fn [mut p, done_ch] () {
			for i in 0 .. 20 {
				if conn := p.try_get() {
					p.put(conn)!
				}
				if i % 5 == 0 {
					_ := p.stats()
				}
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. 4 {
		_ := <-done_ch
	}
	assert p.stats().active_conns == 0
}
