module pool

import time

// ConnSource hands out PooledConn values and keeps every one it created, so a
// test can inspect and mutate the connection the pool is actually holding.
@[heap]
struct ConnSource {
mut:
	conns     []&PooledConn
	fail_next int
	failures  int
	made      int
}

// create is the factory handed to new_connection_pool.
fn conn_source(mut src ConnSource) fn () !&ConnectionPoolable {
	return fn [mut src] () !&ConnectionPoolable {
		if src.failures < src.fail_next {
			src.failures++
			return error('connection creation failed')
		}
		src.made++
		mut conn := &PooledConn{
			id: 'c${src.made}'
		}
		src.conns << conn
		return conn
	}
}

@[heap]
struct PooledConn {
	validated ?chan bool
mut:
	healthy    bool = true
	close_flag bool
	reset_flag bool
	closed     int
	resets     int
	id         string
}

fn (mut c PooledConn) validate() !bool {
	if validated := c.validated {
		_ = validated.try_push(true)
	}
	return c.healthy
}

fn (mut c PooledConn) close() ! {
	if c.close_flag {
		return error('simulated close error')
	}
	c.closed++
}

fn (mut c PooledConn) reset() ! {
	if c.reset_flag {
		return error('simulated reset error')
	}
	c.resets++
}

fn test_connection_pool_config_defaults() {
	config := ConnectionPoolConfig{}
	assert config.max_conns == 20
	assert config.min_idle_conns == 5
	assert config.max_lifetime == time.hour
	assert config.idle_timeout == 30 * time.minute
	assert config.get_timeout == 5 * time.second
	assert config.retry_base_delay == time.second
	assert config.max_retry_delay == 30 * time.second
	assert config.max_retry_attempts == 5
}

fn test_new_connection_pool_rejects_every_invalid_config_field() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)

	mut rejected := 0
	invalid := [
		ConnectionPoolConfig{
			max_conns: -1
		},
		ConnectionPoolConfig{
			max_conns: 0
		},
		ConnectionPoolConfig{
			max_conns:      2
			min_idle_conns: -1
		},
		ConnectionPoolConfig{
			max_conns:      2
			min_idle_conns: 3
		},
		ConnectionPoolConfig{
			max_lifetime: -1
		},
		ConnectionPoolConfig{
			idle_timeout: -1
		},
		ConnectionPoolConfig{
			max_lifetime: 5 * time.second
			idle_timeout: 10 * time.second
		},
		ConnectionPoolConfig{
			get_timeout: -1
		},
		ConnectionPoolConfig{
			retry_base_delay: -1
		},
		ConnectionPoolConfig{
			max_retry_delay: -1
		},
		ConnectionPoolConfig{
			max_retry_attempts: -1
		},
	]
	for config in invalid {
		rejected++
		if _ := new_connection_pool(factory, config) {
			assert false, 'invalid config #${rejected} was accepted'
		} else {
			assert err.code() == 0
		}
	}
	assert rejected == invalid.len
}

fn test_invalid_config_is_rejected_before_any_connection_is_created() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)

	for config in [
		ConnectionPoolConfig{
			max_conns: 0
		},
		ConnectionPoolConfig{
			max_lifetime: -1
		},
		ConnectionPoolConfig{
			idle_timeout: time.minute
			max_lifetime: time.second
		},
	] {
		if _ := new_connection_pool(factory, config) {
			assert false, 'invalid config was accepted'
		}
	}
	assert src.made == 0
	assert src.conns.len == 0
}

fn test_boundary_configs_are_accepted() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)

	// min_idle_conns equal to max_conns, and every duration at its zero limit.
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:          2
		min_idle_conns:     2
		max_lifetime:       0
		idle_timeout:       0
		get_timeout:        0
		retry_base_delay:   0
		max_retry_delay:    0
		max_retry_attempts: 0
	})!
	// Zero lifetime and idle limits expire connections immediately. Only check
	// that the configuration is accepted; acquisition can legitimately time out.
	p.close()
	assert src.made >= 2
	assert p.stats().total_conns == 0
}

fn test_zero_get_timeout_uses_available_connections() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:          2
		min_idle_conns:     2
		get_timeout:        0
		retry_base_delay:   0
		max_retry_delay:    0
		max_retry_attempts: 0
	})!
	defer {
		p.close()
	}
	assert p.stats().total_conns == 2
	c1 := p.get()!
	c2 := p.get()!
	assert p.stats().active_conns == 2
	if _ := p.get() {
		assert false, 'an exhausted pool with zero get_timeout must fail'
	} else {
		assert err.msg() == 'Connection acquisition timeout'
	}
	p.put(c1)!
	c3 := p.get()!
	assert (c3 as PooledConn).id == (c1 as PooledConn).id
	p.put(c2)!
	p.put(c3)!
	assert p.stats().active_conns == 0
}

fn test_update_config_rejects_invalid_values_and_keeps_the_pool_usable() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      4
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	defer {
		p.close()
	}

	// Every malformed replacement is refused ...
	for config in [
		ConnectionPoolConfig{
			max_conns: 0
		},
		ConnectionPoolConfig{
			max_conns:      2
			min_idle_conns: 9
		},
		ConnectionPoolConfig{
			idle_timeout: time.hour
			max_lifetime: time.second
		},
		ConnectionPoolConfig{
			max_retry_attempts: -1
		},
	] {
		if _ := p.update_config(config) {
			assert false, 'invalid update was accepted'
		}
	}

	// ... and the previous configuration is untouched, so min_idle is still 1.
	c1 := p.get()!
	c2 := p.get()!
	assert p.stats().active_conns == 2
	p.put(c1)!
	p.put(c2)!
	assert p.stats().total_conns <= 4
	assert p.stats().total_conns >= 1
}

fn test_update_config_grows_the_idle_connection_count() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      6
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	defer {
		p.close()
	}
	assert p.stats().idle_conns == 1

	p.update_config(ConnectionPoolConfig{
		max_conns:      6
		min_idle_conns: 3
		idle_timeout:   time.minute
	})!

	// The config change signals an eviction, which drives the maintenance
	// thread to top the idle pool back up.
	timer := time.new_stopwatch()
	for p.stats().idle_conns < 3 && timer.elapsed() < 2 * time.second {
		time.sleep(time.millisecond)
	}
	assert p.stats().idle_conns >= 3
	assert p.stats().total_conns >= 3
}

fn test_update_config_shrinking_max_conns_keeps_the_pool_usable() {
	validated := chan bool{cap: 1}
	factory := fn [validated] () !&ConnectionPoolable {
		return &PooledConn{
			validated: validated
		}
	}
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		max_conns:      5
		min_idle_conns: 3
		idle_timeout:   time.minute
	})!
	defer {
		p.close()
	}
	assert p.stats().total_conns == 3
	// Discard the validation signal from pool construction.
	mut initial_validation := false
	_ = validated.try_pop(mut initial_validation)

	// Wait for the configuration change to trigger a validation pass over the idle pool.
	p.update_config(ConnectionPoolConfig{
		max_conns:      3
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	select {
		_ := <-validated {
		}
		2 * time.second {
			assert false, 'maintenance did not validate the idle connections after the update'
			return
		}
	}

	assert p.stats().total_conns == 3
	c := p.get()!
	assert p.stats().active_conns == 1
	p.put(c)!
	assert p.stats().active_conns == 0
}

fn test_update_config_on_a_closed_pool_errors() {
	mut src := &ConnSource{}
	factory := conn_source(mut src)
	mut p := new_connection_pool(factory, ConnectionPoolConfig{
		min_idle_conns: 1
		idle_timeout:   time.minute
	})!
	p.close()

	if _ := p.update_config(ConnectionPoolConfig{
		min_idle_conns: 2
		idle_timeout:   time.minute
	}) {
		assert false, 'update_config accepted a closed pool'
	} else {
		assert err.msg() == 'Connection pool is closed'
	}
}
