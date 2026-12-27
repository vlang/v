// vtest build: !windows // sync.Mutex.try_lock requires -d windows_7 on Windows
module metrics

fn test_try_entry_points_share_state_with_blocking_entry_points() {
	mut r := new_registry()
	c := r.try_counter('requests')!
	c.try_add(2, {
		'route': '/a'
	})!
	assert c.try_get({
		'route': '/a'
	})! == 2.0
	c.add(3, {
		'route': '/a'
	})
	assert c.get({
		'route': '/a'
	}) == 5.0

	g := r.try_gauge('queue_depth')!
	g.try_set(4.0, {})!
	g.try_inc(1.5, {})!
	assert g.try_get({})! == 5.5
	g.set(1.0, {})
	assert g.get({}) == 1.0

	h := r.try_histogram('latency', [0.1, 0.5])!
	h.try_record(0.2, {})!
	assert h.try_bucket_counts({})! == [0, 1, 1]
	assert h.try_sum({})! == 0.2
	assert h.try_count({})! == 1
	h.record(0.7, {})
	assert h.bucket_counts({}) == [0, 1, 2]
	assert h.sum({}) == 0.2 + 0.7
	assert h.count({}) == 2

	out := r.try_to_prometheus()!
	assert out.contains('requests{route="/a"} 5')
	assert out.contains('queue_depth 1')
	assert out.contains('latency_count{} 2')
	assert out == r.to_prometheus()
}

fn test_try_registration_shares_registry_state() {
	mut r := new_registry()
	_ := r.try_counter('hits')!
	_ := r.counter('hits')
	_ := r.try_gauge('load')!
	_ := r.gauge('load')
	_ := r.try_histogram('durations', [1.0])!
	_ := r.histogram('durations', [1.0])
	assert r.try_to_prometheus()!.contains('# TYPE hits counter')
}

fn test_try_and_blocking_entry_points_under_concurrency() {
	mut r := new_registry()
	mut c := r.counter('events')
	mut g := r.gauge('level')
	mut h := r.histogram('size', [10.0])
	done_ch := chan bool{cap: 4}
	for id in 0 .. 4 {
		spawn fn [mut c, mut g, mut h, done_ch, id] () {
			for i in 0 .. 50 {
				if (id + i) % 2 == 0 {
					c.add(1, {})
					g.inc(1, {})
					h.record(1.0, {})
				} else {
					c.try_add(1, {}) or { assert err.msg().contains('lock busy') }
					g.try_inc(1, {}) or { assert err.msg().contains('lock busy') }
					h.try_record(1.0, {}) or { assert err.msg().contains('lock busy') }
				}
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. 4 {
		_ := <-done_ch
	}
	// try_ calls may legitimately fail with 'lock busy'; blocking calls always
	// succeed, so each instrument records between 100 and 200 successes.
	for val in [c.get({}), g.get({}), f64(h.count({})), h.sum({})] {
		assert val >= 100 && val <= 200
	}
	_ := r.try_to_prometheus() or { '' }
}
