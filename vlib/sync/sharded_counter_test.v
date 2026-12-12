// vtest vflags: -check-overflow
import sync

fn test_zero_value() {
	mut c := sync.ShardedCounter{}
	assert c.value() == 0
	c.add(5)
	c.add(7)
	assert c.value() == 12
}

fn test_shards_are_cache_line_padded() {
	// shard_count shards, each padded to one 64-byte cache line.
	assert sizeof(sync.ShardedCounter) == 64 * 64
}

fn test_concurrent_add() {
	threads := 8
	iterations := 50_000
	mut c := &sync.ShardedCounter{}
	done := chan bool{cap: threads}
	for _ in 0 .. threads {
		spawn fn [c, done, iterations] () {
			for _ in 0 .. iterations {
				c.add(1)
			}
			done <- true
		}()
	}
	for _ in 0 .. threads {
		_ = <-done
	}
	assert c.value() == u64(threads * iterations)
}

fn test_add_wraps_like_unsigned_arithmetic() {
	mut c := sync.ShardedCounter{}
	c.add(max_u64)
	c.add(2)
	assert c.value() == 1
}

fn test_value_wraps_across_shards() {
	mut c := &sync.ShardedCounter{}
	done := chan bool{cap: 2}
	for _ in 0 .. 2 {
		spawn fn [c, done] () {
			c.add(max_u64)
			done <- true
		}()
	}
	for _ in 0 .. 2 {
		_ = <-done
	}
	// Two shards of max_u64 wrap their sum, whether or not they collide.
	assert c.value() == max_u64 - 1
}
