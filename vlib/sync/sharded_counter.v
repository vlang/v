module sync

import sync.stdatomic

// shard_bits is log2(shard_count).
const shard_bits = 6

// shard_count is the number of independently updated counter shards.
const shard_count = 1 << shard_bits

// Shard is one cache-line sized slot of a ShardedCounter.
@[aligned: 64]
struct Shard {
mut:
	value u64
}

// ShardedCounter is a counter split into shards, one per calling thread and
// each on its own cache line, so concurrent `add` calls do not contend on a
// single atomic. It is intended for counters that are updated often and read
// rarely. Share one counter between threads through a pointer: struct
// assignment copies the shards.
pub struct ShardedCounter {
mut:
	shards [shard_count]Shard
}

// shard_index returns the shard of the calling thread.
// The multiplicative hash spreads thread IDs whose low bits are aligned,
// like pthread_self values.
@[ignore_overflow; inline]
fn shard_index() int {
	tid := thread_id()
	return int((tid * u64(0x9E3779B97F4A7C15)) >> (64 - shard_bits))
}

// add atomically adds delta to the calling thread's shard.
// The value wraps on overflow, like other unsigned arithmetic.
pub fn (mut c ShardedCounter) add(delta u64) {
	stdatomic.fetch_add_u64(&c.shards[shard_index()].value, delta)
}

// value returns the sum of all shards. It is exact once all add calls have
// finished, but approximate while adds are running, because the shards are
// read one by one.
@[ignore_overflow]
pub fn (c &ShardedCounter) value() u64 {
	mut sum := u64(0)
	for i in 0 .. shard_count {
		sum += stdatomic.load_u64(&c.shards[i].value)
	}
	return sum
}
