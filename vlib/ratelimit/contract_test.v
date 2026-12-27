// vtest build: !windows // sync.Mutex.try_lock requires -d windows_7 on Windows
module ratelimit

struct ContractClock {
mut:
	now i64
}

fn test_try_allow_shares_refill_and_stats_with_allow() {
	mut clk := &ContractClock{ now: 1000 }
	clock := fn [clk] () i64 { return clk.now }
	mut b := new_token_bucket_with_clock(TokenBucketConfig{ rate_per_sec: 10.0, burst: 2 }, clock)
	assert b.try_allow()!
	assert b.allow()
	assert !b.try_allow()!
	s := b.try_stats()!
	assert s.allowed == 2 && s.denied == 1
	clk.now += 100 // refill one token at 10/s
	assert b.try_allow()!
	assert b.try_stats()!.allowed == 3
	assert b.stats().denied == 1
}

fn test_try_allow_under_concurrency() {
	mut b := new_token_bucket(TokenBucketConfig{ rate_per_sec: 1000000.0, burst: 100 })
	done_ch := chan bool{cap: 4}
	for _ in 0 .. 4 {
		spawn fn [mut b, done_ch] () {
			for _ in 0 .. 25 {
				b.try_allow() or { assert err.msg().contains('lock busy') }
				_ := b.try_stats() or { BucketStats{} }
			}
			done_ch <- true
		}()
	}
	for _ in 0 .. 4 {
		_ := <-done_ch
	}
	s := b.stats()
	assert s.allowed + s.denied == 100
}
