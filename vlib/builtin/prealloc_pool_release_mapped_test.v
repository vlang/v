// Regression test: trimming the block pool returns memory to the OS, so the
// live mapped-bytes counter must drop with it. Otherwise the counter drifts
// up on every trim and allocation limits reject mappings that are no longer
// backed by anything.
// vtest vflags: -prealloc -gc none -d prealloc_stats
module builtin

fn test_prealloc_pool_release_reduces_mapped_bytes() {
	$if prealloc && !windows {
		$if !prealloc_no_recycle ? {
			$if prealloc_stats ? {
				before := prealloc_stats_snapshot()
				assert before.enabled
				scope := unsafe { prealloc_scope_begin() }
				mut total := 0
				for _ in 0 .. 4 {
					chunk := []u8{len: 2 * 1024 * 1024, init: 1}
					total += chunk.len
				}
				assert total == 8 * 1024 * 1024
				unsafe { prealloc_scope_leave(scope) }
				unsafe { prealloc_scope_free_after(scope) }
				assert prealloc_block_pool_idle_bytes() >= i64(total)
				// Returning every pooled block to the OS must also return its
				// bytes to the mapped total.
				unsafe { prealloc_block_pool_set_limit(0) }
				assert prealloc_block_pool_idle_bytes() == 0
				after := prealloc_stats_snapshot()
				assert after.mapped_bytes == before.mapped_bytes
			}
		}
	}
}
