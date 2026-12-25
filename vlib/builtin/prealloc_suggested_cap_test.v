// vtest vflags: -prealloc -gc none -d prealloc_stats -d prealloc_limits
// Tests for the suggested prealloc cap and its reports.
// Run with:
//   v -prealloc -gc none -d prealloc_stats -d prealloc_limits test vlib/builtin/prealloc_suggested_cap_test.v
module builtin

import os

const suggested_page = u64(4096)

fn test_prealloc_suggested_cap_small_reach() {
	assert prealloc_suggested_cap(0) == 0
	assert prealloc_suggested_cap(1) == suggested_page
	assert prealloc_suggested_cap(100) == suggested_page
}

fn test_prealloc_suggested_cap_exact_boundary() {
	// 32 KiB plus a quarter is 40 KiB, already page aligned.
	assert prealloc_suggested_cap(u64(32) * 1024) == u64(40) * 1024
}

fn test_prealloc_suggested_cap_rounds_up() {
	// One byte more pushes 40 KiB past a page boundary.
	assert prealloc_suggested_cap(u64(32) * 1024 + 1) == u64(44) * 1024
}

fn test_prealloc_suggested_cap_saturates() {
	assert prealloc_suggested_cap(u64(1) << 62) == u64(1) << 62
	assert prealloc_suggested_cap(u64(0xFFFFFFFFFFFFFFFF)) == u64(1) << 62
}

fn test_prealloc_cap_is_reported_on_limit_hit() {
	$if prealloc && prealloc_limits ? {
		root := os.join_path(os.vtmp_dir(), 'v_prealloc_suggested_cap_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		src := os.join_path(root, 'main.v')
		// The first allocation starts the thread arena, so the hit below is
		// reported against a known mapped reach, not the initial block.
		os.write_file(src, 'fn main() {\n\tunsafe { malloc(1) }\n\tunsafe { prealloc_set_limit(1024 * 1024) }\n\tunsafe { malloc(20 * 1024 * 1024) }\n}\n') or {
			panic(err)
		}
		bin := os.join_path(root, 'program')
		compile := os.exec([@VEXE, '-prealloc', '-gc', 'none', '-d', 'prealloc_limits', '-d',
			'prealloc_stats', '-o', bin, src])
		assert compile.exit_code == 0, compile.output
		run := os.exec([bin])
		assert run.exit_code != 0, run.output
		assert run.output.contains('limit: 1048576 bytes'), run.output
		assert run.output.contains('suggested cap >= 20480 KB'), run.output
	}
}
