module common

// The prealloc tests in vlib/builtin and vlib/arena are written behind
// `$if prealloc`, so an ordinary `v test` run compiles them but executes none
// of their bodies. CI runs each group with exactly the flags it needs instead.
pub const prealloc_plain_test_files = [
	'vlib/arena/arena_prealloc_test.v',
	'vlib/builtin/map_prealloc_realloc_test.v',
	'vlib/builtin/map_prealloc_test.v',
	'vlib/builtin/prealloc_block_pool_limit_test.v',
	'vlib/builtin/prealloc_discard_test.v',
	'vlib/builtin/prealloc_hugepage_test.v',
	'vlib/builtin/prealloc_pool_test.v',
	'vlib/builtin/prealloc_realloc_shrink_test.v',
	'vlib/builtin/prealloc_scope_ownership_test.v',
	'vlib/builtin/prealloc_scope_reenter_test.v',
	'vlib/builtin/prealloc_scope_size_test.v',
	'vlib/builtin/prealloc_string_test.v',
	'vlib/builtin/prealloc_v_realloc_test.v',
]

pub const prealloc_stats_test_files = [
	'vlib/builtin/prealloc_pool_release_mapped_test.v',
	'vlib/builtin/prealloc_stats_test.v',
]

pub const prealloc_limits_test_files = [
	'vlib/builtin/prealloc_limits_test.v',
]

pub const prealloc_cleanup_test_files = [
	'vlib/builtin/prealloc_cleanup_test.v',
]

pub const prealloc_track_heap_test_files = [
	'vlib/builtin/prealloc_track_heap_test.v',
]

// run_prealloc_tests builds and runs every prealloc test group with the flags
// it needs. `extra_vflags` carries the C compiler selection of the CI job.
pub fn run_prealloc_tests(extra_vflags []string) {
	exec_args(['v', ...extra_vflags, '-prealloc', '-gc', 'none', 'test', ...prealloc_plain_test_files])
	exec_args(['v', ...extra_vflags, '-prealloc', '-gc', 'none', '-d', 'prealloc_stats', 'test',
		...prealloc_stats_test_files])
	exec_args(['v', ...extra_vflags, '-prealloc', '-gc', 'none', '-d', 'prealloc_limits', 'test',
		...prealloc_limits_test_files])
	exec_args(['v', ...extra_vflags, '-prealloc', '-gc', 'none', '-d', 'prealloc_cleanup', 'test',
		...prealloc_cleanup_test_files])
	exec_args(['v', ...extra_vflags, '-prealloc', '-gc', 'none', '-d', 'track_heap', '-d',
		'track_heap_test_stub', 'test', ...prealloc_track_heap_test_files])
}
