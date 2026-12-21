import os
import v.tempname

fn test_memory_skill_requires_context_for_allocations_and_argument_construction() {
	root := os.join_path(os.vtmp_dir(), 'memory_skill_allocator_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	prefix := 'import arena
@[allocator]
fn count(values []int) int { return values.len }
'
	accepted := prefix + '@[allocator]
fn work() { assert count([1, 2, 3]) == 3 }
fn main() { work(arena.heap_allocator()) }
'
	examples := [
		accepted,
		prefix + 'fn main() { _ = count(arena.heap_allocator(), [1, 2, 3]) }\n',
		'fn append(mut values []int) { values << 1 }\nfn main() {}\n',
		'fn leaf() int { return [1, 2].len }\nfn main() { _ = leaf() }\n',
	]
	mut paths := []string{}
	for i, example in examples {
		path := os.join_path(root, 'example${i}.v')
		os.write_file(path, example)!
		paths << path
	}
	mut checks := []thread os.Result{}
	for path in paths {
		checks << spawn os.exec([@VEXE, '-gc', 'none', '-explicit-alloc', '-check', path])
	}
	results := checks.wait()
	assert results[0].exit_code == 0, results[0].output
	for failure in results[1..] {
		assert failure.exit_code != 0 && failure.output.contains('-explicit-alloc:'), failure.output
	}
}
