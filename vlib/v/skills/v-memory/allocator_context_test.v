import os
import v.tempname

fn test_memory_skill_requires_context_for_allocations_and_argument_construction() {
	root := os.join_path(os.vtmp_dir(), 'memory_skill_allocator_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	prefix := 'import arena
@[allocator]
fn count(values []int) int { return values.len }
'
	accepted := prefix + '@[allocator]
fn work() { assert count([1, 2, 3]) == 3 }
fn main() { work(arena.heap_allocator()) }
'
	os.write_file(source, accepted)!
	command := [@VEXE, '-gc', 'none', '-explicit-alloc', '-check', source]
	result := os.exec(command)
	assert result.exit_code == 0, result.output
	for rejected in [
		prefix + 'fn main() { _ = count(arena.heap_allocator(), [1, 2, 3]) }\n',
		'fn append(mut values []int) { values << 1 }\nfn main() {}\n',
		'fn leaf() int { return [1, 2].len }\nfn main() { _ = leaf() }\n',
	] {
		os.write_file(source, rejected)!
		failure := os.exec(command)
		assert failure.exit_code != 0 && failure.output.contains('-explicit-alloc:'), failure.output
	}
}
