import os

struct RequiredAllocatorCase {
	name     string
	accepted bool
	source   string
}

fn test_required_allocator_contracts_in_check_and_build() {
	root := os.join_path(os.vtmp_dir(), 'required_allocator_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := [
		RequiredAllocatorCase{
			name:     'pure_recursion'
			accepted: true
			source:   'fn factorial(n int) int { if n < 2 { return 1 }; return n * factorial(n - 1) }
fn main() { _ = factorial(5) }
'
		}
		RequiredAllocatorCase{
			name:     'borrowed_string'
			accepted: true
			source:   "fn length(s string) int { return s.len }\nfn main() { _ = length('value') }\n"
		}
		RequiredAllocatorCase{
			name:     'explicit_allocator_method'
			accepted: true
			source:   'import arena
fn main() {
    allocator := arena.heap_allocator()
    _ = unsafe { allocator.calloc(8) }
}
'
		}
		RequiredAllocatorCase{
			name:     'explicit_fallible_allocator_method'
			accepted: true
			source:   'import arena
fn main() {
    allocator := arena.heap_allocator()
    pointer := unsafe { allocator.try_calloc(8) } or { return }
    _ = pointer
}
'
		}
		RequiredAllocatorCase{
			name:     'explicit_allocator_scope'
			accepted: true
			source:   'import arena
fn unchanged(mut value &u8) { _ = value }
fn main() {
    allocator := arena.heap_allocator()
    mut value := unsafe { &u8(nil) }
    unsafe { allocator.run(mut value, unchanged) }
}
'
		}
		RequiredAllocatorCase{
			name:   'global_allocation'
			source: "const text = 'value'.repeat(2)\nfn main() { _ = text }\n"
		}
		RequiredAllocatorCase{
			name:   'global_allocating_default'
			source: "@[has_globals]\nmodule main\nstruct Item { text string = 'value'.repeat(2) }\n__global item Item\nfn main() { _ = item.text }\n"
		}
		RequiredAllocatorCase{
			name:   'indirect_call'
			source: 'fn one() int { return 1 }
fn invoke(work fn () int) int { return work() }
fn main() { _ = invoke(one) }
'
		}
		RequiredAllocatorCase{
			name:   'foreign_without_contract'
			source: 'fn C.rand() int\nfn main() { _ = C.rand() }\n'
		}
		RequiredAllocatorCase{
			name:     'foreign_noalloc_contract'
			accepted: true
			source:   '@[noalloc]\nfn C.abs(n int) int\nfn main() { _ = C.abs(-1) }\n'
		}
		RequiredAllocatorCase{
			name:   'allocator_name_is_not_a_contract'
			source: 'struct Allocator {}
fn (a Allocator) calloc(size int) &u8 { return unsafe { malloc(size) } }
fn main() { allocator := Allocator{}; _ = allocator.calloc(8) }
'
		}
	]
	for case in cases {
		source := os.join_path(root, case.name + '.c.v')
		os.write_file(source, case.source)!
		for check in [true, false] {
			mut args := [@VEXE, '-explicit-alloc', '-gc', 'none']
			if case.name == 'global_allocating_default' { args << '-enable-globals' }
			if check { args << '-check' }
			args << ['-o', os.join_path(root, case.name), source]
			result := os.exec(args)
			if case.accepted {
				assert result.exit_code == 0, '${case.name}, check=${check}: ${result.output}'
			} else {
				assert result.exit_code != 0, '${case.name}, check=${check}: unexpectedly accepted'
				assert result.output.contains('-explicit-alloc:'), '${case.name}, check=${check}: ${result.output}'
			}
		}
	}
}
