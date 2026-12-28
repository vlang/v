import os

struct RequiredAllocatorCase {
	name     string
	accepted bool
	source   string
}

const required_allocator_root = os.join_path(os.vtmp_dir(), 'required_allocator_${os.getpid()}')

fn testsuite_end() {
	os.rmdir_all(required_allocator_root) or {}
}

fn test_required_allocator_contracts_in_check_and_build() {
	os.mkdir(required_allocator_root)!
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
	mut groups := map[string][]RequiredAllocatorCase{}
	for case in cases {
		group := if case.name == 'global_allocating_default' {
			'globals'
		} else if case.accepted {
			'accepted'
		} else {
			'rejected'
		}
		groups[group] << case
	}
	for name, group in groups {
		check_required_allocator_group(name, group)!
	}
}

fn check_required_allocator_group(name string, cases []RequiredAllocatorCase) ! {
	dir := os.join_path(required_allocator_root, name)
	os.mkdir(dir)!
	// Keep each case reachable and give its diagnostics a distinct source file.
	mut calls := []string{cap: cases.len}
	for case in cases {
		source := case.source.replace_once('fn main()', 'fn ${case.name}()')
		os.write_file(os.join_path(dir, '${case.name}.c.v'), source)!
		calls << '\t${case.name}()'
	}
	os.write_file(os.join_path(dir, 'main.v'), 'fn main() {\n${calls.join('\n')}\n}\n')!
	mut args := [@VEXE, '-explicit-alloc', '-gc', 'none']
	if name == 'globals' {
		args << '-enable-globals'
	}
	accepted := cases[0].accepted
	if !accepted {
		// Global initialization can exhaust the default limit on its own.
		args << ['-nocolor', '-message-limit', '1000']
	}
	output := os.join_path(required_allocator_root, '${name}_program')
	for check in [true, false] {
		flags := if check { ['-check'] } else { []string{} }
		result := os.exec([...args, ...flags, '-o', output, dir])
		if accepted {
			assert result.exit_code == 0, '${name}, check=${check}: ${result.output}'
			continue
		}
		assert result.exit_code != 0, '${name}, check=${check}: unexpectedly accepted'
		mut rejected := map[string]bool{}
		for line in result.output.split_into_lines() {
			location, _ := line.split_once(': error: -explicit-alloc:') or { continue }
			file := location.all_before_last(':').all_before_last(':')
			rejected[os.file_name(file)] = true
		}
		for case in cases {
			assert '${case.name}.c.v' in rejected, '${case.name}, check=${check}: ${result.output}'
		}
	}
}
