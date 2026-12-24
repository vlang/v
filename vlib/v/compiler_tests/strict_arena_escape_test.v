import os
import v.cmdexec

struct ArenaCase {
	name     string
	accepted bool
	needle   string
	source   string
}

const arena_helper = 'module harena\n\n' +
	'pub struct Config {}\n' +
	'pub struct Arena {}\n' +
	'pub struct Temp {}\n' +
	'pub struct Allocator {}\n' +
	'pub struct LifetimeToken { pub id int }\n\n' +
	'pub fn new(_ Config) Arena { return Arena{} }\n' +
	'pub fn temp(_ Config) Temp { return Temp{} }\n' +
	'pub fn lifetime_token(_ voidptr) LifetimeToken { return LifetimeToken{} }\n' +
	'pub fn (a &Arena) alloc(_ int) &u8 { return unsafe { nil } }\n' +
	'pub fn (a &Arena) alloc_slice(_ int) []u8 { return []u8{} }\n' +
	'pub fn (a &Arena) temp_begin() Temp { return Temp{} }\n' +
	'pub fn (a &Arena) allocator() Allocator { return Allocator{} }\n' +
	'pub fn (a Allocator) calloc(_ int) &u8 { return unsafe { nil } }\n' +
	'pub fn (a Allocator) enter() int { return 0 }\n' +
	'pub fn (a Allocator) run[T](mut ctx T, work fn (mut T)) { work(mut ctx) }\n'

const arena_preamble = 'module main\n\nimport harena\n\n'

// test_strict_arena_escape_checks compiles source fixtures with -strict-arena
// in both -check and C-output build modes, asserting the expected diagnostics.
fn test_strict_arena_escape_checks() {
	root := os.join_path(os.vtmp_dir(), 'strict_arena_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	cases := [
		ArenaCase{
			name:     'scalar_copy'
			accepted: true
			source:   arena_preamble + 'fn value() int {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\treturn unsafe { p[0] }\n}\nfn main() { assert value() == 0 }\n'
		}
		ArenaCase{
			name:     'clone_copy'
			accepted: true
			source:   arena_preamble + 'fn value() string {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\ts := unsafe { tos(p, 4) }\n\treturn s.clone()\n}\nfn main() { _ = value() }\n'
		}
		ArenaCase{
			name:     'str_copy'
			accepted: true
			source:   arena_preamble + 'fn value() string {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\ts := unsafe { tos(p, 4) }\n\treturn s.str()\n}\nfn main() { _ = value() }\n'
		}
		ArenaCase{
			name:     'bytes_copy'
			accepted: true
			source:   arena_preamble + 'fn value() []u8 {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\ts := unsafe { tos(p, 4) }\n\treturn s.bytes()\n}\nfn main() { _ = value() }\n'
		}
		ArenaCase{
			name:     'arena_factory'
			accepted: true
			source:   arena_preamble + 'fn make() harena.Arena { return harena.new(harena.Config{}) }\nfn main() { _ = make() }\n'
		}
		ArenaCase{
			name:     'local_slice_use'
			accepted: true
			source:   arena_preamble + 'fn value() int {\n\ta := harena.new(harena.Config{})\n\tmut s := a.alloc_slice(4)\n\ts[0] = 7\n\treturn s[0]\n}\nfn main() { assert value() == 7 }\n'
		}
		ArenaCase{
			name:     'return_direct'
			accepted: false
			needle:   'returns an arena-derived value'
			source:   arena_preamble + 'fn leaked() &u8 {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\treturn p\n}\nfn main() { _ = leaked() }\n'
		}
		ArenaCase{
			name:     'return_assigned'
			accepted: false
			needle:   'returns an arena-derived value'
			source:   arena_preamble + 'fn leaked() &u8 {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\tq := p\n\treturn q\n}\nfn main() { _ = leaked() }\n'
		}
		ArenaCase{
			name:     'return_cast'
			accepted: false
			needle:   'returns an arena-derived value'
			source:   arena_preamble + 'fn leaked() &u8 {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\tq := &u8(p)\n\treturn q\n}\nfn main() { _ = leaked() }\n'
		}
		ArenaCase{
			name:     'return_slice'
			accepted: false
			needle:   'returns an arena-derived value'
			source:   arena_preamble + 'fn leaked() []u8 {\n\ta := harena.new(harena.Config{})\n\ts := a.alloc_slice(8)\n\treturn s\n}\nfn main() { _ = leaked() }\n'
		}
		ArenaCase{
			name:     'return_token'
			accepted: false
			needle:   'returns an arena-derived value'
			source:   arena_preamble + 'fn leaked() harena.LifetimeToken {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\tt := harena.lifetime_token(p)\n\treturn t\n}\nfn main() { _ = leaked() }\n'
		}
		ArenaCase{
			name:     'return_through_field'
			accepted: false
			needle:   'returns an arena-derived value'
			source:   arena_preamble + 'struct Holder { p &u8 }\nfn leaked() &u8 {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\th := Holder{p: p}\n\treturn h.p\n}\nfn main() { _ = leaked() }\n'
		}
		ArenaCase{
			name:     'global_store'
			accepted: false
			needle:   'stores an arena-derived value in global'
			source:   arena_preamble + '__global saved &u8 = unsafe { nil }\nfn leak() {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\tsaved = p\n}\nfn main() { leak() }\n'
		}
		ArenaCase{
			name:     'field_store'
			accepted: false
			needle:   'stores an arena-derived value in field'
			source:   arena_preamble + 'struct Holder { mut: p &u8 }\nfn leak(mut h Holder) {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\th.p = p\n}\nfn main() { mut h := Holder{p: unsafe { nil }}; leak(mut h) }\n'
		}
		ArenaCase{
			name:     'closure_return'
			accepted: false
			needle:   'captures an arena-derived value in an escaping closure'
			source:   arena_preamble + 'fn leaked() fn () &u8 {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\treturn fn [p] () &u8 { return p }\n}\nfn main() { _ = leaked() }\n'
		}
		ArenaCase{
			name:     'spawn_arg'
			accepted: false
			needle:   'passes an arena-derived value to a spawned scope'
			source:   arena_preamble + 'fn worker(p &u8) { _ = unsafe { p[0] } }\nfn leak() {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\tspawn worker(p)\n}\nfn main() { leak() }\n'
		}
		ArenaCase{
			name:     'allocator_calloc_return'
			accepted: false
			needle:   'returns an arena-derived value'
			source:   arena_preamble + 'fn leaked() &u8 {\n\ta := harena.new(harena.Config{})\n\talloc := a.allocator()\n\tp := unsafe { alloc.calloc(4) }\n\treturn p\n}\nfn main() { _ = leaked() }\n'
		}
	]
	env := {
		'VJOBS': '1'
	}
	for case in cases {
		case_dir := os.join_path(root, case.name)
		helper_dir := os.join_path(case_dir, 'harena')
		os.mkdir_all(helper_dir) or { panic(err) }
		os.write_file(os.join_path(helper_dir, 'harena.v'), arena_helper) or { panic(err) }
		source := os.join_path(case_dir, 'main.v')
		os.write_file(source, case.source) or { panic(err) }
		for mode in ['check', 'build'] {
			result := run_arena_fixture(source, os.join_path(root, '${case.name}.c'), mode, env,
				'-strict-arena')
			assert (result.exit_code == 0) == case.accepted, '${case.name} ${mode}: ${result.output}'
			if !case.accepted {
				assert result.output.contains('strict-arena'), '${case.name} ${mode}: ${result.output}'
				assert result.output.contains(case.needle), '${case.name} ${mode}: ${result.output}'
			}
		}
	}
}

// test_strict_arena_opt_in confirms the same escape is accepted without the flag.
fn test_strict_arena_opt_in() {
	root := os.join_path(os.vtmp_dir(), 'strict_arena_opt_in_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	helper_dir := os.join_path(root, 'harena')
	os.mkdir_all(helper_dir) or { panic(err) }
	os.write_file(os.join_path(helper_dir, 'harena.v'), arena_helper) or { panic(err) }
	source := os.join_path(root, 'main.v')
	program := arena_preamble + 'fn leaked() &u8 {\n\ta := harena.new(harena.Config{})\n\tp := unsafe { a.alloc(4) }\n\treturn p\n}\nfn main() { _ = leaked() }\n'
	os.write_file(source, program) or { panic(err) }
	result := run_arena_fixture(source, os.join_path(root, 'main.c'), 'build', {
		'VJOBS': '1'
	})
	assert result.exit_code == 0, result.output
}

fn run_arena_fixture(source string, output string, mode string, env map[string]string,
	flags ...string) os.Result {
	mut args := ['-enable-globals', '-gc', 'none', ...flags]
	if mode == 'check' {
		args << '-check'
	} else {
		args << ['-o', output]
	}
	args << source
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', env)
}
