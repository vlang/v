import os

// A synthetic if block inserted after checking (the pointer-equality helper)
// must not consume a scope-drop slot that belongs to the next source scope.
const struct_pointer_eq_scope_drop_source = r"struct Node {
	n int
}
struct Holder {
	name string
}
fn main() {
	a := &Node{1}
	b := &Node{2}
	if a == b {
		h := Holder{'x'.repeat(3)}
		println(h.name)
	}
}
"

// When a preceding none check lets codegen elide the `or` block, the checker's
// recorded scope slot for that block must still be consumed in order.
const elided_or_block_scope_drop_source = r"struct Val {
	s string
}
struct Restart {
mut:
	value ?Val
}
type SeqOption = Restart | int
fn main() {
	option := SeqOption(Restart{
		value: Val{'xy'}
	})
	match option {
		Restart {
			if option.value != none {
				given := option.value or { Val{} }
				println(given.s)
			}
		}
		else {}
	}
}
"

// An elided `or` block with its own nested scope records one slot per scope;
// codegen must consume all of them, not just the slot of the `or` block.
const elided_or_block_nested_scope_drop_source = r"struct Val {
	s string
}
struct Restart {
mut:
	value ?Val
}
fn main() {
	r := Restart{
		value: Val{'xy'}
	}
	i := 1
	if r.value != none {
		given := r.value or {
			if i > 100 {
				tmp := 'q'.repeat(3)
				println(tmp)
			}
			Val{}
		}
		println(given.s)
	}
	if i > 0 {
		after := 'z'.repeat(2)
		println(after)
	}
}
"

// The same through a match smartcast, where codegen (not the transformer) elides
// the `or` block.
const elided_or_block_nested_scope_smartcast_source = r"struct Val {
	s string
}
struct Restart {
mut:
	value ?Val
}
type SeqOption = Restart | int
fn main() {
	option := SeqOption(Restart{
		value: Val{'xy'}
	})
	i := 1
	match option {
		Restart {
			if option.value != none {
				given := option.value or {
					if i > 100 {
						tmp := 'q'.repeat(3)
						println(tmp)
					}
					Val{}
				}
				println(given.s)
			}
			if i > 0 {
				after := 'z'.repeat(i + 1)
				println(after)
			}
		}
		else {}
	}
}
"

// The program from issue #34359: an elided `or` whose payload owns heap storage
// must be cloned into the new local, or the local and the smartcast source both
// free it.
const elided_or_heap_payload_smartcast_source = r"struct Val {
	s string
}
struct Restart {
	value ?Val
}
struct Other {}
type SeqOption = Other | Restart
fn use_val(v Val) !int {
	if v.s == 'bad' {
		return error('bad')
	}
	return v.s.len
}
fn run(options []SeqOption) !int {
	mut n := 0
	for option in options {
		match option {
			Restart {
				if option.value != none {
					given := option.value or { Val{} }
					n = use_val(given)!
				}
			}
			Other {}
		}
	}
	return n
}
fn main() {
	println(run([SeqOption(Restart{
		value: Val{'abc'.repeat(2)}
	})]) or { 0 })
}
"

// The same heap payload without a smartcast, where the transformer elides the `or`.
const elided_or_heap_payload_source = r"struct Val {
	s string
}
struct Restart {
	value ?Val
}
fn main() {
	r := Restart{
		value: Val{'abc'.repeat(2)}
	}
	if r.value != none {
		given := r.value or { Val{} }
		println(given.s)
	}
	println(r.value or { Val{} }.s.len)
}
"

// A branch decided from literal string comparisons is removed by the transform;
// the checker's recorded scope for it must still be consumed, or every later
// block takes the cleanup of the block before it.
const decided_if_scope_drop_source = r"fn f(n int) {
	if '' == '0' {
		println('unset')
	}
	if n > 0 {
		s := 'x'.repeat(n)
		println(s.len)
	}
	t := 'y'.repeat(n)
	println(t.len)
}
fn main() {
	f(2)
}
"

// The inline stringification of a map whose values have a `str()` method builds
// its loop after checking. That loop must not consume a scope-drop slot the
// checker never recorded, or the drops of the later blocks shift into it.
const inline_map_str_scope_drop_source = r"struct Val {
	n int
}
fn (v Val) str() string {
	return 'v${v.n}'
}
fn f(verbose bool, n int) {
	m := {
		'a': Val{n}
	}
	if verbose {
		println('m: ${m}')
	}
	if n > 0 {
		s := 'x'.repeat(n)
		println(s.len)
	}
	t := 'y'.repeat(n)
	println(t.len)
}
fn main() {
	f(false, 2)
	f(true, 3)
}
"

fn run_autofree_source(name string, source string) ! {
	run_autofree_source_output(name, source)!
}

fn autofree_generated_c(name string, source string) !string {
	root := os.join_path(os.vtmp_dir(), 'autofree_scope_drop_c_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, source)!
	c_file := os.join_path(root, 'main.c')
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-o', c_file, source_file])
	assert out.exit_code == 0, '${name}: ${out.output}'
	return os.read_file(c_file)!
}

fn run_autofree_source_output(name string, source string) !string {
	root := os.join_path(os.vtmp_dir(), 'autofree_scope_drop_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', 'run', source_file])
	assert out.exit_code == 0, '${name}: ${out.output}'
	return out.output
}

fn test_struct_pointer_eq_helper_keeps_scope_drops() {
	run_autofree_source('ptr_eq', struct_pointer_eq_scope_drop_source)!
}

fn test_elided_or_block_keeps_scope_drop_slots() {
	run_autofree_source('elided_or', elided_or_block_scope_drop_source)!
}

fn test_elided_or_block_with_nested_scope_keeps_scope_drop_slots() {
	run_autofree_source('elided_or_nested', elided_or_block_nested_scope_drop_source)!
}

fn test_elided_smartcast_or_block_with_nested_scope_keeps_scope_drop_slots() {
	run_autofree_source('elided_or_nested_smartcast', elided_or_block_nested_scope_smartcast_source)!
}

fn test_elided_smartcast_or_clones_heap_payload() {
	out := run_autofree_source_output('elided_or_heap_smartcast', elided_or_heap_payload_smartcast_source)!
	assert out.trim_space() == '6'
}

fn test_elided_or_clones_heap_payload() {
	out := run_autofree_source_output('elided_or_heap', elided_or_heap_payload_source)!
	assert out.trim_space() == 'abcabc\n6'
}

fn test_decided_if_keeps_later_scope_drops() {
	generated := autofree_generated_c('decided_if', decided_if_scope_drop_source)!
	start := generated.index('void main__f(i64 n) {') or { panic('main__f is missing') }
	body := generated[start..]
	block := body.index('if (n > 0)') or { panic('the later block is missing') }
	drop := body.index('string__free(&(s))') or { panic('the drop of `s` is missing') }
	tail := body.index('string t = string__repeat') or { panic('the tail is missing') }
	assert block < drop && drop < tail, 'the drop of `s` left its block'
}

fn test_inline_map_str_keeps_later_scope_drops() {
	run_autofree_source('inline_map_str', inline_map_str_scope_drop_source)!
}

// A local initialized from a call whose return summary proves a fresh string
// must itself be owned, so its cleanup is emitted at scope exit.
fn test_fresh_string_call_result_is_owned() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fresh_call_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, 'fn f(b []u8) {\n\td := b.hex()\n\tprintln(d)\n}\nfn main() {\n\tf([u8(1), 2])\n}\n')!
	c_file := os.join_path(root, 'main.c')
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-o', c_file, source_file])
	assert out.exit_code == 0, out.output
	generated := os.read_file(c_file)!
	assert generated.contains('string__free(&(d))'), 'the hex result local is not freed'
}
