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

fn run_autofree_source(name string, source string) ! {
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
}

fn test_struct_pointer_eq_helper_keeps_scope_drops() {
	run_autofree_source('ptr_eq', struct_pointer_eq_scope_drop_source)!
}

fn test_elided_or_block_keeps_scope_drop_slots() {
	run_autofree_source('elided_or', elided_or_block_scope_drop_source)!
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
