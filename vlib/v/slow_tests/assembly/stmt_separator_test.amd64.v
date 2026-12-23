import os

const asm_file_content = '
fn asm_fn() {
	mut x := u64(0)
	mut y := u64(0)
	mut z := u64(0)
	mut hi := u64(0)
	mut lo := u64(0)
	asm amd64 {
		mulq rdx
		addq rax, z
		adcq rdx, 0
		; =a (lo)
		=d (hi)
		; a (x)
		  d (y)
		  r (z)
		; cc
	}
}

fn main() {
	asm_fn()
}
'

fn test_stmt_separator() ! {
	root := os.join_path(os.vtmp_dir(), 'stmt_separator_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	v_file := os.join_path(root, 'generated_stmt_separator.amd64.v')
	c_file := os.join_path(root, 'generated_stmt_separator.c')
	os.write_file(v_file, asm_file_content)!
	result := os.exec([@VEXE, '-cg', '-b', 'c', '-o', c_file, v_file])
	assert result.exit_code == 0, result.output
	content := os.read_file(c_file)!
	assert content.contains(r'addq %[z], %%rax\n\t')
}
