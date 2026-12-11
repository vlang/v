import os
import v.cmdexec
import v.tempname

fn test_unwrapped_values_cannot_be_compared_with_none() {
	dir := os.join_path(os.vtmp_dir(), 'unwrapped_none_${tempname.unique_token()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	output := os.join_path(dir, 'main.c')
	for expression in ['maybe()? == none', 'none == maybe()?', 'maybe()? != none', 'none != maybe()?',
		'maybe()? == (none)', '(none) != maybe()?', '(maybe() or { 0 }) == none', 'required()! == none'] {
		for statement in ['assert ${expression}', 'if ${expression} { println("absent") }'] {
			os.write_file(path, 'fn maybe() ?int { return 1 }
fn required() !int { return 1 }
fn main() { ${statement} }
')!
			result := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', '-o', output, path])
			assert result.exit_code != 0, '${statement}: ${result.output}'
			assert result.output.contains('cannot compare with `none`'), result.output
			assert result.output.contains('is not an Option'), result.output
			assert !os.exists(output), 'the checker must reject the expression before C generation'
		}
	}
}

fn test_wrapped_options_still_compare_with_none() {
	dir := os.join_path(os.vtmp_dir(), 'wrapped_none_${tempname.unique_token()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, 'fn maybe(present bool) ?int {
	if present { return 7 }
	return none
}
fn main() {
	assert maybe(false) == none
	assert none == maybe(false)
	assert maybe(true) != none
	assert none != maybe(true)
	assert maybe(false) == (none)
	assert (none) != maybe(true)
	value := maybe(true)
	if value != none {
		assert value != none
		assert value != (none)
	}
}
')!
	result := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', 'run', path])
	assert result.exit_code == 0, result.output
}
