import os

// net.urllib.parse splits its input with a multi-return helper. Under
// -ownership -autofree the helper's by-value parameter is consumed, so the
// returned views must be independent copies.
fn test_urllib_parse_compiles_under_ownership_autofree() {
	root := os.join_path(os.vtmp_dir(), 'autofree_urllib_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import net.urllib

fn main() {
	url := urllib.parse("https://example.com/a?b=1")!
	println(url)
}
')!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-ownership',
		'-autofree', '-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('https://example.com/a?b=1'), out.output
}
