import os

// net.http.parse_request_head_str() returns the request target as a slice of
// the request line. Under -ownership -autofree the line is consumed, so the
// helper must hand back an independent copy.
fn test_http_parse_request_head_compiles_under_ownership_autofree() {
	root := os.join_path(os.vtmp_dir(), 'autofree_http_head_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import net.http

fn main() {
	req := http.parse_request_head_str("GET / HTTP/1.1\\r\\nHost: localhost\\r\\n\\r\\n")!
	println(req.method)
}
')!
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-ownership',
		'-autofree', '-gc', 'none', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('GET'), out.output
}
