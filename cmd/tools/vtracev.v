module main

fn main() {
	eprintln('error: `v tracev` is retired because its compiler tracing defines are no longer supported.')
	eprintln('Use `v -v file.v`, `v -show-timings file.v`, or `v -show-instructions file.v` for stage profiling.')
	exit(1)
}
