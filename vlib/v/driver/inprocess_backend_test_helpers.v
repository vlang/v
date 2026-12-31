// Shared helpers for the in-process backend end-to-end tests. The `$if test`
// gate keeps them out of the compiler proper.
module driver

$if test {
	import os
	import time

	// inprocess_backend_test_root makes an empty scratch directory named after `prefix`.
	fn inprocess_backend_test_root(prefix string) !string {
		root := os.join_path(os.vtmp_dir(), '${prefix}_${os.getpid()}_${time.now().unix_nano()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		return root
	}

	// inprocess_backend_demo_dir is the demo backend shipped with the compiler.
	fn inprocess_backend_demo_dir() string {
		return os.join_path(@VEXEROOT, 'examples', 'backend', 'inprocess_demo')
	}

	// inprocess_backend_exe_suffix is the host's executable file extension.
	fn inprocess_backend_exe_suffix() string {
		$if windows {
			return '.exe'
		}
		return ''
	}

	// inprocess_backend_hello_file writes a trivial V program and returns its path.
	fn inprocess_backend_hello_file(root string) !string {
		hello := os.join_path(root, 'hello.v')
		os.write_file(hello, "fn main() {\n\tprintln('hello world')\n}\n")!
		return hello
	}
}
