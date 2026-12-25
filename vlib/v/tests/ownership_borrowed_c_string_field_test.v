import os

// A string made over a C pointer stays borrowed when it is stored in a struct
// field, an array or a map, so the owner must not free the C memory (#36001).
const borrowed_c_string_field_source = "fn C.getenv(name &char) &char

struct Env {
	home string
}

fn main() {
	env := Env{
		home: unsafe { (&char(C.getenv(c'HOME'))).vstring() }
	}
	mut keep := []string{}
	keep << unsafe { (&char(C.getenv(c'HOME'))).vstring() }
	m := {
		'a': unsafe { (&char(C.getenv(c'HOME'))).vstring_with_len(2) }
	}
	println(env.home.len > 0 && keep.len > 0 && m.len > 0)
}
"

fn test_ownership_borrowed_c_string_field_is_not_freed() {
	root := os.join_path(os.vtmp_dir(), 'ownership_borrowed_c_string_field_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, borrowed_c_string_field_source)!
	// C.getenv returns NULL unless HOME is set; use a value that is non-empty
	// on Windows, Linux and macOS.
	home := os.join_path(root, 'home')
	os.setenv('HOME', home, true)
	for flag in ['-autofree', '-ownership'] {
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-gc', 'none', flag]
		$if windows {
			args << '-cc'
			args << 'gcc'
		}
		args << 'run'
		args << source
		result := os.exec(args)
		assert result.exit_code == 0, '${flag}: ${result.output}'
		assert result.output.trim_space() == 'true', '${flag}: ${result.output}'
	}
}
