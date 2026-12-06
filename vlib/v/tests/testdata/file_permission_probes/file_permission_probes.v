module file_permission_probes

import os

pub const writer_source = "fn write_file(path string, writer string) ! {
	match writer {
		'text' { os.write_file(path, 'written')! }
		'bytes' { os.write_bytes(path, [u8(1), 0, 2])! }
		'empty' { os.write_file(path, '')! }
		'create' {
			mut file := os.create(path)!
			file.close()
		}
		else { assert false }
	}
}

fn write_files(dir string, writers []string) ! {
	for writer in writers {
		write_file(os.join_path(dir, 'new_\${writer}'), writer)!
		write_file(os.join_path(dir, 'existing_\${writer}'), writer)!
	}
}
"

// check verifies newly created and existing files under each umask.
pub fn check(root string, command []string, mode string) ! {
	writers := ['text', 'bytes', 'empty', 'create']
	for mask in [0o000, 0o022, 0o077] {
		dir := os.join_path(root, '${mode}_${mask:o}')
		os.mkdir_all(dir)!
		for writer in writers {
			existing := os.join_path(dir, 'existing_${writer}')
			os.write_file(existing, 'previous longer contents')!
			os.chmod(existing, 0o640)!
		}
		// All writes inherit the same umask, with separate files for each case.
		result := os.exec(['/bin/sh', '-c', 'umask ${mask:o}; exec "$@"', 'sh', ...command, dir,
			...writers])
		assert result.exit_code == 0, '${mode}/${mask:o}: ${result.output}'
		for writer in writers {
			context := '${mode}/${writer}/${mask:o}'
			created := os.join_path(dir, 'new_${writer}')
			existing := os.join_path(dir, 'existing_${writer}')
			permissions := os.stat(created)!.mode & 0o777
			assert permissions == (0o666 & ~mask), '${context}: ${permissions:o}'
			expected := match writer {
				'text' { 'written'.bytes() }
				'bytes' { [u8(1), 0, 2] }
				else { []u8{} }
			}
			assert os.read_bytes(created)! == expected, context
			// Truncation must keep existing permissions under every umask.
			assert os.stat(existing)!.mode & 0o777 == 0o640, context
			assert os.read_bytes(existing)! == expected, context
		}
	}
}
