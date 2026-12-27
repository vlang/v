import compress.szip
import os

fn new_extract_root(name string) string {
	root := os.join_path(os.vtmp_dir(), 'szip_extract_${name}_${os.getpid()}')
	if os.exists(root) {
		os.rmdir_all(root) or { panic(err) }
	}
	os.mkdir_all(root) or { panic(err) }
	return root
}

fn write_extract_archive(path string, entries map[string]string) {
	mut z := szip.open(path, .no_compression, .write) or { panic(err) }
	for name, data in entries {
		z.open_entry(name) or { panic(err) }
		if !name.ends_with('/') {
			z.write_entry(data.bytes()) or { panic(err) }
		}
		z.close_entry()
	}
	z.close()
}

fn test_strip_single_root_moves_entries_up_one_level() {
	root := new_extract_root('strip')
	defer { os.rmdir_all(root) or {} }
	archive := os.join_path(root, 'nested.zip')
	write_extract_archive(archive, {
		'v/':           ''
		'v/vlib/a.txt': 'a'
		'v/cmd/b.txt':  'b'
	})
	stripped := os.join_path(root, 'stripped')
	os.mkdir(stripped)!
	assert szip.extract_zip_to_dir_with_options(archive, stripped, strip_single_root: true)!
	assert os.read_file(os.join_path(stripped, 'vlib', 'a.txt'))! == 'a'
	assert os.read_file(os.join_path(stripped, 'cmd', 'b.txt'))! == 'b'
	assert !os.exists(os.join_path(stripped, 'v'))
	plain := os.join_path(root, 'plain')
	os.mkdir(plain)!
	assert szip.extract_zip_to_dir(archive, plain)!
	assert os.read_file(os.join_path(plain, 'v', 'vlib', 'a.txt'))! == 'a'
	assert os.read_file(os.join_path(plain, 'v', 'cmd', 'b.txt'))! == 'b'
}

fn test_strip_single_root_leaves_unrelated_entries_alone() {
	root := new_extract_root('no_root')
	defer { os.rmdir_all(root) or {} }
	archive := os.join_path(root, 'flat.zip')
	write_extract_archive(archive, {
		'a.txt':   'a'
		'b/c.txt': 'c'
	})
	dest := os.join_path(root, 'out')
	os.mkdir(dest)!
	assert szip.extract_zip_to_dir_with_options(archive, dest, strip_single_root: true)!
	assert os.read_file(os.join_path(dest, 'a.txt'))! == 'a'
	assert os.read_file(os.join_path(dest, 'b', 'c.txt'))! == 'c'
}

fn test_extract_options_limits_are_applied() {
	root := new_extract_root('limits')
	defer { os.rmdir_all(root) or {} }
	archive := os.join_path(root, 'two.zip')
	write_extract_archive(archive, {
		'a.txt': 'a'
		'b.txt': 'b'
	})
	dest := os.join_path(root, 'out')
	os.mkdir(dest)!
	mut rejected := false
	szip.extract_zip_to_dir_with_options(archive, dest,
		limits: szip.Limits{
			max_entries: 1
		}
	) or { rejected = true }
	assert rejected, 'two entries were extracted with max_entries: 1'
	assert szip.extract_zip_to_dir_with_options(archive, dest, szip.ExtractOptions{})!
}
