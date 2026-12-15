import os

fn test_join_path() {
	assert os.join_path('', '', '') == ''
	assert os.join_path('', '') == ''
	assert os.join_path('') == ''
	assert os.join_path('b', '', '') == 'b'
	assert os.join_path('b', '') == 'b'
	assert os.join_path('b') == 'b'
	assert os.join_path('', '', './b') == 'b'
	assert os.join_path('', '', '/b') == os.path_separator + 'b'
	assert os.join_path('', '', 'b') == 'b'
	assert os.join_path('', './b') == 'b'
	assert os.join_path('', '/b') == os.path_separator + 'b'
	assert os.join_path('', 'b') == 'b'
	assert os.join_path('b', '') == 'b'
	$if windows {
		assert os.join_path('./b', '') == r'.\b'
		assert os.join_path('/b', '') == r'\b'
		assert os.join_path('./a', './b') == r'.\a\b'
		assert os.join_path('/', 'test') == r'\test'
		assert os.join_path('v', 'vlib', 'os') == r'v\vlib\os'
		assert os.join_path('', 'f1', 'f2') == r'f1\f2'
		assert os.join_path('v', '', 'dir') == r'v\dir'
		assert os.join_path(r'foo\bar', r'.\file.txt') == r'foo\bar\file.txt'
		assert os.join_path('foo/bar', './file.txt') == r'foo\bar\file.txt'
		assert os.join_path('/opt/v', './x') == r'\opt\v\x'
		assert os.join_path('v', 'foo/bar', 'dir') == r'v\foo\bar\dir'
		assert os.join_path('v', 'foo/bar\\baz', '/dir') == r'v\foo\bar\baz\dir'
		assert os.join_path('C:', 'f1\\..', 'f2') == r'C:\f1\..\f2'
	} $else {
		assert os.join_path('./b', '') == './b'
		assert os.join_path('/b', '') == '/b'
		assert os.join_path('./a', './b') == './a/b'
		assert os.join_path('/', 'test') == '/test'
		assert os.join_path('v', 'vlib', 'os') == 'v/vlib/os'
		assert os.join_path('', 'f1', 'f2') == 'f1/f2'
		assert os.join_path('v', '', 'dir') == 'v/dir'
		assert os.join_path('/foo/bar', './file.txt') == '/foo/bar/file.txt'
		assert os.join_path('foo/bar', './file.txt') == 'foo/bar/file.txt'
		assert os.join_path('/opt/v', './x') == '/opt/v/x'
		assert os.join_path('/foo/bar', './.././file.txt') == '/foo/bar/../file.txt'
		assert os.join_path('v', 'foo/bar\\baz', '/dir') == r'v/foo/bar/baz/dir'
	}
}

fn test_join_path_single() {
	assert os.join_path_single('', '') == ''
	assert os.join_path_single('', './b') == 'b'
	assert os.join_path_single('', '/b') == os.path_separator + 'b'
	assert os.join_path_single('', 'b') == 'b'
	assert os.join_path_single('b', '') == 'b'
	$if windows {
		assert os.join_path_single('./b', '') == r'.\b'
		assert os.join_path_single('/b', '') == r'\b'
		assert os.join_path_single('/foo/bar', './file.txt') == r'\foo\bar\file.txt'
		assert os.join_path_single('/', 'test') == r'\test'
		assert os.join_path_single('foo\\bar', '.\\file.txt') == r'foo\bar\file.txt'
		assert os.join_path_single('/opt/v', './x') == r'\opt\v\x'
	} $else {
		assert os.join_path_single('./b', '') == r'./b'
		assert os.join_path_single('/b', '') == r'/b'
		assert os.join_path_single('/foo/bar', './file.txt') == '/foo/bar/file.txt'
		assert os.join_path_single('/', 'test') == '/test'
		assert os.join_path_single('foo/bar', './file.txt') == 'foo/bar/file.txt'
		assert os.join_path_single('/opt/v', './x') == '/opt/v/x'
		assert os.join_path_single('./a', './b') == './a/b'
		assert os.join_path_single('a', './b') == 'a/b'
	}
}

fn test_join_path_preserves_current_directory() {
	for component in ['./', '././', './/', '.\\', '.\\.\\'] {
		assert os.join_path('', component) == '.'
		assert os.join_path('', '', component) == '.'
		dirs := ['', component]
		assert os.join_path('', ...dirs) == '.'
		assert os.join_path_single('', component) == '.'
		assert os.is_dir(os.join_path('', component))
		assert os.is_dir(os.join_path_single('', component))
	}
}

fn test_join_path_separators_and_roots() {
	sep := os.path_separator
	empty_dirs := []string{}
	for base in ['a', 'a/', 'a\\'] {
		for elem in ['/b', '//b', '///b', '\\b', '\\\\b', './b', './/b'] {
			dirs := [elem]
			assert os.join_path(base, elem) == 'a${sep}b', '${base} ${elem}'
			assert os.join_path(base, ...dirs) == 'a${sep}b', '${base} ${elem}'
			assert os.join_path_single(base, elem) == 'a${sep}b', '${base} ${elem}'
		}
	}
	for root in ['/', '\\'] {
		assert os.join_path(root, ...empty_dirs) == sep
		assert os.join_path(root, '') == sep
		assert os.join_path('', root) == sep
		assert os.join_path('', '', root, 'b') == '${sep}b'
		assert os.join_path_single(root, '') == sep
		assert os.join_path_single('', root) == sep
		for elem in ['/b', '\\b', '//b', '\\\\b'] {
			assert os.join_path(root, elem) == '${sep}b'
			assert os.join_path('', root, elem) == '${sep}b'
			assert os.join_path_single(root, elem) == '${sep}b'
		}
	}
	assert os.join_path('a', '/./b') == 'a${sep}b'
	assert os.join_path('a', 'b///') == 'a${sep}b${sep}'
	assert os.join_path('', '././b') == 'b'
	assert os.join_path('', 'a', '/b', '//c') == 'a${sep}b${sep}c'
	dirs := ['', '/b']
	assert os.join_path('', ...dirs) == '${sep}b'
	$if windows {
		for root in [r'\\', '//'] {
			assert os.join_path(root, ...empty_dirs) == r'\\'
			assert os.join_path('', root) == r'\\'
			assert os.join_path(root, 'server', 'share') == r'\\server\share'
			assert os.join_path('', root, 'server', 'share') == r'\\server\share'
			assert os.join_path_single(root, 'server') == r'\\server'
			assert os.join_path_single('', root) == r'\\'
		}
		for base in [r'C:\', r'C:/'] {
			assert os.join_path(base, ...empty_dirs) == r'C:\'
			assert os.join_path_single(base, '') == r'C:\'
			assert os.join_path(base, 'x') == r'C:\x'
			assert os.join_path_single(base, 'x') == r'C:\x'
		}
		assert os.join_path(r'\\?\C:\', ...empty_dirs) == r'\\?\C:\'
		assert os.join_path_single(r'\\?\C:\', '') == r'\\?\C:\'
		for root in [r'\\server\share', r'\\?\C:', r'\\.\device'] {
			assert os.join_path(root, 'x') == root + r'\x'
			assert os.join_path('', root, 'x') == root + r'\x'
			assert os.join_path_single(root, 'x') == root + r'\x'
			assert os.join_path_single('', root) == root
		}
	}
}

fn test_dir_removes_every_separator_before_the_last_element() {
	assert os.dir('a//b') == 'a'
	assert os.dir('/a//b') == '/a'
	assert os.dir('a/b///c') == 'a/b'
	assert os.dir('a\\\\b') == 'a'
}

fn test_dir_returns_one_separator_for_the_root() {
	assert os.dir('//a') == '/'
	assert os.dir('///a') == '/'
	assert os.dir('\\\\\\a') == '\\'
}

fn test_dir_keeps_its_other_results() {
	assert os.dir('') == '.'
	assert os.dir('a') == '.'
	assert os.dir('/a') == '/'
	assert os.dir('a/b') == 'a'
	assert os.dir('a/b/') == 'a/b'
	assert os.dir('/usr/lib/test.so') == '/usr/lib'
}

fn test_file_ext() {
	assert os.file_ext('file.v') == '.v'
	assert os.file_ext('a/b/c.tar.gz') == '.gz'
	assert os.file_ext('dir.d/name') == ''
	assert os.file_ext('x/.hidden') == ''
	assert os.file_ext('.ignore_me') == ''
	assert os.file_ext('trailing.') == ''
	assert os.file_ext('dir/') == ''
	// Anything shorter than 3 characters can not carry a name and an extension.
	assert os.file_ext('') == ''
	assert os.file_ext('a') == ''
	assert os.file_ext('ab') == ''
	assert os.file_ext('a.b') == '.b'
}

fn test_file_name() {
	assert os.file_name('') == ''
	assert os.file_name('plain') == 'plain'
	assert os.file_name('a/b/c.tar.gz') == 'c.tar.gz'
	assert os.file_name('a\\b\\c.tar.gz') == 'c.tar.gz'
	assert os.file_name('a/b/') == ''
}

fn test_split_path_splits_directory_name_and_extension() {
	d1, n1, e1 := os.split_path('/usr/lib/test.so')
	assert d1 == '/usr/lib'
	assert n1 == 'test'
	assert e1 == '.so'

	d2, n2, e2 := os.split_path('C:\\dir\\file.txt')
	assert d2 == 'C:\\dir'
	assert n2 == 'file'
	assert e2 == '.txt'

	d3, n3, e3 := os.split_path('a/b/c')
	assert [d3, n3, e3] == ['a/b', 'c', '']

	d4, n4, e4 := os.split_path('a/b/')
	assert [d4, n4, e4] == ['a/b', '', '']

	d5, n5, e5 := os.split_path('name')
	assert [d5, n5, e5] == ['.', 'name', '']

	d6, n6, e6 := os.split_path('.hidden')
	assert [d6, n6, e6] == ['.', '.hidden', '']

	d7, n7, e7 := os.split_path('trailing.')
	assert [d7, n7, e7] == ['.', 'trailing.', '']

	for dot in ['', '.', '..', '/'] {
		d, n, e := os.split_path(dot)
		assert n == ''
		assert e == ''
		assert d != ''
	}
}

fn test_resource_abs_path_builds_an_absolute_nested_path() {
	// The base directory is the folder of the running executable, unless
	// V_RESOURCE_PATH is set, so only assert the parts that are stable.
	res := os.resource_abs_path(os.join_path('one', 'two'))
	assert os.is_abs_path(res)
	assert os.file_name(res) == 'two'
	assert os.dir(res).ends_with('one')
}

fn test_page_size_and_is_main_thread() {
	ps := os.page_size()
	assert ps >= 1024
	assert ps <= 1024 * 1024
	assert os.is_main_thread()
}

fn test_path_predicates_on_a_blank_directory() {
	root := os.join_path(os.vtmp_dir(), 'os_path_helpers_tests_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	empty := os.join_path(root, 'empty')
	os.mkdir(empty) or { panic(err) }
	missing := os.join_path(root, 'missing')
	file := os.join_path(root, 'file.txt')
	os.write_file(file, 'x')!

	assert os.is_dir_empty(empty)
	// Documented as returning true for a path that does not exist.
	assert os.is_dir_empty(missing)
	assert !os.is_dir_empty(root)

	assert os.is_file(file)
	assert !os.is_file(empty)
	assert !os.is_file(missing)
	assert os.is_dir(empty)
	assert !os.is_dir(file)
	assert !os.is_link(file)
	assert os.exists(file)
	assert !os.exists(missing)

	assert os.is_readable(file)
	assert os.is_writable(file)
	assert os.file_size(file) == 1
	assert os.read_lines(file)! == ['x']
}
