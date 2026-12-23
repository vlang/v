module os

const path_ops_root = join_path(vtmp_dir(), 'os_path_ops_${getpid()}')

fn testsuite_begin() {
	rmdir_all(path_ops_root) or {}
	mkdir(path_ops_root)!
}

fn testsuite_end() {
	rmdir_all(path_ops_root) or {}
}

fn test_is_absolute_and_separator() {
	$if windows {
		assert is_absolute('C:/Users/me')
		assert is_absolute('c:/Users/me')
		assert is_absolute('//server/share')
		assert !is_absolute('C:relative')
		assert !is_absolute('C:')
		assert !is_absolute('/current-drive')
		assert !is_absolute(r'\current-drive')
		assert !is_absolute('//server')
		assert !is_absolute('//server/')
		assert !is_absolute('Users/me')
		assert !is_absolute('')
		assert is_path_separator(`\\`)
		assert is_path_separator(`/`)
		assert !is_path_separator(`:`)
	} $else {
		assert is_absolute('/etc/passwd')
		assert is_absolute('/')
		assert !is_absolute('etc/passwd')
		assert !is_absolute('./etc')
		assert !is_absolute('')
		assert is_path_separator(`/`)
		assert !is_path_separator(`\\`)
	}
}

fn test_volume_name() {
	$if windows {
		assert volume_name('C:/Windows') == 'C:'
		assert volume_name('d:') == 'd:'
		assert volume_name('//server/share/file') == '//server/share'
		assert volume_name(r'\\?\UNC\server\share\file') == r'\\?\UNC\server\share'
		assert volume_name(r'\\.\UNC\server\share\file') == r'\\.\UNC\server\share'
		assert volume_name(r'\\.\unc\server\share\file') == r'\\.\unc\server\share'
		assert volume_name(r'\\.\UNCx\a\b') == r'\\.\UNCx'
		// Only the tag `UNC` after a prefix has a server behind it. `\\h\UNC` is a share.
		for start in [r'\\h\UNC', r'\\.\XNC', r'\\.\UXC', r'\\.\UNX'] {
			assert volume_name(start + r'\a\b') == start
		}
		assert volume_name('/Windows') == ''
		assert volume_name('') == ''
	} $else {
		assert volume_name('/home/me') == ''
		assert volume_name('C:/x') == ''
	}
}

fn test_same_file() {
	path := join_path(path_ops_root, 'v_os_samefile_a.txt')
	copy_path := join_path(path_ops_root, 'v_os_samefile_link.txt')
	other := join_path(path_ops_root, 'v_os_samefile_b.txt')
	write_file(path, 'same content') or { panic('write: ${err}') }
	write_file(other, 'same content') or { panic('write: ${err}') }
	assert same_file(path, path)!
	assert !same_file(path, other)!
	// a byte-for-byte copy made by read/write is a distinct object ...
	write_file(copy_path, read_file(path)!)!
	assert !same_file(path, copy_path)!, 'byte copies are distinct objects'
	// ... while a hard link is the very same one (POSIX only)
	$if !windows {
		hard := join_path(path_ops_root, 'v_os_samefile_hard.txt')
		link(path, hard)!
		assert same_file(path, hard)!
		rm(hard)!
	}
	rm(path) or {}
	same_file(path, other) or {
		// platform-specific wording ('cannot stat' on POSIX, 'cannot open'
		// on Windows), but the path must be named
		assert err.msg().contains(path)
		return
	}
	assert false, 'missing file must error'
}

fn test_copy_file_preserves_mode_and_content() {
	src := join_path(path_ops_root, 'v_os_copy_src.txt')
	dst := join_path(path_ops_root, 'v_os_copy_dst.txt')
	write_file(src, 'payload') or { panic('write: ${err}') }
	chmod(src, 0o640) or {}
	copy_file(src, dst)!
	assert read_file(dst) or { panic('read: ${err}') } == 'payload'
	$if !windows {
		assert inode(dst).typ == .regular
		assert stat(dst)!.mode & 0o777 == 0o640
	}
	write_file(src, 'x') or {}
	assert read_file(dst) or { panic('read: ${err}') } == 'payload', 'copy must be independent'
}

fn test_user_dirs() {
	names := ['USERPROFILE', 'LOCALAPPDATA', 'APPDATA', 'XDG_CACHE_HOME', 'XDG_CONFIG_HOME']
	saved := environ()
	defer {
		for name in names {
			if value := saved[name] {
				setenv(name, value, true)
			} else {
				unsetenv(name)
			}
		}
	}
	$if windows {
		setenv('USERPROFILE', 'C:/fakehome', true)
		setenv('LOCALAPPDATA', 'C:/fakecache', true)
		setenv('APPDATA', 'C:/fakeconfig', true)
		setenv('XDG_CACHE_HOME', '/ignored-cache', true)
		setenv('XDG_CONFIG_HOME', '/ignored-config', true)
		assert user_home_dir()! == 'C:/fakehome'
		assert user_cache_dir()! == 'C:/fakecache'
		assert user_config_dir()! == 'C:/fakeconfig'
		setenv('LOCALAPPDATA', '', true)
		setenv('APPDATA', '', true)
		assert user_cache_dir()! == join_path('C:/fakehome', 'AppData', 'Local')
		assert user_config_dir()! == join_path('C:/fakehome', 'AppData', 'Roaming')
	} $else {
		setenv('LOCALAPPDATA', '/ignored-cache', true)
		setenv('APPDATA', '/ignored-config', true)
		setenv('XDG_CACHE_HOME', '/fakecache', true)
		setenv('XDG_CONFIG_HOME', '/fakeconfig', true)
		assert user_cache_dir()! == '/fakecache'
		assert user_config_dir()! == '/fakeconfig'
		setenv('XDG_CACHE_HOME', '', true)
		setenv('XDG_CONFIG_HOME', '', true)
		home := user_home_dir()!
		assert user_cache_dir()! == join_path(home, '.cache')
		assert user_config_dir()! == join_path(home, '.config')
		setenv('XDG_CACHE_HOME', 'relative-cache', true)
		setenv('XDG_CONFIG_HOME', 'relative-config', true)
		if cache := user_cache_dir() {
			assert false, 'accepted ${cache}'
		} else {
			assert err.msg().contains('absolute')
		}
		if config := user_config_dir() {
			assert false, 'accepted ${config}'
		} else {
			assert err.msg().contains('absolute')
		}
	}
}

fn test_same_file_unicode_and_directories() {
	root := join_path(path_ops_root, 'v_same_file_é_目录')
	mkdir(root)!
	path := join_path(root, 'café.txt')
	write_file(path, 'payload')!
	assert same_file(root, root)!
	assert same_file(path, path)!
	$if !windows {
		symbolic := join_path(root, 'symbolic')
		symlink(path, symbolic)!
		assert same_file(path, symbolic)!
	}
}

fn test_copy_file_uses_symbolic_link_target_mode() {
	$if windows {
		return
	}
	source := join_path(path_ops_root, 'mode_source')
	symbolic := join_path(path_ops_root, 'symbolic')
	destination := join_path(path_ops_root, 'mode_destination')
	write_file(source, 'content')!
	chmod(source, 0o640)!
	symlink(source, symbolic)!
	copy_file(symbolic, destination)!
	assert read_file(destination)! == 'content'
	assert stat(destination)!.mode & 0o777 == 0o640
}

fn test_copy_file_rejects_source_aliases() {
	source := join_path(path_ops_root, 'alias_source')
	alias := join_path(path_ops_root, 'alias')
	write_file(source, 'preserved')!
	link(source, alias)!
	for destination in [source, alias] {
		copy_file(source, destination) or {
			assert err.msg().contains('same file')
			continue
		}
		assert false, 'copy to a source alias must fail'
	}
	assert read_file(source)! == 'preserved'
}

struct ExpandEnvSavedValue {
	name  string
	value ?string
}

fn set_expand_env_test_values(values map[string]string) []ExpandEnvSavedValue {
	mut saved := []ExpandEnvSavedValue{}
	for name, value in values {
		saved << ExpandEnvSavedValue{name, getenv_opt(name)}
		setenv(name, value, true)
	}
	return saved
}

fn restore_expand_env_test_values(saved []ExpandEnvSavedValue) {
	for entry in saved {
		if value := entry.value {
			setenv(entry.name, value, true)
		} else {
			unsetenv(entry.name)
		}
	}
}

fn test_expand_env() {
	saved := set_expand_env_test_values({
		'V_TEST_EXPAND': 'hello'
	})
	defer { restore_expand_env_test_values(saved) }
	assert expand_env('\$V_TEST_EXPAND') == 'hello'
	assert expand_env('\${V_TEST_EXPAND}') == 'hello'
	assert expand_env('x=\$V_TEST_EXPAND!') == 'x=hello!'
	assert expand_env('\$V_TEST_EXPAND/\${V_TEST_EXPAND}') == 'hello/hello'
	assert expand_env('no vars') == 'no vars'
	assert expand_env('') == ''
}

fn test_expand_env_missing_empty_and_nonrecursive_values() {
	saved := set_expand_env_test_values({
		'V_TEST_EXPAND_MISSING': ''
		'V_TEST_EXPAND_EMPTY':   ''
		'V_TEST_EXPAND_LITERAL': '\$V_TEST_EXPAND_MISSING'
	})
	defer { restore_expand_env_test_values(saved) }
	unsetenv('V_TEST_EXPAND_MISSING')
	assert expand_env('a\$V_TEST_EXPAND_MISSING/b') == 'a/b'
	assert expand_env('a\${V_TEST_EXPAND_EMPTY}b') == 'ab'
	assert expand_env('\$V_TEST_EXPAND_LITERAL') == '\$V_TEST_EXPAND_MISSING'
}

fn test_expand_env_special_and_numeric_names() {
	saved := set_expand_env_test_values({
		'1':  'one'
		'10': 'ten'
		'*':  'star'
		'#':  'count'
		'$':  'dollar'
		'@':  'args'
		'!':  'bang'
		'?':  'status'
		'-':  'flags'
	})
	defer { restore_expand_env_test_values(saved) }
	assert expand_env('\$10') == 'one0'
	assert expand_env('\${10}') == 'ten'
	assert expand_env('\$1suffix') == 'onesuffix'
	assert expand_env('\$*\$#\$\$\$@\$!\$?\$-') == 'starcountdollarargsbangstatusflags'
	assert expand_env('\${*}\${#}\${\$}\${@}\${!}\${?}\${-}') == 'starcountdollarargsbangstatusflags'
}

fn test_expand_env_malformed_braces_and_literal_dollars() {
	assert expand_env('before\${}after') == 'beforeafter'
	assert expand_env('before\${after') == 'beforeafter'
	assert expand_env('\${') == ''
	assert expand_env('\$') == '\$'
	assert expand_env('a\$ b') == 'a\$ b'
	assert expand_env('\$+\$%\$}') == '\$+\$%\$}'
}

fn test_expand_env_braced_names_and_unicode() {
	saved := set_expand_env_test_values({
		'V_TEST_EXPAND_WITH-DASH': 'dash'
		'V_TEST_EXPAND_Büro':      'gebäude'
	})
	defer { restore_expand_env_test_values(saved) }
	assert expand_env('\${V_TEST_EXPAND_WITH-DASH}') == 'dash'
	assert expand_env('前\${V_TEST_EXPAND_Büro}後') == '前gebäude後'
	assert expand_env('\$界') == '\$界'
}

fn test_expand_env_does_not_truncate_names_at_nul() {
	saved := set_expand_env_test_values({
		'V_TEST_EXPAND_NUL': 'prefix value'
	})
	defer { restore_expand_env_test_values(saved) }
	assert expand_env('\${V_TEST_EXPAND_NUL\0suffix}') == ''
}
