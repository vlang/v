module os

fn sec_snapshot_env(name string) (string, bool) {
	val := getenv_opt(name) or { return '', false }
	return val, true
}

fn sec_restore_env(name string, value string, existed bool) {
	if existed {
		setenv(name, value, true)
	} else {
		unsetenv(name)
	}
}

fn test_batch_arg_quoting_neutralizes_percent_expansion() ! {
	cmd_args := ['100%PATH%', 'two words', 'trailing\\', '']
	cmd_line := requote_args_for_cmd(cmd_args)!
	assert !cmd_line.contains('100%PATH%'), cmd_line
	assert cmd_line.contains('%%cd:~,%'), cmd_line
	assert cmd_line.contains('"two words"'), cmd_line
	trailing := requote_arg_for_cmd('trailing\\')!
	assert trailing.ends_with(r'\\"'), trailing
	assert cmd_line.contains('""'), cmd_line
	assert !cmd_line.contains('\n') && !cmd_line.contains('\r'), cmd_line
}

fn test_batch_arg_quoting_rejects_cmd_metacharacters() {
	for bad in ['a\rb', 'a\nb', 'a\x00b', 'a&calc', 'a|b', 'a<b', 'a>b', 'a^b', 'a"b', 'a(b', 'a!b'] {
		requote_arg_for_cmd(bad) or {
			assert err.msg().contains('batch'), err.msg()
			continue
		}
		assert false, 'unsafe batch argument accepted: ${bad}'
	}
}

fn test_batch_command_line_rejects_unsafe_script_names() {
	assert is_batch_file('C:\\tmp\\run.bat')
	assert is_batch_file('C:\\tmp\\RUN.CMD')
	assert !is_batch_file('C:\\tmp\\run.exe')
	// Windows normalizes trailing dots/spaces and `.`/`..` before launching,
	// so these spellings must also be recognised as batch files (BatBadBut).
	for variant in [
		'C:\\tmp\\tool.bat.',
		'C:\\tmp\\tool.cmd.',
		'C:\\tmp\\tool.bat ',
		'C:\\tmp\\tool.cmd ',
		'C:\\tmp\\tool.bat. .',
		'C:\\tmp\\tool.cmd. .',
		'C:\\tmp\\tool.bat/.',
		'C:\\tmp\\tool.cmd/.',
		'C:\\tmp\\tool.bat\\.',
		'C:\\tmp\\tool.cmd\\.',
	] {
		assert is_batch_file(variant), 'expected batch file: ${variant}'
	}
	for bad in [
		'C:\\tmp\\a"b.bat',
		'C:\\tmp\\a^b.bat',
		'C:\\tmp\\a%b.bat',
	] {
		win_build_command_line(bad, ['hello']) or {
			assert err.msg().contains('batch'), err.msg()
			continue
		}
		assert false, 'unsafe batch script accepted: ${bad}'
	}
	line := win_build_command_line('C:\\tmp\\run.bat', ['100%PATH%'])!
	assert line.starts_with('cmd.exe /e:ON /v:OFF /d /c ""C:\\tmp\\run.bat"'), line
	assert line.contains('%%cd:~,%'), line
	assert line.ends_with('"'), line
}

$if windows {
	fn test_system_dll_path_is_absolute() ! {
		path := win_system_dll_path('shell32.dll')!
		assert is_abs_path(path), path
		assert path.to_lower().ends_with('\\shell32.dll'), path
	}
}

fn test_vtmp_dir_rejects_symlink() ! {
	names := ['VTMP', 'TMPDIR']
	mut saved := map[string](string, bool){}
	for name in names {
		saved[name] = sec_snapshot_env(name)
	}
	defer {
		for name in names {
			val, existed := saved[name]
			sec_restore_env(name, val, existed)
		}
	}
	root := join_path(temp_dir(), 'os_vtmp_security_${getpid()}')
	target := join_path(root, 'attacker')
	sym := join_path(root, 'v_${getuid()}')
	mkdir_all(target)!
	defer {
		rmdir_all(root) or {}
	}
	$if unix {
		symlink(target, sym)!
	} $else {
		symlink(target, sym) or { return }
	}
	setenv('TMPDIR', root, true)
	unsetenv('VTMP')
	vtmp_dir_checked() or {
		assert err.msg().contains('symbolic link') || err.msg().contains('unsafe'), err.msg()
		return
	}
	assert false, 'vtmp_dir accepted a symlink'
}

$if unix {
	fn test_vtmp_dir_tightens_permissions() ! {
		names := ['VTMP', 'TMPDIR']
		mut saved := map[string](string, bool){}
		for name in names {
			saved[name] = sec_snapshot_env(name)
		}
		defer {
			for name in names {
				val, existed := saved[name]
				sec_restore_env(name, val, existed)
			}
		}
		root := join_path(temp_dir(), 'os_vtmp_perms_${getpid()}')
		dir := join_path(root, 'v_${getuid()}')
		mkdir_all(dir, mode: 0o755)!
		defer {
			chmod(dir, 0o700) or {}
			rmdir_all(root) or {}
		}
		setenv('TMPDIR', root, true)
		unsetenv('VTMP')
		got := vtmp_dir_checked()!
		assert got == dir
		st := lstat(dir)!
		assert st.mode & 0o077 == 0, 'vtmp dir still has group/other bits: ${st.mode:o}'
	}
}

$if !windows {
	fn test_cp_strips_setuid_and_setgid_bits() ! {
		root := join_path(vtmp_dir(), 'os_cp_priv_bits_${getpid()}')
		mkdir_all(root)!
		defer {
			rmdir_all(root) or {}
		}
		src := join_path(root, 'src')
		dst := join_path(root, 'dst')
		write_file(src, 'data')!
		chmod(src, 0o6755)!
		cp(src, dst)!
		st := stat(dst)!
		assert st.mode & 0o7000 == 0, 'cp preserved privileged mode bits: ${st.mode:o}'
		assert st.mode & 0o777 == 0o755, 'cp lost permission bits: ${st.mode:o}'
	}
}
