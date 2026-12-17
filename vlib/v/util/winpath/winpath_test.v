import os
import v.util.winpath

// What Windows makes of a path is spelled out here, not asked of V. A path that Windows makes none
// of, such as one longer than the 32767 characters a path can have, stays as it is, and so does every
// path on another system.
fn test_a_full_path_is_the_one_windows_makes() {
	long := 'C:\\' + 'a'.repeat(40000)
	assert winpath.full_path(long) == long
	$if windows {
		assert os.is_abs_path(winpath.absolute_path('a'.repeat(40000)))
	}
	for path, expected in {
		'C:\\x\\tools.':         'C:\\x\\tools'
		'C:\\x\\a\\..\\tools':   'C:\\x\\tools'
		'C:/x/tools':            'C:\\x\\tools'
		'C:\\x\\nul':            '\\\\.\\nul'
		'\\\\server\\share\\x.': '\\\\server\\share\\x'
	} {
		$if windows {
			assert winpath.full_path(path) == expected, path
			assert winpath.absolute_path(path) == expected, path
		} $else {
			assert winpath.full_path(path) == path, expected
			assert winpath.absolute_path(path) == path, expected
		}
	}
}

fn test_find_powershell_prefers_powershell_and_falls_back_to_pwsh() ! {
	root := os.join_path(os.abs_path(os.vtmp_dir()), 'find powershell ${os.getpid()}')
	old_path := os.getenv('PATH')
	defer {
		os.setenv('PATH', old_path, true)
		os.rmdir_all(root) or {}
	}
	powershell := os.join_path(root, 'windows powershell', 'powershell.exe')
	pwsh := os.join_path(root, 'powershell 7', 'pwsh.exe')
	empty := os.join_path(root, 'empty')
	os.mkdir_all(empty)!
	for program in [powershell, pwsh] {
		os.mkdir_all(os.dir(program))!
		os.write_file(program, '')!
		os.chmod(program, 0o755)!
	}
	for folders, expected in {
		os.dir(powershell):                                         powershell
		os.dir(pwsh):                                               pwsh
		[os.dir(powershell), os.dir(pwsh)].join(os.path_delimiter): powershell
		[os.dir(pwsh), os.dir(powershell)].join(os.path_delimiter): powershell
	} {
		os.setenv('PATH', folders, true)
		assert winpath.find_powershell()! == expected, folders
	}
	os.setenv('PATH', empty, true)
	if found := winpath.find_powershell() {
		assert false, 'found ${found}'
	} else {
		assert err.msg().contains('powershell.exe'), err.msg()
		assert err.msg().contains('pwsh.exe'), err.msg()
	}
}

// A path that is no whole one is taken from the folder that is current, also when that is a link,
// which is not followed, with `..` as text.
fn test_a_path_is_taken_from_the_current_folder_and_not_from_where_it_leads() ! {
	$if !windows {
		return
	}
	root := os.join_path(os.abs_path(os.vtmp_dir()), 'winpath_test_${os.getpid()}')
	project := os.join_path(root, 'project')
	link := os.join_path(project, 'link')
	deep := os.join_path(root, 'elsewhere', 'deep')
	previous_dir := os.getwd()
	os.mkdir_all(project)!
	os.mkdir_all(deep)!
	defer {
		os.chdir(previous_dir) or {}
		// The junction itself, before what is around it.
		os.rmdir(link) or {}
		os.rmdir_all(root) or {}
	}
	junction := os.exec(['cmd', '/c', 'mklink', '/J', link, deep])
	assert junction.exit_code == 0, junction.output
	os.chdir(link)!
	drive := root[..2]
	assert drive[1] == `:`, root
	for path, expected in {
		'cache':             os.join_path_single(link, 'cache')
		'..\\cache':         os.join_path_single(project, 'cache')
		'${drive}cache':     os.join_path_single(link, 'cache')
		'${drive}..\\cache': os.join_path_single(project, 'cache')
		'${drive}':          link
		'\\cache':           '${drive}\\cache'
		'/cache':            '${drive}\\cache'
	} {
		assert winpath.full_path(path) == expected, path
		assert winpath.absolute_path(path) == expected, path
	}
}
