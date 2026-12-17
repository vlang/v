import os
import v.tempname

const powershell_makefile = os.join_path(@VEXEROOT, 'GNUmakefile')

// `_SYS=MinGW` selects the Windows branch on every platform. The stand-ins report how they were
// started and then fail, which ends the build before it needs a C compiler.
fn test_windows_bootstrap_uses_powershell_and_falls_back_to_pwsh() ! {
	// Elsewhere, such as on the BSDs, `make` need not be GNU make.
	if os.user_os() !in ['windows', 'linux', 'macos'] {
		return
	}
	make := os.find_abs_path_of_executable('make') or {
		os.find_abs_path_of_executable('mingw32-make') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'v_make_powershell_${tempname.unique_token()}')
	defer { os.rmdir_all(root) or {} }
	mut folders := map[string]string{}
	for folder, names in {
		'both':       ['powershell', 'pwsh']
		'powershell': ['powershell']
		'pwsh':       ['pwsh']
		'neither':    []string{}
	} {
		folders[folder] = os.join_path(root, folder)
		os.mkdir_all(folders[folder])!
		for name in names {
			program := os.join_path(folders[folder], name)
			os.write_file(program, '#!/bin/sh\necho "ran ${name} with \$*"\nexit 3\n')!
			os.chmod(program, 0o755)!
		}
	}
	os.cp(powershell_makefile, os.join_path(root, 'GNUmakefile'))!
	mut path_end := ''
	$if windows {
		// make starts its recipes with the sh.exe on PATH.
		sh := os.find_abs_path_of_executable('sh') or { return }
		path_end = os.path_delimiter + os.dir(sh)
	}
	old_path := os.getenv('PATH')
	defer { os.setenv('PATH', old_path, true) }
	arguments := 'with -NoProfile -ExecutionPolicy Bypass -File ./cmd/tools/vc_compat_uint.ps1 ' +
		'-Source ./vc/v_win.c -Destination ./vc/v_win_compat.c'
	for folder, expected in {
		'both':       'ran powershell ${arguments}'
		'powershell': 'ran powershell ${arguments}'
		'pwsh':       'ran pwsh ${arguments}'
		'neither':    'Neither powershell nor pwsh was found on PATH'
	} {
		os.setenv('PATH', folders[folder] + path_end, true)
		result := os.exec([make, '-C', root, '--no-print-directory', 'all', 'local=1', '_SYS=MinGW',
			'VROOT=.', 'VC=./vc'])
		assert result.exit_code != 0, result.output
		// The recipe is echoed with the message in it, so only whole lines count.
		lines := result.output.split_into_lines().map(it.trim_space())
		assert lines.any(it.starts_with(expected)), '${folder}: ${result.output}'
		// make reports the status of the recipe line: 3 from a stand-in, 1 when there is none.
		status := if folder == 'neither' { 1 } else { 3 }
		assert lines.any(it.ends_with('Error ${status}')), '${folder}: ${result.output}'
	}
}
