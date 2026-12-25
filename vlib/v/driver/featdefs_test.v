module driver

import os
import v.cmdexec
import v.pref

fn test_collect_featdef_declarations() {
	root := os.join_path(os.vtmp_dir(), 'featdefs_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	file := os.join_path(root, 'main.v')
	os.write_file(file, 'module main\n\$featdef WAYLAND\n\$featdef GFX = WAYLAND || windows || linux\n')!
	mut prefs := pref.new_preferences()
	collect_featdef_declarations([file], mut prefs)
	assert 'WAYLAND' in prefs.featdefs
	assert prefs.featdefs['WAYLAND'] == ''
	assert prefs.featdefs['GFX'] == 'WAYLAND || windows || linux'
	assert !prefs.featdef_values['WAYLAND']
	assert prefs.featdef_values['GFX']
	assert 'GFX' in prefs.user_defines
	assert !('WAYLAND' in prefs.user_defines)
}

fn test_featdef_and_target_queries_cli() {
	root := os.join_path(os.vtmp_dir(), 'featdefs_cli_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	src := 'module main\n' +
		'\$featdef WAYLAND\n' +
		'\$featdef GFX = WAYLAND || windows || linux\n' +
		'fn main() {\n' +
		'\t\$if GFX {\n\t\tprintln("gfx")\n\t} \$else {\n\t\tprintln("no_gfx")\n\t}\n' +
		'\t\$if WAYLAND ? {\n\t\tprintln("wayland")\n\t}\n' +
		'\tprintln(@POINTER_SIZE)\n\tprintln(@VECTOR_SIZE)\n}\n'
	os.write_file(source, src)!
	result := cmdexec.run(@VEXE, ['run', source])
	assert result.exit_code == 0, result.output
	assert result.output.contains('gfx'), result.output
	assert !result.output.contains('wayland'), result.output
	assert result.output.trim_space().contains('64') || result.output.trim_space().contains('32'), result.output
}
