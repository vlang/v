import os
import v.cmdexec

fn test_parser_map_type() ! {
	path := os.join_path(os.vtmp_dir(), 'v3_invalid_map_type_${os.getpid()}.v')
	os.write_file(path, 'a := map[*Node]bool')!
	defer {
		os.rm(path) or {}
	}

	// A malformed map type must produce a source diagnostic.
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-no-builtin', '-check-syntax', path], '', {
		'VFLAGS':  ''
		'VCOLORS': 'never'
	})
	location := os.file_name(path) + ':1:'
	assert result.exit_code == 1, result.output
	assert result.output.split_into_lines().any(it.contains(location) && it.contains('error:')), result.output
}
