import os

fn compile_debugger_probe(name string, source string, flags []string) ! {
	probe_path := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	source_path := probe_path + '.v'
	exe_path := probe_path + '.exe'
	defer {
		os.rm(source_path) or {}
		os.rm(exe_path) or {}
	}
	os.write_file(source_path, source)!
	gc_flags := if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		['-gc', 'none']
	} else {
		[]string{}
	}
	args := [@VEXE, ...gc_flags, ...flags, '-o', exe_path, source_path]
	res := os.exec(args)
	assert res.exit_code == 0, '${args.map(os.quoted_path(it)).join(' ')}\n${res.output}'
}

fn test_dbg_compiles_with_reserved_argument_and_global_anon_fn() {
	source := [
		'pub fn bad_function(array []u8) u8 {',
		r'	$dbg',
		'	return array[0]',
		'}',
		'',
		'__global cb = fn () {',
		r'	$dbg',
		'}',
		'',
		'fn main() {',
		'	_ = bad_function([u8(1)])',
		'	cb()',
		'}',
	].join_lines()
	compile_debugger_probe('v_issue_26746_debugger_reserved_arg_name', source, ['-enable-globals'])!
}

fn test_dbg_compiles_as_first_script_statement() {
	source := [
		r'$dbg;',
		"println('after dbg')",
	].join_lines()
	compile_debugger_probe('v_dbg_first_script_statement', source, [])!
}

fn test_dbg_compiles_in_first_script_comptime_if_branch() {
	source := [
		r'$if linux {',
		r'	$dbg;',
		r'}',
		"println('after dbg')",
	].join_lines()
	compile_debugger_probe('v_dbg_first_script_comptime_if_branch', source, [])!
}

fn test_dbg_compiles_in_first_script_comptime_match_branch() {
	source := [
		r'$match @OS {',
		r"	'linux' { $dbg; }",
		r"	'macos' { $dbg; }",
		r"	'windows' { $dbg; }",
		r'	$else { $dbg; }',
		r'}',
		"println('after dbg')",
	].join_lines()
	compile_debugger_probe('v_dbg_first_script_comptime_match_branch', source, [])!
}

fn test_dbg_compiles_after_hash_in_first_script_comptime_branches() {
	sources := {
		'if':    [
			r'$if linux {',
			r'	#include <stdint.h>',
			r'	$dbg;',
			r'} $else {',
			r'	#include <stdint.h>',
			r'	$dbg;',
			r'}',
			"println('after dbg')",
		].join_lines()
		'match': [
			r'$match @OS {',
			r"	'linux' {",
			r'		#include <stdint.h>',
			r'		$dbg;',
			r'	}',
			r'	$else {',
			r'		#include <stdint.h>',
			r'		$dbg;',
			r'	}',
			r'}',
			"println('after dbg')",
		].join_lines()
	}
	for name, source in sources {
		compile_debugger_probe('v_dbg_first_script_comptime_hash_${name}', source, [])!
	}
}
