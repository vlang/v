module replcmd

import os

// cd_directory parses the single directory argument after the REPL's cd command.
pub fn cd_directory(input string, windows bool) !string {
	path := input.trim_left(' \t')
	// split_args treats backslashes as escapes outside single quotes. Keep
	// both leading separators and any trailing separator in Windows UNC paths.
	text := if windows && (path.starts_with(r'\\') || path.starts_with(r'"\\')) {
		path.replace(r'\', r'\\')
	} else {
		path
	}
	args := os.split_args(text)!
	if args.len != 1 || args[0] == '' {
		return error('usage: !sh cd DIRECTORY')
	}
	return args[0]
}
