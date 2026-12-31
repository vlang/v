module os

import strings

@[manualfree]
fn requote_args(cargs []string) string {
	mut sb := strings.new_builder(128)
	defer { unsafe { sb.free() } }
	for idx, a in cargs {
		if idx > 0 {
			sb.write_rune(` `)
		}
		sb.write_string(requote_arg(a))
	}
	res := sb.str()
	return res
}

fn requote_arg(arg string) string {
	if arg.len == 0 {
		return '""'
	}
	// Leave simple tokens bare so cmd.exe can recognize its builtin names and switches.
	if !arg.contains_any(' \t"') {
		return arg
	}
	// Escape a literal argv entry using the same backslash+quote rules that
	// Windows uses when reconstructing argc/argv from CreateProcessW.
	mut sb := strings.new_builder(arg.len + 8)
	defer { unsafe { sb.free() } }
	sb.write_u8(`"`)
	mut pending_backslashes := 0
	for i := 0; i < arg.len; i++ {
		ch := arg[i]
		if ch == `\\` {
			pending_backslashes++
			continue
		}
		if ch == `"` {
			for _ in 0 .. pending_backslashes * 2 + 1 {
				sb.write_u8(`\\`)
			}
			sb.write_u8(`"`)
			pending_backslashes = 0
			continue
		}
		for _ in 0 .. pending_backslashes {
			sb.write_u8(`\\`)
		}
		pending_backslashes = 0
		sb.write_u8(ch)
	}
	for _ in 0 .. pending_backslashes * 2 {
		sb.write_u8(`\\`)
	}
	sb.write_u8(`"`)
	return sb.str()
}

// is_batch_file reports whether `filename` names a cmd.exe batch script.
// Windows normalizes a path (dropping trailing dots/spaces and resolving
// `.`/`..`) before deciding how to launch it, so the check must run on the
// normalized name rather than on the spelling the caller supplied.
fn is_batch_file(filename string) bool {
	normalized := real_path(filename)
	lc := normalized.to_lower_ascii()
	return lc.ends_with('.bat') || lc.ends_with('.cmd')
}

// win_build_command_line builds the CreateProcessW command line for `filename`
// and `args`. Windows runs .bat/.cmd files through cmd.exe, which re-parses the
// command line; those targets explicitly invoke cmd.exe with the whole command
// wrapped in an extra quote pair and use cmd.exe-specific argument quoting
// instead of the MSVCRT argv rules in requote_args (BatBadBut).
fn win_build_command_line(filename string, args []string) !string {
	if is_batch_file(filename) {
		if filename.contains_any('"^%') || filename.ends_with('\\') {
			return error('os: batch script path contains unsafe cmd.exe characters: ${filename}')
		}
		mut cmd := 'cmd.exe /e:ON /v:OFF /d /c ""${filename}"'
		if args.len > 0 {
			cmd += ' ' + requote_args_for_cmd(args)!
		}
		return cmd + '"'
	}
	mut cmd := requote_arg(filename)
	if args.len > 0 {
		cmd += ' ' + requote_args(args)
	}
	return cmd
}

fn requote_args_for_cmd(cargs []string) !string {
	mut sb := strings.new_builder(128)
	defer {
		unsafe { sb.free() }
	}
	for idx, a in cargs {
		if idx > 0 {
			sb.write_u8(` `)
		}
		sb.write_string(requote_arg_for_cmd(a)!)
	}
	return sb.str()
}

// requote_arg_for_cmd quotes one argument for cmd.exe. Every argument is quoted
// and `%` is neutralized with a no-op cmd.exe substring expansion. Command
// separators, redirection, quotes, carets, line breaks and NUL bytes are
// rejected outright: batch scripts commonly re-parse `%1` (via `%~1` or
// `set "VAR=%1"`), so escaping alone cannot protect every script (BatBadBut).
fn requote_arg_for_cmd(arg string) !string {
	if arg.contains_any('\r\n\x00&|<>()^!"') {
		return error('os: batch arguments cannot contain cmd.exe metacharacters')
	}
	mut sb := strings.new_builder(arg.len + 16)
	defer {
		unsafe { sb.free() }
	}
	sb.write_u8(`"`)
	mut backslashes := 0
	for i := 0; i < arg.len; i++ {
		ch := arg[i]
		if ch == `\\` {
			backslashes++
			continue
		}
		for _ in 0 .. backslashes {
			sb.write_u8(`\\`)
		}
		backslashes = 0
		if ch == `"` {
			// Double the preceding backslashes and the quote itself, so `%~1`
			// in a batch script reconstructs literal backslashes and quotes.
			for _ in 0 .. backslashes {
				sb.write_u8(`\\`)
			}
			sb.write_string('""')
		} else if ch == `%` {
			sb.write_string('%%cd:~,%')
		} else {
			sb.write_u8(ch)
		}
	}
	// Double trailing backslashes so `%~1` in a batch script cannot escape the
	// closing quote.
	for _ in 0 .. backslashes * 2 {
		sb.write_u8(`\\`)
	}
	sb.write_u8(`"`)
	return sb.str()
}
