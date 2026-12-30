module main

import os
import term { blue, bright_cyan, bright_green, bright_magenta, bright_red, bright_yellow, colorize }
import regex
import os.cmdline
import v.pref
import v.scanner
import v.token

// Finder is entity that contains all the logic
struct Finder {
mut:
	symbol   Symbol
	visib    Visibility
	mutab    Mutability
	name     string
	modul    string
	receiver string
	dirs     []string
	matches  []Match // all the results are collected here
}

fn (mut fdr Finder) configure_from_arguments(args []string) {
	if args.len == 1 {
		fdr.name = args[0]
		return
	}
	fdr.symbol.set_from_str(args[0])
	if fdr.symbol == .method && !args[1].contains('.') {
		make_and_print_error('method require a special notation:', [
			'Receiver.method',
		], '${args[1]}')
	} else if fdr.symbol == .method {
		temp_args := args[1].split('.')
		fdr.receiver = temp_args[0]
		fdr.name = temp_args[1]
	} else {
		fdr.name = args[1]
	}
	if fdr.symbol != .regexp && fdr.name.contains('-') {
		make_and_print_error('It seems you forgot positional arg name:', [], fdr.name)
	}
	fdr.visib.set_from_str(cmdline.option(args, '-vis', '${Visibility.all}'))
	if fdr.symbol == .var && fdr.visib != .all {
		make_and_print_error('-vis ${fdr.visib} just can be set with symbol_type:', [
			'fn',
			'method',
			'const',
			'struct',
			'enum',
			'interface',
			'regexp',
		], '${fdr.symbol}')
	}
	fdr.mutab.set_from_str(cmdline.option(args, '-mut', '${Mutability.any}'))
	if fdr.symbol != .var && fdr.mutab != .any {
		make_and_print_error('-mut ${fdr.mutab} just can be set with symbol_type:', [
			'var',
		], '${fdr.symbol}')
	}
	fdr.modul = cmdline.option(args, '-mod', '')
	fdr.dirs = cmdline.options(args, '-dir')
}

fn (mut fdr Finder) search_for_matches() {
	// Define where search
	mut recursive := true
	mut paths_to_search := []string{}
	if fdr.dirs.len == 0 && fdr.modul == '' {
		paths_to_search << current_dir
		if os.is_dir(vmod_dir) {
			paths_to_search << vmod_dir
		}
		if vlib_dir !in paths_to_search && paths_to_search.all(!vlib_dir.starts_with(it)) {
			paths_to_search << vlib_dir
		}
		paths_to_search << vmod_paths.filter(os.is_dir(it))
	} else if fdr.dirs.len == 0 && fdr.modul != '' {
		paths_to_search << if fdr.modul == 'main' {
			current_dir
		} else {
			resolve_module(fdr.modul) or {
				panic(err)
			}
		}
	} else if fdr.dirs.len != 0 && fdr.modul == '' {
		paths_to_search << fdr.dirs.map(resolve_dir(it) or { panic(err) })
	} else {
		recursive = false
		paths_to_search << if fdr.modul == 'main' {
			current_dir
		} else {
			resolve_module(fdr.modul) or {
				panic(err)
			}
		}
		paths_to_search << fdr.dirs.map(resolve_dir(it) or { panic(err) })
	}

	// dump(paths_to_search)
	mut files_to_search := []string{}
	for p in paths_to_search {
		files_to_search << collect_v_files(p, recursive) or { panic(err) }
	}
	// dump(files_to_search)

	// Auxiliary rgx
	sp := r'\s*'
	op := r'\('
	cp := r'\)'

	generics := r'(?:\[[^\]]+\])?'
	separator := r'\s+'

	// Build regex query
	sy := '${fdr.symbol}'
	st := if fdr.receiver != '' {
		'${sp}${op}${sp}[a-z].*${separator}&?${fdr.receiver}${generics}${cp}${sp}'
	} else {
		'.*'
	}
	na := fdr.name
	before_name := r'(?:.*[^a-zA-Z0-9_])?'
	after_name := r'(?![a-zA-Z0-9_])'

	query := match fdr.symbol {
		.fn { '.*${sy}${separator}${na}${generics}${sp}${op}.*${cp}.*' }
		.method { '.*fn${st}${na}${generics}${sp}${op}.*${cp}.*' }
		.var { '${before_name}${na}${sp}:=.*' }
		.const { '${na}${after_name}' }
		.regexp { '${na}' }
		else { '.*${sy}${separator}${na}${after_name}.*' }
	}

	// struct, enum, interface

	// dump(query)
	for file in files_to_search {
		fdr.search_within_file(file, query)
	}
}

// Read declaration tokens so comments and values cannot change visibility.
fn (mut fdr Finder) search_constants(file string, re &regex.RE) {
	source := os.read_file(file) or { panic(err) }
	if !source.contains('const') {
		return
	}
	mut info := token.File.unindexed(file, source.len)
	mut scan := scanner.new_scanner(pref.new_preferences(), .skip_interpolation)
	scan.init(info, source)
	mut prev := token.Token.eof
	mut visibility := Visibility.pri
	mut group_depth := 0
	mut candidate_pos := -1
	for {
		tok := scan.scan()
		if tok == .eof {
			break
		}
		// Only a name followed by an assignment declares a constant.
		if tok == .assign && candidate_pos >= 0 {
			if info.line_count() == 0 {
				info.index_line_starts(source)
			}
			line := info.find_line(candidate_pos)
			text := source[info.line_start(line)..].all_before('\n').trim_space()
			fdr.matches << Match{file, line, text}
		}
		candidate_pos = -1
		if tok == .key_const && group_depth == 0 {
			visibility = if prev == .key_pub { Visibility.pub } else { Visibility.pri }
		} else if (prev == .key_const && tok == .lpar)
			|| (group_depth > 0 && tok in [.lpar, .lcbr, .lsbr]) {
			group_depth++
		} else if group_depth > 0 && tok in [.rpar, .rcbr, .rsbr] {
			group_depth--
		} else if tok == .name && ((group_depth == 0 && prev == .key_const)
			|| (group_depth == 1 && prev in [.lpar, .semicolon])) {
			if (fdr.visib == .all || fdr.visib == visibility) && re.matches_string(scan.lit) {
				candidate_pos = scan.pos
			}
		}
		prev = tok
	}
}

fn (mut fdr Finder) search_within_file(file string, query string) {
	mut re := regex.regex_opt(query) or { panic(err) }
	if fdr.symbol == .const {
		fdr.search_constants(file, re)
		return
	}
	lines := os.read_lines(file) or { panic(err) }
	for i, line in lines {
		if re.matches_string(line) {
			words := line.split(' ').filter(it != '').map(it.trim('\t'))
			match fdr.visib {
				.all {}
				.pub {
					if 'pub' !in words {
						continue
					}
				}
				.pri {
					if 'pub' in words {
						continue
					}
				}
			}

			match fdr.mutab {
				.any {}
				.yes {
					if 'mut' !in words {
						continue
					}
				}
				.not {
					if 'mut' in words {
						continue
					}
				}
			}

			fdr.matches << Match{file, i + 1, words.join(' ').trim(' {')}
		}
	}
}

fn (fdr Finder) show_results() {
	if fdr.matches.len < 1 && (verbose || header) {
		print(fdr)
		println(colorize(bright_yellow, 'No Matches found'))
	} else if verbose || header {
		print(fdr)
		println(colorize(bright_green, '${fdr.matches.len} matches Found\n'))
		for result in fdr.matches {
			result.show()
		}
	} else {
		for result in fdr.matches {
			result.show()
		}
	}
}

fn (fdr Finder) str() string {
	v := colorize(bright_red, '${fdr.visib}')
	m := colorize(bright_red, '${fdr.mutab}')
	st := if fdr.receiver != '' { ' ( _ ${fdr.receiver})' } else { '' }
	s := colorize(bright_magenta, '${fdr.symbol}')
	n := colorize(bright_cyan, '${fdr.name}')

	mm := if fdr.modul != '' { colorize(blue, '${fdr.modul}') } else { '' }
	dd := if fdr.dirs.len != 0 {
		fdr.dirs.map(colorize(blue, it))
	} else {
		fdr.dirs
	}

	dm := if fdr.dirs.len == 0 && fdr.modul == '' {
		'all the project scope'
	} else if fdr.dirs.len == 0 && fdr.modul != '' {
		'module ${mm}'
	} else if fdr.dirs.len != 0 && fdr.modul == '' {
		'directories: ${dd}'
	} else {
		'module ${mm} searching within directories: ${dd}'
	}

	return '\nFind: ${s}${st} ${n} | visibility: ${v} mutability: ${m}\nwithin ${dm} '
}

// Match is one result of the search_for_matches() process
struct Match {
	path string @[required]
	line int    @[required]
	text string @[required]
}

fn (mtc Match) show() {
	path := colorize(bright_magenta, mtc.path)
	line := colorize(bright_yellow, '${mtc.line}')
	text := colorize(bright_green, '${mtc.text}')
	if verbose || format {
		println('${path}\n${line} : [ ${text} ]\n')
	} else {
		println('${path}:${line}: ${text}')
	}
}
