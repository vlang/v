// Copyright (c) 2020 Lars Pontoppidan. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import os
import flag

const tool_name = 'v missdoc'
const tool_version = '0.1.0'
const tool_description = 'Prints all V functions in .v files under PATH/, that do not yet have documentation comments.\nNote: use `v missdoc @vlib`, to find public fns that still lack documentation.'
const work_dir_prefix = normalise_path(os.real_path(os.wd_at_startup) + os.path_separator)

struct UndocumentedFN {
	file      string
	line      int
	signature string
	tags      []string
}

struct Options {
	show_help       bool
	collect_tags    bool
	deprecated      bool
	private         bool
	js              bool
	no_line_numbers bool
	exclude         []string
	relative_paths  bool
	verify          bool
	diff            bool
mut:
	additional_args []string
}

fn (opt Options) collect_undocumented_functions_in_dir(directory string) []UndocumentedFN {
	mut files := []string{}
	collect(directory, mut files, fn (npath string, mut accumulated_paths []string) {
		if !npath.ends_with('.v') {
			return
		}
		if npath.ends_with('_test.v') {
			return
		}
		accumulated_paths << npath
	})
	mut undocumented_fns := []UndocumentedFN{}
	for file in files {
		if !opt.js && file.ends_with('.js.v') {
			continue
		}
		if opt.exclude.len > 0 && opt.exclude.any(file.contains(it)) {
			continue
		}
		undocumented_fns << opt.collect_undocumented_functions_in_file(file)
	}
	return undocumented_fns
}

fn (opt &Options) collect_undocumented_functions_in_file(nfile string) []UndocumentedFN {
	file := os.real_path(nfile)
	contents := os.read_file(file) or { panic(err) }
	lines := contents.split('\n')
	mut list := []UndocumentedFN{}
	mut comments := []string{}
	mut tags := []string{}
	for i, line in lines {
		line_trimmed := line.trim_space()
		if line.starts_with('//') {
			comments << line
		} else if line_trimmed.starts_with('@[') || line_trimmed.starts_with('[') {
			tags << collect_tags(line)
		} else if line.starts_with('pub fn')
			|| (opt.private && line.starts_with('fn ') && !line.starts_with('fn C.')
				&& line[3..].all_before('(').trim_space() != 'main') {
			if comments.len == 0 {
				clean_line := line.all_before_last(' {')
				list << UndocumentedFN{
					line:      i + 1
					signature: clean_line
					tags:      tags
					file:      file
				}
			}
			tags = []
			comments = []
		} else {
			tags = []
			comments = []
		}
	}
	return list
}

fn (opt &Options) collect_undocumented_functions_in_path(path string) []UndocumentedFN {
	mut undocumented_functions := []UndocumentedFN{}
	if os.is_file(path) {
		undocumented_functions << opt.collect_undocumented_functions_in_file(path)
	} else {
		undocumented_functions << opt.collect_undocumented_functions_in_dir(path)
	}
	return undocumented_functions
}

fn (opt &Options) report_undocumented_functions_in_path(path string) int {
	list := opt.collect_undocumented_functions_in_path(path)
	return opt.report_undocumented_functions(list)
}

fn (opt &Options) report_undocumented_functions(list []UndocumentedFN) int {
	mut nreports := 0
	if list.len > 0 {
		for undocumented_fn in list {
			mut line_numbers := '${undocumented_fn.line}:0:'
			if opt.no_line_numbers {
				line_numbers = ''
			}
			tags_str := if opt.collect_tags && undocumented_fn.tags.len > 0 {
				'${undocumented_fn.tags}'
			} else {
				''
			}
			file := undocumented_fn.file
			ofile := if opt.relative_paths {
				file.replace(work_dir_prefix, '')
			} else {
				os.real_path(file)
			}
			if opt.deprecated {
				println('${ofile}:${line_numbers}${undocumented_fn.signature} ${tags_str}')
				nreports++
			} else {
				mut has_deprecation_tag := false
				for tag in undocumented_fn.tags {
					if tag.starts_with('deprecated') {
						has_deprecation_tag = true
						break
					}
				}
				if !has_deprecation_tag {
					println('${ofile}:${line_numbers}${undocumented_fn.signature} ${tags_str}')
					nreports++
				}
			}
		}
	}
	return nreports
}

fn (opt &Options) diff_undocumented_functions_in_paths(path_old string, path_new string) []UndocumentedFN {
	old := os.real_path(path_old)
	new := os.real_path(path_new)

	mut signatures := map[string]map[string]bool{}
	for entry in opt.collect_undocumented_functions_in_path(old) {
		file := entry.file.trim_string_left(old).trim_string_left(os.path_separator)
		signatures[file][entry.signature] = true
	}
	mut differs := []UndocumentedFN{}
	for entry in opt.collect_undocumented_functions_in_path(new) {
		file := entry.file.trim_string_left(new).trim_string_left(os.path_separator)
		if entry.signature !in signatures[file] {
			differs << entry
		}
	}
	differs.sort_with_compare(sort_undoc_fns)
	return differs
}

fn sort_undoc_fns(a &UndocumentedFN, b &UndocumentedFN) int {
	if a.file < b.file {
		return -1
	}
	if a.file > b.file {
		return 1
	}
	// same file sort by signature
	else {
		if a.signature < b.signature {
			return -1
		}
		if a.signature > b.signature {
			return 1
		}
		return 0
	}
}

fn normalise_path(path string) string {
	return path.replace('\\', '/')
}

fn collect(path string, mut l []string, f fn (string, mut []string)) {
	if !os.is_dir(path) {
		return
	}
	mut files := os.ls(path) or { return }
	for file in files {
		p := normalise_path(os.join_path_single(path, file))
		if os.is_dir(p) && !os.is_link(p) {
			collect(p, mut l, f)
		} else if os.exists(p) {
			f(p, mut l)
		}
	}
	return
}

fn collect_tags(line string) []string {
	mut cleaned := line.all_before('/')
	cleaned = cleaned.replace_each(['@[', '', '[', '', ']', '', ' ', ''])
	return cleaned.split(',')
}

fn main() {
	// Normalize the single-dash aliases before flag interprets them as short flag clusters.
	mut args := os.args[1..].clone()
	for i in 1 .. args.len {
		arg := args[i]
		if arg == '--' {
			break
		}
		if arg in ['-verify', '-diff'] && args[i - 1] !in ['-e', '--exclude'] {
			args[i] = '-${arg}'
		}
	}
	mut fp := flag.new_flag_parser(args)
	fp.application(tool_name)
	fp.version(tool_version)
	fp.description(tool_description)
	fp.arguments_description('PATH [PATH]...')
	fp.skip_executable() // skip the "missdoc" command.
	// Collect tool options
	mut opt := Options{
		show_help:       fp.bool('help', `h`, false, 'Show this help text.')
		deprecated:      fp.bool('deprecated', `d`, false,
			'Include deprecated functions in output.')
		private:         fp.bool('private', `p`, false, 'Include private functions except main and C declarations.')
		js:              fp.bool('js', 0, false, 'Include JavaScript functions in output.')
		no_line_numbers: fp.bool('no-line-numbers', `n`, false, 'Exclude line numbers in output.')
		collect_tags:    fp.bool('tags', `t`, false, 'Also print function tags if any is found.')
		exclude:         fp.string_multi('exclude', `e`, '')
		relative_paths:  fp.bool('relative-paths', `r`, false, 'Use relative paths in output.')
		diff:            fp.bool('diff', 0, false,
			'Report newly undocumented functions between two paths and exit 1 if any are found.')
		verify:          fp.bool('verify', 0, false,
			'Exit 1 for missing documentation or an invalid path.')
	}
	opt.additional_args = fp.finalize() or { panic(err) }
	if opt.show_help {
		println(fp.usage())
		exit(0)
	}
	if opt.additional_args.len == 0 {
		println(fp.usage())
		eprintln('Error: ${tool_name} is missing PATH input')
		exit(1)
	}
	if opt.diff {
		if opt.additional_args.len < 2 {
			println(fp.usage())
			eprintln('Error: ${tool_name} --diff needs two valid PATH inputs')
			exit(1)
		}
		path_old := opt.additional_args[0]
		path_new := opt.additional_args[1]
		if !(os.is_file(path_old) || os.is_dir(path_old)) || !(os.is_file(path_new)
			|| os.is_dir(path_new)) {
			println(fp.usage())
			eprintln('Error: ${tool_name} --diff needs two valid PATH inputs')
			exit(1)
		}
		list := opt.diff_undocumented_functions_in_paths(path_old, path_new)
		nreports := opt.report_undocumented_functions(list)
		if nreports > 0 {
			exit(1)
		}
		exit(0)
	}
	mut total := 0
	for arg in opt.additional_args {
		path := if arg in ['@vlib', '@cmd', '@examples'] {
			os.join_path(@VEXEROOT, arg[1..])
		} else {
			arg
		}
		if os.is_file(path) || os.is_dir(path) {
			total += opt.report_undocumented_functions_in_path(path)
		} else if opt.verify {
			eprintln('Error: ${tool_name} expected a file or directory: ${path}')
			exit(1)
		}
	}
	if opt.verify && total > 0 {
		exit(1)
	}
}
