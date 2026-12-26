// vunsafe-report.v summarizes the unsafe and C-interop surface of V sources.
//
// The report is lexical: it counts the tokens that open unsafe capabilities
// (`unsafe`, `C.` calls, `asm`, `#include`/`#flag`, `@[direct_array_access]`)
// without type checking the code. It therefore also works on code that does
// not compile, and it points a reviewer at the files worth reading; it does
// not prove anything about them.
module main

import flag
import json2
import os
import v.pref
import v.scanner
import v.token

const count_width = 7
const categories = ['unsafe', 'ffi', 'asm', 'daa', 'include']

// FileStat holds the counts of one scanned file.
struct FileStat {
	path string
mut:
	unsafe_count        int
	c_calls             int
	asm_count           int
	direct_array_access int
	c_includes          int
}

// total returns the number of findings in the file.
fn (s FileStat) total() int {
	return s.unsafe_count + s.c_calls + s.asm_count + s.direct_array_access + s.c_includes
}

// Totals holds the counts over every scanned file.
struct Totals {
mut:
	unsafe_count        int
	c_calls             int
	asm_count           int
	direct_array_access int
	c_includes          int
	total               int
}

// Report is the full result of one run.
struct Report {
	paths []string
mut:
	scanned int
	files   []FileStat
	totals  Totals
}

// tool_args drops the executable name, and the command word when the tool is
// started as `v unsafe-report`.
fn tool_args() []string {
	args := os.args
	if args.len >= 2 && args[1] == 'unsafe-report' {
		return args[2..]
	}
	return args[1..]
}

// has_v_extension reports whether a path holds V source.
fn has_v_extension(path string) bool {
	return os.file_ext(path) in ['.v', '.vsh']
}

// collect_files appends the V sources under `path` to `files`.
fn collect_files(path string, mut files []string) ! {
	if os.is_link(path) {
		return
	}
	if os.is_dir(path) {
		for entry in os.ls(path)! {
			if entry.starts_with('.') {
				continue
			}
			collect_files(os.join_path_single(path, entry), mut files)!
		}
		return
	}
	if os.is_file(path) {
		if has_v_extension(path) {
			files << path
		}
		return
	}
	return error('not a file or directory: `${path}`')
}

// c_directive reports whether a `#...` token names a C interop directive.
fn c_directive(lit string) bool {
	word := lit.fields()[0] or { return false }
	return word in ['include', 'flag', 'pkgconfig']
}

// scan_file counts the unsafe surface tokens of one file.
fn scan_file(path string) !FileStat {
	content := os.read_file(path)!
	mut stat := FileStat{
		path: path
	}
	mut fs := token.FileSet.new()
	mut file := fs.add_file(path, content.len)
	file.index_lines(content)
	mut prefs := pref.new_preferences()
	// Accept explicitly annotated ownership lifetimes in the same way as v fmt.
	prefs.is_fmt = true
	mut scanner_ := scanner.new_scanner(prefs, .normal)
	scanner_.init(file, content)
	mut previous := token.Token.eof
	mut c_name := false
	mut c_dot := false
	mut c_member := false
	mut attribute_depth := 0
	for {
		kind := scanner_.scan()
		if kind == .eof {
			break
		}
		// Count C.name(...) but not fn C.name(...), C.types or C.constants.
		if c_member && kind == .lpar {
			stat.c_calls++
		}
		c_member = c_dot && kind == .name
		c_dot = c_name && kind == .dot
		c_name = previous !in [.key_fn, .dot] && kind == .name && scanner_.lit == 'C'
		if kind == .attribute || (attribute_depth > 0 && kind == .lsbr) {
			attribute_depth++
		} else if attribute_depth > 0 && kind == .rsbr {
			attribute_depth--
		}
		if kind == .key_unsafe {
			stat.unsafe_count++
		} else if kind == .key_asm {
			stat.asm_count++
		} else if kind == .name && scanner_.lit == 'direct_array_access'
			&& attribute_depth == 1 && previous in [.attribute, .semicolon] {
			stat.direct_array_access++
		} else if kind == .hash && c_directive(scanner_.lit) {
			stat.c_includes++
		}
		previous = kind
	}
	for diagnostic in scanner_.diagnostics {
		if diagnostic.severity != 'warning:' {
			return error('at byte ${diagnostic.offset}: ${diagnostic.message}')
		}
	}
	return stat
}

// build_report scans every V source under `paths`.
fn build_report(paths []string) !Report {
	mut files_to_scan := []string{}
	for path in paths {
		collect_files(path, mut files_to_scan)!
	}
	files_to_scan.sort()
	mut report := Report{
		paths: paths
	}
	for path in files_to_scan {
		stat := scan_file(path) or {
			return error('cannot scan `${path}`: ${err.msg()}')
		}
		report.scanned++
		if stat.total() > 0 {
			report.files << stat
		}
		report.totals.unsafe_count += stat.unsafe_count
		report.totals.c_calls += stat.c_calls
		report.totals.asm_count += stat.asm_count
		report.totals.direct_array_access += stat.direct_array_access
		report.totals.c_includes += stat.c_includes
	}
	report.totals.total = report.totals.unsafe_count + report.totals.c_calls +
		report.totals.asm_count + report.totals.direct_array_access + report.totals.c_includes
	report.files.sort_with_compare(fn (a &FileStat, b &FileStat) int {
		if a.total() != b.total() {
			return b.total() - a.total()
		}
		if a.path < b.path {
			return -1
		}
		if a.path > b.path {
			return 1
		}
		return 0
	})
	return report
}

// category_count returns the total of one category.
fn category_count(totals Totals, category string) int {
	return match category {
		'unsafe' { totals.unsafe_count }
		'ffi' { totals.c_calls }
		'asm' { totals.asm_count }
		'daa' { totals.direct_array_access }
		'include' { totals.c_includes }
		else { 0 }
	}
}

// pad_right appends spaces to `text` up to `width`.
fn pad_right(text string, width int) string {
	if text.len >= width {
		return text
	}
	return text + ' '.repeat(width - text.len)
}

// pad_left prepends spaces to `text` up to `width`.
fn pad_left(text string, width int) string {
	if text.len >= width {
		return text
	}
	return ' '.repeat(width - text.len) + text
}

// columns renders one row of the report table.
fn columns(path string, path_width int, unsafe_count int, c_calls int, asm_count int, daa int, c_includes int, total int) string {
	return '${pad_right(path, path_width)} ${pad_left(unsafe_count.str(), count_width)} ${pad_left(c_calls.str(), count_width)} ${pad_left(asm_count.str(), count_width)} ${pad_left(daa.str(), count_width)} ${pad_left(c_includes.str(), count_width)} ${pad_left(total.str(), count_width)}'
}

// print_report writes the human readable report.
fn print_report(report Report) {
	println('unsafe surface report: ${report.scanned} file(s) scanned, ${report.files.len} with findings')
	println('lexical counts, not type checked: `unsafe`, `C.` calls, `asm`, `@[direct_array_access]`, `#include`/`#flag`/`#pkgconfig`')
	if report.files.len == 0 {
		return
	}
	mut path_width := 'TOTAL'.len
	for stat in report.files {
		if stat.path.len > path_width {
			path_width = stat.path.len
		}
	}
	println('')
	println('${pad_right('file', path_width)} ${pad_left('unsafe', count_width)} ${pad_left('C.', count_width)} ${pad_left('asm', count_width)} ${pad_left('daa', count_width)} ${pad_left('incl', count_width)} ${pad_left('total', count_width)}')
	for stat in report.files {
		println(columns(stat.path, path_width, stat.unsafe_count, stat.c_calls, stat.asm_count,
			stat.direct_array_access, stat.c_includes, stat.total()))
	}
	t := report.totals
	println(columns('TOTAL', path_width, t.unsafe_count, t.c_calls, t.asm_count,
		t.direct_array_access, t.c_includes, t.total))
}

fn main() {
	mut fp := flag.new_flag_parser(tool_args())
	fp.application('v unsafe-report')
	fp.version('0.0.1')
	fp.description('Count the unsafe and C-interop surface of V sources.
Paths can be files or directories; directories are searched recursively
for `.v` and `.vsh` files, and hidden directories are skipped.
The counts are lexical (tokens), so the report also works on code that does not compile.')
	fp.arguments_description('[PATH]...')
	show_help := fp.bool('help', `h`, false, 'Show this help.')
	as_json := fp.bool('json', `j`, false, 'Print the report as JSON.')
	fail := fp.bool('fail', `f`, false, 'Exit with code 1 when any finding is reported.')
	max_findings := fp.int('max', `m`, -1, 'Exit with code 1 when more than this many findings are reported.')
	deny := fp.string('deny', `d`, '', 'Comma separated categories that must stay at zero: ${categories.join(', ')}.')
	paths := fp.finalize() or {
		eprintln('v unsafe-report: ${err.msg()}')
		exit(1)
	}
	if show_help {
		println(fp.usage())
		return
	}
	deny_categories := if deny == '' { []string{} } else { deny.split(',').map(it.trim_space()) }
	for category in deny_categories {
		if category !in categories {
			eprintln('v unsafe-report: unknown category `${category}`; expected one of: ${categories.join(', ')}')
			exit(2)
		}
	}
	scan_paths := if paths.len == 0 { ['.'] } else { paths }
	report := build_report(scan_paths) or {
		eprintln('v unsafe-report: ${err.msg()}')
		exit(1)
	}
	if as_json {
		println(json2.encode(report))
	} else {
		print_report(report)
	}
	mut gate_failed := false
	if fail && report.totals.total > 0 {
		gate_failed = true
	}
	if max_findings >= 0 && report.totals.total > max_findings {
		eprintln('v unsafe-report: ${report.totals.total} finding(s) exceed the maximum of ${max_findings}')
		gate_failed = true
	}
	for category in deny_categories {
		count := category_count(report.totals, category)
		if count > 0 {
			eprintln('v unsafe-report: denied category `${category}` has ${count} finding(s)')
			gate_failed = true
		}
	}
	if gate_failed {
		exit(1)
	}
}
