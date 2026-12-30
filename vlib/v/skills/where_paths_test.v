import os
import v.cmdexec

const root = os.join_path(os.vtmp_dir(), 'where_paths_${os.getpid()}')
const tool = os.join_path(root, $if windows { 'vwhere.exe' } $else { 'vwhere' })
const project = os.join_path(root, 'project')

fn testsuite_begin() {
	os.mkdir_all(project) or { panic(err) }
	// Give the tool a small vlib next to its VEXE so a default search stays local.
	module_dir := os.join_path(root, 'vlib', 'net', 'http')
	os.mkdir_all(module_dir) or { panic(err) }
	os.write_file(os.join_path(module_dir, 'http.v'), 'module http\npub fn get() {}\n') or { panic(err) }
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vwhere')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(root) or {}
}

fn where_get(options ...string) os.Result {
	return cmdexec.run_in_merged_with_env(tool, ['where', 'fn', 'get', ...options], project, {
		'VEXE':     tool
		'VMODULES': os.join_path(root, 'missing') + os.path_delimiter + os.join_path(root, 'also_missing')
	})
}

fn test_where_default_skips_absent_module_directories() {
	result := where_get()
	assert result.exit_code == 0 && result.output.contains('http.v'), result.output
}

fn test_where_mod_resolves_dotted_names() {
	result := where_get('-mod', 'net.http')
	assert result.exit_code == 0 && result.output.contains('http.v'), result.output
}

fn test_where_dir_recurses_unless_combined_with_mod() {
	dir := os.join_path(root, 'vlib')
	recursive := where_get('-dir', dir)
	assert recursive.exit_code == 0 && recursive.output.contains('http.v'), recursive.output
	combined := where_get('-dir', dir, '-mod', 'main')
	assert combined.exit_code == 0 && !combined.output.contains('http.v'), combined.output
}

fn check_symbol(source string, line int, options ...string) {
	os.write_file(os.join_path(project, 'sample.v'), source) or { panic(err) }
	result := cmdexec.run_in_merged_with_env(tool, ['where', ...options, '-dir', project], project, {
		'NO_COLOR': '1'
	})
	assert result.exit_code == 0, result.output
	assert result.output.split_into_lines().len == 1 && result.output.contains('sample.v:${line}:'), '${options}: ${result.output}'
}

fn test_where_regexp_accepts_hyphens() {
	check_symbol('x := 0\nx42 := 1', 2, 'regexp', 'x[0-9]+')
}

fn test_where_generic_declarations() {
	check_symbol('fn largest[T](a T, b T) T {}', 1, 'fn', 'largest')
	check_symbol('fn (s OtherStore[T]) read() T {}\nfn (s Store[T]) read() T {}', 2, 'method', 'Store.read')
	check_symbol('fn (s &OtherStore[T]) read() T {}\nfn (s &Store[T]) read() T {}', 2, 'method', 'Store.read')
	check_symbol('fn (s Store) put[K, V](key K, value V) {}', 1, 'method', 'Store.put')
}

fn test_where_matches_whole_names() {
	for kind in ['struct', 'interface', 'enum'] {
		check_symbol('${kind} UserList {}\n${kind} User {}\n${kind} User_2 {}', 2, kind, 'User')
	}
	check_symbol('const filename = 1\nconst name = 2', 2, 'const', 'name')
	check_symbol('filename := 1\nname := 2', 2, 'var', 'name')
}

fn test_where_filter_keeps_source_line_numbers() {
	check_symbol('fn run() {}\npub fn run() {}', 2, 'fn', 'run', '-vis', 'pub')
	check_symbol('count := 0\nmut count := 1', 2, 'var', 'count', '-mut', 'yes')
}

fn test_where_const_visibility() {
	standalone := 'const limit = 10\npub const limit = 20'
	check_symbol(standalone, 1, 'const', 'limit', '-vis', 'pri')
	check_symbol(standalone, 2, 'const', 'limit', '-vis', 'pub')
	grouped := 'const (\n\tlimit = 10\n)\npub const (\n\tlimit = 20\n)'
	check_symbol(grouped, 2, 'const', 'limit', '-vis', 'pri')
	check_symbol(grouped, 5, 'const', 'limit', '-vis', 'pub')
}

fn test_where_const_visibility_uses_declaration_tokens() {
	for private_decl in ["const limit = 'a pub nearby'", 'const limit = 10 // pub',
		'/* pub */ const limit = 10', 'const /* pub */ limit = 10'] {
		source := '// pub const limit = 0\n/*\npub const limit = 1\n*/\n' +
			private_decl + '\npub\tconst\tlimit = 20'
		check_symbol(source, 5, 'const', 'limit', '-vis', 'pri')
		check_symbol(source, 6, 'const', 'limit', '-vis', 'pub')
	}
	grouped := 'const ( // pub\n\tfirst = max(1, 2)\n\tlimit = 10\n\t)\n' +
		'pub\tconst (\n\tlimit = 20\n)\nconst note = "pub const limit = 30"'
	check_symbol(grouped, 3, 'const', 'limit', '-vis', 'pri')
	check_symbol(grouped, 6, 'const', 'limit', '-vis', 'pub')
}

fn test_where_const_skips_nested_fields() {
	source := 'module main

struct Point {
	x int
	y int
}

pub const (
	origin = Point{
		x: 1
		y: 2
	}
	points = [
		Point{
			x: 3
			y: 4
		},
	]
	y = 5
)

const\tprivate_limit = 6 // pub
pub\tconst\tpublic_limit = 7

fn main() {
	assert origin.y + points[0].y + y + private_limit == 17
	assert public_limit == 7
}'
	check_symbol(source, 19, 'const', 'y', '-vis', 'pub')
	check_symbol(source, 13, 'const', 'points', '-vis', 'pub')
	check_symbol(source, 22, 'const', 'private_limit', '-vis', 'pri')
	check_symbol(source, 23, 'const', 'public_limit', '-vis', 'pub')
}
