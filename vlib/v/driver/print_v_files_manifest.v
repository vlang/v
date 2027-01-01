// Conservative batch dependency cones for affected-test selection.
//
// `-print-v-files-manifest FILE` reads one V source path per line from FILE and
// prints `<input>\t<dependency>` for every file in that input's dependency
// cone. The cone is a superset of what a full compile parses: it includes the
// input, every file in each locally imported module directory and the whole
// builtin directory. Being a superset keeps selection fail-safe for `$if`
// branches, new files in imported directories and platform-specific sources,
// while one compiler process serves all inputs.
module driver

import os

fn print_v_files_manifest(manifest string) {
	text := os.read_file(manifest) or {
		eprintln('cannot read the -print-v-files-manifest file `${manifest}`: ${err}')
		exit(1)
	}
	vroot := @VEXEROOT
	builtin_dir := os.join_path(vroot, 'vlib', 'builtin')
	mut builtin_files := builtin_v_sources(builtin_dir)
	builtin_files.sort()
	mut dir_cache := map[string][]string{}
	for raw in text.split_into_lines() {
		input := raw.trim_space()
		if input == '' {
			continue
		}
		src := os.read_file(input) or {
			eprintln('cannot read `${input}` for -print-v-files-manifest: ${err}')
			exit(1)
		}
		mut cone := map[string]bool{
			input: true
		}
		for dep in builtin_files {
			cone[dep] = true
		}
		imports := source_header_imports(src, [])
		for mod in imports {
			for dir in manifest_module_dirs(input, mod, vroot) {
				files := dir_cache[dir] or {
					found := v_source_files_in(dir)
					dir_cache[dir] = found
					found
				}
				for file in files {
					cone[file] = true
				}
			}
		}
		mut deps := cone.keys()
		deps.sort()
		for dep in deps {
			println('${input}\t${dep}')
		}
	}
}

// manifest_module_dirs returns local candidate directories for one import.
// Several candidates are returned when both a project-local module and a V
// stdlib module of the same name exist; including all of them stays fail-safe.
fn manifest_module_dirs(input string, mod string, vroot string) []string {
	if mod == 'builtin' || mod.starts_with('C.') || mod.starts_with('JS.') {
		return []string{}
	}
	rel := mod.replace('.', os.path_separator)
	input_dir := os.dir(os.abs_path(input))
	mut candidates := [
		os.join_path(input_dir, rel),
		os.join_path(vroot, 'vlib', rel),
		os.join_path(vroot, rel),
	]
	parent := manifest_project_root(input_dir)
	if parent != '' {
		candidates << os.join_path(parent, rel)
		if parent != vroot {
			candidates << os.join_path(parent, 'vlib', rel)
		}
	}
	mut out := []string{}
	for dir in candidates {
		if dir !in out && os.is_dir(dir) {
			out << dir
		}
	}
	return out
}

fn manifest_project_root(start string) string {
	mut dir := os.abs_path(start)
	for {
		if os.is_file(os.join_path(dir, 'v.mod')) {
			return dir
		}
		parent := os.dir(dir)
		if parent == dir {
			return ''
		}
		dir = parent
	}
}

// builtin_v_sources lists builtin V sources, including platform backends and
// the closure runtime, but excluding testdata fixtures.
fn builtin_v_sources(dir string) []string {
	mut files := top_level_v_sources(dir)
	for entry in os.ls(dir) or { return files } {
		if entry == 'testdata' {
			continue
		}
		sub := os.join_path(dir, entry)
		if os.is_dir(sub) {
			files << v_source_files_in(sub)
		}
	}
	mut seen := map[string]bool{}
	mut out := []string{cap: files.len}
	for file in files {
		if !seen[file] {
			seen[file] = true
			out << file
		}
	}
	return out
}

fn top_level_v_sources(dir string) []string {
	entries := os.ls(dir) or { return []string{} }
	mut out := []string{}
	for entry in entries {
		if entry.ends_with('.v') {
			out << os.abs_path(os.join_path(dir, entry))
		}
	}
	return out
}

fn v_source_files_in(dir string) []string {
	mut files := os.walk_ext(dir, '.v')
	files << os.walk_ext(dir, '.vsh')
	mut seen := map[string]bool{}
	mut out := []string{cap: files.len}
	for file in files {
		abs := os.abs_path(file)
		if !seen[abs] {
			seen[abs] = true
			out << abs
		}
	}
	return out
}
