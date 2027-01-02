// Batch dependency cones for `v test --fast-cones`.
//
// `-print-v-files-manifest FILE` reads one test file path per line from FILE and prints,
// in one compiler process, a cone for each: a superset of what `-print-v-files` with the
// same flags lists for that file alone. It runs inside the driver, after every flag has
// been read and the builtin sources have been selected, and asks the import resolver of
// an ordinary build for the directory of every import. What it does not do is parse:
//
// - it takes the `import` declarations from the tokens of each source, so the imports of
//   every `$if` branch count, not only those of the branch that this build selects;
// - it adds the modules that the compiler imports by itself (the closure and channel
//   runtimes, the modules cached with builtin, ...) whether or not the program needs them.
//
// Each source is read and scanned once per process, and the imports of a module are
// resolved once per project. An input that cannot be answered this way, for example
// because an import resolves to no module, gets a `none` line instead of a cone, and only
// that input has to be asked for with `-print-v-files`.
//
// The output is a list of tab separated lines. `<line>` is the line of an input in FILE:
//
//	file	<path>	the next dependency; the first one has the number 1
//	cone	<line>	<number> <number> ...
//	none	<line>	<reason>
//	end	<amount of inputs>
module driver

import os
import strings
import v.flat
import v.modulecache
import v.pref
import v.scanner

// ConeInput is an input of a cone manifest.
struct ConeInput {
	line int
	path string
}

// ConeEdge is an import that resolved to the module directory with the index `module`.
struct ConeEdge {
	name   string
	module int
}

// ConeFile is what one source file, read from one project, adds to a cone.
struct ConeFile {
	id      int
	edges   []ConeEdge
	problem string
}

// ConeModule is a module directory, seen from one project.
struct ConeModule {
	dir     string
	context int
mut:
	expanded bool
	files    []int
	// The modules that the files declare; an import only accepts its own name.
	declared []string
	edges    []ConeEdge
	problem  string
}

// ConeSource is what the text of a source file tells, in any project.
struct ConeSource {
	id      int
	imports []string
	// The imports that only stand in `$if flag ? {` blocks whose flag is not defined.
	unused   []string
	declared string
	problem  string
}

// ConeContext holds the answers that depend on the project of the entry file.
struct ConeContext {
	project_root    string
	resolution_root string
mut:
	paths   map[string]V3ImportResolution
	files   map[string]ConeFile
	modules map[string]int
}

struct ConeBatch {
	implicit []string
mut:
	a            &flat.FlatAst
	prefs        &pref.Preferences
	scanner      scanner.Scanner
	paths        []string
	path_ids     map[string]int
	sources      map[string]ConeSource
	siblings     map[string][]string
	dir_problems map[string]string
	contexts     []ConeContext
	context_ids  map[string]int
	modules      []ConeModule
	// The number of the last input whose cone has the file or the module. One pair of
	// lists for all inputs takes much less memory than a set for each.
	input        int
	path_marks   []int
	module_marks []int
}

// read_cone_manifest returns the inputs of the cone manifest `path`. Empty lines name none.
fn read_cone_manifest(path string) ![]ConeInput {
	mut inputs := []ConeInput{}
	for index, line in os.read_file(path)!.split('\n') {
		input := line.trim_right('\r')
		if input != '' {
			inputs << ConeInput{index + 1, input}
		}
	}
	return inputs
}

// cone_representative returns an input that can stand for all of them while the driver
// derives its preferences from the flags and the entry file, or '' without one.
fn cone_representative(inputs []ConeInput) string {
	for input in inputs {
		if pref.is_test_file_for_backend(input.path, 'c') && os.is_file(input.path)
			&& cone_entry_dir_problem(input.path) == '' {
			return input.path
		}
	}
	return ''
}

// cone_entry_dir_problem tells why a build of `path` would not reach the parser of this
// compiler, or returns ''. The answer is the same for all files of a directory.
fn cone_entry_dir_problem(path string) string {
	if os.getenv(v_vvmrc_skip_env) == '' && find_v_project_vvmrc(path) != '' {
		return 'its project selects a V version'
	}
	$if !prod {
		pref.check_vprod_requirement(path) or { return err.msg() }
	}
	return ''
}

// print_rejected_cone_inputs answers a manifest without a single usable input.
fn print_rejected_cone_inputs(inputs []ConeInput) {
	for input in inputs {
		println('none\t${input.line}\tnot a test file that this compiler can build')
	}
	println('end\t${inputs.len}')
}

// print_cone_batch prints the cones of `inputs`. `builtin_files` and `prefs` are those of an
// ordinary build with the same flags, and `implicit` names the modules that such a build can
// import by itself.
fn print_cone_batch(mut a flat.FlatAst, mut prefs pref.Preferences, inputs []ConeInput, builtin_files []string, implicit []string) {
	mut batch := ConeBatch{
		a:          a
		prefs:      prefs
		path_marks: [0]
		scanner:    scanner.new_scanner(prefs, .normal)
		implicit:   implicit
	}
	plain_defines := prefs.user_defines.clone()
	mut out := strings.new_builder(1 << 16)
	mut printed := 0
	// An ordinary build defines `test` for the tests that this target can run. It reads the
	// tests of another platform without it, and both can select different sources.
	for runs_here in [true, false] {
		batch.prefs.user_defines = plain_defines.clone()
		if runs_here && 'test' !in plain_defines {
			batch.prefs.user_defines << 'test'
		}
		batch.forget_selections()
		for input in inputs {
			if is_v_test_file(input.path, prefs.backend, prefs.target) != runs_here {
				continue
			}
			ids, problem := batch.cone(input.path, builtin_files)
			for printed < batch.paths.len {
				out.writeln('file\t${batch.paths[printed]}')
				printed++
			}
			if problem != '' {
				out.writeln('none\t${input.line}\t${problem.replace('\n', ' ')}')
				continue
			}
			out.write_string('cone\t${input.line}\t')
			for i, id in ids {
				if i > 0 {
					out.write_u8(` `)
				}
				out.write_decimal(id)
			}
			out.write_u8(`\n`)
		}
	}
	out.writeln('end\t${inputs.len}')
	end_import_dir_memo()
	print(out.str())
}

// forget_selections drops every answer that depends on the defines.
fn (mut batch ConeBatch) forget_selections() {
	begin_import_dir_memo()
	batch.siblings = map[string][]string{}
	batch.contexts = []ConeContext{}
	batch.context_ids = map[string]int{}
	batch.modules = []ConeModule{}
	batch.module_marks = []int{}
}

// cone returns the numbers of the files in the cone of the test file `path`, or the reason
// why it is not known.
fn (mut batch ConeBatch) cone(path string, builtin_files []string) ([]int, string) {
	if !path.ends_with('.v') || !os.is_file(path)
		|| !pref.is_test_file_for_backend(path, batch.prefs.backend) {
		return []int{}, 'not a readable test file for this backend'
	}
	dir_problem := batch.entry_dir_problem(path)
	if dir_problem != '' {
		return []int{}, dir_problem
	}
	mut entry_files := batch.entry_siblings(path)
	entry_files << path
	context := batch.context_of(entry_files)
	batch.prefs.module_resolution_root = batch.contexts[context].resolution_root
	batch.input++
	mut ids := []int{cap: 512}
	mut pending := []ConeEdge{}
	entry_files << builtin_files
	for file in entry_files {
		found := batch.file_in(context, file)
		if found.problem != '' {
			return []int{}, found.problem
		}
		batch.add_file(found.id, mut ids)
		pending << found.edges
	}
	// An ordinary build can take these from the module cache together with builtin.
	for name in modulecache.builtin_bundle_imports {
		pending << ConeEdge{name, batch.module_in(context, batch.prefs.get_vlib_module_path(name))}
	}
	for pending.len > 0 {
		edge := pending.pop()
		if !batch.modules[edge.module].expanded {
			batch.expand(edge.module)
		}
		mod := &batch.modules[edge.module]
		if mod.problem != '' {
			return []int{}, mod.problem
		}
		if mod.declared.len != 1 || mod.declared[0] != edge.name.all_after_last('.') {
			return []int{}, 'the sources in `${mod.dir}` do not declare module `${edge.name}`'
		}
		if batch.module_marks[edge.module] == batch.input {
			continue
		}
		batch.module_marks[edge.module] = batch.input
		for id in mod.files {
			batch.add_file(id, mut ids)
		}
		pending << mod.edges
	}
	return ids, ''
}

// add_file adds the file with the number `id` to the cone `ids` of the current input once.
@[inline]
fn (mut batch ConeBatch) add_file(id int, mut ids []int) {
	if batch.path_marks[id] != batch.input {
		batch.path_marks[id] = batch.input
		ids << id
	}
}

// entry_dir_problem is cone_entry_dir_problem, which also rejects an entry file that an
// ordinary build would compile with the sources of another V checkout.
fn (mut batch ConeBatch) entry_dir_problem(path string) string {
	dir := os.dir(path)
	if problem := batch.dir_problems[dir] {
		return problem
	}
	mut problem := cone_entry_dir_problem(path)
	if problem == '' {
		defaults := pref.new_preferences()
		if os.real_path(v_entry_vroot(defaults, path)) != batch.prefs.vroot {
			problem = 'it belongs to another V checkout'
		}
	}
	batch.dir_problems[dir] = problem
	return problem
}

// entry_siblings returns the other files of the module that the test file `path` is in.
fn (mut batch ConeBatch) entry_siblings(path string) []string {
	mut key := batch.source(path).declared
	if key == '' {
		// The siblings of a test without a module follow from its imports.
		key = '\t' + declared_imports_in_file(path).join('\t')
	}
	key = os.dir(path) + '\n' + key
	if files := batch.siblings[key] {
		return files.clone()
	}
	mut files := expand_single_test_file_inputs(mut batch.a, [path], batch.prefs)
	files.pop()
	batch.siblings[key] = files.clone()
	return files
}

fn (mut batch ConeBatch) context_of(entry_files []string) int {
	project_root := project_root_for_files(entry_files)
	resolution_root := v_module_resolution_root(entry_files.last())
	key := '${project_root}\n${resolution_root}'
	if known := batch.context_ids[key] {
		return known
	}
	batch.contexts << ConeContext{
		project_root:    project_root
		resolution_root: resolution_root
	}
	batch.context_ids[key] = batch.contexts.len - 1
	return batch.contexts.len - 1
}

fn (mut batch ConeBatch) module_in(context int, dir string) int {
	if known := batch.contexts[context].modules[dir] {
		return known
	}
	batch.modules << ConeModule{
		dir:     dir
		context: context
	}
	batch.module_marks << 0
	batch.contexts[context].modules[dir] = batch.modules.len - 1
	return batch.modules.len - 1
}

fn (mut batch ConeBatch) expand(index int) {
	context := batch.modules[index].context
	dir := batch.modules[index].dir
	mut files := []int{}
	mut declared := []string{}
	mut edges := []ConeEdge{}
	mut problem := ''
	sources := imported_module_files(mut batch.a, dir, batch.prefs)
	if sources.len == 0 {
		problem = 'no V sources in `${dir}`'
	}
	for path in sources {
		file := batch.file_in(context, path)
		if file.problem != '' {
			problem = file.problem
			break
		}
		files << file.id
		name := batch.source(path).declared.all_after_last('.')
		if name !in declared {
			declared << name
		}
		for edge in file.edges {
			if edge !in edges {
				edges << edge
			}
		}
	}
	mut mod := &batch.modules[index]
	mod.expanded = true
	mod.files = files
	mod.declared = declared
	mod.edges = edges
	mod.problem = problem
}

// file_in returns the imports of the source file `path`, resolved for one project. The
// compiler can add its own imports behind any file, so each file counts as their importer.
fn (mut batch ConeBatch) file_in(context int, path string) ConeFile {
	if known := batch.contexts[context].files[path] {
		return known
	}
	source := batch.source(path)
	mut edges := []ConeEdge{}
	mut problem := source.problem
	mut names := source.imports.clone()
	names << batch.implicit
	for name in names {
		if problem != '' {
			break
		}
		if name in ['main', 'builtin'] {
			continue
		}
		dir := resolve_project_or_pref_module_path_cached(batch.prefs, name, path,
			batch.contexts[context].project_root, mut batch.contexts[context].paths)
		if dir == '' || !os.is_dir(dir) {
			if name in source.unused {
				// The parser drops the import, and no build with these flags can need it.
				continue
			}
			problem = 'cannot resolve `import ${name}` of `${path}`'
			break
		}
		edges << ConeEdge{name, batch.module_in(context, dir)}
	}
	file := ConeFile{
		id:      source.id
		edges:   edges
		problem: problem
	}
	batch.contexts[context].files[path] = file
	return file
}

// source reads and scans the source file `path`, once per process.
fn (mut batch ConeBatch) source(path string) ConeSource {
	if known := batch.sources[path] {
		return known
	}
	real_path := batch.a.record_source_path(path)
	mut id := batch.path_ids[real_path]
	mut problem := ''
	if real_path.contains_any('\r\n') {
		problem = 'the path of `${path}` has a line break'
	} else if id == 0 {
		batch.paths << real_path
		batch.path_marks << 0
		id = batch.paths.len
		batch.path_ids[real_path] = id
	}
	text := os.read_file(path) or {
		problem = 'cannot read `${path}`'
		''
	}
	mut imports, unused := batch.scan_imports(text)
	needs_embed, needs_debugger := scan_runtime_calls(text)
	if needs_embed {
		imports << embed_file_import_node().value
	}
	if needs_debugger {
		imports << debugger_import_node().value
	}
	source := ConeSource{
		id:       id
		imports:  imports
		unused:   unused
		declared: declared_module_in_source(text)
		problem:  problem
	}
	batch.sources[path] = source
	return source
}

// scan_runtime_calls tells whether `text` can need the runtime of `$embed_file` and its
// variants, and that of `$dbg`. Both are imported without an `import`. Every `$` counts,
// also in a string, which can only add files. It reads `text` in place, in one pass: a big
// source can hold thousands of `$`.
@[direct_array_access]
fn scan_runtime_calls(text string) (bool, bool) {
	// The literals of these types need the runtime as well.
	mut embed := text.contains('EmbedFileData') || text.contains('EmbeddedFS')
	mut debugger := false
	names_embed := text.contains('embed_')
	names_debugger := text.contains('dbg')
	names_template := text.contains('tmpl') || text.contains('html')
	if !names_embed && !names_debugger && !names_template {
		return embed, debugger
	}
	mut i := 0
	for i < text.len {
		if text[i] != `$` {
			i++
			continue
		}
		i++
		// The blanks that the scanner skips between two tokens.
		for i < text.len && text[i] in [` `, `\t`, `\r`, `\n`] {
			i++
		}
		if i + 1 < text.len && text[i] == `/` && text[i + 1] in [`/`, `*`] {
			// A comment before the name. That is rare enough to take any name in the text
			// for the one behind it.
			return embed || names_embed || names_template, debugger || names_debugger
				|| names_template
		}
		if i < text.len && text[i] == `@` {
			i++
		}
		start := i
		for i < text.len && (text[i].is_alnum() || text[i] == `_`) {
			i++
		}
		if i - start < 3 || i - start > 'embed_files'.len {
			continue
		}
		name := text[start..i]
		// A template is V code as well, which can use both.
		from_template := name in ['tmpl', 'html', 'veb', 'vweb']
		embed = embed || from_template || name.starts_with('embed_')
		debugger = debugger || from_template || name == 'dbg'
	}
	return embed, debugger
}

// scan_imports returns the modules that `text` imports, in any `$if` branch, and those of
// them that it only imports for a flag that is not defined. The tokens are those that the
// parser sees, so an `import` in a comment or a string is none, and one after other
// declarations counts.
fn (mut batch ConeBatch) scan_imports(text string) ([]string, []string) {
	mut names := []string{}
	mut used := []string{}
	// Nothing behind the last `import` can matter: most sources end their scan early.
	last := text.last_index('import') or { return names, used }
	batch.scanner.init(unsafe { nil }, text)
	// The open braces of a `$if flag ? {` block without its flag, or 0 outside of one.
	mut unused_depth := 0
	mut tok := batch.scanner.scan()
	for tok != .eof && batch.scanner.pos <= last {
		if tok == .dollar {
			tok = batch.scanner.scan()
			if tok == .key_if && unused_depth == 0 {
				tok = batch.scanner.scan()
				flag := batch.scanner.lit
				if tok == .name {
					tok = batch.scanner.scan()
					if tok == .question {
						tok = batch.scanner.scan()
						// Builtin is parsed with `v3_backend` defined.
						if tok == .lcbr && flag != 'v3_backend'
							&& !pref.comptime_optional_flag_value(batch.prefs, flag) {
							unused_depth = 1
							tok = batch.scanner.scan()
						}
					}
				}
			}
			continue
		}
		if tok != .key_import {
			if unused_depth > 0 {
				if tok == .lcbr {
					unused_depth++
				} else if tok == .rcbr {
					unused_depth--
				} else if tok == .string {
					// The braces of an interpolation are not worth following here.
					unused_depth = 0
				}
			}
			tok = batch.scanner.scan()
			continue
		}
		mut name := ''
		for {
			tok = batch.scanner.scan()
			part := if batch.scanner.lit != '' { batch.scanner.lit } else { tok.str() }
			if tok != .name && !tok.is_keyword() {
				break
			}
			name += part
			tok = batch.scanner.scan()
			if tok != .dot {
				break
			}
			name += '.'
		}
		if name == '' {
			continue
		}
		if name !in names {
			names << name.clone()
		}
		if unused_depth == 0 && name !in used {
			used << name.clone()
		}
	}
	return names, names.filter(it !in used)
}
