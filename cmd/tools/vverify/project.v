module main

import os
import rand
import v.pref
import v.verify

struct VerificationProject {
	sources            []verify.SourceFile
	root_modules       []string
	module_directories map[string]string
	import_directories map[string]string
}

// inputs returns the project's own sources, without signature-only files.
fn (project VerificationProject) inputs() []verify.SourceFile {
	return project.sources.filter(!it.signatures_only)
}

// c_backend_source reports whether `path` belongs to a source family that the
// C backend compiles. The snapshot is type-checked as C, so copying another
// backend's family (for example `*.wasm.v` beside `*.c.v`) would turn two
// alternative implementations into duplicate project declarations.
fn c_backend_source(path string) bool {
	return !path.ends_with('.wasm.v') && !path.ends_with('.native.v')
}

fn load_verification_project(paths []string) !VerificationProject {
	mut prefs := pref.new_preferences()
	mut pending := []string{}
	mut root_directories := []string{}
	mut file_modules := map[string]string{}
	mut module_directories := map[string]string{}
	mut directory_modules := map[string]string{}
	mut import_directories := map[string]string{}
	mut root_modules := []string{}
	mut root_files := map[string]bool{}
	for path in paths {
		if !os.is_dir(path) && (!os.is_file(path) || os.file_ext(path) != '.v') {
			return error('expected a V source file or module directory, got `${path}`')
		}
		directory := os.real_path(if os.is_dir(path) { path } else { os.dir(path) })
		if directory !in root_directories { root_directories << directory }
	}
	for index, directory in root_directories {
		name := if root_directories.len == 1 { 'main' } else { 'root${index + 1}' }
		directory_modules[directory] = name
		module_directories[name] = directory
		root_modules << name
	}
	for path in paths {
		directory := os.real_path(if os.is_dir(path) { path } else { os.dir(path) })
		selected := pref.get_v_files_from_dir_for_backend_target(directory, []string{}, 'c', prefs.target).filter(c_backend_source(it))
		if !os.is_dir(path) && os.real_path(path) !in selected {
			return error('`${path}` is not selected by the host C backend; explicit inputs must be compatible non-test source files')
		}
		files := if os.is_dir(path) {
			selected
		} else {
			[os.real_path(path)]
		}
		for input in files {
			file := os.real_path(input)
			if file in root_files { continue }
			root_files[file] = true
			file_modules[file] = directory_modules[directory]
			pending << file
		}
	}
	if pending.len == 0 { return error('no V source files found') }
	mut sources := []verify.SourceFile{}
	mut seen := map[string]bool{}
	mut cursor := 0
	for cursor < pending.len {
		file := pending[cursor]
		cursor++
		if file in seen { continue }
		seen[file] = true
		source := os.read_file(file)!
		mut aliases := map[string]string{}
		for imported in verify.source_imports(file, source)! {
			if imported.module_name in ['C', 'JS'] { continue }
			resolved := prefs.get_module_path(imported.module_name, file)
			if resolved == '' { continue }
			directory := os.real_path(resolved)
			if previous := import_directories[imported.module_name] {
				if previous != directory {
					return error('import `${imported.module_name}` resolves to multiple directories; verify these projects separately')
				}
			}
			import_directories[imported.module_name] = directory
			mut module_name := directory_modules[directory]
			if module_name == '' {
				module_name = imported.module_name
				directory_modules[directory] = module_name
				module_directories[module_name] = directory
			}
			aliases[imported.alias] = module_name
			// Imports used only for their types are loaded too: they supply
			// struct layouts and method signatures. Only reachable functions of
			// a dependency are checked.
			for input in pref.get_v_files_from_dir_for_backend_target(directory, []string{}, 'c',
				prefs.target).filter(c_backend_source(it)) {
				dependency := os.real_path(input)
				if dependency in file_modules { continue }
				file_modules[dependency] = module_name
				pending << dependency
			}
		}
		sources << verify.SourceFile{
			file:          file
			source:        source
			module_name:   file_modules[file]
			imports:       aliases
			is_dependency: file !in root_files
		}
	}
	// Builtin functions and methods are never proved here, but their declared
	// signatures let calls to them be verified as abstract calls.
	builtin_directory := os.real_path(prefs.get_module_path('builtin', pending[0]))
	if builtin_directory != '' && os.is_dir(builtin_directory) {
		for input in pref.get_v_files_from_dir_for_backend_target(builtin_directory, []string{},
			'c', prefs.target).filter(c_backend_source(it)) {
			file := os.real_path(input)
			if file in seen { continue }
			sources << verify.SourceFile{
				file:            file
				source:          os.read_file(file)!
				module_name:     'builtin'
				signatures_only: true
			}
		}
	}
	// Code such as `$if flag ? { run_with_flag() }` calls functions of a file
	// that this build leaves out. Their signatures let the caller be checked.
	mut flag_directories := module_directories.clone()
	if builtin_directory != '' { flag_directories['builtin'] = builtin_directory }
	for module_name, directory in flag_directories {
		for name in os.ls(directory) or { []string{} } {
			if !name.ends_with('.v') || !name.contains('_d_') || name.ends_with('_test.v')
				|| name.ends_with('.js.v') || !c_backend_source(name) {
				continue
			}
			file := os.real_path(os.join_path(directory, name))
			if file in seen || sources.any(it.file == file) { continue }
			sources << verify.SourceFile{
				file:            file
				source:          os.read_file(file)!
				module_name:     module_name
				signatures_only: true
				is_inactive:     true
			}
		}
	}
	return VerificationProject{sources, root_modules, module_directories, import_directories}
}

fn check_project_sources(project VerificationProject) ! {
	compile_project_snapshot(project, '')!
}

fn compile_project_snapshot(project VerificationProject, backend_function string) !string {
	// The process id keeps concurrent runs apart even when their time-seeded
	// UUIDs coincide.
	directory := os.join_path(os.temp_dir(), 'v_verify_project_${os.getpid()}_${rand.uuid_v4()}')
	os.mkdir(directory, mode: 0o700)!
	defer { os.rmdir_all(directory) or {} }
	dependencies := os.join_path(directory, 'dependencies')
	os.mkdir(dependencies, mode: 0o700)!
	mut copied := map[string]string{}
	mut root_paths := map[string]string{}
	for module_name in project.root_modules {
		root_path := os.join_path(directory, module_name)
		os.mkdir_all(root_path)!
		root_paths[module_name] = root_path
	}
	// Unchanged vlib files are checked in place: the compiler applies vlib path
	// rules (C struct shims, test file names) that a copy under the temporary
	// directory would lose. They are read again after the check instead.
	vlib := vlib_directory()
	mut in_place := []verify.SourceFile{}
	mut in_place_roots := map[string]bool{}
	for module_name in project.root_modules {
		original := project.module_directories[module_name] or { '' }
		in_place_roots[module_name] = vlib != '' && is_inside(original, vlib)
	}
	for input in project.sources {
		if input.signatures_only { continue }
		if vlib != '' && is_inside(input.file, vlib)
			&& (input.is_dependency || in_place_roots[input.module_name]) {
			in_place << input
			continue
		}
		mut targets := []string{}
		if !input.is_dependency { targets << root_paths[input.module_name] }
		for import_name, original_directory in project.import_directories {
			if os.dir(input.file) == original_directory {
				targets << os.join_path(dependencies, import_name.replace('.', os.path_separator))
			}
		}
		for target in targets {
			os.mkdir_all(target)!
			snapshot := os.join_path(target, os.file_name(input.file))
			os.write_file(snapshot, input.source)!
			copied[snapshot] = input.file
		}
	}
	mut search_paths := [dependencies, '@vlib']
	for original in project.module_directories.values() {
		search_paths << original
		search_paths << os.dir(original)
	}
	search_paths << '@vmodules'
	mut output := ''
	for module_name in project.root_modules {
		root := if in_place_roots[module_name] {
			project.module_directories[module_name]
		} else {
			root_paths[module_name]
		}
		output = compile_snapshot(root, directory, search_paths, copied, backend_function)!
		if backend_function != '' { break }
	}
	for input in in_place {
		current := os.read_file(input.file) or { '' }
		if current != input.source {
			return error('`${input.file}` changed during verification')
		}
	}
	return output
}

// vlib_directory returns the `vlib` directory of the compiler that checks the
// snapshot, or an empty string when it cannot be found.
fn vlib_directory() string {
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	directory := os.join_path(os.dir(os.real_path(compiler)), 'vlib')
	return if os.is_dir(directory) { os.real_path(directory) } else { '' }
}

fn is_inside(path string, directory string) bool {
	return path.starts_with(directory + os.path_separator)
}
