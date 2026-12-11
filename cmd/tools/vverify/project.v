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

// c_backend_source_files selects the sources the C backend's family owns.
// The shared selector keeps another backend's qualified files (for example
// `foo.wasm.v`), and a normal build tolerates their duplicate declarations
// because vlib is not a project file. A verification snapshot copies every
// selected file into the project directory, so such a duplicate would be
// reported as a redefinition instead.
fn c_backend_source_files(directory string, prefs &pref.Preferences) []string {
	return pref.get_v_files_from_dir_for_backend_target(directory, []string{}, 'c', prefs.target).filter(!it.ends_with('.wasm.v') && !it.ends_with('.native.v'))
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
		selected := c_backend_source_files(directory, prefs)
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
			// Unused imports remain compiler context, without requesting their proofs.
			if imported.functions.len == 0 { continue }
			for input in c_backend_source_files(directory, prefs) {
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
	return VerificationProject{sources, root_modules, module_directories, import_directories}
}

fn check_project_sources(project VerificationProject) ! {
	directory := os.join_path(os.temp_dir(), 'v_verify_project_${rand.uuid_v4()}')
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
	for input in project.sources {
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
	for module_name in project.root_modules {
		check_snapshot(root_paths[module_name], directory, search_paths, copied)!
	}
}
