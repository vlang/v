module main

import crypto.sha256
import os
import v.pref

// The in-process backend registry is compiled into an on-demand compiler, the
// same way the optional native and FastC backends are. `-backend-source <dir>`
// names the backend module, and the compiler build includes a generated
// registry that imports it. The registry source is generated below the user's
// temporary directory, never in the V source tree.
//
// The tool cache keys the helper compiler on its build arguments, which carry
// the content hash of the backend sources, and its manifest records the whole
// source closure. A changed backend can therefore never reuse a stale binary.

// inprocess_backend_registry_module is the generated module the driver imports.
const inprocess_backend_registry_module = 'inprocess_backend_registry'

// inprocess_backend_definition is the define that marks a compiler built with
// an in-process backend.
const inprocess_backend_definition = 'inprocess_backend'

// backend_source_dir returns the `-backend-source` value, or ''.
fn backend_source_dir(args []string) string {
	mut dir := ''
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg == '-backend-source' && i + 1 < args.len {
			dir = args[i + 1]
			i += 2
			continue
		}
		if arg.starts_with('-backend-source=') {
			dir = arg.all_after('=')
			i++
			continue
		}
		if arg in ['-prof', '-profile'] {
			i += if profile_option_consumes_value(args, i) { 2 } else { 1 }
			continue
		}
		if arg == '-cf' || pref.option_may_consume_value(arg) {
			i += 2
			continue
		}
		i++
	}
	return dir
}

// module_search_path_spec returns the `-path` value, or ''.
fn module_search_path_spec(args []string) string {
	mut spec := ''
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg == '-path' && i + 1 < args.len {
			spec = args[i + 1]
			i += 2
			continue
		}
		if arg.starts_with('-path=') {
			spec = arg.all_after('=')
			i++
			continue
		}
		if arg in ['-prof', '-profile'] {
			i += if profile_option_consumes_value(args, i) { 2 } else { 1 }
			continue
		}
		if arg == '-cf' || pref.option_may_consume_value(arg) {
			i += 2
			continue
		}
		i++
	}
	return spec
}

// inprocess_backend_compiler_is_required reports whether this compiler has to
// be rebuilt to run the requested backend.
fn inprocess_backend_compiler_is_required(args []string) bool {
	if backend_source_dir(args) == '' {
		return false
	}
	// A builtin or an external backend stays on its own path; the driver reports the misuse
	// of combining it with `-backend-source`.
	backend := selected_backend(args)
	if backend in ['c', 'fastc', 'arm64', 'amd64', 'wasm', 'eval'] || backend.starts_with('ext:') {
		return false
	}
	$if inprocess_backend ? {
		return false
	}
	return true
}

// launch_inprocess_backend builds (or reuses) a compiler that contains the
// requested backend and hands the original request to it.
@[noreturn]
fn launch_inprocess_backend(args []string) {
	vexe := os.real_path(os.executable())
	vroot := find_vroot(vexe) or {
		find_vroot(@VEXEROOT) or {
			eprintln('the V source tree could not be found')
			exit(1)
		}
	}
	// Arguments after the program belong to it, even if they look like flags.
	compiler_args := compiler_args_before_program(args)
	source_dir := os.real_path(backend_source_dir(compiler_args))
	if !os.is_dir(source_dir) {
		eprintln('`-backend-source` is not a directory: `${source_dir}`')
		exit(1)
	}
	id := inprocess_backend_source_id(source_dir) or {
		eprintln('cannot read the backend sources in `${source_dir}`: ${err.msg()}')
		exit(1)
	}
	// The build directory is keyed by the backend's location, not its contents,
	// so V's own module cache can supply every unchanged module to a rebuild.
	// The content hash goes into the build arguments below: the tool cache keys
	// on them, so a same-size edit (which mtime and size stamps cannot tell
	// apart) still selects a fresh compiler.
	location := sha256.hexhash(os.real_path(source_dir))
	build_dir := os.join_path(os.vtmp_dir(), 'v_inprocess_backend', location)
	write_inprocess_backend_registry(source_dir, build_dir, id) or {
		eprintln('cannot prepare the backend registry in `${build_dir}`: ${err.msg()}')
		exit(1)
	}
	mut search_roots := [build_dir]
	user_spec := module_search_path_spec(compiler_args)
	if user_spec.trim_space() != '' {
		search_roots << user_spec
	}
	path_spec := '@vlib|@vmodules|' + search_roots.join('|')
	// The helper is a single-shot compiler build, so use the same cheap
	// allocation settings as the other on-demand compilers. The source hash is
	// part of the arguments so the tool cache identity follows the content.
	mut build_args := ['-d', inprocess_backend_definition, '-d', 'inprocess_backend_source_id=${id}',
		'-path', path_spec, '-gc', 'none', '-prealloc']
	// Include the checker in the same helper. Launching a separate ownership
	// compiler would discard this registry and launch another backend helper.
	if ownership_compiler_is_required(compiler_args) {
		build_args << ['-d', 'ownership']
	}
	launch_optional_compiler(vexe, vroot, 'v3_backend', 'in-process backend', build_args, args)
}

// inprocess_backend_source_id is the content hash of a backend directory. It
// is recorded in the generated registry, so editing any backend file changes
// what the helper compiler is built from.
fn inprocess_backend_source_id(dir string) !string {
	mut files := []string{}
	inprocess_backend_collect_files(dir, '', mut files)!
	files.sort()
	mut digest := sha256.new()
	for relative in files {
		path := os.join_path(dir, relative)
		data := os.read_bytes(path)!
		name := relative.replace('\\', '/')
		digest.write('${name.len}:${name}:${data.len}:'.bytes())!
		digest.write(data)!
	}
	return digest.sum([]u8{}).hex()
}

// inprocess_backend_collect_files lists the backend sources below `root`. An
// unreadable directory is an error: its files cannot be hashed, and a partial
// list would silently hide source changes from the cache identity.
fn inprocess_backend_collect_files(root string, relative string, mut files []string) ! {
	dir := if relative == '' { root } else { os.join_path(root, relative) }
	entries := os.ls(dir)!
	for entry in entries {
		if entry.starts_with('.') {
			continue
		}
		rel := if relative == '' { entry } else { os.join_path(relative, entry) }
		path := os.join_path(root, rel)
		if os.is_dir(path) {
			inprocess_backend_collect_files(root, rel, mut files)!
			continue
		}
		if os.is_file(path) {
			files << rel
		}
	}
}

// write_inprocess_backend_registry lays out the generated modules:
//   <build_dir>/backend/alias.v                     points at the user's module
//   <build_dir>/inprocess_backend_registry/registry.v imports it
//
// The alias keeps the user's directory layout free: `import backend` resolves
// to it wherever the sources live.
fn write_inprocess_backend_registry(source_dir string, build_dir string, source_id string) ! {
	if source_dir.contains('"') {
		return error('the backend source path may not contain a double quote: `${source_dir}`')
	}
	alias_path := os.join_path(build_dir, 'backend')
	alias := '@[alias: "${source_dir.replace('\\', '/')}"]\nmodule backend\n'
	write_backend_build_file(os.join_path(alias_path, 'alias.v'), alias)!
	registry := 'module ${inprocess_backend_registry_module}

import backend
import v.backend as vbackend

// source_id identifies the backend sources this compiler was built from.
pub const source_id = \'${source_id}\'

// registered_backends returns the backends compiled in from `-backend-source`.
pub fn registered_backends() []vbackend.Backend {
	return [backend.new_backend()]
}
'
	write_backend_build_file(os.join_path(build_dir, inprocess_backend_registry_module,
		'registry.v'), registry)!
}

// write_backend_build_file writes `content` unless it is already there. Keeping
// an unchanged file's timestamp is what lets the tool cache stay warm.
fn write_backend_build_file(path string, content string) ! {
	if os.is_file(path) {
		existing := os.read_file(path)!
		if existing == content {
			return
		}
	}
	os.mkdir_all(os.dir(path))!
	staged := '${path}.${os.getpid()}.tmp'
	os.write_file(staged, content)!
	os.mv(staged, path) or {
		os.rm(staged) or {}
		return error('cannot install `${path}`: ${err.msg()}')
	}
}
