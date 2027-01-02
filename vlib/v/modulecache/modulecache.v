module modulecache

import os
import os.filelock
import crypto.sha256
import strings
import v.flat
import v.pref
import v.scanner
import v.tempname
import v.token as vtoken
import v.types
import v.util
import v.util.cache_refresh

pub const builtin_bundle_imports = ['strconv', 'strings', 'hash', 'math.bits']
pub const builtin_bundle_modules = ['builtin', 'strconv', 'strings', 'hash', 'bits', 'math.bits']

const cache_format = 'v3-module-cache-61'
const c_body_begin = '/* V3CACHE_BODY_BEGIN */'
const c_body_end = '/* V3CACHE_BODY_END */'
const c_module_prefix = '/* V3CACHE_MODULE '
const c_native_directives_begin = '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */'
const c_native_directives_end = '/* V3CACHE_NATIVE_DIRECTIVES_END */'
const c_source_directives_begin = '/* V3CACHE_SOURCE_DIRECTIVES_BEGIN */'
const c_source_directives_end = '/* V3CACHE_SOURCE_DIRECTIVES_END */'
const c_late_directives_begin = '/* V3CACHE_LATE_DIRECTIVES_BEGIN */'
const c_late_directives_end = '/* V3CACHE_LATE_DIRECTIVES_END */'
const source_body_marker = '// v3cache: source bodies required'
// recover_call_marker is a line of the header of a module whose code calls
// `recover()`. A header has the declarations of a module and not its code, so a
// build that reads it cannot tell otherwise that the program reaches that call.
const recover_call_marker = '// v3cache: calls recover'
const c_struct_source_marker = '// v3cache: c struct source '
const source_signature_cache_format = 'v3-source-signature-cache-16'
const program_executable_format = 'v3-program-executable-2'
const source_type_void_pointer_head = flat.source_type_id('&void')

// PkgConfigProbes remembers what `pkg-config --exists` answered in this compiler
// process, and which recorded answers apply to it. A build validates the sources
// of `builtin` several times, and each validation asked again. The table holds no
// heap memory of its own, so what is written to it inside a disposable allocation
// scope outlives that scope.
struct PkgConfigProbes {
mut:
	len         int
	names       [16]u64
	available   [16]bool
	state_known bool
	state_key   u64 // 0 when the answers of this pkg-config cannot be recorded
}

// pkg_config_exists reports whether pkg-config knows `name`. It asks pkg-config
// at most once per process when `probes` has room for the answer, and not at
// all when `cache_dir` holds the answer that the same pkg-config gave while its
// packages were as they are now (see pkg_config_state_key).
fn pkg_config_exists(name string, cache_dir string, probes &PkgConfigProbes) bool {
	key := hash_bytes(u64(1469598103934665603), name.bytes()) ^ u64(name.len)
	if !isnil(probes) {
		for i in 0 .. probes.len {
			if probes.names[i] == key {
				return probes.available[i]
			}
		}
	}
	mut available := false
	answers := pkg_config_answers_path(cache_dir, probes)
	if answer := pkg_config_recorded_answer(answers, name) {
		available = answer
	} else {
		available = os.exec(['pkg-config', '--exists', '${name}']).exit_code == 0
		pkg_config_record_answer(answers, name, available)
	}
	if !isnil(probes) && probes.len < 16 {
		// The table is the one place a manager, handed around by value and by
		// immutable reference, keeps anything that it learns.
		mut known := unsafe { &PkgConfigProbes(voidptr(probes)) }
		known.names[known.len] = key
		known.available[known.len] = available
		known.len++
	}
	return available
}

// pkg_config_answers_path returns the file that holds the answers recorded for
// the present state of pkg-config, or '' when they cannot be recorded. The state
// is worked out once per process when `probes` can keep it.
fn pkg_config_answers_path(cache_dir string, probes &PkgConfigProbes) string {
	if cache_dir.len == 0 {
		return ''
	}
	mut state_key := u64(0)
	if !isnil(probes) && probes.state_known {
		state_key = probes.state_key
	} else {
		state_key = pkg_config_state_key(cache_dir)
		if !isnil(probes) {
			mut known := unsafe { &PkgConfigProbes(voidptr(probes)) }
			known.state_known = true
			known.state_key = state_key
		}
	}
	if state_key == 0 {
		return ''
	}
	return os.join_path(cache_dir, '.pkgconfig_answers_${state_key.hex()}')
}

// pkg_config_state_key identifies everything that an answer of
// `pkg-config --exists` depends on: the executable, the environment variables
// that steer it, and every `.pc` file of the directories that it searches. A
// package exists when its file and the files of what it requires are there and
// agree on their versions, so one file does not decide the answer, while a file
// outside those directories has no part in it. Installing, removing or editing
// any package therefore makes the answers recorded so far unreachable.
// It returns 0 when that state cannot be told, and pkg-config is then asked.
fn pkg_config_state_key(cache_dir string) u64 {
	executable := os.find_abs_path_of_executable('pkg-config') or { return 0 }
	executable_identity := file_metadata_signature(os.real_path(executable))
	if executable_identity.len == 0 {
		return 0
	}
	mut steering := []string{}
	for name, value in os.environ() {
		if name.starts_with('PKG_CONFIG') {
			steering << '${name}=${value}'
		}
	}
	steering.sort()
	search_key := hash_text(executable_identity + '\x00' + steering.join('\x00'))
	search_file := os.join_path(cache_dir, '.pkgconfig_search_${search_key}')
	search_path := os.read_file(search_file) or {
		result := os.exec([executable, '--variable', 'pc_path', 'pkg-config'])
		if result.exit_code != 0 {
			return 0
		}
		listed := result.output.trim_space()
		os.mkdir_all(cache_dir) or {}
		write_atomic(search_file, listed) or {}
		listed
	}
	mut dirs := []string{}
	for listed in [os.getenv('PKG_CONFIG_PATH'), os.getenv('PKG_CONFIG_LIBDIR'), search_path] {
		for dir in listed.split(os.path_delimiter) {
			if dir.len > 0 && dir !in dirs {
				dirs << dir
			}
		}
	}
	mut hash := hash_bytes(u64(1469598103934665603), search_key.bytes())
	mut searched := 0
	for dir in dirs {
		hash = hash_bytes(hash, dir.bytes())
		hash = hash_bytes(hash, [u8(0)])
		mut entries := os.ls(dir) or {
			// A searchable directory can contain readable package files without
			// granting permission to list them. Their identities must be known
			// before any answer can persist across compiler processes.
			if os.exists(dir) {
				return 0
			}
			continue
		}
		searched++
		entries.sort()
		for entry in entries {
			if !entry.ends_with('.pc') {
				continue
			}
			path := os.join_path(dir, entry)
			mut metadata := file_metadata_signature(path)
			if metadata.len == 0 {
				if os.exists(path) {
					// Changed too recently to tell this state from the next one.
					return 0
				}
				// A link to a file that is gone: pkg-config cannot read it either.
				metadata = 'unreadable'
			}
			hash = hash_bytes(hash, entry.bytes())
			hash = hash_bytes(hash, [u8(0)])
			hash = hash_bytes(hash, metadata.bytes())
			hash = hash_bytes(hash, [u8(0xff)])
		}
		hash = hash_bytes(hash, [u8(0xfe)])
	}
	if searched == 0 {
		// Not the answer of a pkg-config: nothing ties a record to its packages.
		return 0
	}
	return hash
}

fn pkg_config_recorded_answer(answers string, name string) ?bool {
	if answers.len == 0 {
		return none
	}
	content := os.read_file(answers) or { return none }
	for line in content.split_into_lines() {
		if line == '${name}\t1' {
			return true
		}
		if line == '${name}\t0' {
			return false
		}
	}
	return none
}

fn pkg_config_record_answer(answers string, name string, available bool) {
	if answers.len == 0 || name.contains_any('\t\r\n') {
		return
	}
	mut lines := []string{}
	if content := os.read_file(answers) {
		for line in content.split_into_lines() {
			if line.len > 0 && line.all_before('\t') != name {
				lines << line
			}
		}
	}
	lines << '${name}\t${if available { 1 } else { 0 }}'
	write_atomic(answers, lines.join('\n') + '\n') or {}
}

// SourcePaths remembers the resolved path of each source file that a build asks
// the cache about. A build validates the sources of a module several times, by
// their resolved paths, and resolving one path costs a system call per component
// of it. The table takes new paths until freeze_source_paths: later stages ask
// from several threads and inside disposable allocation scopes, and read only.
@[heap]
struct SourcePaths {
mut:
	resolved map[string]string
	frozen   bool
}

// ParsedSources lists, by resolved path, the files that the parser of this build
// read from their source text. Every `$pkgconfig` condition that such a file
// reaches was evaluated in this process (see pref.note_pkgconfig_condition).
@[heap]
struct ParsedSources {
mut:
	paths map[string]bool
}

// parsed_sources_cover reports whether the parser of this build read all of
// `paths` from their source text.
fn parsed_sources_cover(parsed &ParsedSources, paths []string) bool {
	if isnil(parsed) || paths.len == 0 {
		return false
	}
	for path in paths {
		if !parsed.paths[path] {
			return false
		}
	}
	return true
}

// Manager owns persistent v3 module cache paths for one compiler configuration.
pub struct Manager {
	build_pseudo_values   string
	version_pseudo_values string
	pkg_probes            &PkgConfigProbes = unsafe { nil }
	source_paths          &SourcePaths     = unsafe { nil }
	parsed_sources        &ParsedSources   = unsafe { nil }
pub:
	dir     string
	enabled bool
	salt    string
}

// Entry contains the persistent artifacts for one V module.
pub struct Entry {
	source_bodies       bool
	source_bodies_known bool
	calls_recover       bool
	// auto_str_types lists the types of the auto-str helpers that the object of the
	// module calls, see header_auto_str_types.
	auto_str_types []string
pub:
	header         string
	object         string
	header_stamp   string
	object_stamp   string
	c_source       string
	source_digests map[string]string
}

// CgenEntry contains the persistent whole-program C generation artifacts.
pub struct CgenEntry {
pub:
	source           string
	metadata         string
	stamp            string
	prepared_main    string
	prepared_tcc     string
	prepared_prefix  string
	prepared_objects string
	prepared_stamp   string
}

// CgenPreparedEntry contains cache-marked C sources already split for linking.
pub struct CgenPreparedEntry {
pub:
	main   string
	tcc    string
	prefix string
}

// GenericProgramEntry contains program-specific dependency specializations that
// remain valid across edits which do not change the program's generic ABI.
pub struct GenericProgramEntry {
pub:
	specs        string
	used         string
	prefix       string
	declarations string
	body         string
	literals     string
	metadata     string
	stamp        string
}

// IncrementalProgramEntry contains a complete program body split into stable
// function sections plus the semantic/link metadata needed to regenerate only
// functions whose parsed bodies changed.
pub struct IncrementalProgramEntry {
pub:
	manifest         string
	body             string
	used             string
	specs            string
	prefix           string
	declarations     string
	tcc_declarations string
	objects          string
	metadata         string
	stamp            string
}

// ProgramExecutable is the linked executable that the cache keeps for a program,
// with what its build printed about the program.
pub struct ProgramExecutable {
	metadata string
pub:
	path    string
	notices string
}

// CSplit contains the declaration/runtime prefix and per-module C function bodies.
pub struct CSplit {
pub:
	prefix  string
	modules map[string]string
}

// new_manager creates a configuration-scoped persistent module cache manager.
// Delegated compilers retain V3_PRIMARY_VEXE for isolated cache lookup.
pub fn new_manager(vroot string, salt string, enabled bool, build_pseudo_values string, version_pseudo_values string) Manager {
	config_key := hash_text(cache_format + '\n' + salt)
	primary := os.getenv_opt('V3_PRIMARY_VEXE') or { os.getenv_opt('VEXE') or { os.executable() } }
	return Manager{
		dir:                   os.join_path(cache_refresh.root_dir(vroot, primary), config_key)
		enabled:               enabled
		salt:                  salt
		build_pseudo_values:   build_pseudo_values
		version_pseudo_values: version_pseudo_values
		pkg_probes:            &PkgConfigProbes{}
		source_paths:          &SourcePaths{}
		parsed_sources:        &ParsedSources{}
	}
}

// note_parsed_sources records that the parser of this build read `files` from
// their source text. The source signature of a set of such files then depends on
// the answers of only the `$pkgconfig` conditions that the build evaluated: a
// condition in a branch that is never taken cannot change what is compiled.
pub fn (m &Manager) note_parsed_sources(files []string) {
	if isnil(m.parsed_sources) {
		return
	}
	// The table is the one place a manager, handed around by value and by
	// immutable reference, keeps the files that were parsed.
	mut parsed := unsafe { &ParsedSources(voidptr(m.parsed_sources)) }
	for file in files {
		parsed.paths[m.real_source_path(file)] = true
	}
}

// real_source_path returns `os.real_path(path)` for a source file. The answer is
// kept for the rest of the build when it is asked for before freeze_source_paths.
pub fn (m &Manager) real_source_path(path string) string {
	if isnil(m.source_paths) {
		return os.real_path(path)
	}
	if resolved := m.source_paths.resolved[path] {
		return resolved
	}
	resolved := os.real_path(path)
	if !m.source_paths.frozen {
		// The table is the one place a manager, handed around by value and by
		// immutable reference, keeps the paths that it resolved.
		mut known := unsafe { &SourcePaths(voidptr(m.source_paths)) }
		known.resolved[path.clone()] = resolved
	}
	return resolved
}

// remember_source_path records that `resolved` is `os.real_path(path)`, for a caller
// that has resolved the path already. It does nothing after freeze_source_paths.
pub fn (m &Manager) remember_source_path(path string, resolved string) {
	if isnil(m.source_paths) || m.source_paths.frozen || path in m.source_paths.resolved {
		return
	}
	mut known := unsafe { &SourcePaths(voidptr(m.source_paths)) }
	known.resolved[path.clone()] = resolved.clone()
}

// real_source_paths returns real_source_path of every file, in the order of `files`.
pub fn (m &Manager) real_source_paths(files []string) []string {
	mut paths := []string{cap: files.len}
	for file in files {
		paths << m.real_source_path(file)
	}
	return paths
}

// freeze_source_paths ends the recording of resolved source paths. Call it on the
// thread that owns the build, outside any disposable allocation scope and before
// other threads use the manager; what was resolved until then stays available.
pub fn (m &Manager) freeze_source_paths() {
	if !isnil(m.source_paths) {
		mut known := unsafe { &SourcePaths(voidptr(m.source_paths)) }
		known.frozen = true
	}
}

// ensure_dir creates the manager's private cache directory.
pub fn (m &Manager) ensure_dir() bool {
	if !m.enabled {
		return false
	}
	if !os.exists(m.dir) {
		os.mkdir_all(m.dir, mode: 0o700) or { return false }
	}
	return os.is_dir(m.dir) && os.is_readable(m.dir) && os.is_writable(m.dir)
}

// entry returns collision-resistant artifact paths for a module and source root.
pub fn (m &Manager) entry(module_name string, source_files []string) Entry {
	mut source_root := module_name
	if source_files.len > 0 {
		source_root = os.dir(m.real_source_path(source_files[0]))
	}
	id := '${sanitize_name(module_name)}_${hash_text(source_root)}'
	return Entry{
		header:       os.join_path(m.dir, '${id}.vh')
		object:       os.join_path(m.dir, '${id}.o')
		header_stamp: os.join_path(m.dir, '${id}.vh.stamp')
		object_stamp: os.join_path(m.dir, '${id}.body.stamp')
		c_source:     os.join_path(m.dir, '${id}.c')
	}
}

// object_entry returns the C artifacts for one effective compile-flag set.
pub fn (m &Manager) object_entry(module_name string, source_files []string, compile_signature string) Entry {
	entry := m.entry(module_name, source_files)
	key := hash_text(compile_signature)
	base := entry.object.all_before_last('.o')
	return Entry{
		header:       entry.header
		object:       '${base}_${key}.o'
		header_stamp: entry.header_stamp
		object_stamp: '${base}_${key}.o.stamp'
		c_source:     '${base}_${key}.c'
	}
}

// object_alias_path returns the file that names the object of a module for one set of
// program facts that a build knows before it has generated the C of the module.
fn (m &Manager) object_alias_path(module_name string, source_files []string, alias_signature string) string {
	entry := m.entry(module_name, source_files)
	return '${entry.object.all_before_last('.o')}_${hash_text(alias_signature)}.alias'
}

// object_alias returns the content key of the object that an earlier build compiled
// or found for `alias_signature`. The key says nothing about the sources or the
// dependencies of the module: the stamp of the object it leads to does.
pub fn (m &Manager) object_alias(module_name string, source_files []string, alias_signature string) ?string {
	if !m.enabled || source_files.len == 0 {
		return none
	}
	content := os.read_file(m.object_alias_path(module_name, source_files, alias_signature)) or {
		return none
	}
	key := content.trim_space()
	if key.len == 0 || key.contains_any(' \t\r\n/\\') {
		return none
	}
	return key
}

// write_object_alias records that a build with `alias_signature` generates the C
// that `content_key` identifies for this module.
pub fn (m &Manager) write_object_alias(module_name string, source_files []string, alias_signature string, content_key string) ! {
	write_atomic(m.object_alias_path(module_name, source_files, alias_signature), content_key +
		'\n')!
}

// cgen_entry returns the artifact paths for one stable program source set.
pub fn (m &Manager) cgen_entry(source_files []string) CgenEntry {
	mut paths := m.real_source_paths(source_files)
	paths.sort()
	id := hash_text(paths.join('\n'))
	base := os.join_path(m.dir, 'program_${id}')
	return CgenEntry{
		source:           '${base}.c'
		metadata:         '${base}.cflags'
		stamp:            '${base}.c.stamp'
		prepared_main:    '${base}.main.c'
		prepared_tcc:     '${base}.tcc.c'
		prepared_prefix:  '${base}.prefix.c'
		prepared_objects: '${base}.objects'
		prepared_stamp:   '${base}.prepared.stamp'
	}
}

fn (m &Manager) generic_program_entry(source_files []string) GenericProgramEntry {
	cgen := m.cgen_entry(source_files)
	base := cgen.source.all_before_last('.c')
	return GenericProgramEntry{
		specs:        '${base}.generic.specs'
		used:         '${base}.generic.used'
		prefix:       '${base}.generic.prefix.c'
		declarations: '${base}.generic.declarations.c'
		body:         '${base}.generic.body.c'
		literals:     '${base}.generic.literals'
		metadata:     '${base}.generic.metadata'
		stamp:        '${base}.generic.stamp'
	}
}

fn (m &Manager) incremental_program_entry(source_files []string) IncrementalProgramEntry {
	cgen := m.cgen_entry(source_files)
	base := cgen.source.all_before_last('.c')
	return IncrementalProgramEntry{
		manifest:         '${base}.incremental.manifest'
		body:             '${base}.incremental.body.c'
		used:             '${base}.incremental.used'
		specs:            '${base}.incremental.specs'
		prefix:           '${base}.incremental.prefix.c'
		declarations:     '${base}.incremental.declarations.c'
		tcc_declarations: '${base}.incremental.tcc.declarations.c'
		objects:          '${base}.incremental.objects'
		metadata:         '${base}.incremental.metadata'
		stamp:            '${base}.incremental.stamp'
	}
}

// source_signature hashes selected source paths, contents, resolved module roots,
// build/environment values, and pkg-config probe results in stable order.
pub fn source_signature(source_files []string) string {
	return source_signature_details(source_files, '', '').signature
}

// source_files_use_build_time_pseudo reports whether selected sources depend on build time.
pub fn source_files_use_build_time_pseudo(source_files []string) bool {
	for file in source_files {
		facts := source_file_facts(file) or { continue }
		if facts.uses_build_pseudo {
			return true
		}
	}
	return false
}

struct SourceSignatureDetails {
	signature        string
	validation       []string
	source_digests   []string
	declared_modules []DeclaredModule
	cacheable        bool
}

// DeclaredModule is what the head of a source file tells about its module.
pub struct DeclaredModule {
pub:
	name            string // as declared_module_in_source reads it
	own_name_import string // as pref.own_name_import_in_source reads it
}

// declared_module_in_source returns the module that the source text `content`
// declares, or an empty string when it declares none.
pub fn declared_module_in_source(content string) string {
	return pref.declared_module_in_source(content)
}

fn source_signature_details(source_files []string, build_pseudo_values string, version_pseudo_values string) SourceSignatureDetails {
	return source_signature_details_probed(source_files, build_pseudo_values, version_pseudo_values,
		'', unsafe { nil })
}

fn source_signature_details_probed(source_files []string, build_pseudo_values string, version_pseudo_values string, cache_dir string, probes &PkgConfigProbes) SourceSignatureDetails {
	return source_signature_details_scoped(source_files, build_pseudo_values, version_pseudo_values,
		cache_dir, probes, PkgConditionScope{})
}

// PkgConditionScope tells which `$pkgconfig` answers a set of sources depends on.
// Without either, it depends on every package its text names in a condition.
struct PkgConditionScope {
	// Every source was parsed in this process: on the packages asked about here.
	parsed_here bool
	// The sources had these digests when only `names` were asked about, under the
	// same compile-time inputs: on those packages while the contents are the same.
	previous_digests []string
	previous_names   map[string]bool
}

// source_signature_details_scoped is source_signature_details_probed for the
// `$pkgconfig` answers that `scope` names.
fn source_signature_details_scoped(source_files []string, build_pseudo_values string, version_pseudo_values string, cache_dir string, probes &PkgConfigProbes, scope PkgConditionScope) SourceSignatureDetails {
	mut files := source_files.clone()
	files.sort()
	mut hash := u64(1469598103934665603)
	mut env_names := map[string]bool{}
	mut pkgconfig_names := map[string]bool{}
	mut uses_build_pseudo := false
	mut uses_version_pseudo := false
	mut cacheable := true
	mut validation := []string{}
	mut source_digests := []string{cap: files.len}
	mut declared_modules := []DeclaredModule{cap: files.len}
	for file in files {
		path := os.real_path(file)
		hash = hash_bytes(hash, path.bytes())
		hash = hash_bytes(hash, [u8(0)])
		// Reuse the digest and compile-time facts of an unchanged source file.
		digest := file_sha256(path) or { return SourceSignatureDetails{} }
		facts := source_file_facts(path) or { return SourceSignatureDetails{} }
		source_digests << digest
		hash = hash_bytes(hash, digest.bytes())
		hash = hash_bytes(hash, [u8(0xff)])
		declared_modules << facts.declared_module
		if facts.uses_spec_contracts {
			cacheable = false
		}
		if facts.uses_build_pseudo {
			uses_build_pseudo = true
		}
		if facts.uses_version_pseudo {
			uses_version_pseudo = true
		}
		uses_vmod_hash := facts.uses_vmod_hash
		if uses_vmod_hash || facts.uses_vmod_root {
			root, vmod_file := signature_vmod_root(file)
			vmod_metadata := if vmod_file.len > 0 {
				file_change_signature(vmod_file)
			} else {
				''
			}
			if vmod_file.len > 0 && vmod_metadata.len == 0 {
				cacheable = false
			}
			validation << 'vmod=${path}\t${root}\t${vmod_file}\t${vmod_metadata}'
			hash = hash_bytes(hash, [u8(0xfc)])
			hash = hash_bytes(hash, root.bytes())
			hash = hash_bytes(hash, [u8(0)])
			if vmod_file.len > 0 {
				vmod_content := os.read_bytes(vmod_file) or { return SourceSignatureDetails{} }
				hash = hash_bytes(hash, [u8(1)])
				hash = hash_bytes(hash, vmod_file.bytes())
				hash = hash_bytes(hash, [u8(0)])
				hash = hash_bytes(hash, vmod_content)
			} else {
				hash = hash_bytes(hash, [u8(0)])
			}
			hash = hash_bytes(hash, [u8(0xff)])
			if uses_vmod_hash {
				vmod_hash := signature_vmod_hash(root, vmod_file)
				validation << 'vmodhash=${path}\t${root}\t${vmod_file}\t${hash_text(vmod_hash)}'
				hash = hash_bytes(hash, [u8(0xfa)])
				hash = hash_bytes(hash, vmod_hash.bytes())
				hash = hash_bytes(hash, [u8(0xff)])
			}
		}
		for name in facts.env_names {
			env_names[name] = true
		}
		for name in facts.pkgconfig_names {
			pkgconfig_names[name] = true
		}
	}
	if uses_build_pseudo {
		validation << 'build=${hash_text(build_pseudo_values)}'
		hash = hash_bytes(hash, [u8(0xfb)])
		hash = hash_bytes(hash, build_pseudo_values.bytes())
		hash = hash_bytes(hash, [u8(0xff)])
	}
	if uses_version_pseudo {
		validation << 'version=${hash_text(version_pseudo_values)}'
		hash = hash_bytes(hash, [u8(0xf9)])
		hash = hash_bytes(hash, version_pseudo_values.bytes())
		hash = hash_bytes(hash, [u8(0xff)])
	}
	mut names := env_names.keys()
	names.sort()
	for name in names {
		value := pref.macos_v_caller_env_value(name)
		validation << 'env=${name}\t${hash_text(value)}'
		hash = hash_bytes(hash, [u8(0xfe)])
		hash = hash_bytes(hash, name.bytes())
		hash = hash_bytes(hash, [u8(0)])
		hash = hash_bytes(hash, value.bytes())
		hash = hash_bytes(hash, [u8(0xff)])
	}
	mut packages := pkgconfig_names.keys()
	packages.sort()
	evaluated_only := scope.parsed_here
		|| (scope.previous_digests.len > 0 && scope.previous_digests == source_digests)
	if evaluated_only {
		// Recorded before the answers, so that a reader knows which it has.
		validation << pkg_conditions_evaluated_line
		packages = packages.filter(if scope.parsed_here {
			pref.pkgconfig_condition_may_be_evaluated(it)
		} else {
			it in scope.previous_names
		})
	}
	for name in packages {
		available := pkg_config_exists(name, cache_dir, probes)
		validation << 'pkg=${name}\t${if available { 1 } else { 0 }}'
		hash = hash_bytes(hash, [u8(0xfd)])
		hash = hash_bytes(hash, name.bytes())
		hash = hash_bytes(hash, [u8(0)])
		hash = hash_bytes(hash, [u8(if available { 1 } else { 0 })])
		hash = hash_bytes(hash, [u8(0xff)])
	}
	if !cacheable {
		// Keep repeated queries consistent inside one compiler process, while
		// ensuring another process cannot reuse an artifact whose compile-time input
		// could not be extracted from source text.
		hash = hash_bytes(hash, [u8(0xf7)])
		hash = hash_bytes(hash, os.getpid().str().bytes())
	}
	return SourceSignatureDetails{
		signature:        hash.hex()
		validation:       validation
		source_digests:   source_digests
		declared_modules: declared_modules
		cacheable:        cacheable
	}
}

// SourceFileFacts are what a source file's text decides about the compile-time
// inputs of a build besides the file itself: the pseudo variables it reads, the
// environment variables its `$env` calls name and the packages it probes.
struct SourceFileFacts {
	declared_module     DeclaredModule
	uses_build_pseudo   bool
	uses_version_pseudo bool
	uses_vmod_hash      bool
	uses_vmod_root      bool
	uses_spec_contracts bool
	env_names           []string
	pkgconfig_names     []string
}

// source_file_facts returns the facts of the file at `path`, remembered with its
// content hashes (memoized_file_hash) so that an unchanged file is not read again.
fn source_file_facts(path string) ?SourceFileFacts {
	encoded := memoized_file_hash(path, source_file_facts_kind, source_file_facts_uncached)
	if encoded.len == 0 {
		return none
	}
	return decode_source_file_facts(encoded)
}

// source_file_facts_kind names the facts in the memo of file hashes; it changes
// with their encoding (encode_source_fact_names), and with the meaning of a fact: the
// memo outlives the compiler that wrote it. 'facts5' records lack the import that has the
// name of the module of its file.
const source_file_facts_kind = 'facts6'

fn source_file_facts_uncached(path string) string {
	source := os.read_file(path) or { return '' }
	mut flags := []u8{cap: 5}
	for used in [
		source_uses_pseudo(source, ['@BUILD_TIMESTAMP', '@BUILD_DATE', '@BUILD_TIME']),
		source_uses_pseudo(source, ['@VHASH', '@VCURRENTHASH']),
		source_uses_pseudo(source, ['@VMODHASH']),
		source_uses_pseudo(source, ['@VMODROOT', '@VMOD_FILE', '@VROOT']),
		source_contains_spec_contracts(source),
	] {
		flags << if used { u8(`1`) } else { u8(`0`) }
	}
	mut module_names := [declared_module_in_source(source)]
	own_name_import := pref.own_name_import_in_source(source, module_names[0])
	if own_name_import.len > 0 {
		module_names << own_name_import
	}
	return 'f${flags.bytestr()}|${encode_source_fact_names(compile_time_env_names(source))}|${encode_source_fact_names(compile_time_pkgconfig_names(source))}|${encode_source_fact_names(module_names)}'
}

// encode_source_fact_names writes each of `names` in hexadecimal, separated by
// spaces: a name of `$env` can hold a space or a `|` (`$env('A B')`), and the facts
// of a file stay one line of the memo.
fn encode_source_fact_names(names []string) string {
	return names.map(it.bytes().hex()).join(' ')
}

fn hex_digit_value(c u8) ?u8 {
	return match c {
		`0`...`9` { c - `0` }
		`a`...`f` { c - `a` + 10 }
		else { none }
	}
}

// decode_source_fact_names reads the names of encode_source_fact_names.
fn decode_source_fact_names(encoded string) ?[]string {
	mut names := []string{}
	for field in encoded.fields() {
		if field.len % 2 != 0 {
			return none
		}
		mut bytes := []u8{cap: field.len / 2}
		for i := 0; i < field.len; i += 2 {
			bytes << (hex_digit_value(field[i])? << 4) | hex_digit_value(field[i + 1])?
		}
		names << bytes.bytestr()
	}
	return names
}

fn decode_source_file_facts(encoded string) ?SourceFileFacts {
	parts := encoded.split('|')
	if parts.len != 4 || parts[0].len != 6 || parts[0][0] != `f` {
		return none
	}
	flags := parts[0][1..]
	modules := decode_source_fact_names(parts[3])?
	return SourceFileFacts{
		declared_module:     DeclaredModule{
			name:            modules[0] or { '' }
			own_name_import: modules[1] or { '' }
		}
		uses_build_pseudo:   flags[0] == `1`
		uses_version_pseudo: flags[1] == `1`
		uses_vmod_hash:      flags[2] == `1`
		uses_vmod_root:      flags[3] == `1`
		uses_spec_contracts: flags[4] == `1`
		env_names:           decode_source_fact_names(parts[1])?
		pkgconfig_names:     decode_source_fact_names(parts[2])?
	}
}

fn source_uses_pseudo(source string, names []string) bool {
	// Every use spells one of the names, so text without any of them needs no scan.
	if !names.any(source.contains(it)) {
		return false
	}
	mut pos := 0
	for pos < source.len {
		if source[pos] == `/` && pos + 1 < source.len
			&& (source[pos + 1] == `/` || source[pos + 1] == `*`) {
			pos = skip_signature_space_and_comments(source, pos)
			continue
		}
		if source[pos] in [`'`, `"`] {
			found, next_pos := signature_quoted_interpolation_mentions_pseudo(source, pos, names)
			if found {
				return true
			}
			pos = next_pos
			continue
		}
		if source[pos] == `\`` {
			pos = skip_signature_quoted_text(source, pos, false)
			continue
		}
		if source[pos] == `r` && pos + 1 < source.len && source[pos + 1] in [`'`, `"`] {
			pos = skip_signature_quoted_text(source, pos + 1, true)
			continue
		}
		if source[pos] == `#` {
			found, next_pos := signature_directive_mentions_pseudo(source, pos, names)
			if found {
				return true
			}
			pos = next_pos
			continue
		}
		if source[pos] == `$` {
			mut matched_path_call := false
			for fn_name in ['embed_file', 'embed_dir', 'embed_files', 'tmpl', 'res'] {
				name_start := pos + 1
				name_end := name_start + fn_name.len
				if name_end > source.len || source[name_start..name_end] != fn_name
					|| (name_end < source.len && signature_name_char(source[name_end])) {
					continue
				}
				value, next_pos, ok, _ := signature_string_call_arg_prefix(source, name_end)
				if ok {
					if quoted_text_mentions_pseudo(value, 0, value.len, names) {
						return true
					}
					pos = next_pos
					matched_path_call = true
				}
				break
			}
			if matched_path_call {
				continue
			}
		}
		if source[pos] != `@` {
			pos++
			continue
		}
		for name in names {
			end := pos + name.len
			if end <= source.len && source[pos..end] == name
				&& (end == source.len || !signature_name_char(source[end])) {
				return true
			}
		}
		pos++
	}
	return false
}

fn signature_quoted_interpolation_mentions_pseudo(source string, quote_pos int, names []string) (bool, int) {
	quote := source[quote_pos]
	mut pos := quote_pos + 1
	for pos < source.len {
		if source[pos] == `\\` && pos + 1 < source.len {
			pos += 2
			continue
		}
		if source[pos] == quote {
			return false, pos + 1
		}
		if source[pos] != `$` || pos + 1 >= source.len || source[pos + 1] != `{` {
			pos++
			continue
		}
		expr_end, ok := signature_interpolation_expr_end(source, pos + 2)
		if !ok {
			return false, source.len
		}
		if source_uses_pseudo(source[pos + 2..expr_end], names) {
			return true, expr_end + 1
		}
		pos = expr_end + 1
	}
	return false, source.len
}

fn signature_interpolation_expr_end(source string, start int) (int, bool) {
	mut pos := start
	mut depth := 1
	for pos < source.len {
		if source[pos] == `/` && pos + 1 < source.len
			&& (source[pos + 1] == `/` || source[pos + 1] == `*`) {
			pos = skip_signature_space_and_comments(source, pos)
			continue
		}
		if source[pos] == `r` && pos + 1 < source.len && source[pos + 1] in [`'`, `"`] {
			pos = skip_signature_quoted_text(source, pos + 1, true)
			continue
		}
		if source[pos] in [`'`, `"`, `\``] {
			pos = skip_signature_quoted_text(source, pos, false)
			continue
		}
		if source[pos] == `{` {
			depth++
		} else if source[pos] == `}` {
			depth--
			if depth == 0 {
				return pos, true
			}
		}
		pos++
	}
	return source.len, false
}

fn signature_directive_mentions_pseudo(source string, start int, names []string) (bool, int) {
	mut pos := start
	for pos < source.len && source[pos] in [`#`, ` `, `\t`] {
		pos++
	}
	name_start := pos
	for pos < source.len && signature_name_char(source[pos]) {
		pos++
	}
	directive := source[name_start..pos]
	scan_quoted := directive in ['include', 'insert', 'preinclude', 'postinclude', 'flag']
	for pos < source.len && source[pos] != `\n` {
		if pos + 1 < source.len && source[pos] == `/` && source[pos + 1] == `/` {
			for pos < source.len && source[pos] != `\n` {
				pos++
			}
			return false, pos
		}
		if pos + 1 < source.len && source[pos] == `/` && source[pos + 1] == `*` {
			pos += 2
			mut crossed_line := false
			for pos + 1 < source.len && !(source[pos] == `*` && source[pos + 1] == `/`) {
				if source[pos] == `\n` {
					crossed_line = true
				}
				pos++
			}
			pos = if pos + 1 < source.len { pos + 2 } else { source.len }
			if crossed_line {
				return false, pos
			}
			continue
		}
		if source[pos] in [`'`, `"`, `\``] {
			end := skip_signature_quoted_text(source, pos, false)
			if scan_quoted && quoted_text_mentions_pseudo(source, pos + 1, end, names) {
				return true, end
			}
			pos = end
			continue
		}
		if source[pos] == `r` && pos + 1 < source.len && source[pos + 1] in [`'`, `"`] {
			end := skip_signature_quoted_text(source, pos + 1, true)
			if scan_quoted && quoted_text_mentions_pseudo(source, pos + 2, end, names) {
				return true, end
			}
			pos = end
			continue
		}
		if source[pos] == `@` {
			for name in names {
				end := pos + name.len
				if end <= source.len && source[pos..end] == name
					&& (end == source.len || !signature_name_char(source[end])) {
					return true, pos
				}
			}
		}
		pos++
	}
	return false, pos
}

fn quoted_text_mentions_pseudo(source string, from int, to int, names []string) bool {
	mut pos := from
	for pos < to {
		if source[pos] != `@` {
			pos++
			continue
		}
		for name in names {
			end := pos + name.len
			if end <= source.len && source[pos..end] == name
				&& (end == source.len || !signature_name_char(source[end])) {
				return true
			}
		}
		pos++
	}
	return false
}

fn (m &Manager) source_signature(source_files []string) string {
	return m.source_signature_details(source_files).signature
}

// sources_changed_during_build reports whether a source file may be newer than
// what this build compiled. Stamps are written after compiling and sign the
// sources as they are then, so publishing one would vouch for the edited file
// with an artifact of its earlier version. Go fixes a build's view of a file once
// (cache.FileHash) and Zig writes the digests taken in Manifest.hit; V's stamps
// hash again, so they are not written at all.
fn (m &Manager) sources_changed_during_build(source_files []string) bool {
	if !build_is_marked() {
		return false
	}
	for path in m.real_source_paths(source_files) {
		if file_changed_during_build(path) {
			if os.getenv('V3_CACHE_TRACE') != '' {
				eprintln('  V3 module cache not published: ${path} changed during the build')
			}
			return true
		}
	}
	return false
}

fn (m &Manager) cacheable_source_signature(source_files []string) ?string {
	details := m.source_signature_details(source_files)
	if !details.cacheable {
		return none
	}
	return details.signature
}

fn (m &Manager) source_signature_details(source_files []string) SourceSignatureDetails {
	return cached_source_signature_details_resolved(m.dir, 'module', m.real_source_paths(source_files),
		m.build_pseudo_values, m.version_pseudo_values, m.pkg_probes, m.parsed_sources)
}

// cached_source_signature_with_build_values is cached_source_signature for a
// build whose build-time pseudo variables (@BUILD_DATE, @BUILD_TIME,
// @BUILD_TIMESTAMP) are `build_values`: the signature covers them when a source
// reads one of them.
pub fn cached_source_signature_with_build_values(cache_dir string, namespace string, source_files []string, build_values string) string {
	return cached_source_signature_details_with_build_values(cache_dir, namespace, source_files,
		build_values, '').signature
}

// cached_source_signature returns a content signature using file metadata to
// avoid rereading unchanged inputs on subsequent compiler runs.
pub fn cached_source_signature(cache_dir string, namespace string, source_files []string) string {
	return cached_source_signature_details_with_build_values(cache_dir, namespace, source_files, '', '').signature
}

fn cached_source_signature_details_with_build_values(cache_dir string, namespace string, source_files []string, build_pseudo_values string, version_pseudo_values string) SourceSignatureDetails {
	return cached_source_signature_details_probed(cache_dir, namespace, source_files, build_pseudo_values,
		version_pseudo_values, &PkgConfigProbes{})
}

fn cached_source_signature_details_probed(cache_dir string, namespace string, source_files []string, build_pseudo_values string, version_pseudo_values string, probes &PkgConfigProbes) SourceSignatureDetails {
	return cached_source_signature_details_resolved(cache_dir, namespace, source_files.map(os.real_path(it)),
		build_pseudo_values, version_pseudo_values, probes, unsafe { nil })
}

// cached_source_signature_details_resolved is cached_source_signature_details_probed
// for source files that are given by their resolved paths.
// A build that parsed all of the files knows which `$pkgconfig` conditions they
// reach, and records the answers of only those; see note_parsed_sources.
fn cached_source_signature_details_resolved(cache_dir string, namespace string, resolved_files []string, build_pseudo_values string, version_pseudo_values string, probes &PkgConfigProbes, parsed &ParsedSources) SourceSignatureDetails {
	mut paths := resolved_files.clone()
	paths.sort()
	cache_path := source_signature_cache_path(cache_dir, namespace, paths)
	metadata := source_files_metadata_signature(paths)
	parsed_here := parsed_sources_cover(parsed, paths)
	mut cached := ''
	if metadata.len > 0 {
		cached = os.read_file(cache_path) or { '' }
		if details := valid_cached_source_signature(cached, metadata, build_pseudo_values,
			version_pseudo_values, paths.len, cache_dir, probes, parsed_here)
		{
			return details
		}
	}
	mut scope := PkgConditionScope{
		parsed_here: parsed_here
	}
	if !parsed_here {
		// Touched but unchanged sources still ask about the packages they did.
		scope = previous_pkg_condition_scope(cached, build_pseudo_values, version_pseudo_values,
			paths.len, cache_dir, probes)
	}
	details := source_signature_details_scoped(paths, build_pseudo_values, version_pseudo_values,
		cache_dir, probes, scope)
	if details.signature.len == 0 || !details.cacheable {
		return details
	}
	fresh_metadata := source_files_metadata_signature(paths)
	if content := source_signature_cache_content(metadata, fresh_metadata, details) {
		os.mkdir_all(cache_dir) or {}
		if os.is_dir(cache_dir) {
			write_atomic(cache_path, content) or {}
		}
	}
	return details
}

// cached_resolved_file_digests returns the SHA-256 digest of each of the files at the
// resolved `paths`, by path. The digests come from a record in `cache_dir` while the
// files' metadata is as it was when they were taken, as for a source signature.
pub fn cached_resolved_file_digests(cache_dir string, namespace string, paths []string) ?map[string]string {
	if cache_dir.len == 0 || paths.len == 0 {
		return none
	}
	details := cached_source_signature_details_resolved(cache_dir, namespace, paths, '', '',
		&PkgConfigProbes{}, unsafe { nil })
	if details.signature.len == 0 || details.source_digests.len != paths.len {
		return none
	}
	return source_digest_map(paths, details.source_digests)
}

// source_signature_cache_path is the record of the source signature of the
// sorted resolved `paths`.
fn source_signature_cache_path(cache_dir string, namespace string, paths []string) string {
	cache_key := hash_text(namespace + '\n' + paths.join('\n'))
	return os.join_path(cache_dir, '.source_signature_${cache_key}')
}

// recorded_declared_modules returns what each of `source_files` declares about its
// module, by resolved path, from the record of their source signature, without
// reading them. A record only holds while the files are as they were, so none is
// returned for a set of files that changed since, or that has no record.
pub fn (m &Manager) recorded_declared_modules(source_files []string) ?map[string]DeclaredModule {
	if !m.enabled || source_files.len == 0 {
		return none
	}
	mut paths := m.real_source_paths(source_files)
	paths.sort()
	metadata := source_files_metadata_signature(paths)
	if metadata.len == 0 {
		return none
	}
	content := os.read_file(source_signature_cache_path(m.dir, 'module', paths)) or {
		return none
	}
	lines := content.split_into_lines()
	if lines.len < 4 || lines[0] != 'format=${source_signature_cache_format}'
		|| lines[1] != 'metadata=${metadata}' || lines.last() != 'complete=1' {
		return none
	}
	mut declared := map[string]DeclaredModule{}
	mut next := 0
	for line in lines {
		if line.starts_with('declared=') {
			if next >= paths.len {
				return none
			}
			declared[paths[next]] = recorded_declared_module(line)
			next++
		}
	}
	if next != paths.len {
		return none
	}
	return declared
}

// recorded_declared_module reads a `declared=` line of source_signature_cache_content.
fn recorded_declared_module(line string) DeclaredModule {
	name, own_name_import := line['declared='.len..].split_once('\t') or { line['declared='.len..], '' }
	return DeclaredModule{name, own_name_import}
}

// pkg_conditions_evaluated_line marks a cached source signature whose `pkg=`
// answers are those of the `$pkgconfig` conditions that were evaluated, not of
// every condition the sources name.
const pkg_conditions_evaluated_line = 'pkgconditions=evaluated'

// previous_pkg_condition_scope returns the packages that an earlier record of
// the same sources depended on, with the digests the sources had then. Which
// conditions are evaluated depends on the other compile-time inputs too, so the
// record must still hold for all of them but the metadata of the files. The
// scope is empty when the record depended on every package, or does not hold.
fn previous_pkg_condition_scope(content string, build_pseudo_values string, version_pseudo_values string, source_count int, cache_dir string, probes &PkgConfigProbes) PkgConditionScope {
	if !content.contains(pkg_conditions_evaluated_line) {
		return PkgConditionScope{}
	}
	lines := content.split_into_lines()
	if lines.len < 4 || !lines[1].starts_with('metadata=')
		|| pkg_conditions_evaluated_line !in lines {
		return PkgConditionScope{}
	}
	_ := valid_cached_source_signature(content, lines[1]['metadata='.len..], build_pseudo_values,
		version_pseudo_values, source_count, cache_dir, probes, false) or {
		return PkgConditionScope{}
	}
	mut digests := []string{}
	mut names := map[string]bool{}
	for line in lines {
		if line.starts_with('digest=') {
			digests << line.all_after('digest=')
		} else if line.starts_with('pkg=') {
			name := line['pkg='.len..].all_before('\t')
			if name.len > 0 {
				names[name] = true
			}
		}
	}
	if digests.len == 0 {
		return PkgConditionScope{}
	}
	return PkgConditionScope{
		previous_digests: digests
		previous_names:   names
	}
}

fn source_signature_cache_content(metadata string, fresh_metadata string, details SourceSignatureDetails) ?string {
	if metadata.len == 0 || fresh_metadata != metadata {
		return none
	}
	mut out := strings.new_builder(192 + details.validation.len * 96 + details.source_digests.len * 72)
	out.writeln('format=${source_signature_cache_format}')
	out.writeln('metadata=${metadata}')
	for input in details.validation {
		out.writeln(input)
	}
	for digest in details.source_digests {
		out.writeln('digest=${digest}')
	}
	for declared in details.declared_modules {
		out.writeln('declared=${declared.name}\t${declared.own_name_import}')
	}
	out.writeln('source=${details.signature}')
	out.writeln('complete=1')
	return out.str()
}

fn source_files_metadata_signature(paths []string) string {
	mut hash := u64(1469598103934665603)
	for path in paths {
		metadata := file_metadata_signature(path)
		if metadata.len == 0 {
			return ''
		}
		hash = hash_bytes(hash, path.bytes())
		hash = hash_bytes(hash, [u8(0)])
		hash = hash_bytes(hash, metadata.bytes())
		hash = hash_bytes(hash, [u8(0xff)])
	}
	return hash.hex()
}

// With `parsed_here`, a record that has the answer of a package which no
// condition of this build asked about is not used: the build can record a
// signature that does not depend on that answer.
fn valid_cached_source_signature(content string, metadata string, build_pseudo_values string, version_pseudo_values string, source_count int, cache_dir string, probes &PkgConfigProbes, parsed_here bool) ?SourceSignatureDetails {
	lines := content.split_into_lines()
	mut evaluated_only := false
	if lines.len < 4 || lines[0] != 'format=${source_signature_cache_format}'
		|| lines[1] != 'metadata=${metadata}' || lines.last() != 'complete=1' {
		return none
	}
	mut signature := ''
	mut source_digests := []string{cap: source_count}
	mut declared_modules := []DeclaredModule{cap: source_count}
	for line in lines[2..lines.len - 1] {
		if line.starts_with('source=') {
			if signature.len > 0 {
				return none
			}
			signature = line.all_after('source=')
			continue
		}
		if line.starts_with('digest=') {
			digest := line.all_after('digest=')
			if !is_sha256_hex_digest(digest) {
				return none
			}
			source_digests << digest
			continue
		}
		if line.starts_with('declared=') {
			declared_modules << recorded_declared_module(line)
			continue
		}
		if line.starts_with('build=') {
			if line != 'build=${hash_text(build_pseudo_values)}' {
				return none
			}
			continue
		}
		if line.starts_with('version=') {
			if line != 'version=${hash_text(version_pseudo_values)}' {
				return none
			}
			continue
		}
		if line.starts_with('env=') {
			parts := line['env='.len..].split('\t')
			if parts.len != 2 || parts[0].len == 0
				|| hash_text(pref.macos_v_caller_env_value(parts[0])) != parts[1] {
				return none
			}
			continue
		}
		if line == pkg_conditions_evaluated_line {
			evaluated_only = true
			continue
		}
		if line.starts_with('pkg=') {
			parts := line['pkg='.len..].split('\t')
			if parts.len != 2 || parts[0].len == 0 {
				return none
			}
			if parsed_here && !evaluated_only && !pref.pkgconfig_condition_may_be_evaluated(parts[0]) {
				return none
			}
			available := pkg_config_exists(parts[0], cache_dir, probes)
			if parts[1] != '${if available {
				1
			} else {
				0
			}}' {
				return none
			}
			continue
		}
		if line.starts_with('vmod=') {
			parts := line['vmod='.len..].split('\t')
			if parts.len != 4 || parts[0].len == 0 {
				return none
			}
			root, vmod_file := signature_vmod_root(parts[0])
			if root != parts[1] || vmod_file != parts[2] {
				return none
			}
			if vmod_file.len > 0 {
				if !file_change_signature_matches(vmod_file, parts[3]) {
					return none
				}
			} else if parts[3] != '' {
				return none
			}
			continue
		}
		if line.starts_with('vmodhash=') {
			parts := line['vmodhash='.len..].split('\t')
			if parts.len != 4 || parts[0].len == 0 {
				return none
			}
			root, vmod_file := signature_vmod_root(parts[0])
			vmod_hash := signature_vmod_hash(root, vmod_file)
			if root != parts[1] || vmod_file != parts[2] || hash_text(vmod_hash) != parts[3] {
				return none
			}
			continue
		}
		return none
	}
	if signature.len == 0 || source_digests.len != source_count
		|| declared_modules.len != source_count {
		return none
	}
	return SourceSignatureDetails{
		signature:        signature
		source_digests:   source_digests
		declared_modules: declared_modules
		cacheable:        true
	}
}

fn is_sha256_hex_digest(digest string) bool {
	if digest.len != sha256.size * 2 {
		return false
	}
	for c in digest.bytes() {
		if !(c >= `0` && c <= `9`) && !(c >= `a` && c <= `f`) {
			return false
		}
	}
	return true
}

// source_digest_map maps the resolved paths of source files to their digests,
// which are in the order of the sorted paths.
fn source_digest_map(resolved_files []string, digests []string) map[string]string {
	if resolved_files.len != digests.len {
		return {}
	}
	mut paths := resolved_files.clone()
	paths.sort()
	mut result := map[string]string{}
	for i, path in paths {
		result[path] = digests[i]
	}
	return result
}

fn signature_vmod_root(source_file string) (string, string) {
	if root := util.nearest_vmod_root(source_file) {
		return root, os.real_path(os.join_path_single(root, 'v.mod'))
	}
	return os.dir(os.real_path(source_file)), ''
}

fn signature_vmod_hash(root string, vmod_file string) string {
	if vmod_file.len == 0 {
		return ''
	}
	return util.githash(root) or { '' }
}

fn compile_time_env_names(source string) []string {
	if !source.contains('\$env') {
		return []
	}
	mut names := map[string]bool{}
	mut pos := 0
	for pos < source.len {
		if source[pos] == `/` && pos + 1 < source.len
			&& (source[pos + 1] == `/` || source[pos + 1] == `*`) {
			pos = skip_signature_space_and_comments(source, pos)
			continue
		}
		if source[pos] in [`'`, `"`, `\``] {
			pos = skip_signature_quoted_text(source, pos, false)
			continue
		}
		if source[pos] == `r` && pos + 1 < source.len && source[pos + 1] in [`'`, `"`] {
			pos = skip_signature_quoted_text(source, pos + 1, true)
			continue
		}
		if pos + 4 > source.len || source[pos..pos + 4] != '\$env' {
			pos++
			continue
		}
		mut arg_pos := skip_signature_space_and_comments(source, pos + 4)
		if arg_pos >= source.len || source[arg_pos] != `(` {
			pos += 4
			continue
		}
		arg_pos = skip_signature_space_and_comments(source, arg_pos + 1)
		mut is_raw := false
		if arg_pos + 1 < source.len && source[arg_pos] == `r` && source[arg_pos + 1] in [
			`'`,
			`"`,
		] {
			is_raw = true
			arg_pos++
		}
		if arg_pos >= source.len || source[arg_pos] !in [`'`, `"`] {
			pos += 4
			continue
		}
		quote := source[arg_pos]
		name_start := arg_pos + 1
		mut name_end := name_start
		for name_end < source.len {
			if !is_raw && source[name_end] == `\\` && name_end + 1 < source.len {
				name_end += 2
				continue
			}
			if source[name_end] == quote {
				names[source[name_start..name_end]] = true
				break
			}
			name_end++
		}
		pos = if name_end < source.len { name_end + 1 } else { source.len }
	}
	mut result := names.keys()
	result.sort()
	return result
}

fn compile_time_pkgconfig_names(source string) []string {
	if !source.contains('pkgconfig') {
		return []
	}
	mut names := map[string]bool{}
	mut pos := 0
	for pos < source.len {
		if source[pos] == `/` && pos + 1 < source.len
			&& (source[pos + 1] == `/` || source[pos + 1] == `*`) {
			pos = skip_signature_space_and_comments(source, pos)
			continue
		}
		if source[pos] in [`'`, `"`, `\``] {
			pos = skip_signature_quoted_text(source, pos, false)
			continue
		}
		if source[pos] == `r` && pos + 1 < source.len && source[pos + 1] in [`'`, `"`] {
			pos = skip_signature_quoted_text(source, pos + 1, true)
			continue
		}
		if pos + 9 > source.len || source[pos..pos + 9] != 'pkgconfig'
			|| (pos > 0 && signature_name_char(source[pos - 1]))
			|| (pos + 9 < source.len && signature_name_char(source[pos + 9])) {
			pos++
			continue
		}
		name, next_pos, ok, _ := signature_string_call_arg(source, pos + 9)
		if ok && signature_pkgconfig_name_is_safe(name) {
			names[name] = true
		}
		pos = if next_pos > pos { next_pos } else { pos + 9 }
	}
	mut result := names.keys()
	result.sort()
	return result
}

fn signature_string_call_arg(source string, start int) (string, int, bool, bool) {
	value, literal_end, ok, is_raw := signature_string_call_arg_prefix(source, start)
	if !ok {
		return '', literal_end, false, false
	}
	end := skip_signature_space_and_comments(source, literal_end)
	if end >= source.len || source[end] != `)` {
		return '', end, false, false
	}
	return value, end + 1, true, is_raw
}

fn signature_string_call_arg_prefix(source string, start int) (string, int, bool, bool) {
	mut pos := skip_signature_space_and_comments(source, start)
	if pos >= source.len || source[pos] != `(` {
		return '', start, false, false
	}
	pos = skip_signature_space_and_comments(source, pos + 1)
	mut is_raw := false
	if pos + 1 < source.len && source[pos] == `r` && source[pos + 1] in [`'`, `"`] {
		is_raw = true
		pos++
	}
	if pos >= source.len || source[pos] !in [`'`, `"`] {
		return '', start, false, false
	}
	quote := source[pos]
	value_start := pos + 1
	mut value_end := value_start
	for value_end < source.len {
		if !is_raw && source[value_end] == `\\` && value_end + 1 < source.len {
			value_end += 2
			continue
		}
		if source[value_end] == quote {
			return source[value_start..value_end], value_end + 1, true, is_raw
		}
		value_end++
	}
	return '', source.len, false, false
}

// file_change_signature returns a value that changes whenever the file at `path`
// changes, appears or disappears: its metadata when the file system reports one,
// a digest of its contents when it does not, and `missing` when nothing exists at
// `path`. It is empty for an existing path that can be neither described nor
// read, which a cached signature must not depend on.
fn file_change_signature(path string) string {
	metadata := file_metadata_signature(path)
	if metadata.len > 0 {
		return metadata
	}
	if !os.exists(path) {
		return 'missing'
	}
	content := file_signature(path)
	if content.len == 0 {
		return ''
	}
	return 'content:${content}'
}

// file_change_signature_matches reports whether the file at `path` is unchanged
// since `signature` was recorded by file_change_signature.
fn file_change_signature_matches(path string, signature string) bool {
	current := file_change_signature(path)
	return current.len > 0 && current == signature
}

fn signature_name_char(c u8) bool {
	return (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`) || c == `_`
}

fn signature_pkgconfig_name_is_safe(name string) bool {
	if name.len == 0 || !signature_name_char(name[0]) {
		return false
	}
	for c in name.bytes() {
		if signature_name_char(c) || c in [`-`, `.`, `+`] {
			continue
		}
		return false
	}
	return true
}

fn skip_signature_space_and_comments(source string, start int) int {
	mut pos := start
	for pos < source.len {
		for pos < source.len && source[pos] in [` `, `\t`, `\r`, `\n`] {
			pos++
		}
		if pos + 1 >= source.len || source[pos] != `/` {
			break
		}
		if source[pos + 1] == `/` {
			pos += 2
			for pos < source.len && source[pos] != `\n` {
				pos++
			}
			continue
		}
		if source[pos + 1] == `*` {
			pos += 2
			for pos + 1 < source.len && !(source[pos] == `*` && source[pos + 1] == `/`) {
				pos++
			}
			pos = if pos + 1 < source.len { pos + 2 } else { source.len }
			continue
		}
		break
	}
	return pos
}

fn skip_signature_quoted_text(source string, quote_pos int, is_raw bool) int {
	quote := source[quote_pos]
	mut pos := quote_pos + 1
	for pos < source.len {
		if !is_raw && source[pos] == `\\` && pos + 1 < source.len {
			pos += 2
			continue
		}
		if source[pos] == quote {
			return pos + 1
		}
		pos++
	}
	return source.len
}

// valid_entry reports whether both interface and object artifacts match their sources.
pub fn (m &Manager) valid_entry(module_name string, source_files []string) ?Entry {
	mut dependency_metadata := map[string]string{}
	return m.valid_entry_with_metadata_cache(module_name, source_files, mut dependency_metadata)
}

// valid_entry_with_metadata_cache reports whether both interface and object
// artifacts match their sources, reusing dependency metadata already observed
// during this compiler run.
pub fn (m &Manager) valid_entry_with_metadata_cache(module_name string, source_files []string, mut dependency_metadata map[string]string) ?Entry {
	if !m.enabled || source_files.len == 0 {
		return none
	}
	entry := m.entry(module_name, source_files)
	if !os.is_file(entry.header) {
		cache_trace_module_miss(module_name, 'header is missing')
		return none
	}
	stamp := os.read_file(entry.header_stamp) or {
		cache_trace_module_miss(module_name, 'header stamp is missing')
		return none
	}
	source_details := m.source_signature_details(source_files)
	if !source_details.cacheable {
		cache_trace_module_miss(module_name, 'source has an unresolved compile-time input')
		return none
	}
	expected := entry_stamp(m.salt, source_details.signature)
	flags := header_stamp_flags(stamp, expected) or {
		cache_trace_module_miss(module_name, 'source signature changed')
		return none
	}
	object_stamp := os.read_file(entry.object_stamp) or {
		cache_trace_module_miss(module_name, 'object stamp is missing')
		return none
	}
	if !object_stamp_valid_with_metadata_cache(m.dir, object_stamp, expected, mut dependency_metadata) {
		cache_trace_module_miss(module_name, 'object dependency changed')
		return none
	}
	return Entry{
		...entry
		source_bodies:       flags.source_bodies
		source_bodies_known: true
		calls_recover:       flags.calls_recover
		auto_str_types:      flags.auto_str_types
		source_digests:      source_digest_map(m.real_source_paths(source_files), source_details.source_digests)
	}
}

fn cache_trace_module_miss(module_name string, reason string) {
	if os.getenv('V3_CACHE_TRACE') != '' {
		eprintln('  V3 module cache miss: module=${module_name} reason=${reason}')
	}
}

// valid_header reports whether a declaration header matches its module sources.
pub fn (m &Manager) valid_header(module_name string, source_files []string) ?Entry {
	if !m.enabled || source_files.len == 0 {
		return none
	}
	entry := m.entry(module_name, source_files)
	if !os.is_file(entry.header) {
		return none
	}
	stamp := os.read_file(entry.header_stamp) or { return none }
	source_details := m.source_signature_details(source_files)
	if !source_details.cacheable {
		return none
	}
	expected := entry_stamp(m.salt, source_details.signature)
	flags := header_stamp_flags(stamp, expected) or { return none }
	return Entry{
		...entry
		source_bodies:       flags.source_bodies
		source_bodies_known: true
		calls_recover:       flags.calls_recover
		auto_str_types:      flags.auto_str_types
		source_digests:      source_digest_map(m.real_source_paths(source_files), source_details.source_digests)
	}
}

// header_needs_source reports whether a declaration header has bodies that must
// remain available to per-program monomorphization.
pub fn header_needs_source(entry Entry) bool {
	if !entry.source_bodies_known {
		header := os.read_file(entry.header) or { return true }
		return header.contains(source_body_marker)
	}
	return entry.source_bodies
}

// header_calls_recover reports whether the code of the module of a header calls
// `recover()`. Every `defer` of a build with such a module links a panic frame:
// the program may reach the call through a function that the header only
// declares, and the objects of its modules were compiled before it did.
pub fn header_calls_recover(entry Entry) bool {
	if !entry.source_bodies_known {
		header := os.read_file(entry.header) or { return true }
		return header_text_calls_recover(header)
	}
	return entry.calls_recover
}

// header_auto_str_types returns the types of the auto-str helpers that the object
// of the module of a valid header calls. The program unit defines every auto-str
// helper, and a build that reads the module from its header does not lower the
// code that asks for them, so it learns them from here.
pub fn header_auto_str_types(entry Entry) []string {
	return entry.auto_str_types
}

// header_text_calls_recover is header_calls_recover for the text of a header.
pub fn header_text_calls_recover(header string) bool {
	return header.contains('\n${recover_call_marker}\n')
}

// header_c_struct_sources recovers the original V source of each C struct in a
// compiler-generated module header. Native headers remain opaque: these records
// come only from the V declarations serialized into the cache.
pub fn header_c_struct_sources(header string) map[string]string {
	mut sources := map[string]string{}
	// Find the marker lines without splitting the whole header: a line starts the
	// header or follows `\n` or `\r`, and ends before the next one of them.
	mut pos := 0
	for pos < header.len {
		at := header.index_after_(c_struct_source_marker, pos)
		if at < 0 {
			break
		}
		pos = at + 1
		if at > 0 && header[at - 1] != `\n` && header[at - 1] != `\r` {
			continue
		}
		start := at + c_struct_source_marker.len
		mut end := start
		for end < header.len && header[end] != `\n` && header[end] != `\r` {
			end++
		}
		pos = end
		entry := header[start..end]
		name := entry.all_before(' ')
		source := entry.all_after(' ')
		if name.starts_with('C.') && source.len > 0 && source != entry {
			sources[name] = cached_unescape_v_string(source)
		}
	}
	return sources
}

// valid_object reports whether a cached object matches the supplied sources.
pub fn (m &Manager) valid_object(cache_name string, source_files []string) ?Entry {
	if !m.enabled || source_files.len == 0 {
		return none
	}
	entry := m.entry(cache_name, source_files)
	if !os.is_file(entry.object_stamp) {
		cache_trace_module_miss(cache_name, 'object stamp missing')
		return none
	}
	stamp := os.read_file(entry.object_stamp) or { return none }
	source_hash := m.cacheable_source_signature(source_files) or { return none }
	if !object_stamp_valid(m.dir, stamp, entry_stamp(m.salt, source_hash)) {
		cache_trace_module_miss(cache_name, 'object source or dependency changed')
		return none
	}
	return entry
}

// write_entry commits a module interface and stamp after its object was built.
pub fn (m &Manager) write_entry(module_name string, source_files []string, header string) !Entry {
	if !m.ensure_dir() {
		return error('v3 module cache directory is unavailable')
	}
	entry := m.entry(module_name, source_files)
	write_atomic(entry.header, header)!
	if m.sources_changed_during_build(source_files) {
		os.rm(entry.header_stamp) or {}
		return entry
	}
	write_atomic(entry.header_stamp, header_entry_stamp(m.salt, m.source_signature(source_files), header))!
	return entry
}

// write_header commits one declaration-only module header and its source stamp.
pub fn (m &Manager) write_header(module_name string, source_files []string, header string) !Entry {
	return m.write_header_with_auto_str_types(module_name, source_files, header, []string{})
}

// write_header_with_auto_str_types is write_header for a module whose object calls
// the auto-str helpers of `auto_str_types`, which the stamp of the header records
// (see header_auto_str_types).
pub fn (m &Manager) write_header_with_auto_str_types(module_name string, source_files []string, header string, auto_str_types []string) !Entry {
	if !m.ensure_dir() {
		return error('v3 module cache directory is unavailable')
	}
	entry := m.entry(module_name, source_files)
	write_atomic(entry.header, header)!
	if m.sources_changed_during_build(source_files) {
		os.rm(entry.header_stamp) or {}
		return entry
	}
	write_atomic(entry.header_stamp, header_entry_stamp(m.salt, m.source_signature(source_files),
		header) + auto_str_stamp_lines(auto_str_types))!
	return entry
}

// auto_str_stamp_lines records the types of auto-str helpers in a header stamp,
// one line for each, in a stable order.
fn auto_str_stamp_lines(auto_str_types []string) string {
	if auto_str_types.len == 0 {
		return ''
	}
	mut sorted := auto_str_types.clone()
	sorted.sort()
	mut out := strings.new_builder(64 * sorted.len)
	mut previous := ''
	for name in sorted {
		if name.len == 0 || name == previous || name.contains_any('\r\n') {
			continue
		}
		previous = name
		out.write_string(auto_str_stamp_prefix)
		out.write_string(name)
		out.write_u8(`\n`)
	}
	return out.str()
}

// valid_object_for_compile_signature reports whether the flag-specific object
// matches its sources, dependency headers, and effective C compilation flags.
pub fn (m &Manager) valid_object_for_compile_signature(cache_name string, source_files []string, compile_signature string, dependency_inputs map[string]string) ?Entry {
	mut dependency_metadata := map[string]string{}
	return m.object_for_compile_signature(cache_name, source_files, compile_signature,
		dependency_inputs, true, mut dependency_metadata)
}

// valid_object_for_compile_signature_with_metadata_cache is valid_object_for_compile_signature
// that reuses the metadata of the dependencies other objects of this build listed: the
// objects of most modules depend on the same C headers.
pub fn (m &Manager) valid_object_for_compile_signature_with_metadata_cache(cache_name string, source_files []string, compile_signature string, dependency_inputs map[string]string, mut dependency_metadata map[string]string) ?Entry {
	return m.object_for_compile_signature(cache_name, source_files, compile_signature,
		dependency_inputs, true, mut dependency_metadata)
}

// reusable_object is valid_object_for_compile_signature for a build that has the C
// of the module and compiles it when the object is not there: nothing is missing
// then, so nothing is traced.
pub fn (m &Manager) reusable_object(cache_name string, source_files []string, compile_signature string, dependency_inputs map[string]string) ?Entry {
	mut dependency_metadata := map[string]string{}
	return m.object_for_compile_signature(cache_name, source_files, compile_signature,
		dependency_inputs, false, mut dependency_metadata)
}

fn (m &Manager) object_for_compile_signature(cache_name string, source_files []string, compile_signature string, dependency_inputs map[string]string, trace bool, mut dependency_metadata map[string]string) ?Entry {
	source_hash := m.cacheable_source_signature(source_files) or { return none }
	exact := m.object_variant_entry_for_key(cache_name, source_files, compile_signature,
		object_variant_key(m.dir, source_hash, dependency_inputs))
	mut reason := m.object_variant_miss(exact, source_hash, compile_signature, dependency_inputs, mut
		dependency_metadata)
	if reason == '' {
		return exact
	}
	// A previous build whose dependency map covers this build can serve it too.
	keys := m.object_variant_keys(cache_name, source_files, compile_signature)
	for i := keys.len - 1; i >= 0; i-- {
		candidate := m.object_variant_entry_for_key(cache_name, source_files, compile_signature,
			keys[i])
		if candidate.object == exact.object {
			continue
		}
		miss := m.object_variant_miss(candidate, source_hash, compile_signature, dependency_inputs, mut
			dependency_metadata)
		if miss == '' {
			return candidate
		}
		if reason == object_variant_missing {
			reason = miss
		}
	}
	if trace {
		cache_trace_module_miss(cache_name, reason)
	}
	return none
}

const object_variant_missing = 'no object for these C compilation flags and this generated C'
const max_object_variants = 16

// object_variant_miss is the reason why `entry` cannot serve a build with these
// sources, C compilation flags, and dependency inputs, or '' when it can.
fn (m &Manager) object_variant_miss(entry Entry, source_hash string, compile_signature string, dependency_inputs map[string]string, mut dependency_metadata map[string]string) string {
	if !os.is_file(entry.object) || !os.is_file(entry.object_stamp) {
		return object_variant_missing
	}
	stamp := os.read_file(entry.object_stamp) or { return object_variant_missing }
	if !object_stamp_valid_with_metadata_cache(m.dir, stamp, entry_stamp(m.salt, source_hash), mut
		dependency_metadata) {
		return 'object source or dependency changed'
	}
	expected := 'compile=${hash_text(compile_signature)}'
	if !stamp.split_into_lines().any(it == expected) {
		return 'object stamp names other C compilation flags'
	}
	if !object_stamp_dependencies_match(m.dir, stamp, dependency_inputs) {
		return 'object was built against other dependency interfaces${object_stamp_dependency_mismatch(m.dir, stamp, dependency_inputs)}'
	}
	return ''
}

fn (m &Manager) object_variant_entry_for_key(module_name string, source_files []string, compile_signature string, key string) Entry {
	entry := m.object_entry(module_name, source_files, compile_signature)
	base := entry.object.all_before_last('.o')
	return Entry{
		header:       entry.header
		object:       '${base}_${key}.o'
		header_stamp: entry.header_stamp
		object_stamp: '${base}_${key}.o.stamp'
		c_source:     '${base}_${key}.c'
	}
}

fn (m &Manager) object_variants_path(module_name string, source_files []string, compile_signature string) string {
	return m.object_entry(module_name, source_files, compile_signature).object.all_before_last('.o') +
		'.variants'
}

// object_variant_keys returns the dependency keys of the variants that builds
// recorded for one generated C, oldest first.
fn (m &Manager) object_variant_keys(module_name string, source_files []string, compile_signature string) []string {
	content := os.read_file(m.object_variants_path(module_name, source_files, compile_signature)) or {
		return []string{}
	}
	return content.split_into_lines().filter(it.len > 0 && !it.contains_any(' \t/\\'))
}

// record_object_variant updates the lookup index and marks old artifacts for
// collection. An active compiler may still be about to link one of them.
fn (m &Manager) record_object_variant(module_name string, source_files []string, compile_signature string, key string) ! {
	mut index_lock := object_cache_lock(os.join_path(m.dir, 'object_variants.lock'), .exclusive)!
	index_lock.acquire()!
	defer { index_lock.release() }
	mut keys := m.object_variant_keys(module_name, source_files, compile_signature).filter(it != key)
	keys << key
	retired := os.join_path(m.dir, 'retired_object_variants')
	if keys.len > max_object_variants {
		os.mkdir_all(retired)!
		for evicted in keys[..keys.len - max_object_variants] {
			entry := m.object_variant_entry_for_key(module_name, source_files, compile_signature,
				evicted)
			os.write_file(os.join_path(retired, os.file_name(entry.object)), '')!
		}
		keys = keys[keys.len - max_object_variants..].clone()
	}
	write_atomic(m.object_variants_path(module_name, source_files, compile_signature),
		keys.join('\n') + '\n')!
	entry := m.object_variant_entry_for_key(module_name, source_files, compile_signature, key)
	os.rm(os.join_path(retired, os.file_name(entry.object))) or {}
}

fn object_cache_lock(path string, mode filelock.LockMode) !filelock.FileLock {
	if !os.exists(path) {
		os.write_file(path, '') or {
			if !os.is_file(path) {
				return err
			}
		}
	}
	return filelock.new_file(path, mode: mode)
}

// begin_object_cache_build acquires a shared lease on cached module artifacts.
// Only a compiler that can acquire the exclusive lease may delete retired
// objects, so paths handed to the linker remain valid throughout a build.
pub fn (m &Manager) begin_object_cache_build() !filelock.FileLock {
	if !m.ensure_dir() {
		return error('v3 module cache directory is unavailable')
	}
	path := os.join_path(m.dir, 'object_cache_build.lock')
	retired := os.join_path(m.dir, 'retired_object_variants')
	if os.is_dir(retired) {
		mut cleanup := object_cache_lock(path, .exclusive)!
		if cleanup.try_acquire() {
			m.collect_retired_object_variants(retired)
			cleanup.release()
		}
	}
	mut build := object_cache_lock(path, .shared)!
	build.acquire()!
	return build
}

fn (m &Manager) collect_retired_object_variants(retired string) {
	names := os.ls(retired) or { return }
	for name in names {
		if !name.ends_with('.o') {
			continue
		}
		stem := name.all_before_last('.o')
		index := os.join_path(m.dir, stem.all_before_last('_') + '.variants')
		key := stem.all_after_last('_')
		// An interrupted publisher can leave a marker for an indexed object.
		content := os.read_file(index) or { continue }
		if key !in content.split_into_lines() {
			object := os.join_path(m.dir, name)
			os.rm(object) or { if os.exists(object) { continue } }
			os.rm(object + '.stamp') or { if os.exists(object + '.stamp') { continue } }
			source := os.join_path(m.dir, stem + '.c')
			os.rm(source) or { if os.exists(source) { continue } }
			m.retire_shared_object_copy(object)
		}
		os.rm(os.join_path(retired, name)) or {}
	}
	os.rmdir(retired) or {}
}

// The shared pool is an optional cache. Linked artifacts in other
// configurations remain valid even if a concurrent lookup misses this copy.
fn (m &Manager) retire_shared_object_copy(object string) {
	marker := object + '.pool'
	key := os.read_file(marker) or { return }
	defer { os.rm(marker) or {} }
	if key.len != 64 || !key.bytes().all(it.is_hex_digit()) {
		return
	}
	base := os.join_path(os.dir(m.dir), '.shared_objects', key)
	for extension in ['.o', '.c'] {
		if info := os.stat(base + extension) {
			if info.nlink > 1 {
				return
			}
		}
	}
	os.rm(base + '.sha256') or {}
	os.rm(base + '.o') or {}
	os.rm(base + '.c') or {}
}

fn object_variant_key(dir string, source_hash string, dependency_inputs map[string]string) string {
	// Use the same cache-relative names as object stamps. Two cache roots can
	// hold identical compiler-generated interfaces for the same sources.
	mut inputs := []string{cap: dependency_inputs.len}
	for path, signature in dependency_inputs {
		inputs << '${stamp_dependency_name(dir, path)}\x00${signature}\n'
	}
	inputs.sort()
	return hash_text(source_hash + '\n' + hash_text(inputs.join('')))
}

// valid_cgen reports whether a whole-program C plan matches its program sources,
// imported module headers, and semantic generation signature.
pub fn (m &Manager) valid_cgen(source_files []string, generation_signature string, dependency_inputs map[string]string) ?CgenEntry {
	if !m.enabled || source_files.len == 0 {
		return none
	}
	entry := m.cgen_entry(source_files)
	if !os.is_file(entry.source) || !os.is_file(entry.metadata) || !os.is_file(entry.stamp) {
		return none
	}
	stamp := os.read_file(entry.stamp) or { return none }
	source_hash := m.cacheable_source_signature(source_files) or { return none }
	expected := cgen_entry_stamp(m.dir, m.salt, source_hash, dependency_inputs, generation_signature)
	if stamp != expected {
		return none
	}
	return entry
}

// has_cgen_commit reports whether an exact whole-program cache entry still has
// all payloads and its commit stamp, without validating their current inputs.
pub fn (m &Manager) has_cgen_commit(source_files []string) bool {
	if !m.enabled || source_files.len == 0 {
		return false
	}
	entry := m.cgen_entry(source_files)
	return os.is_file(entry.source) && os.is_file(entry.metadata) && os.is_file(entry.stamp)
}

// cached_cgen_dependency_inputs restores dependency records whose prefixes are
// allowed to vary, after validating the program sources, generation signature,
// and every fixed dependency supplied by the caller.
pub fn (m &Manager) cached_cgen_dependency_inputs(source_files []string, generation_signature string, fixed_dependencies map[string]string, restored_prefixes []string) ?map[string]string {
	if !m.enabled || source_files.len == 0 {
		return none
	}
	entry := m.cgen_entry(source_files)
	if !os.is_file(entry.source) || !os.is_file(entry.metadata) || !os.is_file(entry.stamp) {
		return none
	}
	stamp := os.read_file(entry.stamp) or { return none }
	source_hash := m.cacheable_source_signature(source_files) or { return none }
	expected_head := entry_stamp(m.salt, source_hash) + 'generation=${hash_text(generation_signature)}\n'
	return cached_dependency_inputs_from_stamp(m.dir, stamp, expected_head, fixed_dependencies, restored_prefixes)
}

// cached_incremental_dependency_inputs restores dependency records from a
// declaration-stable program snapshot after the main source bodies change.
pub fn (m &Manager) cached_incremental_dependency_inputs(source_files []string, declaration_signature string, generation_signature string, fixed_dependencies map[string]string, restored_prefixes []string) ?map[string]string {
	if !m.enabled || source_files.len == 0 || declaration_signature.len == 0 {
		trace_dependency_restore_miss('incremental cache is unavailable')
		return none
	}
	entry := m.incremental_program_entry(source_files)
	if !os.is_file(entry.stamp) {
		trace_dependency_restore_miss('incremental stamp is missing')
		return none
	}
	stamp := os.read_file(entry.stamp) or {
		trace_dependency_restore_miss('incremental stamp cannot be read')
		return none
	}
	expected_head := entry_stamp(m.salt, declaration_signature) + 'generation=${hash_text('incremental-v5\n${generation_signature}')}\n'
	return cached_dependency_inputs_from_stamp(m.dir, stamp, expected_head, fixed_dependencies, restored_prefixes)
}

fn cached_dependency_inputs_from_stamp(dir string, stamp string, expected_head string, fixed_dependencies map[string]string, restored_prefixes []string) ?map[string]string {
	if !stamp.starts_with(expected_head) {
		trace_dependency_restore_miss('stamp header changed')
		return none
	}
	mut restored := map[string]string{}
	mut fixed_seen := map[string]bool{}
	for line in stamp[expected_head.len..].split_into_lines() {
		if !line.starts_with('dependency=') {
			trace_dependency_restore_miss('malformed dependency line')
			return none
		}
		value := line['dependency='.len..]
		tab := value.index_u8(`\t`)
		if tab <= 0 {
			trace_dependency_restore_miss('malformed dependency value')
			return none
		}
		key := stamp_dependency_path(dir, value[..tab])
		signature := value[tab + 1..]
		if key in restored || fixed_seen[key] {
			trace_dependency_restore_miss('duplicate dependency ${key}')
			return none
		}
		if expected := fixed_dependencies[key] {
			if expected != signature {
				trace_dependency_restore_miss('fixed dependency changed: ${key}')
				return none
			}
			fixed_seen[key] = true
			continue
		}
		if !restored_prefixes.any(key.starts_with(it)) {
			trace_dependency_restore_miss('unexpected dependency: ${key}')
			return none
		}
		restored[key] = signature
	}
	if fixed_seen.len != fixed_dependencies.len {
		mut missing := fixed_dependencies.keys().filter(it !in fixed_seen)
		missing.sort()
		trace_dependency_restore_miss('missing fixed dependencies: ${missing.join(', ')}')
		return none
	}
	return restored
}

fn trace_dependency_restore_miss(reason string) {
	if os.getenv('V3_CACHE_TRACE') != '' {
		eprintln('  V3 cache dependency restore miss: ${reason}')
	}
}

// valid_generic_program reports whether cached dependency specializations match
// the program's type/call shape and all module cache inputs.
pub fn (m &Manager) valid_generic_program(source_files []string, semantic_signature string, generation_signature string, dependency_inputs map[string]string) ?GenericProgramEntry {
	if !m.enabled || source_files.len == 0 || semantic_signature.len == 0 {
		return none
	}
	entry := m.generic_program_entry(source_files)
	if !os.is_file(entry.specs) || !os.is_file(entry.used) || !os.is_file(entry.prefix)
		|| !os.is_file(entry.declarations) || !os.is_file(entry.body) || !os.is_file(entry.literals)
		|| !os.is_file(entry.metadata) || !os.is_file(entry.stamp) {
		return none
	}
	stamp := os.read_file(entry.stamp) or { return none }
	expected := cgen_entry_stamp(m.dir, m.salt, semantic_signature, dependency_inputs, 'generic-v6\n${generation_signature}')
	if stamp != expected {
		return none
	}
	return entry
}

// write_cgen atomically commits a whole-program C plan and its generation metadata.
pub fn (m &Manager) write_cgen(source_files []string, generation_signature string, dependency_inputs map[string]string, source string, metadata string) !CgenEntry {
	if !m.ensure_dir() {
		return error('v3 module cache directory is unavailable')
	}
	entry := m.cgen_entry(source_files)
	// The stamp is the commit marker. Remove the previous one before replacing
	// either payload so concurrent readers never accept a mixed generation.
	os.rm(entry.stamp) or {}
	os.rm(entry.prepared_stamp) or {}
	write_atomic(entry.source, source)!
	write_atomic(entry.metadata, metadata)!
	if m.sources_changed_during_build(source_files) {
		return entry
	}
	stamp := cgen_entry_stamp(m.dir, m.salt, m.source_signature(source_files), dependency_inputs, generation_signature)
	write_atomic(entry.stamp, stamp)!
	return entry
}

// write_generic_program atomically publishes dependency specialization
// metadata. The stamp is written last so readers cannot observe mixed payloads.
pub fn (m &Manager) write_generic_program(source_files []string, semantic_signature string, generation_signature string, dependency_inputs map[string]string, specs string, used string, prefix string, declarations string, body string, literals string, metadata string) !GenericProgramEntry {
	if !m.ensure_dir() {
		return error('v3 module cache directory is unavailable')
	}
	entry := m.generic_program_entry(source_files)
	os.rm(entry.stamp) or {}
	write_atomic(entry.specs, specs)!
	write_atomic(entry.used, used)!
	write_atomic(entry.prefix, prefix)!
	write_atomic(entry.declarations, declarations)!
	write_atomic(entry.body, body)!
	write_atomic(entry.literals, literals)!
	write_atomic(entry.metadata, metadata)!
	stamp := cgen_entry_stamp(m.dir, m.salt, semantic_signature, dependency_inputs, 'generic-v6\n${generation_signature}')
	write_atomic(entry.stamp, stamp)!
	return entry
}

// valid_incremental_program restores function-level artifacts when declarations,
// compiler configuration, dependencies, and native inputs are unchanged.
pub fn (m &Manager) valid_incremental_program(source_files []string, declaration_signature string, generation_signature string, dependency_inputs map[string]string) ?IncrementalProgramEntry {
	if !m.enabled || source_files.len == 0 || declaration_signature.len == 0 {
		trace_incremental_cache_miss('cache is unavailable')
		return none
	}
	entry := m.incremental_program_entry(source_files)
	if !os.is_file(entry.manifest) || !os.is_file(entry.body) || !os.is_file(entry.used)
		|| !os.is_file(entry.specs) || !os.is_file(entry.prefix) || !os.is_file(entry.declarations)
		|| !os.is_file(entry.tcc_declarations) || !os.is_file(entry.objects)
		|| !os.is_file(entry.metadata) || !os.is_file(entry.stamp) {
		trace_incremental_cache_miss('one or more payloads are missing')
		return none
	}
	objects := os.read_lines(entry.objects) or {
		trace_incremental_cache_miss('cached object list cannot be read')
		return none
	}
	if objects.len == 0 || objects.any(it.len == 0 || !os.is_file(it)) {
		trace_incremental_cache_miss('cached module object is missing')
		return none
	}
	stamp := os.read_file(entry.stamp) or {
		trace_incremental_cache_miss('stamp cannot be read')
		return none
	}
	expected := cgen_entry_stamp(m.dir, m.salt, declaration_signature, dependency_inputs, 'incremental-v5\n${generation_signature}')
	if stamp != expected {
		if os.getenv('V3_CACHE_TRACE') != '' {
			actual_lines := stamp.split_into_lines()
			expected_lines := expected.split_into_lines()
			mut line := 0
			for line < actual_lines.len && line < expected_lines.len
				&& actual_lines[line] == expected_lines[line] {
				line++
			}
			actual := if line < actual_lines.len { actual_lines[line] } else { '<missing>' }
			wanted := if line < expected_lines.len { expected_lines[line] } else { '<missing>' }
			eprintln('  V3 incremental cache miss: stamp line ${line + 1}: cached=${actual} expected=${wanted}')
		}
		return none
	}
	return entry
}

fn trace_incremental_cache_miss(reason string) {
	if os.getenv('V3_CACHE_TRACE') != '' {
		eprintln('  V3 incremental cache miss: ${reason}')
	}
}

// write_incremental_program atomically publishes a function-level program
// snapshot. The stamp is the commit marker and is written after every payload.
pub fn (m &Manager) write_incremental_program(source_files []string, declaration_signature string, generation_signature string, dependency_inputs map[string]string, manifest string, body string, used string, specs string, prefix string, declarations string, tcc_declarations string, objects []string, metadata string) !IncrementalProgramEntry {
	if !m.ensure_dir() {
		return error('v3 module cache directory is unavailable')
	}
	entry := m.incremental_program_entry(source_files)
	os.rm(entry.stamp) or {}
	write_atomic(entry.manifest, manifest)!
	write_atomic(entry.body, body)!
	write_atomic(entry.used, used)!
	write_atomic(entry.specs, specs)!
	write_atomic(entry.prefix, prefix)!
	write_atomic(entry.declarations, declarations)!
	write_atomic(entry.tcc_declarations, tcc_declarations)!
	write_atomic(entry.objects, objects.join('\n'))!
	write_atomic(entry.metadata, metadata)!
	stamp := cgen_entry_stamp(m.dir, m.salt, declaration_signature, dependency_inputs, 'incremental-v5\n${generation_signature}')
	write_atomic(entry.stamp, stamp)!
	return entry
}

// valid_cgen_prepared reports whether all pre-split C plan sources match entry's generation.
pub fn (m &Manager) valid_cgen_prepared(entry CgenEntry) ?CgenPreparedEntry {
	if !os.is_file(entry.prepared_main) || !os.is_file(entry.prepared_tcc)
		|| !os.is_file(entry.prepared_prefix) || !os.is_file(entry.prepared_stamp) {
		return none
	}
	stamp := os.read_file(entry.stamp) or { return none }
	prepared_stamp := os.read_file(entry.prepared_stamp) or { return none }
	if prepared_stamp != stamp {
		return none
	}
	return CgenPreparedEntry{
		main:   entry.prepared_main
		tcc:    entry.prepared_tcc
		prefix: entry.prepared_prefix
	}
}

// write_cgen_prepared publishes pre-split C plan sources, committing their stamp last.
pub fn (m &Manager) write_cgen_prepared(entry CgenEntry, main_source string, tcc_source string, prefix_source string) ! {
	os.rm(entry.prepared_stamp) or {}
	write_atomic(entry.prepared_main, main_source)!
	write_atomic(entry.prepared_tcc, tcc_source)!
	write_atomic(entry.prepared_prefix, prefix_source)!
	stamp := os.read_file(entry.stamp)!
	write_atomic(entry.prepared_stamp, stamp)!
}

// valid_cgen_prepared_objects restores the object set for one effective compile signature.
pub fn (m &Manager) valid_cgen_prepared_objects(entry CgenEntry, compile_signature string) ?[]string {
	path := '${entry.prepared_objects}.${hash_text(compile_signature)}'
	content := os.read_file(path) or { return none }
	lines := content.split_into_lines()
	if lines.len < 2 {
		return none
	}
	stamp := os.read_file(entry.stamp) or { return none }
	if lines[0] != 'stamp=${hash_text(stamp)}' {
		return none
	}
	objects := lines[1..].filter(it.len > 0)
	if objects.len == 0 || objects.any(!os.is_file(it)) {
		return none
	}
	return objects
}

// write_cgen_prepared_objects publishes the object set for one effective compile signature.
pub fn (m &Manager) write_cgen_prepared_objects(entry CgenEntry, compile_signature string, objects []string) ! {
	stamp := os.read_file(entry.stamp)!
	content := 'stamp=${hash_text(stamp)}\n' + objects.join('\n') + '\n'
	path := '${entry.prepared_objects}.${hash_text(compile_signature)}'
	write_atomic(path, content)!
}

// program_executable_slot returns the path that every artifact of the linked
// executable of one program source set starts with.
fn (m &Manager) program_executable_slot(source_files []string) string {
	return m.cgen_entry(source_files).source.all_before_last('.c')
}

// program_executable_identity is what a build knows of its executable before it
// has generated any C: the inputs of the whole-program C plan, and what decides
// the link besides them.
fn (m &Manager) program_executable_identity(source_files []string, generation_signature string, dependency_inputs map[string]string, link_signature string) ?string {
	source_hash := m.cacheable_source_signature(source_files) or { return none }
	return 'executable_format=${program_executable_format}\n' +
		cgen_entry_stamp(m.dir, m.salt, source_hash, dependency_inputs, generation_signature) +
		'link=${hash_text(link_signature)}\n'
}

// valid_program_executable returns the executable that an earlier build linked from
// the inputs that this build has: the same program sources, module interfaces,
// native inputs and configuration (as for valid_cgen), the same `link_signature`,
// and inputs of the C compiler and of the linker that are the files they were. The
// headers that the compiler read and the files that the link read are compared by
// their metadata, and a path where either looked for a file in vain has to be
// absent still. Such a build has nothing left to generate, compile or link.
pub fn (m &Manager) valid_program_executable(source_files []string, generation_signature string, dependency_inputs map[string]string, link_signature string) ?ProgramExecutable {
	if !m.enabled || source_files.len == 0 {
		return none
	}
	slot := m.program_executable_slot(source_files)
	stamp := os.read_file('${slot}.exe.stamp') or { return none }
	identity := m.program_executable_identity(source_files, generation_signature, dependency_inputs,
		link_signature) or { return none }
	if !stamp.starts_with(identity) {
		if os.getenv('V3_CACHE_TRACE') != '' {
			actual_lines := stamp.split_into_lines()
			expected_lines := identity.split_into_lines()
			mut line := 0
			for line < actual_lines.len && line < expected_lines.len
				&& actual_lines[line] == expected_lines[line] {
				line++
			}
			actual := if line < actual_lines.len { actual_lines[line] } else { '<missing>' }
			expected := if line < expected_lines.len { expected_lines[line] } else { '<missing>' }
			eprintln('  V3 program executable miss: stamp line ${line + 1}: cached=${actual} expected=${expected}')
		}
		trace_program_executable_miss('the inputs of the program changed')
		return none
	}
	mut executable_metadata := ''
	mut pos := identity.len
	for pos < stamp.len {
		line_end := stamp.index_after_('\n', pos)
		if line_end < 0 {
			return none
		}
		line := stamp[pos..line_end]
		pos = line_end + 1
		if line.starts_with('input=') {
			path, metadata := program_executable_stamp_pair(line['input='.len..]) or { return none }
			if file_metadata_signature(path) != metadata {
				trace_program_executable_miss('an input of the compiler or the linker changed: ${path}')
				return none
			}
		} else if line.starts_with('missing=') {
			if os.exists(line['missing='.len..]) {
				trace_program_executable_miss('a file appeared where the compiler or the linker looks: ${line['missing='.len..]}')
				return none
			}
		} else if line.starts_with('executable=') {
			executable_metadata = line['executable='.len..]
		} else if line.starts_with('notices=') {
			// The notices are the rest of the stamp: nothing else follows them.
			length := line['notices='.len..].int()
			if executable_metadata.len == 0 || length != stamp.len - pos
				|| line != 'notices=${length}' {
				return none
			}
			executable := '${slot}_${hash_text(identity)}.exe'
			if file_metadata_signature(executable) != executable_metadata {
				trace_program_executable_miss('the cached executable is not the one that was recorded')
				return none
			}
			return ProgramExecutable{
				path:     executable
				metadata: executable_metadata
				notices:  stamp[pos..]
			}
		} else {
			return none
		}
	}
	return none
}

fn program_executable_stamp_pair(value string) ?(string, string) {
	tab := value.last_index_u8(`\t`)
	if tab <= 0 || tab + 1 >= value.len {
		return none
	}
	return value[..tab], value[tab + 1..]
}

fn trace_program_executable_miss(reason string) {
	if os.getenv('V3_CACHE_TRACE') != '' {
		eprintln('  V3 program executable miss: ${reason}')
	}
}

// restore copies the cached executable to `destination`, through a new file that
// replaces `destination` when it is complete. It reports false, and leaves
// `destination` alone, unless the bytes it copied are those of the executable that
// valid_program_executable found: a build that publishes at the same moment
// replaces that file, and never changes it in place.
pub fn (e &ProgramExecutable) restore(destination string) bool {
	if file_metadata_signature(e.path) != e.metadata {
		return false
	}
	bytes := os.read_bytes(e.path) or { return false }
	if file_metadata_signature(e.path) != e.metadata {
		return false
	}
	tmp := '${destination}.tmp.${tempname.unique_token()}'
	// A linker creates its output with every permission that the umask of the
	// caller leaves: so does this, by asking for all of them.
	mut file := os.open_file(tmp, 'w', 0o777) or { return false }
	written := file.write(bytes) or { -1 }
	file.close()
	if written != bytes.len {
		os.rm(tmp) or {}
		return false
	}
	os.mv(tmp, destination) or {
		os.rm(tmp) or {}
		return false
	}
	return true
}

// discard_program_entries removes the stamps of every whole-program entry of
// `source_files` (C plan, prepared plan, generic and incremental snapshots, linked
// executable). The entry files stay, but no build reads them again until it writes
// them afresh, so the next build generates the program from its sources.
pub fn (m &Manager) discard_program_entries(source_files []string) {
	if !m.enabled || source_files.len == 0 {
		return
	}
	cgen := m.cgen_entry(source_files)
	for stamp in [cgen.stamp, cgen.prepared_stamp, m.generic_program_entry(source_files).stamp,
		m.incremental_program_entry(source_files).stamp,
		'${m.program_executable_slot(source_files)}.exe.stamp'] {
		os.rm(stamp) or {}
	}
}

// write_program_executable keeps a copy of `executable`, which a build has just
// linked, for the next build of the same inputs. `link_files` are the files that
// the C compiler and the linker read besides the C of the build: headers, objects,
// libraries. `link_identities` is the metadata that each of them had when it was
// read, or before, `link_missing` the paths where a file would have been read too
// if it had been there, and `notices` what the build printed about the program, in
// a form that the driver can print again. A file that is no longer what it was
// then, or a path that is no longer absent, may or may not be what was read:
// nothing is kept then. One executable is kept for a program source
// set: the copy of the previous one is removed.
pub fn (m &Manager) write_program_executable(source_files []string, generation_signature string, dependency_inputs map[string]string, link_signature string, link_files []string, link_identities []string, link_missing []string, executable string, notices string) ! {
	if !m.ensure_dir() {
		return error('v3 module cache directory is unavailable')
	}
	if link_files.len != link_identities.len {
		return error('the link inputs have no identities')
	}
	if m.sources_changed_during_build(source_files) {
		return error('a source file changed during the build')
	}
	slot := m.program_executable_slot(source_files)
	identity := m.program_executable_identity(source_files, generation_signature, dependency_inputs,
		link_signature) or { return error('the program sources cannot be cached') }
	mut out := strings.new_builder(identity.len + 256 + link_files.len * 128 + notices.len)
	out.write_string(identity)
	for i, path in link_files {
		metadata := link_identities[i]
		if metadata.len == 0 || path.contains_any('\t\n') {
			return error('link input ${path} cannot be told apart from a changed one')
		}
		if file_metadata_signature(path) != metadata {
			return error('link input ${path} changed while the program was linked')
		}
		out.writeln('input=${path}\t${metadata}')
	}
	for path in link_missing {
		if path.contains_any('\n') {
			return error('library candidate ${path} cannot be recorded')
		}
		if os.exists(path) {
			return error('${path} appeared while the program was linked')
		}
		out.writeln('missing=${path}')
	}
	stamp_path := '${slot}.exe.stamp'
	cached := '${slot}_${hash_text(identity)}.exe'
	// The stamp is the commit marker, and it names the copy by the identity of the
	// build, so that it can never lead to the executable of another build.
	previous := program_executable_of_stamp(os.read_file(stamp_path) or { '' }, slot)
	os.rm(stamp_path) or {}
	if previous.len == 0 {
		// No stamp says which copy the slot holds: a build that was interrupted, or
		// that published while another one did, may have left one behind.
		copy_prefix := os.file_name(slot) + '_'
		for name in os.ls(os.dir(slot)) or { []string{} } {
			if name.starts_with(copy_prefix) && name.ends_with('.exe') {
				os.rm(os.join_path_single(os.dir(slot), name)) or {}
			}
		}
	} else if previous != cached {
		os.rm(previous) or {}
	}
	tmp := '${cached}.tmp.${tempname.unique_token()}'
	defer {
		os.rm(tmp) or {}
	}
	// One read and one write: os.cp moves a file a kilobyte at a time. The copy
	// is data: a build that restores it creates the executable anew.
	os.write_file_array(tmp, os.read_bytes(executable)!)!
	os.mv(tmp, cached)!
	executable_metadata := file_metadata_signature(cached)
	if executable_metadata.len == 0 {
		os.rm(cached) or {}
		return error('the cached executable cannot be told apart from a changed one')
	}
	out.writeln('executable=${executable_metadata}')
	out.writeln('notices=${notices.len}')
	out.write_string(notices)
	write_atomic(stamp_path, out.str())!
}

// program_executable_of_stamp returns the path of the executable that `stamp`
// commits, or '' for a stamp of another format.
fn program_executable_of_stamp(stamp string, slot string) string {
	link := stamp.index('\nlink=') or { return '' }
	identity_end := stamp.index_after_('\n', link + 1)
	if identity_end < 0 || !stamp.starts_with('executable_format=${program_executable_format}\n') {
		return ''
	}
	return '${slot}_${hash_text(stamp[..identity_end + 1])}.exe'
}

// object_publish_entry picks an artifact path before compilation, independent of
// which other processes have already written an object or its stamp. Builds
// that read different inputs cannot overwrite an object another build will link.
pub fn (m &Manager) object_publish_entry(module_name string, source_files []string, compile_signature string, dependency_inputs map[string]string) Entry {
	return m.object_variant_entry_for_key(module_name, source_files, compile_signature,
		object_variant_key(m.dir, m.source_signature(source_files), dependency_inputs))
}

// write_stamp refreshes a cache stamp after the object and header are durable.
// The object is the one of object_publish_entry for the same arguments.
// dependency_inputs maps every transitive imported `.vh` and non-V input path
// to the content signature that the object was compiled against.
pub fn (m &Manager) write_stamp(module_name string, source_files []string, dependency_inputs map[string]string, compile_signature string) ! {
	m.write_object_stamp(m.object_publish_entry(module_name, source_files, compile_signature,
		dependency_inputs), module_name, source_files, dependency_inputs, compile_signature)!
}

// write_object_stamp is write_stamp for the object that a build published in
// `object`, an entry of object_publish_entry.
pub fn (m &Manager) write_object_stamp(object Entry, module_name string, source_files []string, dependency_inputs map[string]string, compile_signature string) ! {
	entry := m.entry(module_name, source_files)
	if m.sources_changed_during_build(source_files) {
		os.rm(object.object_stamp) or {}
		os.rm(entry.object_stamp) or {}
		return
	}
	stamp := object_entry_stamp(m.dir, m.salt, m.source_signature(source_files), dependency_inputs, compile_signature)
	write_atomic(object.object_stamp, stamp)!
	write_atomic(entry.object_stamp, stamp)!
	m.record_object_variant(module_name, source_files, compile_signature, object.object.all_before_last('.o').all_after_last('_'))!
}

// write_reused_stamp records, for a build that links an object which another
// build published, the dependency inputs of its module. The stamp of that object
// keeps the inputs it was built against: rewriting it with a smaller set would
// keep the object from the programs it was built for.
pub fn (m &Manager) write_reused_stamp(module_name string, source_files []string, dependency_inputs map[string]string, compile_signature string) ! {
	if m.sources_changed_during_build(source_files) {
		return
	}
	entry := m.entry(module_name, source_files)
	write_atomic(entry.object_stamp, object_entry_stamp(m.dir, m.salt, m.source_signature(source_files),
		dependency_inputs, compile_signature))!
}

fn write_atomic(path string, content string) ! {
	// The temporary name must be unique per writer, not just per process: a
	// persistent worker pool can publish the same cache path from several
	// threads at once, and `${path}.tmp.${pid}` would collide between them.
	mut tmp := '${path}.tmp.${tempname.unique_token()}'
	$if windows {
		// Publication is a same-directory rename; the staging name does not
		// need to repeat the destination's basename.
		if tmp.len >= 240 {
			tmp = os.join_path_single(os.dir(path), '.tmp.${tempname.compact_unique_token()}')
		}
	}
	defer {
		os.rm(tmp) or {}
	}
	os.write_file(tmp, content)!
	os.mv(tmp, path)!
}

fn entry_stamp(salt string, source_hash string) string {
	return 'format=${cache_format}\nconfig=${hash_text(salt)}\nsource=${source_hash}\n'
}

fn header_entry_stamp(salt string, source_hash string, header string) string {
	return entry_stamp(salt, source_hash) + 'source_bodies=${int(header.contains(source_body_marker))}\n' +
		'recover=${int(header_text_calls_recover(header))}\n'
}

// HeaderStampFlags is what the stamp of a header says about its text.
struct HeaderStampFlags {
	source_bodies  bool
	calls_recover  bool
	auto_str_types []string
}

// auto_str_stamp_prefix starts a line of a header stamp that names the type of an
// auto-str helper that the object of the module calls.
const auto_str_stamp_prefix = 'auto_str='

fn header_stamp_flags(stamp string, expected_entry string) ?HeaderStampFlags {
	if !stamp.starts_with(expected_entry) {
		return none
	}
	// The two flag lines come first; the types of auto-str helpers follow them.
	first_end := stamp.index_after_('\n', expected_entry.len)
	if first_end < 0 {
		return none
	}
	flags_end := stamp.index_after_('\n', first_end + 1)
	if flags_end < 0 {
		return none
	}
	mut flags := header_stamp_flag_lines(stamp[expected_entry.len..flags_end + 1])?
	if flags_end + 1 < stamp.len {
		mut auto_str_types := []string{}
		for line in stamp[flags_end + 1..].split_into_lines() {
			if !line.starts_with(auto_str_stamp_prefix) || line.len == auto_str_stamp_prefix.len {
				return none
			}
			auto_str_types << line[auto_str_stamp_prefix.len..]
		}
		flags = HeaderStampFlags{
			...flags
			auto_str_types: auto_str_types
		}
	}
	return flags
}

fn header_stamp_flag_lines(rest string) ?HeaderStampFlags {
	if rest == 'source_bodies=0\nrecover=0\n' {
		return HeaderStampFlags{}
	}
	if rest == 'source_bodies=1\nrecover=0\n' {
		return HeaderStampFlags{
			source_bodies: true
		}
	}
	if rest == 'source_bodies=0\nrecover=1\n' {
		return HeaderStampFlags{
			calls_recover: true
		}
	}
	if rest == 'source_bodies=1\nrecover=1\n' {
		return HeaderStampFlags{
			source_bodies: true
			calls_recover: true
		}
	}
	return none
}

// cache_dir_dependency_prefix starts the name that a stamp records for a dependency inside
// the cache directory, such as an imported module header. The rest of the name is relative
// to the directory, so a copy of the cache at another path, or a copy restored to the same
// path, is still valid: headers are checked by content once their metadata changes.
const cache_dir_dependency_prefix = '@cache/'

// stamp_dependency_name returns the name under which a stamp records `path`.
fn stamp_dependency_name(dir string, path string) string {
	if dir.len > 0 && path.len > dir.len + 1 && path.starts_with(dir)
		&& (path[dir.len] == `/` || path[dir.len] == `\\`) {
		return cache_dir_dependency_prefix + path[dir.len + 1..]
	}
	return path
}

// stamp_dependency_path returns the path of a dependency that a stamp records as `name`.
fn stamp_dependency_path(dir string, name string) string {
	if name.starts_with(cache_dir_dependency_prefix) {
		return os.join_path(dir, name[cache_dir_dependency_prefix.len..])
	}
	return name
}

fn object_entry_stamp(dir string, salt string, source_hash string, dependency_inputs map[string]string, compile_signature string) string {
	mut out := strings.new_builder(256 + dependency_inputs.len * 96)
	out.write_string(entry_stamp(salt, source_hash))
	out.writeln('compile=${hash_text(compile_signature)}')
	mut paths := dependency_inputs.keys()
	paths.sort()
	for path in paths {
		// A directory of an embedded tree records no metadata, so every check lists its
		// entries again: adding an entry need not change the size of a directory (ext4
		// allocates them in blocks), and within one timestamp tick its times stay the same.
		metadata := if os.is_dir(path) {
			''
		} else {
			file_metadata_signature_from_before_build(path)
		}
		out.writeln('dependency=${stamp_dependency_name(dir, path)}\t${dependency_inputs[path]}\t${metadata}')
	}
	return out.str()
}

fn cgen_entry_stamp(dir string, salt string, source_hash string, dependency_inputs map[string]string, generation_signature string) string {
	mut out := strings.new_builder(256 + dependency_inputs.len * 96)
	out.write_string(entry_stamp(salt, source_hash))
	out.writeln('generation=${hash_text(generation_signature)}')
	mut paths := dependency_inputs.keys()
	paths.sort()
	for path in paths {
		out.writeln('dependency=${stamp_dependency_name(dir, path)}\t${dependency_inputs[path]}')
	}
	return out.str()
}

fn object_stamp_valid(dir string, stamp string, expected_entry string) bool {
	mut dependency_metadata := map[string]string{}
	return object_stamp_valid_with_metadata_cache(dir, stamp, expected_entry, mut dependency_metadata)
}

// A build validates the stamps of dozens of objects, with hundreds of dependencies each that are
// nearly the same ones: the lines are looked at in place, and nothing is copied for those that the
// build has validated before.
@[direct_array_access]
fn object_stamp_valid_with_metadata_cache(dir string, stamp string, expected_entry string, mut dependency_metadata map[string]string) bool {
	if !stamp.starts_with(expected_entry) {
		return false
	}
	mut has_compile_signature := false
	mut start := expected_entry.len
	for start < stamp.len {
		line := stamp_line_at(stamp, start)
		start += line.len + 1
		if line.len == 0 {
			continue
		}
		if line.starts_with('compile=') {
			if has_compile_signature || line.len == 'compile='.len {
				return false
			}
			has_compile_signature = true
			continue
		}
		dependency := parse_object_stamp_dependency_view(dir, line) or { return false }
		current_metadata := dependency_metadata[dependency.path] or {
			metadata := file_metadata_signature(dependency.path.clone())
			dependency_metadata[dependency.path] = metadata
			metadata
		}
		if dependency.metadata.len > 0 && current_metadata == dependency.metadata {
			continue
		}
		// Headers produced later in a cold cache build can have no metadata in an
		// earlier module's stamp. Hash each such dependency only once per compiler
		// run even when it appears in many transitive object stamps.
		signature_key := '\x00${dependency.path}'
		current_signature := dependency_metadata[signature_key] or {
			signature := dependency_signature(dependency.path.clone())
			dependency_metadata[signature_key] = signature
			signature
		}
		if current_signature != dependency.signature {
			if os.getenv('V3_CACHE_TRACE') != '' {
				eprintln('  V3 module cache dependency miss: path=${dependency.path}')
			}
			return false
		}
	}
	return has_compile_signature
}

// stamp_line_at returns the line of `text` that starts at `start`, as a view of it.
@[direct_array_access]
fn stamp_line_at(text string, start int) string {
	mut end := start
	for end < text.len && text[end] != `\n` {
		end++
	}
	// The view is within the text.
	return unsafe { text.substr_unsafe(start, end) }
}

struct ObjectStampDependency {
	path      string
	signature string
	metadata  string
}

// parse_object_stamp_dependency_view is parse_object_stamp_dependency with fields that are views of
// `line`, other than a path in the cache directory.
@[direct_array_access]
fn parse_object_stamp_dependency_view(dir string, line string) ?ObjectStampDependency {
	prefix := 'dependency='
	if !line.starts_with(prefix) {
		return none
	}
	mut metadata_tab := line.len - 1
	for metadata_tab >= prefix.len && line[metadata_tab] != `\t` {
		metadata_tab--
	}
	mut signature_tab := metadata_tab - 1
	for signature_tab >= prefix.len && line[signature_tab] != `\t` {
		signature_tab--
	}
	if signature_tab <= prefix.len || signature_tab + 1 >= metadata_tab {
		return none
	}
	// The views are within the line.
	name := unsafe { line.substr_unsafe(prefix.len, signature_tab) }
	return ObjectStampDependency{
		path:      stamp_dependency_path(dir, name)
		signature: unsafe { line.substr_unsafe(signature_tab + 1, metadata_tab) }
		metadata:  unsafe { line.substr_unsafe(metadata_tab + 1, line.len) }
	}
}

fn parse_object_stamp_dependency(dir string, line string) ?ObjectStampDependency {
	if !line.starts_with('dependency=') {
		return none
	}
	value := line['dependency='.len..]
	metadata_tab := value.last_index_u8(`\t`)
	if metadata_tab <= 0 {
		return none
	}
	path_and_signature := value[..metadata_tab]
	signature_tab := path_and_signature.last_index_u8(`\t`)
	if signature_tab <= 0 || signature_tab + 1 >= path_and_signature.len {
		return none
	}
	return ObjectStampDependency{
		path:      stamp_dependency_path(dir, path_and_signature[..signature_tab])
		signature: path_and_signature[signature_tab + 1..]
		metadata:  value[metadata_tab + 1..]
	}
}

// object_stamp_dependency_mismatch names, for a cache trace, the first expected
// dependency that the stamp lacks or records with another signature.
fn object_stamp_dependency_mismatch(dir string, stamp string, expected map[string]string) string {
	mut actual := map[string]string{}
	for line in stamp.split_into_lines() {
		if line.starts_with('dependency=') {
			dependency := parse_object_stamp_dependency(dir, line) or { return ': malformed stamp' }
			actual[dependency.path] = dependency.signature
		}
	}
	mut paths := expected.keys()
	paths.sort()
	for path in paths {
		if path !in actual {
			return ': stamp lacks ${path}'
		}
		if actual[path] != expected[path] {
			return ': ${path} has another signature'
		}
	}
	return ''
}

// object_stamp_dependencies_match reports whether the stamp has each of the `expected` dependencies,
// once and with the same signature. It can have others.
@[direct_array_access]
fn object_stamp_dependencies_match(dir string, stamp string, expected map[string]string) bool {
	mut matched := 0
	mut previous := ''
	mut start := 0
	for start < stamp.len {
		line := stamp_line_at(stamp, start)
		start += line.len + 1
		if !line.starts_with('dependency=') {
			continue
		}
		dependency := parse_object_stamp_dependency_view(dir, line) or { return false }
		// The dependencies of a stamp are sorted.
		if dependency.path == previous {
			return false
		}
		previous = dependency.path
		signature := expected[dependency.path] or { continue }
		if signature != dependency.signature {
			return false
		}
		matched++
	}
	return matched == expected.len
}

// implicit_header_imports are the imports that the compiler adds to a program. One of them is
// spliced into the module that first needs it, which differs from program to program, or joins a
// header when the C of the module is known (closures).
const implicit_header_imports = ['import sync', 'import v.embed_file',
	'import builtin.closure as __v_builtin_closure_runtime', 'import v.debug as __v_debugger_runtime',
	'import builtin.overflow as __v_builtin_overflow_runtime']

// split_implicit_imports returns `header` without its implicit imports, and these.
fn split_implicit_imports(header string) (string, []string) {
	mut rest := header
	mut imports := []string{}
	// Those that a header got at its end (header_with_implicit_imports_of, and the closure runtime).
	for {
		mut found := false
		for text in implicit_header_imports {
			if rest.ends_with('\n\n' + text + '\n') {
				rest = rest[..rest.len - text.len - 2]
				imports << text
				found = true
			}
		}
		if !found {
			break
		}
	}
	for text in implicit_header_imports {
		spliced := '\n' + text + '\n\n'
		if index := rest.index(spliced) {
			rest = rest[..index + 1] + rest[index + spliced.len..]
			imports << text
		}
	}
	return rest, imports
}

// headers_declare_the_same reports whether two headers of a module differ only in the imports that
// the compiler adds to a program.
pub fn headers_declare_the_same(first string, second string) bool {
	first_declarations, _ := split_implicit_imports(first)
	second_declarations, _ := split_implicit_imports(second)
	return first_declarations == second_declarations
}

// header_with_implicit_imports_of returns `header`, which declares the same as the cached header
// `cached` of the module, with the implicit imports of both. It is the cached text when that has
// them all. Programs that share the module splice these imports into different modules; each of
// them made the header look changed to the others, which discarded the objects of everything that
// imports the module, and built them again. The object of the module can link against any of them.
pub fn header_with_implicit_imports_of(cached string, header string) string {
	_, cached_imports := split_implicit_imports(cached)
	_, imports := split_implicit_imports(header)
	if imports.all(it in cached_imports) {
		return cached
	}
	mut merged := header
	for text in cached_imports {
		if text !in imports {
			merged += '\n' + text + '\n'
		}
	}
	return merged
}

// header_signature returns the stable content signature stored in dependent
// object stamps for a declaration-only module header.
pub fn header_signature(header string) string {
	return hash_text(header)
}

// file_signature returns a stable content signature for a cache input file.
pub fn file_signature(path string) string {
	return memoized_file_hash(path, 'fnv', file_signature_uncached)
}

// file_content_signature signs bytes already read by the compiler in the same
// format as file_signature.
pub fn file_content_signature(data []u8) string {
	return hash_bytes(u64(1469598103934665603), data).hex()
}

// file_signature_uncached reads and signs the current file even if a memo is available.
pub fn file_signature_uncached(path string) string {
	data := os.read_bytes(path) or { return '' }
	return file_content_signature(data)
}

fn sanitize_name(name string) string {
	mut out := strings.new_builder(name.len + 8)
	for c in name.bytes() {
		if (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`)
			|| c == `_` || c == `-` {
			out.write_u8(c)
		} else {
			out.write_u8(`_`)
		}
	}
	return out.str()
}

fn hash_text(value string) string {
	return hash_string(u64(1469598103934665603), value).hex()
}

// hash_bytes continues the hash `initial` over `bytes`, as hash_string does over
// the bytes of a string. It indexes the array as that one indexes the string:
// `for c in bytes` calls array_get for each byte, also with direct_array_access.
@[direct_array_access]
fn hash_bytes(initial u64, bytes []u8) u64 {
	mut hash := initial
	for i in 0 .. bytes.len {
		hash = (hash ^ u64(bytes[i])) * u64(1099511628211)
	}
	return hash
}

// hash_string is hash_bytes over the bytes of `value`, without copying them. Module
// headers are hashed for every cached object that depends on them.
@[direct_array_access]
fn hash_string(initial u64, value string) u64 {
	mut hash := initial
	for i in 0 .. value.len {
		hash = (hash ^ u64(value[i])) * u64(1099511628211)
	}
	return hash
}

// split_generated_c separates a cache-marked monolithic translation unit.
pub fn split_generated_c(source string) !CSplit {
	begin_line := '${c_body_begin}\n'
	mut begin := 0
	if !source.starts_with(begin_line) {
		begin = source.index('\n${begin_line}') or { return error('missing v3 cache body marker') }
		begin++
	}
	body_start := begin + begin_line.len
	end := source.index_after('\n${c_body_end}', body_start) or {
		return error('missing v3 cache body end marker')
	}
	prefix := source[..begin]
	body := source[body_start..end]
	mut module_segments := map[string][]string{}
	mut current := ''
	mut segment_start := 0
	mut pos := 0
	for {
		marker_start := body.index_after(c_module_prefix, pos) or { break }
		if marker_start > 0 && body[marker_start - 1] != `\n` {
			pos = marker_start + c_module_prefix.len
			continue
		}
		line_end := body.index_after('\n', marker_start) or { body.len }
		marker_line := body[marker_start..line_end]
		if !marker_line.ends_with(' */') {
			pos = if line_end < body.len { line_end + 1 } else { body.len }
			continue
		}
		if current.len > 0 {
			module_segments[current] << body[segment_start..marker_start]
		}
		current = marker_line[c_module_prefix.len..marker_line.len - 3].trim_space()
		segment_start = line_end
		pos = if line_end < body.len { line_end + 1 } else { body.len }
	}
	if current.len > 0 && segment_start < body.len {
		module_segments[current] << body[segment_start..]
	}
	mut modules := map[string]string{}
	for name, segments in module_segments {
		modules[name] = segments.join('')
	}
	return CSplit{
		prefix:  prefix
		modules: modules
	}
}

// declaration_header converts the generated owner prefix into a C header for
// cached module translation units. Type definitions and static helpers stay
// local; owner functions and storage become declarations resolved from main.o.
pub fn declaration_header(prefix string) string {
	sections := [
		CDeclarationSection{
			begin: c_native_directives_begin
			end:   c_native_directives_end
			keep:  true
		},
		CDeclarationSection{
			begin: c_source_directives_begin
			end:   c_source_directives_end
		},
		CDeclarationSection{
			begin: c_late_directives_begin
			end:   c_late_directives_end
		},
	]
	mut out := strings.new_builder(prefix.len / 2)
	mut pos := 0
	for pos < prefix.len {
		mut next_pos := prefix.len
		mut selected := -1
		for i, section in sections {
			if absolute := c_standalone_marker_index_after(prefix, section.begin, pos) {
				if absolute < next_pos {
					next_pos = absolute
					selected = i
				}
			}
		}
		if selected < 0 {
			header, _, _ := c_declaration_header(prefix[pos..])
			out.write_string(header)
			break
		}
		if next_pos > pos {
			header, _, _ := c_declaration_header(prefix[pos..next_pos])
			out.write_string(header)
		}
		section := sections[selected]
		body_start := next_pos + section.begin.len
		body_end := c_standalone_marker_index_after(prefix, section.end, body_start) or {
			header, _, _ := c_declaration_header(prefix[next_pos..])
			out.write_string(header)
			break
		}
		if section.keep {
			out.write_string(c_native_declaration_directives(prefix[body_start..body_end]))
		}
		pos = body_end + section.end.len
	}
	return out.str()
}

fn c_standalone_marker_index_after(source string, marker string, start int) ?int {
	mut pos := start
	for pos < source.len {
		idx := source.index_after(marker, pos) or { return none }
		end := idx + marker.len
		if (idx == 0 || source[idx - 1] == `\n`)
			&& (end == source.len || source[end] in [`\n`, `\r`]) {
			return idx
		}
		pos = end
	}
	return none
}

fn cached_c_string_symbol(value string) string {
	mut hash := u64(1469598103934665603)
	for c in value.bytes() {
		hash = (hash ^ u64(c)) * u64(1099511628211)
	}
	return '_v_lit_${value.len}_${hash.hex()}'
}

fn cached_c_escape(value string) string {
	mut out := strings.new_builder(value.len * 2)
	for b in value.bytes() {
		match b {
			`\\` {
				out.write_string('\\\\')
			}
			`"` {
				out.write_string('\\"')
			}
			`\n` {
				out.write_string('\\n')
			}
			`\t` {
				out.write_string('\\t')
			}
			`\r` {
				out.write_string('\\r')
			}
			else {
				if b < 32 || b == 127 {
					out.write_u8(`\\`)
					out.write_u8(u8(`0` + ((b >> 6) & 7)))
					out.write_u8(u8(`0` + ((b >> 3) & 7)))
					out.write_u8(u8(`0` + (b & 7)))
				} else {
					out.write_u8(b)
				}
			}
		}
	}
	return out.str()
}

// rewrite_cached_runtime_strings updates cached C literal symbols as one simultaneous rewrite.
pub fn rewrite_cached_runtime_strings(cached_source string, old_values []string, new_values []string) ?string {
	if old_values.len != new_values.len {
		return none
	}
	mut unchanged_values := map[string]bool{}
	for idx, old_value in old_values {
		if old_value == new_values[idx] {
			unchanged_values[old_value] = true
		}
	}
	mut replacements := map[string]string{}
	for idx, old_value in old_values {
		new_value := new_values[idx]
		if old_value == new_value {
			continue
		}
		// Equal literals share one C symbol. Rewriting that symbol would also
		// change occurrences whose literal stayed the same.
		if unchanged_values[old_value] {
			return none
		}
		if existing := replacements[old_value] {
			if existing != new_value {
				return none
			}
		} else {
			replacements[old_value] = new_value
		}
	}
	if replacements.len == 0 {
		return cached_source.clone()
	}
	mut replacement_values := replacements.keys()
	replacement_values.sort()
	// Definitions are found by symbol: cgen splits a long literal over several
	// lines, so its text is not the single-line form written here.
	units := c_source_units(cached_source)
	mut defined_symbols := map[string]bool{}
	for unit in units {
		if unit.symbol != '' {
			defined_symbols[unit.symbol] = true
		}
	}
	mut symbol_replacements := map[string]string{}
	mut target_definitions := map[string]string{}
	mut target_definitions_present := map[string]bool{}
	mut removed_definition_symbols := map[string]bool{}
	for old_value in replacement_values {
		new_value := replacements[old_value]
		old_symbol := cached_c_string_symbol(old_value)
		if !cached_source.contains(old_symbol) {
			continue
		}
		new_symbol := cached_c_string_symbol(new_value)
		new_definition := 'static const string ${new_symbol} = {(u8*)"${cached_c_escape(new_value)}", ${new_value.len}, 1};'
		if defined_symbols[new_symbol] {
			target_definitions_present[new_symbol] = true
		}
		if defined_symbols[old_symbol] {
			removed_definition_symbols[old_symbol] = true
		}
		symbol_replacements[old_symbol] = new_symbol
		target_definitions[new_symbol] = new_definition
	}
	mut kept := strings.new_builder(cached_source.len)
	for unit in units {
		if unit.symbol != '' && removed_definition_symbols[unit.symbol] {
			continue
		}
		kept.writeln(unit.text)
	}
	mut source := rewrite_c_identifier_tokens(kept.str(), symbol_replacements)
	mut definitions := []string{}
	mut target_symbols := target_definitions.keys()
	target_symbols.sort()
	for target_symbol in target_symbols {
		if !target_definitions_present[target_symbol] || removed_definition_symbols[target_symbol] {
			definitions << target_definitions[target_symbol]
		}
	}
	if definitions.len == 0 {
		return source
	}
	marker_idx := source.index(c_body_begin) or { return none }
	return source[..marker_idx] + definitions.join('\n') + '\n' + source[marker_idx..]
}

fn rewrite_c_identifier_tokens(source string, replacements map[string]string) string {
	if replacements.len == 0 {
		return source.clone()
	}
	mut out := strings.new_builder(source.len)
	mut last := 0
	mut i := 0
	mut quote := u8(0)
	mut escaped := false
	mut line_comment := false
	mut block_comment := false
	for i < source.len {
		c := source[i]
		next := if i + 1 < source.len { source[i + 1] } else { u8(0) }
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			i++
			continue
		}
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
				i += 2
				continue
			}
			i++
			continue
		}
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			i += 2
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			i += 2
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			i++
			continue
		}
		if c_generated_identifier_byte(c) {
			start := i
			i++
			for i < source.len && c_generated_identifier_byte(source[i]) {
				i++
			}
			if replacement := replacements[source[start..i]] {
				out.write_string(source[last..start])
				out.write_string(replacement)
				last = i
			}
			continue
		}
		i++
	}
	if last == 0 {
		return source.clone()
	}
	out.write_string(source[last..])
	return out.str()
}

// CSourceUnit is one line of generated C, or all lines of one generated literal
// definition.
struct CSourceUnit {
	text   string // without the final newline
	symbol string // the generated literal this unit defines, if any
}

// c_source_units splits generated C into lines, keeping each generated literal
// definition in one unit however many lines it spans.
fn c_source_units(source string) []CSourceUnit {
	lines := source.split_into_lines()
	mut units := []CSourceUnit{cap: lines.len}
	mut i := 0
	for i < lines.len {
		symbol := generated_static_string_definition_symbol(lines[i]) or {
			units << CSourceUnit{
				text: lines[i]
			}
			i++
			continue
		}
		end := static_string_definition_end(lines, i, '')
		units << CSourceUnit{
			text:   if end == i + 1 { lines[i] } else { lines[i..end].join('\n') }
			symbol: symbol
		}
		i = end
	}
	return units
}

// static_string_definition_end returns the index just past the last line of the
// generated literal definition that starts at lines[start]. cgen continues a long
// literal in adjacent literals on the following lines, because C compilers limit
// the length of one literal and of one source line. A definition therefore runs to
// the line that ends its initializer; keeping or dropping only its first line
// leaves bare string lines, which no C compiler accepts. Every line of the
// definition begins with prefix.
fn static_string_definition_end(lines []string, start int, prefix string) int {
	mut end := start + 1
	for end < lines.len && !lines[end - 1].trim_space().ends_with(';') {
		next := lines[end]
		if !next.starts_with(prefix) || !next[prefix.len..].trim_space().starts_with('"') {
			break
		}
		end++
	}
	return end
}

// prune_unreferenced_static_string_definitions removes generated string storage
// that is referenced only by the program body. Cached module objects carry
// their own static copies, while the program translation unit retains the full
// prefix. Keeping body-only strings out of the shared dylib prefix makes an
// ordinary program literal edit reuse the same cached dylib.
pub fn prune_unreferenced_static_string_definitions(prefix string) string {
	units := c_source_units(prefix)
	mut references := map[string]int{}
	for unit in units {
		for symbol in generated_string_symbols(unit.text) {
			references[symbol]++
		}
	}
	mut out := strings.new_builder(prefix.len)
	for unit in units {
		if unit.symbol != '' && references[unit.symbol] == 1 {
			continue
		}
		out.writeln(unit.text)
	}
	return out.str()
}

// StaticStringDefinitionSpan is one generated literal definition of an indexed
// C text.
struct StaticStringDefinitionSpan {
	symbol     string
	first_line int
	end_line   int // just past the last line of the definition
	references int // how often the indexed text names the symbol, the definition included
}

// StaticStringIndex is what prune_unreferenced_static_string_definitions reads
// of a C text, taken down once. A build compiles each cached module with the
// declarations of the whole program, so that text is the same for every module
// while the code that follows it is not.
pub struct StaticStringIndex {
	source string
	// False for a text that the index can not answer for: every query is `none`.
	usable bool
	// The offset that each line of `source` starts at, and `source.len` last.
	line_starts []int
	// For each line: -1, or the entry of `line_symbols` for the generated literals
	// that a line outside a definition names.
	line_symbol_index []int
	line_symbols      [][]string
	// For each line: 0 outside a definition, 1 inside one, 2 for the last line of
	// a definition whose initializer does not end there.
	line_kinds  []u8
	definitions []StaticStringDefinitionSpan
	references  map[string]int
}

// new_static_string_index indexes the generated literal definitions and
// references of `source` for StaticStringIndex.prune_unreferenced.
pub fn new_static_string_index(source string) &StaticStringIndex {
	// Offsets stand for lines only in a text that writing its lines back, each
	// with a newline, leaves as it is: one with no `\r`, and (see below) with a
	// newline after its last line.
	if source.contains_u8(`\r`) {
		return &StaticStringIndex{
			source: source
		}
	}
	units := c_source_units(source)
	mut line_starts := []int{cap: units.len + 1}
	mut line_symbol_index := []int{cap: units.len}
	mut line_symbols := [][]string{}
	mut line_kinds := []u8{cap: units.len}
	mut definitions := []StaticStringDefinitionSpan{}
	mut references := map[string]int{}
	mut offset := 0
	for unit in units {
		symbols := generated_string_symbols(unit.text)
		for symbol in symbols {
			references[symbol]++
		}
		first_line := line_symbol_index.len
		line_starts << offset
		for i in 0 .. unit.text.len {
			if unit.text[i] == `\n` {
				line_starts << offset + i + 1
			}
		}
		offset += unit.text.len + 1
		unit_lines := line_starts.len - first_line
		if unit.symbol == '' {
			if symbols.len > 0 {
				line_symbol_index << line_symbols.len
				line_symbols << symbols
			} else {
				line_symbol_index << -1
			}
			line_kinds << 0
			continue
		}
		for _ in 0 .. unit_lines {
			line_symbol_index << -1
			line_kinds << 1
		}
		if !unit.text.trim_space().ends_with(';') {
			line_kinds[line_kinds.len - 1] = 2
		}
		definitions << StaticStringDefinitionSpan{
			symbol:     unit.symbol
			first_line: first_line
			end_line:   first_line + unit_lines
		}
	}
	line_starts << offset
	// The lines add up to the text when its last one ends with a newline. A
	// definition that the text does not end could go on in what follows it.
	if offset != source.len || (line_kinds.len > 0 && line_kinds[line_kinds.len - 1] == 2) {
		return &StaticStringIndex{
			source: source
		}
	}
	for i, definition in definitions {
		definitions[i] = StaticStringDefinitionSpan{
			...definition
			references: references[definition.symbol]
		}
	}
	return &StaticStringIndex{
		source:            source
		usable:            true
		line_starts:       line_starts
		line_symbol_index: line_symbol_index
		line_symbols:      line_symbols
		line_kinds:        line_kinds
		definitions:       definitions
		references:        references
	}
}

// prune_unreferenced returns what prune_unreferenced_static_string_definitions
// returns for `prefix`, the indexed text without its lines `dropped_lines`, and
// `body`, in that order. `dropped_lines` are line numbers of the indexed text,
// from 0 and ascending. The result is `none` when the index can not tell: the
// caller then prunes the joined text.
@[direct_array_access]
pub fn (x &StaticStringIndex) prune_unreferenced(prefix string, dropped_lines []int, body string) ?string {
	if !x.usable || (prefix.len > 0 && prefix[prefix.len - 1] != `\n`) {
		return none
	}
	line_count := x.line_kinds.len
	// Taking a line out must leave every definition with the lines it had: no
	// line of a definition goes, and no line that separates an unfinished
	// definition from what could continue it.
	mut previous := -2
	for line in dropped_lines {
		if line <= previous || line < 0 || line >= line_count || x.line_kinds[line] != 0 {
			return none
		}
		if line > 0 && previous != line - 1 && x.line_kinds[line - 1] == 2 {
			return none
		}
		previous = line
	}
	prefix_units := c_source_units(prefix)
	if prefix_units.len > 0 {
		last := prefix_units[prefix_units.len - 1]
		if last.symbol != '' && !last.text.trim_space().ends_with(';') {
			return none
		}
	}
	body_units := c_source_units(body)
	// How often the text around the indexed one names a literal, less what the
	// dropped lines name.
	mut outside := map[string]int{}
	for unit in prefix_units {
		for symbol in generated_string_symbols(unit.text) {
			outside[symbol]++
		}
	}
	for unit in body_units {
		for symbol in generated_string_symbols(unit.text) {
			outside[symbol]++
		}
	}
	mut dropped_references := false
	for line in dropped_lines {
		index := x.line_symbol_index[line]
		if index >= 0 {
			dropped_references = true
			for symbol in x.line_symbols[index] {
				outside[symbol]--
			}
		}
	}
	mut out := strings.new_builder(prefix.len + x.source.len + body.len)
	for unit in prefix_units {
		if unit.symbol != '' && x.references[unit.symbol] + outside[unit.symbol] == 1 {
			continue
		}
		out.writeln(unit.text)
	}
	// The kept lines of the indexed text are copied in runs. A dropped line is
	// in no definition, so the two ascending lists merge into one.
	mut run_start := 0
	mut next_dropped := 0
	for definition in x.definitions {
		// A definition named twice in the indexed text stays unless a dropped
		// line named it.
		if definition.references != 1 && !dropped_references {
			continue
		}
		if definition.references + outside[definition.symbol] != 1 {
			continue
		}
		for next_dropped < dropped_lines.len && dropped_lines[next_dropped] < definition.first_line {
			x.write_lines(mut out, run_start, dropped_lines[next_dropped])
			run_start = dropped_lines[next_dropped] + 1
			next_dropped++
		}
		x.write_lines(mut out, run_start, definition.first_line)
		run_start = definition.end_line
	}
	for next_dropped < dropped_lines.len {
		x.write_lines(mut out, run_start, dropped_lines[next_dropped])
		run_start = dropped_lines[next_dropped] + 1
		next_dropped++
	}
	x.write_lines(mut out, run_start, line_count)
	for unit in body_units {
		if unit.symbol != '' && x.references[unit.symbol] + outside[unit.symbol] == 1 {
			continue
		}
		out.writeln(unit.text)
	}
	return out.str()
}

// write_lines appends the lines `first` up to `end` of the indexed text.
@[direct_array_access]
fn (x &StaticStringIndex) write_lines(mut out strings.Builder, first int, end int) {
	if end > first {
		// The lines are adjacent bytes of `source`: one copy, no string per line.
		out.write_string(unsafe { x.source.substr_unsafe(x.line_starts[first], x.line_starts[end]) })
	}
}

// static_string_definition_texts returns each generated literal definition of
// source, without its final newline. A definition can span several lines.
pub fn static_string_definition_texts(source string) []string {
	mut definitions := []string{}
	for unit in c_source_units(source) {
		if unit.symbol != '' {
			definitions << unit.text
		}
	}
	return definitions
}

// static_string_definitions returns generated literal storage needed by the
// current program body. Cached dependency declarations omit these records.
pub fn static_string_definitions(source string) string {
	mut out := strings.new_builder(4096)
	for definition in static_string_definition_texts(source) {
		out.writeln(definition)
	}
	return out.str()
}

// without_duplicate_static_string_definitions removes literal storage already
// supplied by an earlier cached C prefix while retaining new body-only literals.
pub fn without_duplicate_static_string_definitions(source string, existing_source string) string {
	if !(source.contains('static string _v_lit_') || source.contains('static const string _v_lit_'))
		|| !(existing_source.contains('static string _v_lit_')
			|| existing_source.contains('static const string _v_lit_')) {
		return source.clone()
	}
	mut existing := map[string]bool{}
	for line in existing_source.split_into_lines() {
		if symbol := generated_static_string_definition_symbol(line) {
			existing[symbol] = true
		}
	}
	mut out := strings.new_builder(source.len)
	for unit in c_source_units(source) {
		if unit.symbol != '' && existing[unit.symbol] {
			continue
		}
		out.writeln(unit.text)
	}
	return out.str()
}

// materialize_cached_body_string_definitions restores body-only string storage
// recorded as cache marker comments. Real definitions in source take precedence.
pub fn materialize_cached_body_string_definitions(source string) string {
	marker := '// V3CACHE_BASELINE '
	if !source.contains(marker) {
		return source.clone()
	}
	lines := source.split_into_lines()
	mut actual_symbols := map[string]bool{}
	for line in lines {
		if line.starts_with(marker) {
			continue
		}
		if symbol := generated_static_string_definition_symbol(line) {
			actual_symbols[symbol] = true
		}
	}
	mut emitted_symbols := map[string]bool{}
	mut out := strings.new_builder(source.len)
	mut i := 0
	for i < lines.len {
		line := lines[i]
		if line.starts_with(marker) {
			if symbol := generated_static_string_definition_symbol(line[marker.len..]) {
				// A long definition is recorded as one marker line per source line.
				end := static_string_definition_end(lines, i, marker)
				if !actual_symbols[symbol] && !emitted_symbols[symbol] {
					for definition_line in lines[i..end] {
						out.writeln(definition_line[marker.len..])
					}
					emitted_symbols[symbol] = true
				}
				i = end
				continue
			}
		}
		if symbol := generated_static_string_definition_symbol(line) {
			end := static_string_definition_end(lines, i, '')
			if !emitted_symbols[symbol] {
				for definition_line in lines[i..end] {
					out.writeln(definition_line)
				}
				emitted_symbols[symbol] = true
			}
			i = end
			continue
		}
		out.writeln(line)
		i++
	}
	return out.str()
}

fn generated_static_string_definition_symbol(line string) ?string {
	// Most lines are not definitions: tell them by their first character, untrimmed.
	if c_line_first_code_byte(line) != `s` {
		return none
	}
	clean := line.trim_space()
	prefix := if clean.starts_with('static const string ') {
		'static const string '
	} else {
		'static string '
	}
	if !clean.starts_with(prefix) {
		return none
	}
	start := prefix.len
	mut end := start
	for end < clean.len && c_generated_identifier_byte(clean[end]) {
		end++
	}
	if end == start || !clean[start..end].starts_with('_v_lit_') {
		return none
	}
	tail := clean[end..].trim_space()
	if !tail.starts_with('=') {
		return none
	}
	return clean[start..end]
}

fn generated_string_symbols(line string) []string {
	mut symbols := []string{}
	mut i := 0
	for i < line.len {
		// Searching from `i` copies nothing of the line, which can be long.
		start := line.index_after_('_v_lit_', i)
		if start < 0 {
			break
		}
		if start > 0 && c_generated_identifier_byte(line[start - 1]) {
			i = start + 1
			continue
		}
		mut end := start + '_v_lit_'.len
		for end < line.len && c_generated_identifier_byte(line[end]) {
			end++
		}
		if end > start + '_v_lit_'.len
			&& (end == line.len || !c_generated_identifier_byte(line[end])) {
			symbols << line[start..end]
		}
		i = end
	}
	return symbols
}

fn c_generated_identifier_byte(c u8) bool {
	return (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`) || c == `_`
}

struct CDeclarationSection {
	begin string
	end   string
	keep  bool
}

fn c_native_declaration_directives(source string) string {
	mut out := strings.new_builder(source.len)
	mut in_block_comment := false
	for line in source.split_into_lines() {
		trimmed := line.trim_space()
		line_starts_in_comment := in_block_comment
		_, _, next_block_comment, _, _ := c_line_braces(line, in_block_comment)
		in_block_comment = next_block_comment
		if !line_starts_in_comment && trimmed.starts_with('#define ') {
			fields := trimmed['#define '.len..].fields()
			name := if fields.len > 0 { fields[0] } else { '' }
			if name.ends_with('_IMPLEMENTATION')
				|| (name.starts_with('SOKOL') && name.ends_with('_IMPL')) {
				out.writeln('/* v3 cache omitted ${name} */')
				continue
			}
		}
		out.writeln(line)
	}
	return c_native_localize_function_definitions(out.str())
}

fn c_native_localize_function_definitions(source string) string {
	mut out := strings.new_builder(source.len + 256)
	mut pending := strings.new_builder(256)
	mut brace_depth := 0
	mut in_block_comment := false
	for raw_line in source.split_into_lines() {
		delta, _, next_comment, last_code, first_open := c_line_braces(raw_line, in_block_comment)
		trimmed := raw_line.trim_space()
		if brace_depth == 0 {
			if pending.len == 0
				&& (in_block_comment || trimmed.len == 0 || trimmed.starts_with('//')
					|| trimmed.starts_with('#')
					|| trim_leading_c_comments(trimmed).len == 0) {
				out.writeln(raw_line)
				in_block_comment = next_comment
				continue
			}
			pending.writeln(raw_line)
			if first_open >= 0 {
				declaration := pending.str()
				current_line_start := declaration.len - raw_line.len - 1
				head :=
					trim_leading_c_comments(declaration[..current_line_start + first_open].trim_space())
				if c_static_declaration_head_is_function(head)
					&& !c_declaration_head_keeps_definition(head)
					&& !c_declaration_head_has_api_decl_macro(head) {
					indent_len := declaration.len - declaration.trim_left(' \t').len
					out.write_string('${declaration[..indent_len]}static ${declaration[indent_len..]}')
				} else {
					out.write_string(declaration)
				}
				brace_depth += delta
				in_block_comment = next_comment
				continue
			}
			if last_code == `;` {
				pending.transfer_to(mut out)
			}
			in_block_comment = next_comment
			continue
		}
		out.writeln(raw_line)
		brace_depth += delta
		in_block_comment = next_comment
	}
	if pending.len > 0 {
		pending.transfer_to(mut out)
	}
	return out.str()
}

fn c_declaration_head_has_api_decl_macro(head string) bool {
	for field in head.fields() {
		name := field.trim('()*')
		if name.ends_with('_API_DECL') {
			return true
		}
	}
	return false
}

// c_source_has_static_storage reports whether a local C input would give cached
// translation units separate copies of static storage.
pub fn c_source_has_static_storage(source string) bool {
	_, has_static_storage, _ := c_declaration_header(source)
	return has_static_storage
}

// c_source_is_replicable reports whether every translation unit can include a
// native input unchanged: it defines no function or variable with external
// linkage and keeps no static storage, so the copies that separate objects get
// can neither collide at link time nor diverge at run time.
pub fn c_source_is_replicable(source string) bool {
	_, has_static_storage, has_function_static_storage, _, _, defines_external_symbols := c_declaration_header_mode(source,
		false)
	if has_static_storage || has_function_static_storage || defines_external_symbols {
		return false
	}
	variables, complete := c_source_static_variable_identifiers(source)
	return complete && variables.len == 0
}

// c_declaration_item_defines_external_symbol reports whether declaration_header had
// to turn a file-scope item into a declaration because it defines a function or a
// variable with external linkage. A plain declaration that only lacks a visible
// `extern` is not one: a macro such as `GC_API` usually supplies that keyword.
fn c_declaration_item_defines_external_symbol(item string, converted string, has_brace bool) bool {
	if converted == item {
		return false
	}
	if has_brace {
		// Weak definitions, such as the `GC_noop1_ptr` helper in V's `gc.h`, are
		// merged by the linker.
		head := item.all_before('{').replace(' ', '')
		return !head.contains('((weak))') && !head.contains('__weak__')
	}
	return c_declaration_item_has_initializer(item)
}

// c_declaration_item_keeps_static_object reports whether a file-scope item defines
// a `static` object rather than a function, whatever its initializer looks like,
// as in `static uint64_t n = UINT64_C(0);` or `static void (*cb)(void);`.
fn c_declaration_item_keeps_static_object(item string, has_brace bool) bool {
	clean := trim_leading_c_comments(item.trim_space())
	if !clean.starts_with('static') || clean.len == 6 || !clean[6].is_space() {
		return false
	}
	head := if has_brace { clean.all_before('{') } else { clean }
	if c_declaration_item_has_initializer(head) {
		return true
	}
	// An array size such as `[sizeof(int)]` does not make the item a function.
	mut first_paren := -1
	mut bracket_depth := 0
	for i, c in head {
		if c == `[` {
			bracket_depth++
		} else if c == `]` && bracket_depth > 0 {
			bracket_depth--
		} else if c == `(` && bracket_depth == 0 {
			first_paren = i
			break
		}
	}
	if first_paren < 0 {
		return true
	}
	// `static void (*callback)(void);` declares a pointer object, while a function
	// declarator names the function before its parameter list.
	return !has_brace && head[first_paren + 1..].trim_left(' \t').starts_with('*')
}

// c_declaration_item_has_initializer reports whether a declaration assigns a value
// outside parentheses, brackets, literals and comments.
fn c_declaration_item_has_initializer(item string) bool {
	mut depth := 0
	mut i := 0
	for i < item.len {
		c := item[i]
		if c == `/` && i + 1 < item.len && item[i + 1] == `/` {
			i = item.index_after('\n', i) or { return false }
			continue
		}
		if c == `/` && i + 1 < item.len && item[i + 1] == `*` {
			end := item.index_after('*/', i + 2) or { return false }
			i = end + 2
			continue
		}
		if c == `"` || c == `\'` {
			i++
			for i < item.len && item[i] != c {
				if item[i] == `\\` {
					i++
				}
				i++
			}
			i++
			continue
		}
		if c in [`(`, `[`] {
			depth++
		} else if c in [`)`, `]`] && depth > 0 {
			depth--
		} else if c == `=` && depth == 0 {
			prev := if i > 0 { item[i - 1] } else { ` ` }
			next := if i + 1 < item.len { item[i + 1] } else { ` ` }
			if next != `=` && prev !in [`=`, `!`, `<`, `>`] {
				return true
			}
		}
		i++
	}
	return false
}

// c_source_declares_types reports whether a local C input defines a type whose
// declaration may be required by generated V declarations in another cache unit.
pub fn c_source_declares_types(source string) bool {
	_, _, declares_types := c_declaration_header(source)
	return declares_types
}

// c_source_function_identifiers returns C functions defined or declared at file scope.
pub fn c_source_function_identifiers(source string) map[string]bool {
	identifiers, _ := c_source_function_identifiers_with_status(source)
	return identifiers
}

// c_source_function_identifiers_with_status returns file-scope C function names
// and whether every function declaration could be classified.
pub fn c_source_function_identifiers_with_status(source string) (map[string]bool, bool) {
	return c_source_function_identifiers_mode(source, false)
}

// c_source_static_function_identifiers_with_status returns file-scope static C function
// names and whether every potentially static function declaration could be classified.
pub fn c_source_static_function_identifiers_with_status(source string) (map[string]bool, bool) {
	return c_source_function_identifiers_mode(source, true)
}

fn c_source_function_identifiers_mode(source string, static_only bool) (map[string]bool, bool) {
	mut identifiers := map[string]bool{}
	mut parameter_macros := map[string]bool{}
	mut complete := true
	mut pending := strings.new_builder(256)
	mut pending_old_style := false
	mut brace_depth := 0
	mut in_block_comment := false
	for raw_line in source.split_into_lines() {
		trimmed := raw_line.trim_space()
		if brace_depth == 0 && trimmed.starts_with('#') {
			c_record_function_like_macro(trimmed, mut parameter_macros)
			continue
		}
		if brace_depth == 0 {
			pending.writeln(raw_line)
		}
		delta, _, next_comment, last_code, first_open := c_line_braces(raw_line, in_block_comment)
		in_block_comment = next_comment
		if brace_depth == 0 && first_open >= 0 {
			declaration := pending.str()
			current_line_start := declaration.len - raw_line.len - 1
			head :=
				trim_leading_c_comments(declaration[..current_line_start + first_open].trim_space())
			if c_static_declaration_head_is_function(head) {
				if identifier := c_function_declaration_identifier_with_parameter_macros(head, parameter_macros) {
					is_ambiguous := c_function_declaration_identifier_is_ambiguous(head, identifier)
					if !static_only || c_has_static_storage_class(head) {
						identifiers[identifier] = true
					}
					if is_ambiguous {
						complete = false
					}
				} else if !static_only || c_has_static_storage_class(head) {
					complete = false
				}
			}
			pending_old_style = false
		}
		brace_depth += delta
		if brace_depth <= 0 && (first_open >= 0 || last_code == `;`) {
			brace_depth = 0
			if first_open < 0 && last_code == `;`
				&& c_pending_has_old_style_parameter_declaration(pending.after(0)) {
				pending_old_style = true
			} else {
				pending.clear()
				pending_old_style = false
			}
		}
	}
	if pending_old_style {
		complete = false
	}
	unsafe { pending.free() }
	return identifiers, complete
}

fn c_record_function_like_macro(directive string, mut macros map[string]bool) {
	clean := directive.trim_left('#').trim_space()
	if clean.starts_with('undef ') {
		macros.delete(clean['undef '.len..].trim_space().fields()[0] or { '' })
		return
	}
	if !clean.starts_with('define ') {
		return
	}
	declarator := clean['define '.len..].trim_space().fields()[0] or { return }
	open := declarator.index_u8(`(`)
	if open > 0 {
		macros[declarator[..open]] = true
	} else {
		macros.delete(declarator)
	}
}

fn c_pending_has_old_style_parameter_declaration(declaration string) bool {
	clean := trim_leading_c_comments(declaration.trim_space())
	identifier := c_function_declaration_identifier(clean) or { return false }
	mut open := -1
	mut i := 0
	for i + identifier.len <= clean.len {
		if clean[i..i + identifier.len] != identifier {
			i++
			continue
		}
		before := if i > 0 { clean[i - 1] } else { u8(0) }
		after_name := if i + identifier.len < clean.len {
			clean[i + identifier.len]
		} else {
			u8(0)
		}
		if c_generated_identifier_byte(before) || c_generated_identifier_byte(after_name) {
			i += identifier.len
			continue
		}
		mut after := i + identifier.len
		for after < clean.len && clean[after].is_space() {
			after++
		}
		if after < clean.len && clean[after] == `(` {
			open = after
			break
		}
		i += identifier.len
	}
	if open < 0 {
		return false
	}
	mut close := -1
	mut depth := 0
	for pos in open .. clean.len {
		if clean[pos] == `(` {
			depth++
		} else if clean[pos] == `)` {
			depth--
			if depth == 0 {
				close = pos
				break
			}
		}
	}
	if close < 0 {
		return false
	}
	mut parameter_names := []string{}
	for raw_parameter in c_split_top_level_declarators(clean[open + 1..close]) {
		parameter := trim_leading_c_comments(raw_parameter.trim_space())
		if parameter.len == 0 || !((parameter[0] >= `a` && parameter[0] <= `z`)
			|| (parameter[0] >= `A` && parameter[0] <= `Z`) || parameter[0] == `_`) {
			return false
		}
		for c in parameter.bytes() {
			if !c_generated_identifier_byte(c) {
				return false
			}
		}
		parameter_names << parameter
	}
	if parameter_names.len == 0 {
		return false
	}
	declarations := clean[close + 1..].trim_space()
	if declarations.len == 0 {
		return false
	}
	return parameter_names.any(c_code_contains_identifier(declarations, it))
}

fn c_function_declaration_identifier_is_ambiguous(head string, identifier string) bool {
	clean := trim_leading_c_comments(head.trim_space())
	if identifier.len == 0 || !clean.starts_with(identifier) {
		return false
	}
	rest := clean[identifier.len..].trim_left(' \t\r\n')
	// A definition headed only by `NAME(...)` can be an old implicit-int
	// declaration, but in cache inputs it is commonly a function-like macro
	// that emits the real storage class, return type, and function name.
	return rest.starts_with('(')
}

fn c_function_candidate_has_return_type(head string, candidate_start int) bool {
	if candidate_start <= 0 {
		return false
	}
	prefix := head[..candidate_start]
	mut paren_depth := 0
	mut quote := u8(0)
	mut escaped := false
	mut block_comment := false
	mut line_comment := false
	mut i := 0
	for i < prefix.len {
		c := prefix[i]
		next := if i + 1 < prefix.len { prefix[i + 1] } else { u8(0) }
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
				i += 2
			} else {
				i++
			}
			continue
		}
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			i++
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			i += 2
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			i += 2
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			i++
			continue
		}
		if c == `(` {
			paren_depth++
			i++
			continue
		}
		if c == `)` && paren_depth > 0 {
			paren_depth--
			i++
			continue
		}
		if paren_depth == 0 && ((c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || c == `_`) {
			mut end := i + 1
			for end < prefix.len && c_generated_identifier_byte(prefix[end]) {
				end++
			}
			name := prefix[i..end]
			if name !in ['static', 'extern', 'inline', '__inline', '__inline__', '_Noreturn', 'const',
				'volatile', 'restrict', '__restrict', '__restrict__', 'register', 'auto', 'constexpr',
				'thread_local', '_Thread_local', '__thread', '__attribute', '__attribute__',
				'__declspec', '__declspec__', '_Alignas', 'alignas'] {
				return true
			}
			i = end
			continue
		}
		i++
	}
	return false
}

fn c_balanced_parenthesis_close(value string, open int) ?int {
	if open < 0 || open >= value.len || value[open] != `(` {
		return none
	}
	mut depth := 0
	mut quote := u8(0)
	mut escaped := false
	mut block_comment := false
	mut line_comment := false
	mut i := open
	for i < value.len {
		c := value[i]
		next := if i + 1 < value.len { value[i + 1] } else { u8(0) }
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
				i += 2
			} else {
				i++
			}
			continue
		}
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			i++
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			i += 2
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			i += 2
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			i++
			continue
		}
		if c == `(` {
			depth++
		} else if c == `)` {
			depth--
			if depth == 0 {
				return i
			}
		}
		i++
	}
	return none
}

fn c_unwrap_redundant_declarator_parentheses(value string) string {
	mut clean := trim_leading_c_comments(value.trim_space())
	for clean.starts_with('(') {
		close := c_balanced_parenthesis_close(clean, 0) or { break }
		if trim_leading_c_comments(clean[close + 1..].trim_space()).len != 0 {
			break
		}
		clean = trim_leading_c_comments(clean[1..close].trim_space())
	}
	return clean
}

fn c_declarator_without_leading_attributes(value string) ?string {
	mut clean := trim_leading_c_comments(value.trim_space())
	for {
		mut attribute_len := 0
		for attribute in ['__attribute__', '__attribute', '__declspec__', '__declspec'] {
			if clean.starts_with(attribute) && (clean.len == attribute.len
				|| !c_generated_identifier_byte(clean[attribute.len])) {
				attribute_len = attribute.len
				break
			}
		}
		if attribute_len == 0 {
			return clean
		}
		rest := trim_leading_c_comments(clean[attribute_len..].trim_space())
		if !rest.starts_with('(') {
			return none
		}
		close := c_balanced_parenthesis_close(rest, 0) or { return none }
		clean = trim_leading_c_comments(rest[close + 1..].trim_space())
	}
	return clean
}

fn c_attributed_declarator_identifier(value string) ?string {
	mut clean := c_unwrap_redundant_declarator_parentheses(value)
	clean = c_declarator_without_leading_attributes(clean) or { return none }
	clean = c_unwrap_redundant_declarator_parentheses(clean)
	if clean.len == 0 || !((clean[0] >= `a` && clean[0] <= `z`)
		|| (clean[0] >= `A` && clean[0] <= `Z`) || clean[0] == `_`) {
		return none
	}
	mut name_end := 1
	for name_end < clean.len && c_generated_identifier_byte(clean[name_end]) {
		name_end++
	}
	rest := c_declarator_without_leading_attributes(clean[name_end..]) or { return none }
	if rest.len != 0 {
		return none
	}
	return clean[..name_end]
}

fn c_pointer_return_function_declarator_identifier(value string) ?string {
	mut clean := c_declarator_without_leading_attributes(value) or { return none }
	for clean.starts_with('*') {
		clean = c_declarator_without_leading_attributes(clean[1..]) or { return none }
	}
	if !clean.starts_with('(') {
		return c_function_declaration_identifier(clean)
	}
	close := c_balanced_parenthesis_close(clean, 0) or { return none }
	if !trim_leading_c_comments(clean[close + 1..].trim_space()).starts_with('(') {
		return none
	}
	return c_attributed_declarator_identifier(clean[..close + 1])
}

fn c_parenthesized_function_declarator_identifier(head string, open int, close int) ?string {
	if open < 0 || close <= open + 1 || !c_function_candidate_has_return_type(head, open) {
		return none
	}
	mut inner := c_unwrap_redundant_declarator_parentheses(head[open + 1..close])
	inner = c_declarator_without_leading_attributes(inner) or { return none }
	if inner.starts_with('*') {
		identifier := c_pointer_return_function_declarator_identifier(inner) or { return none }
		tail := trim_leading_c_comments(head[close + 1..].trim_space())
		if !tail.starts_with('(') {
			return none
		}
		return identifier
	}
	identifier := c_attributed_declarator_identifier(inner) or { return none }
	tail := trim_leading_c_comments(head[close + 1..].trim_space())
	if !tail.starts_with('(') {
		return none
	}
	return identifier
}

fn c_function_declaration_identifier(head string) ?string {
	return c_function_declaration_identifier_with_parameter_macros(head, map[string]bool{})
}

fn c_function_declaration_identifier_with_parameter_macros(head string, parameter_macros map[string]bool) ?string {
	mut candidate := ''
	mut candidate_start := -1
	mut candidate_tail_end := -1
	mut top_level_open := -1
	mut paren_depth := 0
	mut top_level_updates_candidate_tail := false
	mut previous_top_level_identifier := ''
	mut previous_top_level_identifier_start := -1
	mut last_top_level_identifier := ''
	mut last_top_level_identifier_start := -1
	mut quote := u8(0)
	mut escaped := false
	mut block_comment := false
	mut line_comment := false
	mut i := 0
	for i < head.len {
		c := head[i]
		next := if i + 1 < head.len { head[i + 1] } else { u8(0) }
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
				i += 2
			} else {
				i++
			}
			continue
		}
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			i++
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			i += 2
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			i += 2
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			i++
			continue
		}
		if paren_depth == 0 && ((c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || c == `_`) {
			start := i
			i++
			for i < head.len && c_generated_identifier_byte(head[i]) {
				i++
			}
			previous_top_level_identifier = last_top_level_identifier
			previous_top_level_identifier_start = last_top_level_identifier_start
			last_top_level_identifier = head[start..i]
			last_top_level_identifier_start = start
			continue
		}
		if c == `(` {
			if paren_depth == 0 {
				top_level_open = i
				top_level_updates_candidate_tail = candidate.len > 0
				mut end := i
				for end > 0 && head[end - 1].is_space() {
					end--
				}
				mut start := end
				for start > 0 && c_generated_identifier_byte(head[start - 1]) {
					start--
				}
				if start < end {
					mut name := head[start..end]
					mut name_start := start
					if parameter_macros[name]
						&& name !in ['__attribute', '__attribute__', '__declspec', '__declspec__',
							'__asm', '__asm__', '_Alignas', 'alignas'] && last_top_level_identifier == name
						&& previous_top_level_identifier.len > 0
						&& previous_top_level_identifier !in ['auto', 'char', 'const', 'double',
							'enum', 'extern', 'float', 'inline', 'int', 'long', 'register', 'short',
							'signed', 'static', 'struct', 'typedef', 'union', 'unsigned', 'void',
							'volatile', '_Bool'] && c_function_candidate_has_return_type(head, previous_top_level_identifier_start) {
						name = previous_top_level_identifier
						name_start = previous_top_level_identifier_start
					}
					if name !in ['__attribute', '__attribute__', '__declspec', '__declspec__',
						'__asm', '__asm__', '_Alignas', 'alignas'] {
						is_suffix := candidate.len > 0 && candidate_tail_end >= 0
							&& trim_leading_c_comments(head[candidate_tail_end + 1..i].trim_space()).trim_space() == name
							&& c_function_candidate_has_return_type(head, candidate_start)
						if !is_suffix {
							candidate = name
							candidate_start = name_start
						}
						top_level_updates_candidate_tail = true
					}
				}
			}
			paren_depth++
		} else if c == `)` && paren_depth > 0 {
			paren_depth--
			if paren_depth == 0 {
				if identifier := c_parenthesized_function_declarator_identifier(head, top_level_open, i) {
					candidate = identifier
					candidate_start = top_level_open
					candidate_tail_end = i
					top_level_updates_candidate_tail = false
				} else if top_level_updates_candidate_tail {
					candidate_tail_end = i
					top_level_updates_candidate_tail = false
				}
			}
		}
		i++
	}
	if candidate.len == 0 {
		return none
	}
	return candidate
}

// c_source_static_variable_identifiers returns file-scope static variable names
// and whether every such declaration could be classified.
pub fn c_source_static_variable_identifiers(source string) (map[string]bool, bool) {
	mut identifiers := map[string]bool{}
	mut complete := true
	mut pending := strings.new_builder(256)
	mut brace_depth := 0
	mut item_has_brace := false
	mut item_is_function := false
	mut in_block_comment := false
	mut in_preprocessor_directive := false
	mut in_objc_declaration := false
	for raw_line in source.split_into_lines() {
		trimmed := raw_line.trim_space()
		if in_preprocessor_directive || trimmed.starts_with('#') {
			in_preprocessor_directive = raw_line.trim_right(' \t\r').ends_with('\\')
			continue
		}
		if in_objc_declaration {
			if trimmed.starts_with('@end') {
				in_objc_declaration = false
			}
			continue
		}
		if trimmed.starts_with('@interface')
			|| trimmed.starts_with('@implementation')
			|| (trimmed.starts_with('@protocol') && !trimmed.ends_with(';')) {
			in_objc_declaration = true
			continue
		}
		if brace_depth == 0 && trimmed.starts_with('@') {
			continue
		}
		if brace_depth == 0 || !item_is_function {
			pending.writeln(raw_line)
		}
		delta, _, next_comment, last_code, first_open := c_line_braces(raw_line, in_block_comment)
		in_block_comment = next_comment
		if brace_depth == 0 && first_open >= 0 {
			declaration := pending.after(0)
			current_line_start := declaration.len - raw_line.len - 1
			head :=
				trim_leading_c_comments(declaration[..current_line_start + first_open].trim_space())
			item_is_function = c_static_declaration_head_is_function(head)
			item_has_brace = true
		}
		brace_depth += delta
		if item_is_function {
			if brace_depth <= 0 {
				brace_depth = 0
				pending.clear()
				item_has_brace = false
				item_is_function = false
			}
			continue
		}
		if brace_depth == 0 && item_has_brace && last_code == `}` {
			declaration := pending.after(0)
			if block := c_extern_c_block(declaration) {
				nested_identifiers, nested_complete :=
					c_source_static_variable_identifiers(block.inner)
				for identifier, present in nested_identifiers {
					if present {
						identifiers[identifier] = true
					}
				}
				complete = complete && nested_complete
				pending.clear()
				item_has_brace = false
				continue
			}
			clean_declaration := trim_leading_c_comments(declaration.trim_space())
			brace := clean_declaration.index_u8(`{`)
			if brace >= 0 && !c_has_static_storage_class(clean_declaration[..brace]) {
				pending.clear()
				item_has_brace = false
				continue
			}
			if os.getenv('V3_CACHE_TRACE') != '' {
				trace_declaration := declaration.trim_space().replace('\n', ' ')
				eprintln('  V3 module cache incomplete static braced item: ${trace_declaration[..int_min(trace_declaration.len, 400)]}')
			}
			complete = false
			pending.clear()
			item_has_brace = false
			continue
		}
		if brace_depth > 0 || last_code != `;` {
			continue
		}
		declaration := pending.str()
		if block := c_extern_c_block(declaration) {
			nested_identifiers, nested_complete := c_source_static_variable_identifiers(block.inner)
			for identifier, present in nested_identifiers {
				if present {
					identifiers[identifier] = true
				}
			}
			complete = complete && nested_complete
		} else if c_declaration_item_has_static_storage(declaration, item_has_brace) {
			declaration_identifiers := c_static_variable_declaration_identifiers(declaration)
			if declaration_identifiers.len == 0 {
				if os.getenv('V3_CACHE_TRACE') != '' {
					eprintln('  V3 module cache incomplete static variable declaration: ${declaration.trim_space().replace('\n', ' ')}')
				}
				complete = false
			}
			for identifier in declaration_identifiers {
				identifiers[identifier] = true
			}
		}
		brace_depth = 0
		pending.clear()
		item_has_brace = false
	}
	unsafe { pending.free() }
	return identifiers, complete
}

fn c_static_variable_declaration_identifiers(declaration string) []string {
	mut clean := trim_leading_c_comments(declaration.trim_space()).trim_right(';').trim_space()
	clean = c_declarator_without_leading_attributes(clean) or { return [] }
	if clean.len == 0 {
		return []
	}
	mut identifiers := []string{}
	for part in c_split_top_level_declarators(clean) {
		mut declarator := part.trim_space()
		if eq := c_top_level_assign_index(declarator) {
			declarator = declarator[..eq].trim_space()
		}
		for suffix in ['__attribute__', '__declspec', '__asm__', '__asm', 'asm'] {
			if pos := c_declaration_annotation_index(declarator, suffix) {
				declarator = declarator[..pos].trim_space()
			}
		}
		bracket := declarator.index_u8(`[`)
		if bracket > 0 {
			declarator = declarator[..bracket].trim_space()
		}
		if identifier := c_static_variable_declarator_identifier(declarator) {
			identifiers << identifier
		}
	}
	return identifiers
}

fn c_declaration_annotation_index(declaration string, name string) ?int {
	mut offset := 0
	for offset < declaration.len {
		relative := declaration[offset..].index(name) or { return none }
		pos := offset + relative
		end := pos + name.len
		if (pos == 0 || !c_generated_identifier_byte(declaration[pos - 1]))
			&& (end == declaration.len || !c_generated_identifier_byte(declaration[end])) {
			return pos
		}
		offset = end
	}
	return none
}

fn c_static_variable_declarator_identifier(declarator string) ?string {
	mut clean_declarator := declarator
	for marker in ['//', '/*'] {
		if pos := clean_declarator.index(marker) {
			clean_declarator = clean_declarator[..pos]
		}
	}
	mut offset := 0
	for offset < clean_declarator.len {
		relative := clean_declarator[offset..].index('(*') or { break }
		mut start := offset + relative + 2
		for start < clean_declarator.len && clean_declarator[start].is_space() {
			start++
		}
		mut end := start
		for end < clean_declarator.len && c_generated_identifier_byte(clean_declarator[end]) {
			end++
		}
		if end > start {
			return clean_declarator[start..end]
		}
		offset = start
	}
	mut candidate := ''
	mut i := 0
	for i < clean_declarator.len {
		if !c_generated_identifier_byte(clean_declarator[i]) || clean_declarator[i].is_digit() {
			i++
			continue
		}
		start := i
		i++
		for i < clean_declarator.len && c_generated_identifier_byte(clean_declarator[i]) {
			i++
		}
		candidate = clean_declarator[start..i]
	}
	if candidate.len == 0
		|| candidate in ['auto', 'char', 'const', 'double', 'enum', 'extern', 'float', 'inline',
			'int', 'long', 'register', 'short', 'signed', 'static', 'struct', 'typedef', 'union',
			'unsigned', 'void', 'volatile', '_Bool'] {
		return none
	}
	return candidate
}

// c_source_typedef_identifiers returns file-scope C typedef aliases.
pub fn c_source_typedef_identifiers(source string) map[string]bool {
	mut identifiers := map[string]bool{}
	mut brace_depth := 0
	mut paren_depth := 0
	mut bracket_depth := 0
	mut function_depth := 0
	mut item_start := 0
	mut typedef_start := -1
	mut typedef_brace_depth := 0
	mut quote := u8(0)
	mut escaped := false
	mut in_block_comment := false
	mut line_comment := false
	mut i := 0
	for i < source.len {
		c := source[i]
		next := if i + 1 < source.len { source[i + 1] } else { u8(0) }
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if in_block_comment {
			if c == `*` && next == `/` {
				in_block_comment = false
				i += 2
			} else {
				i++
			}
			continue
		}
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			i++
			continue
		}
		if c == `/` && next == `*` {
			in_block_comment = true
			i += 2
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			i += 2
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			i++
			continue
		}
		if c == `#` && c_source_line_prefix_is_space(source, i) {
			for i < source.len {
				for i < source.len && source[i] != `\n` {
					i++
				}
				mut last := i
				for last > 0 && source[last - 1] in [` `, `\t`, `\r`] {
					last--
				}
				if last == 0 || source[last - 1] != `\\` || i >= source.len {
					break
				}
				i++
			}
			item_start = i
			continue
		}
		if c_generated_identifier_byte(c) && !c.is_digit() {
			start := i
			i++
			for i < source.len && c_generated_identifier_byte(source[i]) {
				i++
			}
			if function_depth == 0 && paren_depth == 0 && bracket_depth == 0 && typedef_start < 0
				&& source[start..i] == 'typedef' {
				typedef_start = start
				typedef_brace_depth = brace_depth
			}
			continue
		}
		match c {
			`(` {
				paren_depth++
			}
			`)` {
				paren_depth--
			}
			`[` {
				bracket_depth++
			}
			`]` {
				bracket_depth--
			}
			`{` {
				if function_depth == 0 && brace_depth == 0 && typedef_start < 0 {
					head := trim_leading_c_comments(source[item_start..i].trim_space())
					if c_static_declaration_head_is_function(head) {
						function_depth = 1
					}
				} else if function_depth > 0 {
					function_depth++
				}
				brace_depth++
			}
			`}` {
				if brace_depth > 0 {
					brace_depth--
				}
				if function_depth > 0 {
					function_depth--
					if function_depth == 0 {
						item_start = i + 1
					}
				} else if brace_depth == 0 && typedef_start < 0 {
					// Macro-decorated function heads are not always recognizable. Once
					// their outer block closes, do not rescan that whole body as the
					// prefix of every following declaration.
					item_start = i + 1
				}
			}
			`;` {
				if typedef_start >= 0 && brace_depth == typedef_brace_depth && paren_depth == 0
					&& bracket_depth == 0 {
					for identifier in c_typedef_declaration_identifiers(source[typedef_start..i + 1]) {
						identifiers[identifier] = true
					}
					typedef_start = -1
				}
				if function_depth == 0 {
					item_start = i + 1
				}
			}
			else {}
		}
		i++
	}
	return identifiers
}

fn c_source_line_prefix_is_space(source string, pos int) bool {
	mut start := pos
	for start > 0 && source[start - 1] != `\n` {
		start--
	}
	return source[start..pos].trim_space().len == 0
}

fn c_typedef_declaration_identifiers(declaration string) []string {
	clean := trim_leading_c_comments(declaration.trim_space()).trim_right(';').trim_space()
	if clean.len == 0 {
		return []
	}
	mut identifiers := []string{}
	for part in c_split_top_level_declarators(clean) {
		mut declarator := part.trim_space()
		for suffix in ['__attribute__', '__declspec', '__asm__', '__asm', 'asm'] {
			if pos := c_declaration_annotation_index(declarator, suffix) {
				declarator = declarator[..pos].trim_space()
			}
		}
		bracket := declarator.index_u8(`[`)
		if bracket > 0 {
			declarator = declarator[..bracket].trim_space()
		}
		if identifier := c_static_variable_declarator_identifier(declarator) {
			identifiers << identifier
		} else if identifier := c_function_declaration_identifier(declarator) {
			identifiers << identifier
		}
	}
	return identifiers
}

// c_source_type_identifiers returns C typedef aliases and named aggregate tags.
pub fn c_source_type_identifiers(source string) map[string]bool {
	mut identifiers := map[string]bool{}
	mut tokens := []string{}
	mut i := 0
	for i < source.len {
		if !c_generated_identifier_byte(source[i]) || source[i].is_digit() {
			i++
			continue
		}
		start := i
		i++
		for i < source.len && c_generated_identifier_byte(source[i]) {
			i++
		}
		tokens << source[start..i]
	}
	for idx, token in tokens {
		if token in ['struct', 'union', 'enum'] && idx + 1 < tokens.len {
			identifiers[tokens[idx + 1]] = true
		}
	}
	mut offset := 0
	for offset < source.len {
		relative := source[offset..].index('typedef') or { break }
		start := offset + relative
		before_ok := start == 0 || !c_generated_identifier_byte(source[start - 1])
		after := start + 'typedef'.len
		after_ok := after >= source.len || !c_generated_identifier_byte(source[after])
		if !before_ok || !after_ok {
			offset = after
			continue
		}
		mut end := after
		mut brace_depth := 0
		mut paren_depth := 0
		for end < source.len {
			match source[end] {
				`{` {
					brace_depth++
				}
				`}` {
					if brace_depth > 0 {
						brace_depth--
					}
				}
				`(` {
					paren_depth++
				}
				`)` {
					if paren_depth > 0 {
						paren_depth--
					}
				}
				`;` {
					if brace_depth == 0 && paren_depth == 0 {
						break
					}
				}
				else {}
			}
			end++
		}
		if end >= source.len {
			break
		}
		declaration := source[after..end]
		mut alias_end := declaration.len
		for alias_end > 0 && !c_generated_identifier_byte(declaration[alias_end - 1]) {
			alias_end--
		}
		mut alias_start := alias_end
		for alias_start > 0 && c_generated_identifier_byte(declaration[alias_start - 1]) {
			alias_start--
		}
		if alias_start < alias_end {
			identifiers[declaration[alias_start..alias_end]] = true
		}
		offset = end + 1
	}
	return identifiers
}

// c_source_type_declarations keeps preprocessor context and C type declarations,
// while omitting function bodies, function declarations, and storage.
pub fn c_source_type_declarations(source string) string {
	header, _ := c_source_type_declarations_with_status(source)
	return header
}

// c_source_type_declarations_with_status also reports whether every declaration-like
// file-scope macro invocation could be classified.
pub fn c_source_type_declarations_with_status(source string) (string, bool) {
	header, _, _, _, complete, _ := c_declaration_header_mode(source, true)
	return header, complete
}

fn c_declaration_header(prefix string) (string, bool, bool) {
	header, has_static_storage, _, declares_types, _, _ := c_declaration_header_mode(prefix, false)
	return header, has_static_storage, declares_types
}

// c_source_replicated_function_has_static_storage reports whether a function
// definition retained by declaration_header contains function-local static storage.
pub fn c_source_replicated_function_has_static_storage(source string) bool {
	_, _, has_replicated_function_static_storage, _, _, _ := c_declaration_header_mode(source,
		false)
	return has_replicated_function_static_storage
}

fn c_declaration_header_mode(prefix string, types_only bool) (string, bool, bool, bool, bool, bool) {
	mut out := strings.new_builder(prefix.len / 2)
	mut item := strings.new_builder(512)
	mut item_head := strings.new_builder(512)
	mut brace_depth := 0
	mut has_brace := false
	mut is_function_block := false
	mut function_has_conditionals := false
	mut function_conditional_depth := 0
	mut has_static_storage := false
	mut has_replicated_function_static_storage := false
	mut declares_types := false
	mut types_complete := true
	mut defines_external_symbols := false
	mut in_block_comment := false
	mut in_preprocessor_directive := false
	mut preprocessor_in_item := false
	mut in_extern_c_block := false
	type_declaration_macros := c_type_declaration_macro_names(prefix)
	// Both macro sets come from the same `#define`s of the prefix: collect them once.
	macro_replacements := c_source_macro_replacements(prefix)
	static_storage_macros := c_macro_identifiers_referencing(macro_replacements, {
		'static': true
	})
	definition_preserving_macros := c_definition_preserving_macros(macro_replacements)
	lines := prefix.split_into_lines()
	for line_idx, raw_line in lines {
		// Only lines that begin with these characters, or none, are told apart by
		// their trimmed text; any other line answers every test below as itself.
		first := c_line_first_code_byte(raw_line)
		trimmed := if first in [u8(0), `e`, `}`, `#`, `/`] {
			raw_line.trim_space()
		} else {
			raw_line
		}
		if in_preprocessor_directive {
			if preprocessor_in_item {
				write_c_line(mut item, raw_line)
			} else {
				write_c_line(mut out, raw_line)
			}
			in_preprocessor_directive = c_preprocessor_line_continues(raw_line)
			if !in_preprocessor_directive {
				preprocessor_in_item = false
			}
			continue
		}
		is_extern_c_open := trimmed.starts_with('extern "C"') && trimmed.ends_with('{')
		is_extern_c_close := in_extern_c_block && (trimmed == '}' || trimmed.starts_with('} //')
			|| trimmed.starts_with('} /*'))
		if !in_block_comment && brace_depth == 0 && (is_extern_c_open || is_extern_c_close) {
			if item.len > 0 {
				pending := item.str()
				if trim_leading_c_comments(pending).len != 0 {
					write_c_line(mut item, raw_line)
					continue
				}
				out.write_string(pending)
				item_head.clear()
			}
			write_c_line(mut out, raw_line)
			in_extern_c_block = is_extern_c_open
			continue
		}
		if !in_block_comment && trimmed.starts_with('#') {
			if brace_depth > 0 {
				if is_function_block {
					conditional_delta := c_preprocessor_conditional_delta(trimmed)
					if conditional_delta > 0 {
						function_has_conditionals = true
						function_conditional_depth++
					} else if conditional_delta < 0 && function_conditional_depth > 0 {
						function_conditional_depth--
					}
				}
				write_c_line(mut item, raw_line)
				in_preprocessor_directive = c_preprocessor_line_continues(raw_line)
				preprocessor_in_item = in_preprocessor_directive
				continue
			}
			if brace_depth == 0 && item.len > 0 {
				pending := item.str()
				if trim_leading_c_comments(pending).len == 0 {
					out.write_string(pending)
					item_head.clear()
					has_brace = false
				} else {
					item.write_string(pending)
					write_c_line(mut item, raw_line)
					in_preprocessor_directive = c_preprocessor_line_continues(raw_line)
					preprocessor_in_item = in_preprocessor_directive
					continue
				}
			}
			write_c_line(mut out, raw_line)
			in_preprocessor_directive = c_preprocessor_line_continues(raw_line)
			continue
		}
		if !in_block_comment && brace_depth == 0 && item.len == 0
			&& (trimmed.len == 0 || trimmed.starts_with('//')) {
			write_c_line(mut out, raw_line)
			continue
		}
		write_c_line(mut item, raw_line)
		delta, saw_brace, next_comment, last_code, first_open := c_line_braces(raw_line, in_block_comment)
		in_block_comment = next_comment
		brace_depth += delta
		if !has_brace {
			if first_open >= 0 {
				item_head.write_string(raw_line[..first_open])
				head := item_head.str()
				clean_head := trim_leading_c_comments(head.trim_space())
				is_function_block = c_static_declaration_head_is_function(clean_head)
				function_has_conditionals = false
				function_conditional_depth = 0
			} else {
				write_c_line(mut item_head, raw_line)
			}
			has_brace = saw_brace
		}
		mut closes_function_block := is_function_block && brace_depth <= 0
		if is_function_block && brace_depth > 0 && function_has_conditionals
			&& function_conditional_depth == 0 && c_function_block_closes_at_line_start(raw_line)
			&& c_next_line_is_preprocessor_endif(lines, line_idx + 1) {
			// C macro functions and conditionally compiled bodies do not always
			// have balanced raw braces. Once their conditional nesting has closed,
			// the column-zero outer delimiter still bounds the declaration.
			brace_depth = 0
			closes_function_block = true
		}
		if in_block_comment || brace_depth > 0 {
			continue
		}
		if has_brace {
			// Function and type blocks emitted by v3 finish at depth zero. A
			// typedef/global initializer may carry its semicolon on the same line.
			if !closes_function_block && last_code != `}` && last_code != `;` {
				continue
			}
		} else if last_code != `;` {
			continue
		}
		declaration := item.str()
		macro_name := c_declaration_macro_invocation_name(declaration, has_brace) or { '' }
		storage_macro_name := c_static_storage_macro_invocation_name(declaration, has_brace)
		has_static_storage = has_static_storage
			|| c_declaration_item_has_static_storage(declaration, has_brace)
			|| static_storage_macros[storage_macro_name]
		has_replicated_function_static_storage = has_replicated_function_static_storage
			|| c_declaration_item_has_replicated_function_static_storage(declaration, has_brace, definition_preserving_macros, static_storage_macros)
		item_declares_type := c_declaration_item_declares_type(declaration, has_brace)
			|| type_declaration_macros[macro_name]
		if types_only && macro_name.len > 0 && !item_declares_type {
			types_complete = false
		}
		declares_types = declares_types || item_declares_type
		if !types_only || item_declares_type {
			converted := c_declaration_item(declaration, has_brace, types_only, definition_preserving_macros)
			defines_external_symbols = defines_external_symbols
				|| c_declaration_item_defines_external_symbol(declaration, converted, has_brace)
				|| c_declaration_item_keeps_static_object(declaration, has_brace)
			out.write_string(converted)
		}
		item_head.clear()
		brace_depth = 0
		has_brace = false
		is_function_block = false
		function_has_conditionals = false
		function_conditional_depth = 0
	}
	if item.len > 0 {
		declaration := item.str()
		macro_name := c_declaration_macro_invocation_name(declaration, has_brace) or { '' }
		storage_macro_name := c_static_storage_macro_invocation_name(declaration, has_brace)
		has_static_storage = has_static_storage
			|| c_declaration_item_has_static_storage(declaration, has_brace)
			|| static_storage_macros[storage_macro_name]
		has_replicated_function_static_storage = has_replicated_function_static_storage
			|| c_declaration_item_has_replicated_function_static_storage(declaration, has_brace, definition_preserving_macros, static_storage_macros)
		item_declares_type := c_declaration_item_declares_type(declaration, has_brace)
			|| type_declaration_macros[macro_name]
		if types_only && macro_name.len > 0 && !item_declares_type {
			types_complete = false
		}
		declares_types = declares_types || item_declares_type
		if !types_only || item_declares_type {
			converted := c_declaration_item(declaration, has_brace, types_only, definition_preserving_macros)
			defines_external_symbols = defines_external_symbols
				|| c_declaration_item_defines_external_symbol(declaration, converted, has_brace)
				|| c_declaration_item_keeps_static_object(declaration, has_brace)
			out.write_string(converted)
		}
	}
	return out.str(), has_static_storage, has_replicated_function_static_storage, declares_types, types_complete, defines_external_symbols
}

// write_c_line writes `line` and the newline that splitting C into lines removed.
fn write_c_line(mut out strings.Builder, line string) {
	out.write_string(line)
	out.write_u8(`\n`)
}

// c_line_first_code_byte is the first character of `line` that `trim_space` keeps,
// or 0 for a line of only space.
@[direct_array_access]
fn c_line_first_code_byte(line string) u8 {
	for i in 0 .. line.len {
		if !is_declaration_space(line[i]) {
			return line[i]
		}
	}
	return 0
}

fn c_type_declaration_macro_names(source string) map[string]bool {
	mut seen := map[string]bool{}
	mut type_macros := map[string]bool{}
	mut directive := strings.new_builder(128)
	for raw_line in source.split_into_lines() {
		if directive.len == 0 && c_line_first_code_byte(raw_line) != `#` {
			continue
		}
		directive.writeln(raw_line)
		if c_preprocessor_line_continues(raw_line) {
			continue
		}
		clean := directive.str().trim_space()
		directive.clear()
		if clean.len < 2 || clean[0] != `#` {
			continue
		}
		body := clean[1..].trim_space()
		if body.len > 'undef'.len && body.starts_with('undef') && body['undef'.len].is_space() {
			name := body['undef'.len..].trim_space().fields()[0] or { continue }
			if seen[name] {
				type_macros[name] = false
			}
			continue
		}
		if body.len <= 'define'.len || !body.starts_with('define') || !body['define'.len].is_space() {
			continue
		}
		definition := body['define'.len..].trim_left(' \t')
		mut name_end := 0
		for name_end < definition.len && c_generated_identifier_byte(definition[name_end]) {
			name_end++
		}
		if name_end == 0 {
			continue
		}
		name := definition[..name_end]
		mut replacement_start := name_end
		is_function_like := replacement_start < definition.len
			&& definition[replacement_start] == `(`
		if is_function_like {
			mut depth := 0
			for replacement_start < definition.len {
				if definition[replacement_start] == `(` {
					depth++
				} else if definition[replacement_start] == `)` {
					depth--
					if depth == 0 {
						replacement_start++
						break
					}
				}
				replacement_start++
			}
		}
		replacement := if replacement_start < definition.len {
			definition[replacement_start..]
		} else {
			''
		}
		is_type_macro := c_declaration_item_declares_type(replacement, replacement.contains('{'))
		if seen[name] {
			type_macros[name] = type_macros[name] && is_type_macro
		} else {
			seen[name] = true
			type_macros[name] = is_type_macro
		}
	}
	return type_macros
}

// c_sources_macro_identifiers_referencing returns macro names whose replacements
// directly or transitively reference one of the supplied identifiers.
pub fn c_sources_macro_identifiers_referencing(sources []string, identifiers map[string]bool) map[string]bool {
	mut replacements := map[string][]string{}
	for source in sources {
		for name, bodies in c_source_macro_replacements(source) {
			replacements[name] << bodies
		}
	}
	return c_macro_identifiers_referencing(replacements, identifiers)
}

// c_macro_identifiers_referencing is c_sources_macro_identifiers_referencing for the
// macro `replacements` of the sources, by macro name.
fn c_macro_identifiers_referencing(replacements map[string][]string, identifiers map[string]bool) map[string]bool {
	mut reachable := identifiers.clone()
	mut result := map[string]bool{}
	for _ in 0 .. replacements.len {
		mut changed := false
		for name, bodies in replacements {
			if reachable[name] {
				continue
			}
			for body in bodies {
				if c_macro_replacement_references_identifiers(body, reachable) {
					reachable[name] = true
					result[name] = true
					changed = true
					break
				}
			}
		}
		if !changed {
			break
		}
	}
	return result
}

fn c_source_macro_replacements(source string) map[string][]string {
	mut replacements := map[string][]string{}
	mut directive := strings.new_builder(128)
	for raw_line in source.split_into_lines() {
		if directive.len == 0 && c_line_first_code_byte(raw_line) != `#` {
			continue
		}
		directive.writeln(raw_line)
		if c_preprocessor_line_continues(raw_line) {
			continue
		}
		clean := directive.str().trim_space()
		directive.clear()
		if clean.len < 2 || clean[0] != `#` {
			continue
		}
		body := clean[1..].trim_space()
		if body.len <= 'define'.len || !body.starts_with('define') || !body['define'.len].is_space() {
			continue
		}
		definition := body['define'.len..].trim_left(' \t')
		mut name_end := 0
		for name_end < definition.len && c_generated_identifier_byte(definition[name_end]) {
			name_end++
		}
		if name_end == 0 {
			continue
		}
		name := definition[..name_end]
		mut replacement_start := name_end
		if replacement_start < definition.len && definition[replacement_start] == `(` {
			mut depth := 0
			for replacement_start < definition.len {
				if definition[replacement_start] == `(` {
					depth++
				} else if definition[replacement_start] == `)` {
					depth--
					if depth == 0 {
						replacement_start++
						break
					}
				}
				replacement_start++
			}
		}
		replacement := if replacement_start < definition.len {
			definition[replacement_start..].trim_left(' \t')
		} else {
			''
		}
		mut bodies := replacements[name]
		bodies << replacement
		replacements[name] = bodies
	}
	return replacements
}

fn c_macro_replacement_references_identifiers(replacement string, identifiers map[string]bool) bool {
	for identifier, present in identifiers {
		if present && c_code_contains_identifier(replacement, identifier) {
			return true
		}
	}
	return false
}

fn c_declaration_macro_invocation_name(item string, has_brace bool) ?string {
	if has_brace {
		return none
	}
	clean := trim_leading_c_comments(item.trim_space())
	if clean.len == 0 || !c_generated_identifier_byte(clean[0]) || clean[0].is_digit() {
		return none
	}
	mut name_end := 1
	for name_end < clean.len && c_generated_identifier_byte(clean[name_end]) {
		name_end++
	}
	name := clean[..name_end]
	if name in ['_Static_assert', 'static_assert'] {
		return none
	}
	mut paren := name_end
	for paren < clean.len && clean[paren].is_space() {
		paren++
	}
	if paren >= clean.len || clean[paren] != `(` {
		if paren < clean.len && clean[paren] == `;` {
			tail := clean[paren + 1..].trim_space()
			if tail.len == 0 || tail.starts_with('//') || tail.starts_with('/*') {
				return name
			}
		}
		return none
	}
	return name
}

fn c_static_storage_macro_invocation_name(item string, has_brace bool) string {
	if !has_brace {
		return c_declaration_macro_invocation_name(item, false) or { '' }
	}
	brace := item.index_u8(`{`)
	if brace < 0 {
		return ''
	}
	return c_declaration_macro_invocation_name(item[..brace], false) or { '' }
}

fn c_function_block_closes_at_line_start(line string) bool {
	return line.len > 0 && line[0] == `}`
}

fn c_next_line_is_preprocessor_endif(lines []string, start int) bool {
	for line in lines[start..] {
		clean := line.trim_space()
		if clean.len == 0 || clean.starts_with('//') {
			continue
		}
		if clean.len < 2 || clean[0] != `#` {
			return false
		}
		fields := clean[1..].trim_space().fields()
		return fields.len > 0 && fields[0] == 'endif'
	}
	return false
}

fn c_preprocessor_conditional_delta(line string) int {
	clean := line.trim_space()
	if clean.len < 2 || clean[0] != `#` {
		return 0
	}
	fields := clean[1..].trim_space().fields()
	if fields.len == 0 {
		return 0
	}
	return match fields[0] {
		'if', 'ifdef', 'ifndef' { 1 }
		'endif' { -1 }
		else { 0 }
	}
}

fn c_preprocessor_line_continues(line string) bool {
	return line.trim_right('\r').ends_with('\\')
}

fn c_declaration_item(item string, has_brace bool, types_only bool, definition_preserving_macros map[string]bool) string {
	trimmed := item.trim_space()
	if trimmed.len == 0 {
		return item
	}
	clean := trim_leading_c_comments(trimmed)
	// Keep the ordinary declaration path immutable; GNU markers are uncommon.
	if clean.len >= '__extension__'.len && clean[0] == `_`
		&& clean.starts_with('__extension__')
		&& (clean.len == '__extension__'.len
			|| !c_generated_identifier_byte(clean['__extension__'.len])) {
		mut rest := clean
		for rest.starts_with('__extension__') {
			tail := rest['__extension__'.len..]
			if tail.len > 0 && c_generated_identifier_byte(tail[0]) {
				break
			}
			rest = trim_leading_c_comments(tail.trim_space())
		}
		converted := c_declaration_item(rest, has_brace, types_only, definition_preserving_macros)
		// Classification ignores the markers; unchanged declarations retain them.
		return if converted == rest { item } else { converted }
	}
	if block := c_extern_c_block(item) {
		inner_header, _, _, _, _, _ := c_declaration_header_mode(block.inner, types_only)
		mut result := block.before
		if !result.ends_with('\n') && !inner_header.starts_with('\n') {
			result += '\n'
		}
		result += inner_header
		if !result.ends_with('\n') && !block.after.starts_with('\n') {
			result += '\n'
		}
		return result + block.after
	}
	brace := if has_brace { clean.index_u8(`{`) } else { -1 }
	head := if brace > 0 { clean[..brace].trim_space() } else { clean }
	if c_has_static_storage_class(head)
		|| c_declaration_head_uses_macro(head, definition_preserving_macros)
		|| clean.starts_with('typedef ')
		|| c_tag_declaration_is_type_only(clean, has_brace) {
		return item
	}
	if has_brace && brace > 0 {
		if c_declaration_head_is_function(head) {
			if c_declaration_head_keeps_definition(head)
				|| c_declaration_head_uses_macro(head, definition_preserving_macros) {
				return item
			}
			return '${head};\n'
		}
		if c_tag_declaration_keyword_len(clean) > 0 {
			return c_extern_storage_decl(clean.trim_right(';'))
		}
		return c_extern_storage_decl(head)
	}
	if clean.starts_with('extern ') || clean.starts_with('_Static_assert')
		|| c_declaration_head_is_function(clean) {
		return item
	}
	return c_extern_storage_decl(clean.trim_right(';'))
}

// c_definition_preserving_macros returns the macros, of the `#define` replacements of a
// source by macro name, whose every replacement is a declaration head that keeps its
// definition in a header.
fn c_definition_preserving_macros(macro_replacements map[string][]string) map[string]bool {
	mut result := map[string]bool{}
	for name, replacements in macro_replacements {
		if replacements.len > 0
			&& replacements.all(c_declaration_head_keeps_definition(it.trim_space())) {
			result[name] = true
		}
	}
	return result
}

fn c_declaration_head_uses_macro(head string, macros map[string]bool) bool {
	for name, present in macros {
		if present && c_code_contains_identifier(head, name) {
			return true
		}
	}
	return false
}

fn c_declaration_item_has_replicated_function_static_storage(item string, has_brace bool, definition_preserving_macros map[string]bool, static_storage_macros map[string]bool) bool {
	if block := c_extern_c_block(item) {
		return c_source_replicated_function_has_static_storage(block.inner)
			|| c_declaration_head_uses_macro(block.inner, static_storage_macros)
	}
	if !has_brace {
		macro_name := c_declaration_macro_invocation_name(item, false) or { return false }
		return static_storage_macros[macro_name]
	}
	clean := trim_leading_c_comments(item.trim_space())
	brace := clean.index_u8(`{`)
	if brace <= 0 {
		return false
	}
	head := clean[..brace].trim_space()
	if !c_static_declaration_head_is_function(head) {
		return false
	}
	if !c_declaration_head_keeps_definition(head)
		&& !c_declaration_head_uses_macro(head, definition_preserving_macros) {
		return false
	}
	body := clean[brace + 1..]
	return c_code_contains_identifier(body, 'static')
		|| c_declaration_head_uses_macro(body, static_storage_macros)
}

fn c_declaration_item_has_static_storage(item string, has_brace bool) bool {
	clean := trim_leading_c_comments(item.trim_space())
	if block := c_extern_c_block(item) {
		_, has_static_storage, _ := c_declaration_header(block.inner)
		return has_static_storage
	}
	mut storage_head := clean
	if has_brace {
		brace := clean.index_u8(`{`)
		if brace > 0 {
			head := clean[..brace].trim_space()
			storage_head = head
			if c_static_declaration_head_is_function(head) {
				if c_has_static_storage_class(head) && !c_declaration_head_is_inline(head) {
					return true
				}
				return c_declaration_head_keeps_definition(head)
					&& c_code_contains_identifier(clean[brace + 1..], 'static')
			}
		}
	}
	if !c_has_static_storage_class(storage_head) {
		return false
	}
	if !has_brace {
		mut declaration_head := clean.trim_right(';').trim_space()
		if c_function_declaration_identifier(declaration_head) != none {
			return false
		}
		declaration_head = c_declarator_without_leading_attributes(declaration_head) or {
			return true
		}
		for suffix in ['__attribute__', '__declspec', '__asm__', '__asm', 'asm'] {
			if pos := c_declaration_annotation_index(declaration_head, suffix) {
				declaration_head = declaration_head[..pos].trim_space()
			}
		}
		return !c_declaration_head_is_function(declaration_head)
	}
	return true
}

fn c_declaration_item_declares_type(item string, has_brace bool) bool {
	clean := trim_leading_c_comments(item.trim_space())
	if block := c_extern_c_block(item) {
		_, _, declares_types := c_declaration_header(block.inner)
		return declares_types
	}
	mut brace := -1
	if has_brace {
		brace = clean.index_u8(`{`)
		if brace > 0 {
			head := clean[..brace].trim_space()
			if c_static_declaration_head_is_function(head) || c_has_top_level_assign(head) {
				return false
			}
		}
	}
	if c_code_contains_identifier(clean, 'typedef') {
		return true
	}
	if brace <= 0 {
		return false
	}
	head := clean[..brace].trim_space()
	return c_code_contains_identifier(head, 'struct') || c_code_contains_identifier(head, 'union')
		|| c_code_contains_identifier(head, 'enum')
}

struct CExternBlock {
	before string
	inner  string
	after  string
}

fn c_extern_c_block(item string) ?CExternBlock {
	clean := trim_leading_c_comments(item.trim_space())
	if !clean.starts_with('extern "C"') {
		return none
	}
	rest := clean['extern "C"'.len..].trim_space()
	if !rest.starts_with('{') {
		return none
	}
	marker_pos := item.index('extern "C"') or { return none }
	brace_offset := item[marker_pos + 'extern "C"'.len..].index_u8(`{`)
	if brace_offset < 0 {
		return none
	}
	open := marker_pos + 'extern "C"'.len + brace_offset
	close := item.last_index_u8(`}`)
	if close <= open {
		return none
	}
	return CExternBlock{
		before: item[..open + 1]
		inner:  item[open + 1..close]
		after:  item[close..]
	}
}

fn c_has_static_storage_class(value string) bool {
	return c_code_contains_identifier(value, 'static')
}

fn c_declaration_head_is_function(value string) bool {
	return value.contains('(') && !c_contains_top_level_parenthesized_pointer_declarator(value)
		&& !c_contains_declaration_attribute(value) && !c_declaration_head_is_control_flow(value)
		&& !c_has_top_level_assign(value)
}

fn c_static_declaration_head_is_function(value string) bool {
	return value.contains('(') && !c_contains_top_level_parenthesized_pointer_declarator(value)
		&& !c_declaration_head_is_control_flow(value) && !c_has_top_level_assign(value)
}

fn c_declaration_head_is_control_flow(value string) bool {
	clean := trim_leading_c_comments(value.trim_space())
	for keyword in ['if(', 'if (', 'for(', 'for (', 'while(', 'while (', 'switch(', 'switch ('] {
		if clean.starts_with(keyword) {
			return true
		}
	}
	return false
}

fn c_declaration_head_keeps_definition(value string) bool {
	if c_has_static_storage_class(value) {
		return true
	}
	return !c_code_contains_identifier(value, 'extern') && c_declaration_head_is_inline(value)
}

fn c_declaration_head_is_inline(value string) bool {
	return c_code_contains_identifier(value, 'inline')
		|| c_code_contains_identifier(value, '__inline')
		|| c_code_contains_identifier(value, '__inline__')
}

fn c_code_contains_identifier(value string, name string) bool {
	if name.len == 0 {
		return false
	}
	mut quote := u8(0)
	mut escaped := false
	mut block_comment := false
	mut line_comment := false
	for i, c in value {
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			continue
		}
		next := if i + 1 < value.len { value[i + 1] } else { u8(0) }
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
			}
			continue
		}
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			continue
		}
		if c == `'` || c == `"` {
			quote = c
			continue
		}
		if c != name[0] || !source_has_text_at(value, i, value.len, name) {
			continue
		}
		prev := if i > 0 { value[i - 1] } else { u8(0) }
		after := if i + name.len < value.len { value[i + name.len] } else { u8(0) }
		if !signature_name_char(prev) && !signature_name_char(after) {
			return true
		}
	}
	return false
}

fn c_contains_top_level_parenthesized_pointer_declarator(value string) bool {
	mut depth := 0
	for i, c in value {
		if c == `)` {
			if depth > 0 {
				depth--
			}
			continue
		}
		if c != `(` {
			continue
		}
		is_top_level := depth == 0
		depth++
		if !is_top_level {
			continue
		}
		mut pos := i + 1
		for pos < value.len && value[pos] in [` `, `\t`, `\r`, `\n`] {
			pos++
		}
		if pos < value.len && value[pos] == `*` {
			if c_parenthesized_pointer_declarator_is_function(value, i) {
				continue
			}
			return true
		}
	}
	return false
}

fn c_parenthesized_pointer_declarator_is_function(value string, open int) bool {
	mut depth := 0
	for i in open .. value.len {
		if value[i] == `(` {
			depth++
			continue
		}
		if value[i] != `)` {
			continue
		}
		depth--
		if depth != 0 {
			continue
		}
		inner := value[open + 1..i]
		if _ := c_pointer_return_function_declarator_identifier(inner) {
			return true
		}
		return false
	}
	return false
}

fn c_contains_declaration_attribute(value string) bool {
	return value.contains('__attribute__') || value.contains('__declspec')
		|| value.contains('_Alignas(') || value.contains('alignas(')
}

fn c_tag_declaration_is_type_only(value string, has_brace bool) bool {
	keyword_len := c_tag_declaration_keyword_len(value)
	if keyword_len == 0 {
		return false
	}
	if !has_brace {
		head := value.trim_right(';').trim_space()
		return c_tag_definition_head_is_type_only(head, keyword_len)
	}
	open := value.index_u8(`{`)
	close := value.last_index_u8(`}`)
	if open < 0 || close <= open {
		return false
	}
	head := value[..open].trim_space()
	if c_has_top_level_assign(head) || !c_tag_definition_head_is_type_only(head, keyword_len) {
		return false
	}
	tail := value[close + 1..].trim_space().trim_right(';').trim_space()
	return tail.len == 0
		|| ((tail.starts_with('__attribute__') || tail.starts_with('__declspec'))
			&& tail.ends_with(')'))
}

fn c_tag_declaration_keyword_len(value string) int {
	for keyword in ['struct', 'union', 'enum'] {
		if value.len > keyword.len && value[..keyword.len] == keyword
			&& value[keyword.len] in [` `, `\t`, `\r`, `\n`] {
			return keyword.len
		}
	}
	return 0
}

fn c_tag_definition_head_is_type_only(head string, keyword_len int) bool {
	mut tail := head[keyword_len..].trim_space()
	if tail.len == 0 {
		return true
	}
	if tail.starts_with('__attribute__') || tail.starts_with('__declspec') {
		return true
	}
	mut name_end := 0
	for name_end < tail.len && (signature_name_char(tail[name_end]) || tail[name_end] == `$`) {
		name_end++
	}
	if name_end == 0 {
		return false
	}
	tail = tail[name_end..].trim_space()
	return tail.len == 0 || tail.starts_with(':') || tail.starts_with('__attribute__')
		|| tail.starts_with('__declspec')
}

fn c_extern_storage_decl(head string) string {
	mut declarators := []string{}
	for part in c_split_top_level_declarators(head.trim_space()) {
		mut declaration := part.trim_space()
		if eq := c_top_level_assign_index(declaration) {
			declaration = declaration[..eq].trim_space()
		}
		if declaration.len > 0 {
			declarators << declaration
		}
	}
	if declarators.len == 0 {
		return ''
	}
	return 'extern ${declarators.join(', ')};\n'
}

fn c_split_top_level_declarators(value string) []string {
	mut parts := []string{}
	mut start := 0
	mut paren := 0
	mut bracket := 0
	mut brace := 0
	mut quote := u8(0)
	mut escaped := false
	mut block_comment := false
	mut line_comment := false
	for i, c in value {
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			continue
		}
		next := if i + 1 < value.len { value[i + 1] } else { u8(0) }
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
			}
			continue
		}
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			continue
		}
		if c == `'` || c == `"` {
			quote = c
			continue
		}
		match c {
			`(` {
				paren++
			}
			`)` {
				paren--
			}
			`[` {
				bracket++
			}
			`]` {
				bracket--
			}
			`{` {
				brace++
			}
			`}` {
				brace--
			}
			`,` {
				if paren == 0 && bracket == 0 && brace == 0 {
					parts << value[start..i]
					start = i + 1
				}
			}
			else {}
		}
	}
	parts << value[start..]
	return parts
}

fn c_has_top_level_assign(value string) bool {
	return c_top_level_assign_index(value) != none
}

fn c_top_level_assign_index(value string) ?int {
	mut paren := 0
	mut bracket := 0
	mut brace := 0
	mut quote := u8(0)
	mut escaped := false
	mut block_comment := false
	mut line_comment := false
	for i, c in value {
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			continue
		}
		next := if i + 1 < value.len { value[i + 1] } else { u8(0) }
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
			}
			continue
		}
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			continue
		}
		if c == `'` || c == `"` {
			quote = c
			continue
		}
		match c {
			`(` {
				paren++
			}
			`)` {
				paren--
			}
			`[` {
				bracket++
			}
			`]` {
				bracket--
			}
			`{` {
				brace++
			}
			`}` {
				brace--
			}
			`=` {
				if paren == 0 && bracket == 0 && brace == 0 {
					prev := if i > 0 { value[i - 1] } else { u8(0) }
					if prev !in [`=`, `!`, `<`, `>`] && next != `=` {
						return i
					}
				}
			}
			else {}
		}
	}
	return none
}

fn trim_leading_c_comments(value string) string {
	mut clean := value.trim_space()
	for {
		if clean.starts_with('//') {
			newline := clean.index_u8(`\n`)
			if newline < 0 {
				return ''
			}
			clean = clean[newline + 1..].trim_space()
			continue
		}
		if clean.starts_with('/*') {
			end := clean.index('*/') or { return '' }
			clean = clean[end + 2..].trim_space()
			continue
		}
		return clean
	}
	return clean
}

// c_line_braces scans a `line` of C. The loop indexes only within the line, which it
// does not copy: it runs for every line of the generated C.
@[direct_array_access]
fn c_line_braces(line string, initial_block_comment bool) (int, bool, bool, u8, int) {
	mut depth := 0
	mut saw := false
	mut last_code := u8(0)
	mut first_open := -1
	mut quote := u8(0)
	mut escaped := false
	mut block_comment := initial_block_comment
	mut i := 0
	for i < line.len {
		c := line[i]
		next := if i + 1 < line.len { line[i + 1] } else { u8(0) }
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
				i += 2
				continue
			}
			i++
			continue
		}
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			if c !in [` `, `\t`, `\r`, `\n`] {
				last_code = c
			}
			i++
			continue
		}
		if c == `/` && next == `/` {
			break
		}
		if c == `/` && next == `*` {
			block_comment = true
			i += 2
			continue
		}
		if c == `'` || c == `"` {
			quote = c
			last_code = c
			i++
			continue
		}
		if c == `{` {
			if first_open < 0 {
				first_open = i
			}
			depth++
			saw = true
		} else if c == `}` {
			depth--
			saw = true
		}
		if c !in [` `, `\t`, `\r`, `\n`] {
			last_code = c
		}
		i++
	}
	return depth, saw, block_comment, last_code, first_open
}

// module_header serializes the declaration-only interface for one flat-AST module.
pub fn module_header(a &flat.FlatAst, tc &types.TypeChecker, module_name string, vroot string, import_paths map[string]string) string {
	return module_header_with_const_order(a, tc, module_name, vroot, import_paths, []string{})
}

struct ModuleHeaderConstDecl {
	id      flat.NodeId
	rank    int
	ordinal int
}

fn module_header_const_storage_name(module_name string, name string) string {
	if module_name.len > 0 && module_name !in ['main', 'builtin'] && !name.contains('.') {
		return '${module_name}.${name}'
	}
	return name
}

fn module_header_const_replacements(a &flat.FlatAst, tc &types.TypeChecker, module_name string, file_ids []flat.NodeId, const_order []string) (map[int]flat.NodeId, map[int]string) {
	mut replacements := map[int]flat.NodeId{}
	mut files := map[int]string{}
	if const_order.len == 0 {
		return replacements, files
	}
	mut ranks := map[string]int{}
	for i, name in const_order {
		ranks[name] = i
	}
	mut declarations := []ModuleHeaderConstDecl{}
	for file_id in file_ids {
		file_node := a.node(file_id)
		for i in 0 .. file_node.children_count {
			mut decl_ids := []flat.NodeId{}
			append_declaration_nodes(a, a.child(file_node, i), mut decl_ids)
			for id in decl_ids {
				node := a.nodes[int(id)]
				if node.kind != .const_decl {
					continue
				}
				mut rank := const_order.len + declarations.len
				mut has_initializer := false
				for j in 0 .. node.children_count {
					field := a.child_node(&node, j)
					if field.children_count == 0 {
						continue
					}
					expr_id := a.child(field, 0)
					if const_initializer_is_stored(a, expr_id, tc.resolve_type(expr_id)) {
						continue
					}
					has_initializer = true
					name := module_header_const_storage_name(module_name, field.value)
					if field_rank := ranks[name] {
						if field_rank < rank {
							rank = field_rank
						}
					}
				}
				// Stored constants have no initializer in the header. Keep their
				// declaration slots stable when cached helper bodies change the ranks.
				if !has_initializer {
					continue
				}
				files[int(id)] = file_node.value
				declarations << ModuleHeaderConstDecl{
					id:      id
					rank:    rank
					ordinal: declarations.len
				}
			}
		}
	}
	mut ordered := declarations.clone()
	for i := 1; i < ordered.len; i++ {
		current := ordered[i]
		mut j := i
		for j > 0 && (current.rank < ordered[j - 1].rank
			|| (current.rank == ordered[j - 1].rank && current.ordinal < ordered[j - 1].ordinal)) {
			ordered[j] = ordered[j - 1]
			j--
		}
		ordered[j] = current
	}
	for i, declaration in declarations {
		replacements[int(declaration.id)] = ordered[i].id
	}
	return replacements, files
}

struct ModuleHeaderIndex {
	files           map[string][]flat.NodeId
	modules         map[string][]flat.NodeId
	imports         map[string][]flat.NodeId
	attrs           map[int]CachedDeclarationAttrs
	generic_callees map[string]bool
}

fn module_header_index(a &flat.FlatAst, tc &types.TypeChecker) ModuleHeaderIndex {
	mut files := map[string][]flat.NodeId{}
	mut modules := map[string][]flat.NodeId{}
	mut imports := map[string][]flat.NodeId{}
	mut stream_module := ''
	for i, node in a.nodes {
		match node.kind {
			.file {
				stream_module = file_module_name(a, node)
				if node.children_count > 0 {
					files[stream_module] << flat.NodeId(i)
				}
			}
			.module_decl { modules[node.value] << flat.NodeId(i) }
			.import_decl { imports[stream_module] << flat.NodeId(i) }
			else {}
		}
	}
	return ModuleHeaderIndex{
		files:           files
		modules:         modules
		imports:         imports
		attrs:           cached_declaration_attrs(a)
		generic_callees: generic_specialization_callee_names(tc)
	}
}

// module_headers_with_const_order generates module headers using one declaration index for the
// checked AST, preserving the same source and constant order as module_header_with_const_order.
pub fn module_headers_with_const_order(a &flat.FlatAst, tc &types.TypeChecker, module_names []string, vroot string, import_paths map[string]string, const_order []string) map[string]string {
	if module_names.len == 0 {
		return map[string]string{}
	}
	index := module_header_index(a, tc)
	mut headers := map[string]string{}
	mut source_cache := map[string]string{}
	for module_name in module_names {
		headers[module_name] = module_header_indexed(a, tc, module_name, vroot, import_paths, const_order, index, mut source_cache)
	}
	return headers
}

// module_header_with_const_order preserves dependency ordering for runtime
// constants whose helper bodies are intentionally omitted from warm headers.
pub fn module_header_with_const_order(a &flat.FlatAst, tc &types.TypeChecker, module_name string, vroot string, import_paths map[string]string, const_order []string) string {
	index := module_header_index(a, tc)
	mut source_cache := map[string]string{}
	return module_header_indexed(a, tc, module_name, vroot, import_paths, const_order, index, mut source_cache)
}

// header_with_type_constants spells the type constants of a header as the source does.
fn header_with_type_constants(header string, tc &types.TypeChecker) string {
	if !header.contains(flat.type_constant_marker) {
		return header
	}
	mut names := map[string]bool{}
	for name, _ in tc.const_types {
		if name.contains(flat.type_constant_marker) {
			names[name.all_after_last('.')] = true
		}
	}
	return flat.type_constants_in_source_spelling(header, names)
}

fn module_header_indexed(a &flat.FlatAst, tc &types.TypeChecker, module_name string, vroot string, import_paths map[string]string, const_order []string, index &ModuleHeaderIndex, mut source_cache map[string]string) string {
	mut out := strings.new_builder(4096)
	declaration_attrs := index.attrs
	mut module_attr_lines := []string{}
	mut seen_module_attrs := map[string]bool{}
	for id in index.modules[module_name] {
		attrs := declaration_attrs[int(id)] or { continue }
		for line in cached_declaration_attrs_text(attrs).split_into_lines() {
			if line.len == 0 || seen_module_attrs[line] {
				continue
			}
			seen_module_attrs[line] = true
			module_attr_lines << line
		}
	}
	if module_attr_lines.len > 0 {
		out.writeln(module_attr_lines.join('\n'))
	}
	out.writeln('module ${module_name.all_after_last('.')}')
	file_ids := index.files[module_name]
	generic_specialization_callees := index.generic_callees
	needs_source_bodies := module_needs_source_bodies(a, tc, file_ids, generic_specialization_callees)
	embed_source_bodies := needs_source_bodies
		&& module_source_bodies_are_embeddable(a, tc, file_ids, generic_specialization_callees, mut source_cache)
	if needs_source_bodies && !embed_source_bodies {
		out.writeln(source_body_marker)
	}
	out.writeln('')
	mut trusted_c_fns := map[string]bool{}
	mut calls_recover := false
	for file_id in file_ids {
		file_node := a.node(file_id)
		for i in 0 .. file_node.children_count {
			mut decl_ids := []flat.NodeId{}
			append_declaration_nodes(a, a.child(file_node, i), mut decl_ids)
			for id in decl_ids {
				node := a.nodes[int(id)]
				if node.kind == .c_fn_decl && node.is_mut {
					trusted_c_fns[node.value] = true
				}
				if !calls_recover && node_calls_recover(a, tc, id, false, false) {
					calls_recover = true
				}
			}
		}
	}
	if calls_recover {
		out.writeln(recover_call_marker)
		out.writeln('')
	}
	mut seen := map[string]bool{}
	mut seen_types := map[u64]bool{}
	mut selected_imports := map[string]bool{}
	mut mapped_declarations := []string{}
	// Built on the first declaration that names an anonymous struct or union.
	mut anonymous_sources := map[string]string{}
	mut anonymous_sources_ready := false
	const_replacements, const_files := module_header_const_replacements(a, tc, module_name, file_ids, const_order)
	for file_id in file_ids {
		file_node := a.node(file_id)
		cached_struct_sources := if file_node.value in a.cached_header_sources {
			cached_header := source_cache[file_node.value] or {
				loaded := os.read_file(file_node.value) or { '' }
				source_cache[file_node.value] = loaded
				loaded
			}
			header_c_struct_sources(cached_header)
		} else {
			map[string]string{}
		}
		for i in 0 .. file_node.children_count {
			mut decl_ids := []flat.NodeId{}
			append_declaration_nodes(a, a.child(file_node, i), mut decl_ids)
			for id in decl_ids {
				effective_id := const_replacements[int(id)] or { id }
				node := a.nodes[int(effective_id)]
				source_file := const_files[int(effective_id)] or { file_node.value }
				if node.kind == .module_decl {
					continue
				}
				type_key := nominal_decl_key(node)
				key := if type_key == 0 { decl_key(a, node) } else { '' }
				if (type_key != 0 && seen_types[type_key]) || (key.len > 0 && seen[key]) {
					continue
				}
				if node.kind == .import_decl {
					seen[key] = true
					out.writeln(header_import_text(a, node, import_paths, mut selected_imports))
					out.writeln('')
					continue
				}
				attrs := declaration_attrs[int(effective_id)] or { CachedDeclarationAttrs{} }
				needs_declaration_source := declaration_node_needs_source(a, effective_id)
					|| node_creates_generic_specialization(a, tc, effective_id, generic_specialization_callees)
				source_embedded := embed_source_bodies && needs_declaration_source
					&& declaration_node_source_is_embeddable(a, effective_id)
				// Locating a declaration in its file scans the source: do it once.
				declaration_source := declaration_source_with_line(a, node, source_file, mut
					source_cache) or { CachedDeclarationSource{} }
				source_attrs_text := declaration_text_attrs(declaration_source.text)
				source_is_public := declaration_text_is_public(declaration_source.text)
				mut effective_attrs := attrs.attrs.clone()
				for source_attr in declaration_source_attr_values(source_attrs_text) {
					if source_attr !in effective_attrs {
						effective_attrs << source_attr
					}
				}
				raw_source := if source_embedded {
					declaration_source
				} else {
					CachedDeclarationSource{}
				}
				mut text := if source_embedded {
					cached_embedded_declaration_source(raw_source.text, vroot, source_file, raw_source.line)
				} else {
					decl_text(a, tc, module_name, node, vroot, source_file, import_paths, effective_attrs, source_is_public)
				}
				if text.len == 0 {
					continue
				}
				if !source_embedded && (text.contains('AnonStruct_') || text.contains('AnonUnion_')) {
					if !anonymous_sources_ready {
						anonymous_sources = anonymous_aggregate_sources(a, mut source_cache)
						anonymous_sources_ready = true
					}
					text = spell_anonymous_aggregates(text, anonymous_sources)
				}
				// Prefer the declaration's source spelling. Attribute marker node ids are
				// internal parser bookkeeping and can differ when a cache warmup replaces
				// some source files with headers; the source text is stable across both
				// layouts and prevents needless dependent-object invalidation.
				mut attrs_text := source_attrs_text
				if attrs_text.len == 0 {
					attrs_text = cached_declaration_attrs_text(attrs)
				}
				if node.kind == .c_fn_decl && trusted_c_fns[node.value]
					&& !cached_declaration_has_attr(declaration_source_attr_values(attrs_text), 'trusted') {
					attrs_text = if attrs_text.len > 0 {
						'@[trusted]\n${attrs_text}'
					} else {
						'@[trusted]'
					}
				}
				mut prefix_lines := 0
				if attrs_text.len > 0 && (!source_embedded || !text.trim_space().starts_with('@[')) {
					text = '${attrs_text}\n${text}'
					prefix_lines = attrs_text.count('\n') + 1
				}
				// A panic in an embedded body reports its .v position, so map the body
				// back to its source file. Only such bodies get a directive: the header
				// is its dependents' signature, and line numbers make every edit above
				// the declaration change it.
				line_directive := if source_embedded && node_calls_panic(a, effective_id) {
					cached_declaration_line_directive(a, node, raw_source.start, prefix_lines)
				} else {
					''
				}
				if type_key != 0 {
					seen_types[type_key] = true
				} else if key.len > 0 {
					seen[key] = true
				}
				if node.kind == .struct_decl && node.value.starts_with('C.') {
					origin := cached_struct_sources[node.value] or { source_file }
					out.writeln('${c_struct_source_marker}${node.value} ${escape_v_string(origin)}')
				}
				if line_directive.len > 0 {
					// A `#line` directive maps all the lines after it, so the mapped
					// declarations go last, each after its own directive.
					mapped_declarations << '${line_directive}\n${text}'
				} else {
					out.writeln(text)
					out.writeln('')
				}
			}
		}
	}
	// Implicit imports are spliced into the flat top-level stream after parsing
	// (`sync` for locks and `v.embed_file` for `$embed_file`). They are not file
	// children, so preserve them separately or a warm header would omit the
	// cached object's link dependencies.
	for import_id in index.imports[module_name] {
		node := a.node(import_id)
		key := decl_key(a, node)
		if seen[key] {
			continue
		}
		text := header_import_text(a, node, import_paths, mut selected_imports)
		seen[key] = true
		out.writeln(text)
		out.writeln('')
	}
	for text in mapped_declarations {
		out.writeln(text)
		out.writeln('')
	}
	return header_with_type_constants(out.str(), tc)
}

struct CachedDeclarationAttrs {
	attrs []string
	kinds []int
}

fn cached_declaration_attrs(a &flat.FlatAst) map[int]CachedDeclarationAttrs {
	mut result := map[int]CachedDeclarationAttrs{}
	for node in a.nodes {
		if node.kind != .directive || !node.value.starts_with('@attributes:') {
			continue
		}
		decl_id := node.value['@attributes:'.len..].int()
		params := node.generic_params()
		if decl_id < 0 || decl_id >= a.nodes.len || params.len == 0 {
			continue
		}
		result[decl_id] = CachedDeclarationAttrs{
			attrs: params.clone()
			kinds: if node.typ != 0 {
				node.typ_text().split(',').map(it.int())
			} else {
				[]int{}
			}
		}
	}
	return result
}

fn cached_declaration_attrs_text(data CachedDeclarationAttrs) string {
	return cached_attribute_sources(data.attrs, data.kinds).map('@[${it}]').join('\n')
}

fn cached_attribute_sources(attrs []string, kinds []int) []string {
	mut result := []string{cap: attrs.len}
	mut i := 0
	for i < attrs.len {
		kind := if i < kinds.len { kinds[i] } else { 0 }
		raw := attrs[i]
		if kind & flat.attribute_kind_call != 0 {
			base := raw.all_before(':').trim_space()
			mut args := []string{}
			if raw.contains(':') {
				args << raw.all_after(':').trim_space()
			}
			end := flat.attribute_use_end(kinds, i)
			for j in i + 1 .. end {
				key := attrs[j].all_before(':').trim_space()[base.len + 1..]
				value := attrs[j].all_after(':').trim_space()
				args << if key.bytes().all(it.is_digit()) { value } else { '${key}: ${value}' }
			}
			result << '${base}(${args.join(', ')})'
			i = end
			continue
		}
		attr := cached_declaration_attr_source(raw, kind)
		if attr.len > 0 {
			result << attr
		}
		i++
	}
	return result
}

fn cached_field_attribute_sources(field &flat.Node, attrs []string) []string {
	kinds_id := field.attribute_kinds_id()
	if kinds_id == 0 || attrs.len == 0 {
		return attrs
	}
	kinds := flat.source_type_name(kinds_id).split(',').map(it.int())
	if !kinds.any(it & flat.attribute_kind_call != 0) {
		return attrs
	}
	return cached_attribute_sources(attrs, kinds)
}

// declaration_text_attrs returns the attribute lines that start the source
// `text` of a declaration.
fn declaration_text_attrs(text string) string {
	mut attrs := []string{}
	for line in text.split_into_lines() {
		clean := line.trim_space()
		if !clean.starts_with('@[') || !clean.ends_with(']') {
			break
		}
		attrs << clean
	}
	return attrs.join('\n')
}

fn declaration_source_attr_values(attrs_text string) []string {
	mut attrs := []string{}
	for line in attrs_text.split_into_lines() {
		clean := line.trim_space()
		if !clean.starts_with('@[') || !clean.ends_with(']') {
			continue
		}
		inner := clean[2..clean.len - 1]
		mut start := 0
		mut quote := u8(0)
		mut escaped := false
		for i, c in inner.bytes() {
			if escaped {
				escaped = false
				continue
			}
			if quote != 0 {
				if c == `\\` {
					escaped = true
				} else if c == quote {
					quote = 0
				}
				continue
			}
			if c in [`'`, `"`] {
				quote = c
				continue
			}
			if c == `;` {
				attr := inner[start..i].trim_space()
				if attr.len > 0 {
					attrs << attr
				}
				start = i + 1
			}
		}
		attr := inner[start..].trim_space()
		if attr.len > 0 {
			attrs << attr
		}
	}
	return attrs
}

// declaration_text_is_public reports whether the source `text` of a declaration
// declares it `pub`.
fn declaration_text_is_public(text string) bool {
	for line in text.split_into_lines() {
		clean := line.trim_space()
		if clean.len == 0 || clean.starts_with('@[') {
			continue
		}
		return clean.starts_with('pub ')
	}
	return false
}

fn cached_declaration_attr_source(raw_attr string, kind int) string {
	attr := raw_attr.trim_space()
	if attr.len == 0 {
		return ''
	}
	if kind == 1 {
		colon := attr.index_u8(`:`)
		if colon < 0 || !cached_attribute_string_literal(attr[colon + 1..].trim_space()) {
			return "'${escape_v_string(attr)}'"
		}
	}
	return attr
}

fn cached_attribute_string_literal(value string) bool {
	return value.len >= 2 && value[0] in [`'`, `\"`] && value[value.len - 1] == value[0]
}

fn cached_declaration_has_attr(attrs []string, name string) bool {
	for attr in attrs {
		if attr.all_before(':').trim_space() == name {
			return true
		}
	}
	return false
}

fn append_declaration_nodes(a &flat.FlatAst, id flat.NodeId, mut declarations []flat.NodeId) {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return
	}
	node := a.nodes[int(id)]
	if node.kind == .block {
		for i in 0 .. node.children_count {
			append_declaration_nodes(a, a.child(&node, i), mut declarations)
		}
		return
	}
	declarations << id
}

fn module_needs_source_bodies(a &flat.FlatAst, tc &types.TypeChecker, file_ids []flat.NodeId, generic_callees map[string]bool) bool {
	for file_id in file_ids {
		file_node := a.node(file_id)
		for i in 0 .. file_node.children_count {
			id := a.child(file_node, i)
			if declaration_node_needs_source(a, id)
				|| node_creates_generic_specialization(a, tc, id, generic_callees) {
				return true
			}
		}
	}
	return false
}

fn module_source_bodies_are_embeddable(a &flat.FlatAst, tc &types.TypeChecker, file_ids []flat.NodeId, generic_callees map[string]bool, mut source_cache map[string]string) bool {
	for file_id in file_ids {
		file_node := a.node(file_id)
		// An embedded declaration is parsed again without the `#line` directives of its
		// file, which would change the source locations that it reports.
		uses_line_directives := if file := a.source_files[file_node.pos.id] {
			file.has_line_directives()
		} else {
			false
		}
		for i in 0 .. file_node.children_count {
			mut decl_ids := []flat.NodeId{}
			append_declaration_nodes(a, a.child(file_node, i), mut decl_ids)
			for id in decl_ids {
				needs_source := declaration_node_needs_source(a, id)
					|| node_creates_generic_specialization(a, tc, id, generic_callees)
				if !needs_source {
					continue
				}
				node := a.nodes[int(id)]
				if uses_line_directives || !declaration_node_source_is_embeddable(a, id) {
					return false
				}
				source := declaration_source_text(a, node, file_node.value, mut source_cache) or {
					return false
				}
				if source.contains('@LOCATION') || source.contains('@COLUMN')
					|| source.contains('@VMODHASH') {
					return false
				}
			}
		}
	}
	return true
}

fn declaration_node_source_is_embeddable(a &flat.FlatAst, id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return false
	}
	node := a.nodes[int(id)]
	return node.kind in [.fn_decl, .const_decl, .struct_decl, .enum_decl, .interface_decl, .type_decl,
		.global_decl, .comptime_if]
}

struct CachedDeclarationSource {
	text  string
	line  int
	start int // byte offset of `text` in its source file
}

fn declaration_source_text(a &flat.FlatAst, node flat.Node, file_name string, mut source_cache map[string]string) ?string {
	source := declaration_source_with_line(a, node, file_name, mut source_cache)?
	return source.text
}

// anonymous_aggregate_sources maps the names that the parser made up for the
// anonymous structs and unions of `a` to their source spelling, `struct { ... }`.
// A header has no declaration for such a name, as the source has none: it spells
// the type out, and parsing the header makes the anonymous type again.
fn anonymous_aggregate_sources(a &flat.FlatAst, mut source_cache map[string]string) map[string]string {
	mut sources := map[string]string{}
	if a.synthesized_anon_struct_types.len == 0 {
		return sources
	}
	for node in a.nodes {
		if node.kind != .struct_decl
			|| !(node.value.starts_with('AnonStruct_') || node.value.starts_with('AnonUnion_')) {
			continue
		}
		if !a.synthesized_anon_struct_types[flat.source_type_id(node.value)] {
			continue
		}
		if !node.pos.is_valid() || node.pos.offset < 0 || node.pos.end <= node.pos.offset {
			continue
		}
		file := a.source_files[node.pos.id] or { continue }
		source := source_cache[file.name] or {
			loaded := os.read_file(file.name) or { continue }
			source_cache[file.name] = loaded
			loaded
		}
		if node.pos.end > source.len {
			continue
		}
		text := source[node.pos.offset..node.pos.end].trim_space()
		if text.starts_with('struct') || text.starts_with('union') {
			sources[node.value] = text
		}
	}
	return sources
}

// spell_anonymous_aggregates replaces each made-up anonymous type name in the
// header text `text` by its source spelling from `sources`.
fn spell_anonymous_aggregates(text string, sources map[string]string) string {
	mut out := strings.new_builder(text.len)
	mut i := 0
	for i < text.len {
		if text[i] == `A` && (i == 0 || !is_header_ident_char(text[i - 1]))
			&& (text[i..].starts_with('AnonStruct_') || text[i..].starts_with('AnonUnion_')) {
			mut end := i
			for end < text.len && is_header_ident_char(text[end]) {
				end++
			}
			if spelled := sources[text[i..end]] {
				out.write_string(spelled)
				i = end
				continue
			}
		}
		out.write_u8(text[i])
		i++
	}
	return out.str()
}

fn is_header_ident_char(c u8) bool {
	return c.is_letter() || c.is_digit() || c == `_`
}

fn declaration_source_with_line(a &flat.FlatAst, node flat.Node, file_name string, mut source_cache map[string]string) ?CachedDeclarationSource {
	if !node.pos.is_valid() || node.pos.offset < 0 {
		return none
	}
	path := if file_name.len > 0 {
		file_name
	} else {
		file := a.source_files[node.pos.id] or { return none }
		file.name
	}
	source := source_cache[path] or {
		loaded := os.read_file(path) or { return none }
		source_cache[path] = loaded
		loaded
	}
	start := declaration_source_start(a, source, node, node.pos.offset) or { return none }
	end := declaration_source_end(source, node.kind, start, declaration_descendant_end(a, node))
	if end <= start || end > source.len {
		return none
	}
	text := source[start..end]
	return CachedDeclarationSource{
		text:  text
		start: start
		line:  if text.contains('@LINE') || text.contains('@FILE_LINE') {
			source[..start].count('\n') + 1
		} else {
			1
		}
	}
}

struct CachedSourcePathEdit {
	start       int
	end         int
	replacement string
}

// CachedEmbedArgument is the first argument of one `$embed_*` call in a source
// file, with the offsets of the argument text (inside the quotes) and its end.
struct CachedEmbedArgument {
	start int
	end   int
	value string
}

const cached_embed_call_names = ['embed_file', 'embed_dir', 'embed_files']

// node_calls_panic reports whether the declaration `id` calls `panic`. It matches
// the callee by name, because the bodies of generic functions stay unresolved; a
// function of that name of the module's own only costs a needless directive.
fn node_calls_panic(a &flat.FlatAst, id flat.NodeId) bool {
	mut pending := [id]
	for pending.len > 0 {
		current := pending.pop()
		if int(current) < 0 || int(current) >= a.nodes.len {
			continue
		}
		node := a.nodes[int(current)]
		if node.kind == .call && node.children_count > 0 {
			callee := a.child_node(&node, 0)
			if callee.kind == .ident && callee.value == 'panic' {
				return true
			}
		}
		for i in 0 .. node.children_count {
			pending << a.child(&node, i)
		}
	}
	return false
}

// cached_declaration_line_directive returns a `#line` directive that maps the
// declaration source starting at byte `start` (preceded by `prefix_lines` extra
// header lines) back to its logical source position.
fn cached_declaration_line_directive(a &flat.FlatAst, node flat.Node, start int, prefix_lines int) string {
	file := a.source_files[node.pos.id] or { return '' }
	if start < 0 || start > file.size {
		return ''
	}
	// A header that is cached again keeps the position its own directives give.
	position := file.logical_position_at(start)
	line := position.line - prefix_lines
	if line < 1 || position.filename.len == 0 {
		return ''
	}
	name := position.filename.replace('\\', '\\\\').replace('"', '\\"')
	return '#line ${line} "${name}"'
}

fn cached_embedded_declaration_source(source string, vroot string, source_file string, source_line int) string {
	return cached_embedded_source_paths(source, vroot, source_file, source_line)
}

fn cached_embedded_directive_edit(source string, start int, vroot string, source_file string) ?CachedSourcePathEdit {
	mut line_start := start
	for line_start > 0 && source[line_start - 1] != `\n` {
		line_start--
	}
	for i in line_start .. start {
		if source[i] !in [` `, `\t`] {
			return none
		}
	}
	mut line_end := start + 1
	for line_end < source.len && source[line_end] != `\n` {
		line_end++
	}
	mut name_start := start + 1
	for name_start < line_end && source[name_start] in [` `, `\t`] {
		name_start++
	}
	mut name_end := name_start
	for name_end < line_end && ((source[name_end] >= `a` && source[name_end] <= `z`)
		|| source[name_end] == `_`) {
		name_end++
	}
	if name_end == name_start {
		return none
	}
	mut value_start := name_end
	for value_start < line_end && source[value_start] in [` `, `\t`] {
		value_start++
	}
	if value_start >= line_end {
		return none
	}
	directive := source[name_start..name_end]
	value := source[value_start..line_end]
	resolved := cached_directive_value(directive, value, vroot, source_file)
	if resolved == value {
		return none
	}
	return CachedSourcePathEdit{
		start:       value_start
		end:         line_end
		replacement: resolved
	}
}

fn cached_embedded_source_paths(source string, vroot string, source_file string, source_line int) string {
	mut out := strings.new_builder(source.len + 128)
	mut last := 0
	mut i := 0
	mut quote := u8(0)
	mut raw_string := false
	mut escaped := false
	mut line_comment := false
	mut block_comment := false
	mut line_nr := source_line
	for i < source.len {
		c := source[i]
		next := if i + 1 < source.len { source[i + 1] } else { u8(0) }
		if c == `\n` {
			line_nr++
		}
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			i++
			continue
		}
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
				i += 2
				continue
			}
			i++
			continue
		}
		if quote != 0 {
			if !raw_string && escaped {
				escaped = false
			} else if !raw_string && c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
				raw_string = false
			}
			i++
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			i += 2
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			i += 2
			continue
		}
		if c == `#` {
			if edit := cached_embedded_directive_edit(source, i, vroot, source_file) {
				out.write_string(source[last..edit.start])
				out.write_string(edit.replacement)
				last = edit.end
				i = edit.end
				continue
			}
		}
		if c == `'` {
			if end := scanner.lifetime_end_at(source, i) {
				i = end
				continue
			}
		}
		if c in [`'`, `"`] {
			quote = c
			raw_string = i > 0 && source[i - 1] == `r` && (i < 2 || (!source[i - 2].is_alnum()
				&& source[i - 2] != `_`))
			i++
			continue
		}
		if c == `$` && i + 1 < source.len {
			mut edit := ?CachedSourcePathEdit(none)
			for call_name in cached_embed_call_names {
				if source[i + 1..].starts_with(call_name) {
					edit = cached_embed_call_path_edit(source, i, call_name, vroot, source_file)
					if edit != none {
						break
					}
				}
			}
			if found := edit {
				out.write_string(source[last..found.start])
				out.write_string(found.replacement)
				last = found.end
				i = found.end
				continue
			}
		}
		if c == `@` {
			if edit := cached_source_pseudo_edit(source, i, source_file, line_nr) {
				out.write_string(source[last..edit.start])
				out.write_string(edit.replacement)
				last = edit.end
				i = edit.end
				continue
			}
		}
		i++
	}
	if last == 0 {
		return source
	}
	out.write_string(source[last..])
	return out.str()
}

fn cached_source_pseudo_edit(source string, start int, source_file string, line_nr int) ?CachedSourcePathEdit {
	mut name := ''
	for candidate in ['@VMOD_FILE', '@VMODROOT', '@FILE_LINE', '@FILE', '@DIR', '@LINE'] {
		if source[start..].starts_with(candidate) {
			name = candidate
			break
		}
	}
	if name.len == 0 {
		return none
	}
	end := start + name.len
	if end < source.len && (source[end].is_alnum() || source[end] == `_`) {
		return none
	}
	file := os.real_path(source_file)
	value := match name {
		'@VMOD_FILE' {
			_, vmod_file := signature_vmod_root(source_file)
			if vmod_file.len == 0 {
				return none
			}
			vmod_content := os.read_file(vmod_file) or { return none }
			vmod_content.replace('\r\n', '\n')
		}
		'@VMODROOT' {
			vmod_root, _ := signature_vmod_root(source_file)
			vmod_root
		}
		'@FILE_LINE' {
			'${os.file_name(source_file)}:${line_nr}'
		}
		'@FILE' {
			file
		}
		'@DIR' {
			os.real_path(os.dir(source_file))
		}
		else {
			line_nr.str()
		}
	}
	return CachedSourcePathEdit{
		start:       start
		end:         end
		replacement: "'${escape_v_string(value)}'"
	}
}

// cached_embed_argument reads the first argument of `$call_name(...)` at
// `start`, when it is a string literal or `@FILE`.
fn cached_embed_argument(source string, start int, call_name string) ?CachedEmbedArgument {
	mut pos := start + 1 + call_name.len
	if pos > source.len || (pos < source.len && (source[pos].is_alnum() || source[pos] == `_`)) {
		return none
	}
	for pos < source.len && source[pos].is_space() {
		pos++
	}
	if pos >= source.len || source[pos] != `(` {
		return none
	}
	pos++
	for pos < source.len && source[pos].is_space() {
		pos++
	}
	argument_start := pos
	if pos + '@FILE'.len <= source.len && source[pos..].starts_with('@FILE') {
		end := pos + '@FILE'.len
		if end < source.len && (source[end].is_alnum() || source[end] == `_`) {
			return none
		}
		return CachedEmbedArgument{
			start: argument_start
			value: '@FILE'
			end:   end
		}
	}
	mut is_raw := false
	if pos + 1 < source.len && source[pos] == `r` && source[pos + 1] in [`'`, `"`] {
		is_raw = true
		pos++
	}
	if pos >= source.len || source[pos] !in [`'`, `"`] {
		return none
	}
	quote := source[pos]
	content_start := pos + 1
	mut content_end := content_start
	for content_end < source.len {
		if !is_raw && source[content_end] == `\\` {
			if content_end + 1 >= source.len {
				return none
			}
			content_end += 2
			continue
		}
		if source[content_end] == quote {
			break
		}
		content_end++
	}
	if content_end >= source.len {
		return none
	}
	raw_path := source[content_start..content_end]
	path_value := if is_raw { raw_path } else { cached_unescape_v_string(raw_path) }
	return CachedEmbedArgument{
		start: argument_start
		value: path_value
		end:   content_end + 1
	}
}

// cached_embed_call_path_edit rewrites the path argument of a cached `$embed_*`
// call to an absolute one, so that a declaration header re-parsed from the cache
// directory still names the files of the module it came from.
fn cached_embed_call_path_edit(source string, start int, call_name string, vroot string, source_file string) ?CachedSourcePathEdit {
	argument := cached_embed_argument(source, start, call_name) or { return none }
	if argument.value == '@FILE' {
		if call_name != 'embed_file' {
			return none
		}
		return CachedSourcePathEdit{
			start:       argument.start
			end:         argument.end
			replacement: "'${escape_v_string(os.real_path(source_file))}'"
		}
	}
	if call_name == 'embed_file' {
		resolved := cached_resolve_embedded_source_path(argument.value, vroot, source_file) or {
			return none
		}
		return CachedSourcePathEdit{
			start:       argument.start
			end:         argument.end
			replacement: "'${escape_v_string(resolved)}'"
		}
	}
	prefix := util.embed_pattern_prefix(argument.value)
	mut resolved_prefix := if prefix.len == 0 {
		os.real_path(os.dir(source_file))
	} else {
		cached_embedded_source_abs(prefix, vroot, source_file)
	}
	if !os.exists(resolved_prefix) {
		return none
	}
	resolved_prefix = os.real_path(resolved_prefix)
	rest := if prefix.len == 0 { argument.value } else { argument.value[prefix.len..] }
	separator := if prefix.len == 0 { '/' } else { '' }
	new_value := resolved_prefix + separator + rest
	return CachedSourcePathEdit{
		start:       argument.start
		end:         argument.end
		replacement: "'${escape_v_string(new_value)}'"
	}
}

// add_embedded_file adds an existing file, by its real path, once.
fn add_embedded_file(mut paths []string, mut seen map[string]bool, file string) {
	if !os.is_file(file) {
		return
	}
	real := os.real_path(file)
	if real !in seen {
		seen[real] = true
		paths << real
	}
}

// add_embedded_tree adds every regular file below root, without following links.
fn add_embedded_tree(mut paths []string, mut seen map[string]bool, root string) {
	for file in util.embed_walk(root, true).files {
		add_embedded_file(mut paths, mut seen, file)
	}
}

// embedded_source_paths lists the resolved `$embed_file`, `$embed_dir` and
// `$embed_files` inputs in one source file. Embedded directories are expanded
// to their current files, so a file added to one changes the set too. Callers
// use it to keep resources that cached declaration bodies omit in the
// whole-program cache identity.
pub fn embedded_source_paths(source_file string, vroot string) []string {
	source := os.read_file(source_file) or { return [] }
	mut paths := []string{}
	mut seen := map[string]bool{}
	for call_name in cached_embed_call_names {
		mut search_from := 0
		for {
			marker := source.index_after('$' + call_name, search_from) or { break }
			search_from = marker + 1 + call_name.len
			argument := cached_embed_argument(source, marker, call_name) or { continue }
			search_from = argument.end
			if argument.value == '@FILE' {
				if call_name == 'embed_file' {
					add_embedded_file(mut paths, mut seen, os.real_path(source_file))
				}
				continue
			}
			if call_name == 'embed_file' {
				if resolved := cached_resolve_embedded_source_path(argument.value, vroot, source_file) {
					add_embedded_file(mut paths, mut seen, resolved)
				}
				continue
			}
			prefix := util.embed_pattern_prefix(argument.value)
			root := if prefix.len == 0 {
				os.real_path(os.dir(source_file))
			} else {
				cached_embedded_source_abs(prefix, vroot, source_file)
			}
			add_embedded_tree(mut paths, mut seen, root)
		}
	}
	return paths
}

// add_embedded_dirs adds root and every directory below it, without following links.
fn add_embedded_dirs(mut dirs []string, mut seen map[string]bool, root string) {
	for dir in util.embed_walk(root, true).dirs {
		real := os.real_path(dir)
		if real !in seen {
			seen[real] = true
			dirs << real
		}
	}
}

// embedded_dir_signature signs the entry names of one directory of an embedded
// tree. Adding, removing or renaming an entry changes it; the files themselves are
// signed separately, and so is every directory below it.
pub fn embedded_dir_signature(dir string) string {
	mut names := os.ls(dir) or { return '' }
	names.sort()
	return hash_text('embedded-dir\n' + names.join('\n'))
}

// dependency_signature is file_signature for a stamp dependency, which can also be
// a directory of an embedded tree.
fn dependency_signature(path string) string {
	if os.is_dir(path) {
		return embedded_dir_signature(path)
	}
	return file_signature(path)
}

// embedded_source_dir_paths lists every directory below an `$embed_dir` or
// `$embed_files` root named in one source file. A directory's metadata changes
// when an entry is added to it, so a file added anywhere in an embedded tree
// changes at least one signed input even when a cached AST still has the old
// file list.
pub fn embedded_source_dir_paths(source_file string, vroot string) []string {
	source := os.read_file(source_file) or { return [] }
	mut dirs := []string{}
	mut seen := map[string]bool{}
	for call_name in ['embed_dir', 'embed_files'] {
		mut search_from := 0
		for {
			marker := source.index_after('$' + call_name, search_from) or { break }
			search_from = marker + 1 + call_name.len
			argument := cached_embed_argument(source, marker, call_name) or { continue }
			search_from = argument.end
			prefix := util.embed_pattern_prefix(argument.value)
			root := if prefix.len == 0 {
				os.real_path(os.dir(source_file))
			} else {
				cached_embedded_source_abs(prefix, vroot, source_file)
			}
			add_embedded_dirs(mut dirs, mut seen, root)
		}
	}
	return dirs
}

fn cached_unescape_v_string(value string) string {
	if !value.contains('\\') {
		return value
	}
	mut out := strings.new_builder(value.len)
	mut i := 0
	for i < value.len {
		if value[i] != `\\` || i + 1 >= value.len {
			out.write_u8(value[i])
			i++
			continue
		}
		next := value[i + 1]
		if next == `\n` {
			i += 2
			for i < value.len && value[i] in [` `, `\t`, `\r`] {
				i++
			}
			continue
		}
		if next == `\r` && i + 2 < value.len && value[i + 2] == `\n` {
			i += 3
			for i < value.len && value[i] in [` `, `\t`] {
				i++
			}
			continue
		}
		if next == `x` && i + 3 < value.len {
			if code := cached_v_string_fixed_hex(value, i + 2, 2) {
				out.write_u8(u8(code))
				i += 4
				continue
			}
		}
		if next == `u` && i + 5 < value.len {
			if code := cached_v_string_fixed_hex(value, i + 2, 4) {
				out.write_rune(rune(code))
				i += 6
				continue
			}
		}
		if next == `U` && i + 9 < value.len {
			if code := cached_v_string_fixed_hex(value, i + 2, 8) {
				out.write_rune(rune(code))
				i += 10
				continue
			}
		}
		decoded := match next {
			`n` { int(`\n`) }
			`t` { int(`\t`) }
			`r` { int(`\r`) }
			`\\` { int(`\\`) }
			`'` { int(`'`) }
			`"` { int(`"`) }
			`$` { int(`$`) }
			`0` { 0 }
			`a` { 7 }
			`b` { 8 }
			`f` { 12 }
			`v` { 11 }
			else { -1 }
		}
		if decoded >= 0 {
			out.write_u8(u8(decoded))
		} else {
			out.write_u8(`\\`)
			out.write_u8(next)
		}
		i += 2
	}
	return out.str()
}

fn cached_v_string_fixed_hex(value string, start int, count int) ?u32 {
	mut code := u32(0)
	for i in 0 .. count {
		if start + i >= value.len {
			return none
		}
		digit := cached_v_string_hex_digit(value[start + i]) or { return none }
		code = (code << 4) | digit
	}
	return code
}

fn cached_v_string_hex_digit(c u8) ?u32 {
	if c >= `0` && c <= `9` {
		return u32(c - `0`)
	}
	if c >= `a` && c <= `f` {
		return u32(c - `a` + 10)
	}
	if c >= `A` && c <= `F` {
		return u32(c - `A` + 10)
	}
	return none
}

// cached_embedded_source_abs resolves the compile time parts of an embed path
// against the source file, without requiring it to exist.
fn cached_embedded_source_abs(path string, vroot string, source_file string) string {
	mut resolved := path
	if resolved.starts_with('@VEXEROOT') && vroot.len > 0 {
		resolved = vroot + resolved['@VEXEROOT'.len..]
	}
	if resolved.starts_with('@VROOT') {
		resolved = '@VMODROOT' + resolved['@VROOT'.len..]
	}
	if resolved.starts_with('@VMODROOT') {
		resolved = cached_vmod_root(source_file) + resolved['@VMODROOT'.len..]
	}
	if !os.is_abs_path(resolved) {
		resolved = os.join_path_single(os.dir(source_file), resolved)
	}
	return resolved
}

fn cached_resolve_embedded_source_path(path string, vroot string, source_file string) ?string {
	if path.len == 0 || source_file.len == 0 {
		return none
	}
	resolved := cached_embedded_source_abs(path, vroot, source_file)
	if !os.exists(resolved) {
		return none
	}
	return os.real_path(resolved)
}

// declaration_source_start finds where the declaration of `node` begins in `source`,
// attributes included, from `anchor` on. The loops index only within `source`.
@[direct_array_access]
fn declaration_source_start(a &flat.FlatAst, source string, node flat.Node, anchor int) ?int {
	if anchor < 0 || anchor > source.len {
		return none
	}
	if node.kind in [.const_decl, .global_decl] {
		mut names := []string{cap: node.children_count}
		for i in 0 .. node.children_count {
			name := flat.display_type_constants(a.child_node(&node, i).value)
			if name.len > 0 {
				names << name
			}
		}
		if names.len > 0 {
			if line_start := declaration_source_named_line_start(source, node.kind, names) {
				return declaration_source_attribute_start(source, line_start)
			}
		}
	}
	mut pos := if anchor == source.len && anchor > 0 { anchor - 1 } else { anchor }
	for {
		mut start := pos
		for start > 0 && source[start - 1] != `\n` {
			start--
		}
		mut end := pos
		for end < source.len && source[end] != `\n` {
			end++
		}
		if declaration_source_line_matches(source, start, end, node.kind) {
			return declaration_source_attribute_start(source, start)
		}
		if start == 0 {
			break
		}
		pos = start - 1
	}
	return none
}

fn declaration_source_attribute_start(source string, declaration_start int) int {
	mut start := declaration_start
	for start > 0 {
		mut line_end := start - 1
		if source[line_end] == `\r` {
			line_end--
		}
		mut line_start := line_end
		for line_start > 0 && source[line_start - 1] != `\n` {
			line_start--
		}
		line := source[line_start..line_end + 1].trim_space()
		if !line.starts_with('@[') || !line.ends_with(']') {
			break
		}
		start = line_start
	}
	return start
}

// declaration_source_named_line_start returns the start of the first line of
// `source` that declares one of `names` as a constant or global of `kind`. It
// compares the lines in place: a file has many lines, and few declare anything.
@[direct_array_access]
fn declaration_source_named_line_start(source string, kind flat.NodeKind, names []string) ?int {
	keywords := if kind == .const_decl {
		['const ', 'pub const ']
	} else if kind == .global_decl {
		['__global ']
	} else {
		[]string{}
	}
	mut line_start := 0
	for line_start < source.len {
		line_end := source.index_after_('\n', line_start)
		end_of_line := if line_end < 0 { source.len } else { line_end }
		mut start := line_start
		for start < end_of_line && is_declaration_space(source[start]) {
			start++
		}
		mut end := end_of_line
		for end > start && is_declaration_space(source[end - 1]) {
			end--
		}
		for keyword in keywords {
			if !source_has_text_at(source, start, end, keyword) {
				continue
			}
			name_start := start + keyword.len
			for name in names {
				name_end := name_start + name.len
				if name_end < end && source_has_text_at(source, name_start, end, name)
					&& source[name_end] in [` `, `=`] {
					return line_start
				}
			}
		}
		if end_of_line >= source.len {
			break
		}
		line_start = end_of_line + 1
	}
	return none
}

// declaration_source_line_matches reports whether the line of `source` from
// `line_start` to `line_end`, without its surrounding space, begins a
// declaration of `kind`.
@[direct_array_access]
fn declaration_source_line_matches(source string, line_start int, line_end int, kind flat.NodeKind) bool {
	if line_start < 0 || line_end > source.len || line_start > line_end {
		return false
	}
	mut start := line_start
	mut end := line_end
	for start < end && is_declaration_space(source[start]) {
		start++
	}
	for end > start && is_declaration_space(source[end - 1]) {
		end--
	}
	return match kind {
		.fn_decl {
			source_has_text_at(source, start, end, 'fn ')
				|| source_has_text_at(source, start, end, 'pub fn ')
		}
		.struct_decl {
			source_has_text_at(source, start, end, 'struct ')
				|| source_has_text_at(source, start, end, 'pub struct ')
				|| source_has_text_at(source, start, end, 'union ')
				|| source_has_text_at(source, start, end, 'pub union ')
		}
		.enum_decl {
			source_has_text_at(source, start, end, 'enum ')
				|| source_has_text_at(source, start, end, 'pub enum ')
		}
		.interface_decl {
			source_has_text_at(source, start, end, 'interface ')
				|| source_has_text_at(source, start, end, 'pub interface ')
		}
		.type_decl {
			source_has_text_at(source, start, end, 'type ')
				|| source_has_text_at(source, start, end, 'pub type ')
		}
		.const_decl {
			source_has_text_at(source, start, end, 'const ')
				|| source_has_text_at(source, start, end, 'pub const ')
		}
		.global_decl {
			source_has_text_at(source, start, end, '__global')
		}
		.comptime_if {
			source_has_text_at(source, start, end, '\$if ')
		}
		else {
			false
		}
	}
}

// is_declaration_space reports whether `c` is one of the characters that
// `trim_space` removes.
fn is_declaration_space(c u8) bool {
	return c == ` ` || (c >= `\t` && c <= `\r`)
}

// source_has_text_at reports whether `text` is in `source` at `pos` and ends at
// or before `end`.
@[direct_array_access]
fn source_has_text_at(source string, pos int, end int, text string) bool {
	if pos < 0 || end > source.len || pos + text.len > end {
		return false
	}
	for i in 0 .. text.len {
		if source[pos + i] != text[i] {
			return false
		}
	}
	return true
}

fn declaration_descendant_end(a &flat.FlatAst, node flat.Node) int {
	mut end := if node.pos.end > node.pos.offset { node.pos.end } else { node.pos.offset }
	for i in 0 .. node.children_count {
		child := a.child_node(&node, i)
		child_end := declaration_descendant_end(a, *child)
		if child_end > end {
			end = child_end
		}
	}
	return end
}

fn declaration_source_end(source string, kind flat.NodeKind, start int, descendant_end int) int {
	if kind in [.fn_decl, .struct_decl, .enum_decl, .interface_decl, .comptime_if] {
		if end := source_balanced_declaration_end(source, start, `{`, `}`) {
			return end
		}
	}
	if kind in [.const_decl, .global_decl] {
		if end := source_value_declaration_end(source, kind, start) {
			return end
		}
	}
	line_end := source.index_after('\n', start) or { source.len }
	mut end := if descendant_end > start { descendant_end } else { line_end }
	for end < source.len && source[end] != `\n` {
		end++
	}
	return end
}

// source_value_declaration_end finds the end of the constant or global declaration
// of `kind` that begins at `start` in `source`. The loop indexes only within `source`.
@[direct_array_access]
fn source_value_declaration_end(source string, kind flat.NodeKind, start int) ?int {
	if start < 0 {
		return none
	}
	mut quote := u8(0)
	mut escaped := false
	mut line_comment := false
	mut block_comment := false
	mut paren_depth := 0
	mut bracket_depth := 0
	mut brace_depth := 0
	mut last_code := u8(0)
	mut line_start := start
	mut saw_declaration := false
	mut i := start
	for i < source.len {
		c := source[i]
		next := if i + 1 < source.len { source[i + 1] } else { u8(0) }
		if line_comment {
			if c == `\n` {
				line_comment = false
				saw_declaration = saw_declaration
					|| declaration_source_line_matches(source, line_start, i, kind)
				if saw_declaration && paren_depth == 0 && bracket_depth == 0 && brace_depth == 0
					&& !source_value_line_continues(last_code) {
					return i
				}
				line_start = i + 1
			}
			i++
			continue
		}
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
				i += 2
				continue
			}
			i++
			continue
		}
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			i += 2
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			i += 2
			continue
		}
		if c == `'` {
			if end := scanner.lifetime_end_at(source, i) {
				i = end
				last_code = source[end - 1]
				continue
			}
		}
		if c in [`'`, `"`, `\``] {
			quote = c
			last_code = c
			i++
			continue
		}
		match c {
			`(` { paren_depth++ }
			`)` { paren_depth-- }
			`[` { bracket_depth++ }
			`]` { bracket_depth-- }
			`{` { brace_depth++ }
			`}` { brace_depth-- }
			else {}
		}
		if c == `\n` {
			saw_declaration = saw_declaration
				|| declaration_source_line_matches(source, line_start, i, kind)
			if saw_declaration && paren_depth == 0 && bracket_depth == 0 && brace_depth == 0
				&& !source_value_line_continues(last_code) {
				return i
			}
			line_start = i + 1
		} else if c !in [` `, `\t`, `\r`] {
			last_code = c
		}
		i++
	}
	if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 {
		return source.len
	}
	return none
}

fn source_value_line_continues(last_code u8) bool {
	return last_code in [`=`, `,`, `+`, `-`, `*`, `/`, `%`, `&`, `|`, `^`, `.`, `?`, `:`, `\\`]
}

// source_balanced_declaration_end finds the end of the block, delimited by `open` and
// `close`, of the declaration that begins at `start` in `source`. The loop indexes only
// within `source`.
@[direct_array_access]
fn source_balanced_declaration_end(source string, start int, open u8, close u8) ?int {
	if start < 0 {
		return none
	}
	mut quote := u8(0)
	mut escaped := false
	mut line_comment := false
	mut block_comment := false
	mut depth := 0
	mut found := false
	mut i := start
	for i < source.len {
		c := source[i]
		next := if i + 1 < source.len { source[i + 1] } else { u8(0) }
		if line_comment {
			if c == `\n` {
				line_comment = false
			}
			i++
			continue
		}
		if block_comment {
			if c == `*` && next == `/` {
				block_comment = false
				i += 2
				continue
			}
			i++
			continue
		}
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c == `/` && next == `/` {
			line_comment = true
			i += 2
			continue
		}
		if c == `/` && next == `*` {
			block_comment = true
			i += 2
			continue
		}
		if c == `'` {
			if end := scanner.lifetime_end_at(source, i) {
				i = end
				continue
			}
		}
		if c in [`'`, `"`, `\``] {
			quote = c
			i++
			continue
		}
		if c == open {
			depth++
			found = true
		} else if c == close && found {
			depth--
			if depth == 0 {
				return i + 1
			}
		}
		i++
	}
	return none
}

fn type_has_generic_receiver_args(tc &types.TypeChecker, type_id u32) bool {
	if !flat.source_type_shape(type_id).has(.bracketed) {
		return false
	}
	base := flat.source_type_syntax(type_id).generic_base()
	short_base := flat.source_type_syntax(base).unqualified()
	// Declaration lookup and structural selection share source spelling IDs.
	return base in tc.struct_generic_params
		|| short_base in tc.struct_generic_params
}

fn node_creates_generic_specialization(a &flat.FlatAst, tc &types.TypeChecker, id flat.NodeId, generic_callees map[string]bool) bool {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return false
	}
	if name := tc.resolved_call_name(id) {
		if name in tc.fn_generic_params || generic_callees[name] {
			return true
		}
	}
	if name := tc.resolved_fn_value_name(id) {
		if name in tc.fn_generic_params || generic_callees[name] {
			return true
		}
	}
	node := a.nodes[int(id)]
	if node.kind == .infix && node.children_count > 0 {
		// Generic operator calls are represented by the infix node itself, not a
		// call node with a resolved generic callee. Preserve the containing source
		// body so a warm build can recreate the concrete operator specialization
		// required by the cached module object. Unwrap aliases first: a `type
		// IntNumber = Number[int]` operand resolves to the alias name (no `[`), which
		// would otherwise hide the generic receiver base.
		operand_id := types.unalias_type(tc.resolve_type(a.child(&node, 0))).source_type_id()
		operand_type := flat.source_type_syntax(operand_id).source_wrapper_base()
		if type_has_generic_receiver_args(tc, operand_type) {
			return true
		}
	}
	if node.kind == .call && node.children_count > 0 {
		callee_id := a.child(&node, 0)
		if name := generic_call_source_name(a, callee_id) {
			if generic_callees[name] {
				return true
			}
		}
		callee := a.nodes[int(callee_id)]
		if callee.kind == .selector && callee.children_count > 0 {
			mut receiver_type := types.unalias_type(tc.resolve_type(a.child(callee, 0))).source_type_id()
			for {
				shape := flat.source_type_shape(receiver_type)
				if !shape.has(.pointer) && !shape.has(.option_type) {
					break
				}
				receiver_type = flat.source_type_syntax(receiver_type).raw_base()
			}
			if type_has_generic_receiver_args(tc, receiver_type) {
				return true
			}
		}
	}
	for i in 0 .. node.children_count {
		if node_creates_generic_specialization(a, tc, a.child(&node, i), generic_callees) {
			return true
		}
	}
	return false
}

// node_calls_recover reports whether the code below a node calls the builtin
// `recover()`, or with `values`, also uses it as a value, like `f := recover`.
// With `values`, `shadowed` says that the function around the node binds the name
// itself, as a parameter, a capture or a local.
fn node_calls_recover(a &flat.FlatAst, tc &types.TypeChecker, id flat.NodeId, values bool, shadowed bool) bool {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return false
	}
	node := a.nodes[int(id)]
	// What a name the checker leaves unresolved stands for. It leaves the body of a
	// generic function unresolved and untyped.
	unresolved := if shadowed { '' } else { 'recover' }
	if values && node.kind == .ident && node.value == 'recover' {
		// A typed name that is not the builtin's value is not the builtin.
		untyped := tc.expr_type(id) == none
		name := tc.resolved_fn_value_name(id) or { if untyped { unresolved } else { '' } }
		if name in ['recover', 'builtin.recover'] {
			return true
		}
	}
	mut start := 0
	mut bound := shadowed
	if values && node.kind in [.fn_decl, .fn_literal] {
		// A function sees the locals around it only through its captures, which come
		// before its parameters.
		bound = false
		for start < node.children_count {
			child := a.child_node(&node, start)
			if child.kind !in [.ident, .param] {
				break
			}
			bound = bound || child.value == 'recover'
			start++
		}
	} else if node.kind == .call && node.children_count > 0 {
		callee := a.child_node(&node, 0)
		if callee.kind == .ident && callee.value == 'recover' {
			// A module can have a function of that name of its own.
			name := tc.resolved_call_name(id) or { unresolved }
			if node.children_count == 1 && name in ['recover', 'builtin.recover'] {
				return true
			}
			// The call itself was decided above; its callee is not a value use.
			start = 1
		}
	}
	for i in start .. node.children_count {
		child_id := a.child(&node, i)
		child := a.node(child_id)
		if values && node.kind in [.fn_decl, .fn_literal, .block] && binds_recover(a, child) {
			// `recover := value` in a function body or a block: the value comes first, and the
			// name is a local from the next statement on. Elsewhere, like an if-guard, which
			// binds only in its guarded block, the name stays unbound and counts.
			if node_calls_recover(a, tc, a.child(child, 1), values, bound) {
				return true
			}
			bound = true
		} else if node_calls_recover(a, tc, child_id, values, bound) {
			return true
		}
	}
	return false
}

// binds_recover reports whether a statement is `recover := value`.
fn binds_recover(a &flat.FlatAst, node &flat.Node) bool {
	if node.kind != .decl_assign || node.children_count != 2 {
		return false
	}
	name := a.child_node(node, 0)
	return name.kind == .ident && name.value == 'recover'
}

// declarations_use_recover reports whether a declaration of the program may use the
// builtin `recover`, by calling it or using it as a value. A name the checker leaves
// unresolved counts, unless the function around it binds that name itself, so the
// answer errs toward panic frames. A build that keeps every concrete function
// (`-no-skip-unused`) can run any of them, as an object file can export them.
pub fn declarations_use_recover(a &flat.FlatAst, tc &types.TypeChecker) bool {
	for node_idx in tc.top_level_idx {
		file := a.nodes[node_idx]
		if file.kind != .file {
			continue
		}
		// Each declaration on its own, also inside a top-level block: a top-level
		// `recover :=` of a script binds nothing for the declarations after it.
		for i in 0 .. file.children_count {
			mut decl_ids := []flat.NodeId{}
			append_declaration_nodes(a, a.child(&file, i), mut decl_ids)
			for id in decl_ids {
				if node_calls_recover(a, tc, id, true, false) {
					return true
				}
			}
		}
	}
	return false
}

fn generic_call_source_name(a &flat.FlatAst, id flat.NodeId) ?string {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return none
	}
	node := a.nodes[int(id)]
	match node.kind {
		.ident {
			return flat.written_import_name(node.value_text())
		}
		.selector {
			if node.children_count == 0 {
				return none
			}
			base := a.child_node(&node, 0)
			if base.kind == .ident && base.value_text().len > 0 && node.value_text().len > 0 {
				return '${flat.written_import_name(base.value_text())}.${node.value_text()}'
			}
		}
		.index, .paren {
			if node.children_count > 0 {
				return generic_call_source_name(a, a.child(&node, 0))
			}
		}
		else {}
	}
	return none
}

fn generic_specialization_callee_names(tc &types.TypeChecker) map[string]bool {
	mut names := map[string]bool{}
	for name in tc.fn_generic_params.keys() {
		names[name] = true
	}
	for name in tc.fn_param_type_texts.keys() {
		if !receiver_has_generic_type_args(name) {
			continue
		}
		closed := generic_receiver_name_without_type_args(name)
		if closed.len == 0 {
			continue
		}
		names[closed] = true
		receiver := closed.all_before_last('.')
		method := closed.all_after_last('.')
		if receiver.contains('.') {
			names['${receiver.all_after_last('.')}.${method}'] = true
		}
	}
	return names
}

// receiver_has_generic_type_args reports whether the receiver of the method
// `name` is an instance of a generic type, like `Stack[int].push`. The brackets
// of an array, a fixed array or a map receiver (`[]u8.hex`, `map[string]int.x`)
// hold no type arguments: without them the name is that of another method
// (`u8.hex`), and each of its callers would pass for the user of a generic one.
fn receiver_has_generic_type_args(name string) bool {
	open := name.index_u8(`[`)
	if open <= 0 {
		return false
	}
	mut start := open
	for start > 0 && (name[start - 1].is_alnum() || name[start - 1] == `_`) {
		start--
	}
	base := name[start..open]
	return base.len > 0 && base != 'map'
}

fn generic_receiver_name_without_type_args(name string) string {
	mut out := strings.new_builder(name.len)
	mut depth := 0
	for c in name.bytes() {
		if c == `[` {
			depth++
			continue
		}
		if c == `]` {
			if depth > 0 {
				depth--
			}
			continue
		}
		if depth == 0 {
			out.write_u8(c)
		}
	}
	return out.str()
}

fn declaration_node_needs_source(a &flat.FlatAst, id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return false
	}
	node := a.nodes[int(id)]
	if node.kind == .import_decl {
		// The payload of an import is the path it was spelled with, not a list of
		// generic parameters, and a header repeats the import itself.
		return false
	}
	if node.generic_params().len > 0 || fn_decl_has_generic_receiver(a, node)
		|| a.free_method_receiver_calls(id).len > 0
		|| declaration_contains_fn_literal(a, node)
		|| (node.kind in [.const_decl, .struct_decl, .global_decl]
			&& declaration_has_unserializable_initializer(a, node))
		|| node.kind == .comptime_if
		|| (node.kind == .struct_decl && struct_has_unserializable_children(a, node)) {
		return true
	}
	if node.kind == .block {
		for i in 0 .. node.children_count {
			if declaration_node_needs_source(a, a.child(&node, i)) {
				return true
			}
		}
	}
	return false
}

fn declaration_contains_fn_literal(a &flat.FlatAst, node flat.Node) bool {
	if node.kind == .fn_literal {
		return true
	}
	for i in 0 .. node.children_count {
		if declaration_contains_fn_literal(a, *a.child_node(&node, i)) {
			return true
		}
	}
	return false
}

fn struct_has_unserializable_children(a &flat.FlatAst, node flat.Node) bool {
	for i in 0 .. node.children_count {
		child := a.child_node(&node, i)
		if child.kind == .field_decl {
			continue
		}
		if child.kind == .block {
			if struct_has_unserializable_children(a, *child) {
				return true
			}
			continue
		}
		if child.kind != .empty {
			return true
		}
	}
	return false
}

fn declaration_has_unserializable_initializer(a &flat.FlatAst, node flat.Node) bool {
	for i in 0 .. node.children_count {
		field := a.child_node(&node, i)
		if field.kind == .block {
			if declaration_has_unserializable_initializer(a, *field) {
				return true
			}
			continue
		}
		if field.children_count > 0 && !expr_can_serialize(a, a.child(field, 0)) {
			return true
		}
	}
	return false
}

fn fn_decl_has_generic_receiver(a &flat.FlatAst, node flat.Node) bool {
	if node.kind != .fn_decl || !node.value.contains('.') || node.children_count == 0 {
		return false
	}
	receiver := a.child_node(&node, 0)
	if receiver.kind != .param {
		return false
	}
	receiver_type := clean_receiver_type(receiver.typ)
	declared_receiver := flat.source_type_id(node.value.all_before_last('.'))
	if receiver_type != declared_receiver
		&& flat.source_type_syntax(receiver_type).unqualified() != flat.source_type_syntax(declared_receiver).unqualified() {
		return false
	}
	return flat.source_type_shape(receiver_type).has(.bracketed)
		&& flat.source_type_syntax(receiver_type).contains_closing_bracket()
}

fn file_module_name(a &flat.FlatAst, file_node flat.Node) string {
	for i in 0 .. file_node.children_count {
		child := a.child_node(&file_node, i)
		if child.kind == .module_decl {
			return child.value
		}
	}
	return ''
}

fn nominal_decl_key(node flat.Node) u64 {
	return match node.kind {
		.struct_decl, .enum_decl, .type_decl, .interface_decl {
			(u64(node.kind) << 32) | u64(flat.source_type_id(node.value))
		}
		else { u64(0) }
	}
}

fn decl_key(a &flat.FlatAst, node flat.Node) string {
	return match node.kind {
		.import_decl {
			mut selected := []string{}
			for i in 0 .. node.children_count {
				selected << a.child_node(&node, i).value
			}
			'import:${node.value}:${node.typ_text()}:${selected.join(',')}'
		}
		.fn_decl, .c_fn_decl {
			'${int(node.kind)}:${node.value}'
		}
		.directive {
			// C preprocessor directives are stateful and order-sensitive. Do not
			// deduplicate repeated branches, includes, or matching `#endif`s.
			''
		}
		else {
			''
		}
	}
}

fn decl_text(a &flat.FlatAst, tc &types.TypeChecker, module_name string, node flat.Node, vroot string, source_file string, import_paths map[string]string, declaration_attrs []string, source_is_public bool) string {
	return match node.kind {
		.import_decl {
			import_text(a, node, import_paths)
		}
		.fn_decl {
			fn_text(a, module_name, node, false, declaration_attrs, source_is_public)
		}
		.c_fn_decl {
			fn_text(a, module_name, node, true, declaration_attrs, source_is_public)
		}
		.struct_decl {
			struct_text(a, node, declaration_attrs, source_is_public)
		}
		.global_decl {
			global_text(a, tc, module_name, node)
		}
		.const_decl {
			const_text(a, tc, module_name, node, source_is_public)
		}
		.enum_decl {
			enum_text(a, node, declaration_attrs, source_is_public)
		}
		.type_decl {
			type_text(a, node, source_is_public)
		}
		.interface_decl {
			interface_text(a, node, source_is_public)
		}
		.directive {
			cached_directive_text(node, vroot, source_file)
		}
		else {
			''
		}
	}
}

fn cached_directive_text(node flat.Node, vroot string, source_file string) string {
	if node.value !in ['include', 'insert', 'preinclude', 'postinclude', 'flag', 'pkgconfig', 'define',
		'undef', 'ifdef', 'ifndef', 'if', 'elif', 'else', 'endif', 'pragma', 'error', 'warning'] {
		return ''
	}
	value := cached_directive_value(node.value, node.typ_text(), vroot, source_file)
	return if value.len > 0 { '#${node.value} ${value}' } else { '#${node.value}' }
}

fn cached_directive_value(directive string, value string, vroot string, source_file string) string {
	if directive == 'flag' {
		return cached_resolve_flag_value(value, vroot, source_file)
	}
	result := cached_expand_pseudo_paths(value, vroot, source_file)
	if directive in ['include', 'insert', 'preinclude', 'postinclude'] {
		return cached_resolve_relative_include_path(result, source_file)
	}
	return result
}

fn cached_expand_pseudo_paths(value string, vroot string, source_file string) string {
	mut result := value.replace('@VEXEROOT', vroot)
	result = result.replace('@VROOT', '@VMODROOT')
	if result.contains('@VMODROOT') {
		result = result.replace('@VMODROOT', cached_vmod_root(source_file))
	}
	if result.contains('@DIR') {
		result = result.replace('@DIR', os.real_path(os.dir(source_file)))
	}
	return result
}

fn cached_resolve_relative_include_path(value string, source_file string) string {
	if source_file.len == 0 {
		return value
	}
	quote_start := value.index_u8(`"`)
	if quote_start < 0 {
		return value
	}
	rest := value[quote_start + 1..]
	quote_end_offset := rest.index_u8(`"`)
	if quote_end_offset < 0 {
		return value
	}
	path := rest[..quote_end_offset]
	if path.len == 0 || os.is_abs_path(path) {
		return value
	}
	candidate := os.join_path_single(os.dir(source_file), path)
	if !os.exists(candidate) {
		return value
	}
	resolved := os.real_path(candidate)
	quote_end := quote_start + 1 + quote_end_offset
	return value[..quote_start + 1] + resolved + value[quote_end..]
}

// cached_resolve_flag_value resolves the pseudo variables and the relative paths of
// a `#flag` value for a cached header, one argument at a time. The header is parsed
// again later, so a path that has white space or quotes in it (a V root such as
// `/Volumes/Data 4TB/v`) is quoted where it replaces plain text. Unquoted, it split
// `@VEXEROOT/vlib/builtin/gc_boehm_helpers.o` into two arguments, and the second one
// was then resolved as a path relative to the directory of the header.
fn cached_resolve_flag_value(value string, vroot string, source_file string) string {
	tokens, valid := cached_split_flag_tokens(value)
	if !valid {
		return cached_expand_pseudo_paths(value, vroot, source_file)
	}
	base_dir := if source_file.len > 0 { os.dir(source_file) } else { '' }
	mut changed := false
	mut resolved := []string{cap: tokens.len}
	for token in tokens {
		mut arg := cached_expand_pseudo_paths(token, vroot, source_file)
		if base_dir.len > 0 {
			arg = cached_resolve_relative_flag_path_token(arg, base_dir)
		}
		if arg != token {
			// Without quotes or escapes, the token is plain text, and so is the path
			// that it became. A token with them keeps its own quoting.
			if !token.contains_any('\'"\\') {
				arg = cached_quote_flag_arg(arg)
			}
			changed = true
		}
		resolved << arg
	}
	return if changed { resolved.join(' ') } else { value }
}

// cached_quote_flag_arg quotes a plain `#flag` argument that has white space or quotes
// in it. A joined `-I` or `-L` stays outside of the quotes, so that the argument still
// starts with it. Path-selection expressions are evaluated from their text when the
// header is read, and are kept as they are.
fn cached_quote_flag_arg(arg string) string {
	if !arg.contains_any(' \t\r\n\'"') || arg.contains(r'$first_existing')
		|| arg.contains(r'$when_first_existing') {
		return arg
	}
	for prefix in ['-I', '-L'] {
		if arg.starts_with(prefix) && arg.len > prefix.len {
			return prefix + cached_single_quoted(arg[prefix.len..])
		}
	}
	return cached_single_quoted(arg)
}

// cached_single_quoted quotes `text` for the flag parsers that read cached headers.
// Single quotes have no escapes in them, so the backslashes of a Windows path stay as
// they are on every platform.
fn cached_single_quoted(text string) string {
	return "'" + text.replace("'", "'\\''") + "'"
}

fn cached_split_flag_tokens(value string) ([]string, bool) {
	mut tokens := []string{}
	mut start := -1
	mut quote := u8(0)
	mut escaped := false
	for i, c in value.bytes() {
		if start < 0 {
			if c.is_space() {
				continue
			}
			start = i
		}
		if escaped {
			escaped = false
			continue
		}
		if c == `\\` {
			escaped = true
			continue
		}
		if quote != 0 {
			if c == quote {
				quote = 0
			}
			continue
		}
		if c in [`'`, `\"`] {
			quote = c
			continue
		}
		if c.is_space() {
			tokens << value[start..i]
			start = -1
		}
	}
	if quote != 0 {
		return []string{}, false
	}
	if start >= 0 {
		tokens << value[start..]
	}
	return tokens, true
}

fn cached_resolve_relative_flag_path_token(token string, base_dir string) string {
	// Keep path-selection expressions intact. They are evaluated by the flag parser
	// when the cached header is read; prefixing them with the original source
	// directory changes both their meaning and the program cache key.
	if token.contains(r'$when_first_existing') || token.contains(r'$first_existing') {
		return token
	}
	for prefix in ['-I', '-L'] {
		if token.starts_with(prefix) && token.len > prefix.len {
			path := token[prefix.len..]
			return prefix + cached_resolve_relative_flag_path(path, base_dir)
		}
	}
	if !token.starts_with('-') {
		return cached_resolve_relative_flag_path(token, base_dir)
	}
	return token
}

fn cached_resolve_relative_flag_path(path_token string, base_dir string) string {
	mut path := path_token
	mut quote := u8(0)
	if path.len >= 2 && path[0] in [`'`, `\"`] && path[path.len - 1] == path[0] {
		quote = path[0]
		path = path[1..path.len - 1]
	}
	if !cached_flag_path_is_relative(path) {
		return path_token
	}
	resolved := os.real_path(os.join_path_single(base_dir, path))
	return if quote == 0 { resolved } else { quote.ascii_str() + resolved + quote.ascii_str() }
}

fn cached_flag_path_is_relative(path string) bool {
	if path.len == 0 || os.is_abs_path(path) {
		return false
	}
	return path.starts_with('./') || path.starts_with('../') || path.contains('/')
}

fn cached_vmod_root(source_file string) string {
	if root := util.nearest_vmod_root(source_file) {
		return root
	}
	return os.dir(os.real_path(source_file))
}

fn import_text(a &flat.FlatAst, node flat.Node, import_paths map[string]string) string {
	mut names := []string{}
	for i in 0 .. node.children_count {
		names << a.child_node(&node, i).value
	}
	return import_text_with_names(node, import_paths[node.value] or { node.value }, names)
}

// header_import_text is import_text for a module header, which joins the imports of
// all the files of a module in one file. Two files can select the same symbol of
// a module, which one file cannot do twice: the header selects it once.
fn header_import_text(a &flat.FlatAst, node flat.Node, import_paths map[string]string, mut selected map[string]bool) string {
	import_path := import_paths[node.value] or { node.value }
	mut names := []string{}
	for i in 0 .. node.children_count {
		name := a.child_node(&node, i).value
		key := '${import_path}\x00${name}'
		if selected[key] {
			continue
		}
		selected[key] = true
		names << name
	}
	return import_text_with_names(node, import_path, names)
}

fn import_text_with_names(node flat.Node, import_path string, names []string) string {
	mut text := 'import ${import_path}'
	default_alias := import_path.all_after_last('.')
	if node.typ != 0 && node.typ_text() != default_alias {
		text += ' as ${node.typ_text()}'
	}
	if names.len > 0 {
		text += ' { ${names.join(', ')} }'
	}
	return text
}

fn fn_text(a &flat.FlatAst, module_name string, node flat.Node, is_c bool, declaration_attrs []string, source_is_public bool) string {
	mut params := []flat.Node{}
	for i in 0 .. node.children_count {
		child := a.child_node(&node, i)
		if child.kind == .param {
			params << child
		}
	}
	decl_name := node.value
	name := if node.is_static_type_method() {
		if receiver, method := flat.decode_static_type_method_name(decl_name) {
			'${receiver}.${method}'
		} else {
			decl_name
		}
	} else {
		decl_name
	}
	visibility := if !is_c && (node.op == .arrow || source_is_public) { 'pub ' } else { '' }
	mut head := if is_c { 'fn C.${name}' } else { '${visibility}fn ${name}' }
	mut param_start := 0
	if !is_c && !node.is_static_type_method() && name.contains('.') && params.len > 0 {
		receiver_type := flat.source_type_id(name.all_before_last('.'))
		first_type := clean_receiver_type(params[0].typ)
		if first_type == receiver_type
			|| flat.source_type_syntax(first_type).unqualified() == flat.source_type_syntax(receiver_type).unqualified() {
			receiver := params[0]
			receiver_name := if receiver.value.len > 0 { receiver.value } else { 'it' }
			mut receiver_decl_type := receiver.typ
			mut receiver_prefix := ''
			if receiver.is_mut {
				receiver_prefix = 'mut '
				receiver_decl_type = flat.source_type_syntax(flat.source_type_syntax(receiver_decl_type).pointer_raw_base()).trimmed()
			} else if flat.source_type_shape(receiver_decl_type).has(.shared_type) {
				receiver_prefix = 'shared '
				receiver_decl_type = flat.source_type_syntax(flat.source_type_syntax(receiver_decl_type).raw_base()).trimmed()
			}
			head = '${visibility}fn (${receiver_prefix}${receiver_name} ${flat.source_type_name(receiver_decl_type)}) ${name.all_after_last('.')}'
			param_start = 1
		}
	}
	generic_params := node.generic_params()
	if generic_params.len > 0 {
		head += '[${generic_params.join(', ')}]'
	}
	mut ptexts := []string{}
	for i := param_start; i < params.len; i++ {
		p := params[i]
		mut pname := p.value
		if pname.len == 0 {
			pname = 'arg${i - param_start}'
		}
		mut ptype := p.typ
		mut prefix := ''
		if p.is_mut && p.op == .amp {
			prefix = 'mut '
			if !flat.source_type_shape(ptype).has(.pointer) {
				ptype = flat.source_type_composition_one(.pointer, ptype)
			}
		} else if flat.source_type_shape(ptype).has(.pointer) && p.is_mut {
			prefix = 'mut '
			ptype = flat.source_type_syntax(flat.source_type_syntax(ptype).raw_base()).trimmed()
		}
		ptexts << '${prefix}${pname} ${flat.source_type_name(ptype)}'
	}
	head += '(${ptexts.join(', ')})'
	if node.typ != 0 && node.typ != flat.source_type_void {
		head += ' ${node.typ_text()}'
	}
	mut attr_lines := []string{}
	if fn_is_disabled(a, module_name, decl_name) {
		attr_lines << '@[if false]'
	}
	mut attrs := []string{}
	if !cached_declaration_has_attr(declaration_attrs, 'export') {
		if export_name := fn_export_name(a, module_name, decl_name) {
			attrs << "export: '${escape_v_string(export_name)}'"
		}
	}
	if !cached_declaration_has_attr(declaration_attrs, 'noreturn')
		&& fn_is_noreturn(a, module_name, if is_c { 'C.${decl_name}' } else { decl_name }) {
		attrs << 'noreturn'
	}
	if attrs.len > 0 {
		attr_lines << '@[${attrs.join('; ')}]'
	}
	if attr_lines.len > 0 {
		return '${attr_lines.join('\n')}\n${head}'
	}
	return head
}

fn fn_is_disabled(a &flat.FlatAst, module_name string, name string) bool {
	if module_name.len == 0 || module_name in ['main', 'builtin'] {
		return name in a.disabled_fns
	}
	qualified_name := if name.starts_with('${module_name}.') {
		name
	} else {
		'${module_name}.${name}'
	}
	// Only the exact module: `dbg` of `c.util` is not the disabled one of `util`.
	return qualified_name in a.disabled_fns
}

fn fn_export_name(a &flat.FlatAst, module_name string, name string) ?string {
	if module_name.len == 0 || module_name in ['main', 'builtin'] {
		return a.export_fn_names[name] or { none }
	}
	qualified_name := if name.starts_with('${module_name}.') {
		name
	} else {
		'${module_name}.${name}'
	}
	return a.export_fn_names[qualified_name] or { none }
}

fn fn_is_noreturn(a &flat.FlatAst, module_name string, name string) bool {
	if module_name.len == 0 || module_name in ['main', 'builtin'] || name.starts_with('C.') {
		return name in a.noreturn_fns
	}
	qualified_name := if name.starts_with('${module_name}.') {
		name
	} else {
		'${module_name}.${name}'
	}
	if qualified_name in a.noreturn_fns {
		return true
	}
	short_module := module_name.all_after_last('.')
	short_qualified_name := if name.starts_with('${short_module}.') {
		name
	} else {
		'${short_module}.${name}'
	}
	return short_qualified_name in a.noreturn_fns
}

fn clean_receiver_type(value u32) u32 {
	mut typ := flat.source_type_syntax(value).pointer_base()
	if flat.source_type_shape(typ).has(.shared_type) {
		typ = flat.source_type_syntax(flat.source_type_syntax(typ).raw_base()).trimmed()
	}
	return typ
}

fn generic_suffix(params []string) string {
	return if params.len > 0 { '[${params.join(', ')}]' } else { '' }
}

fn append_struct_field_nodes(a &flat.FlatAst, id flat.NodeId, mut fields []flat.NodeId) {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return
	}
	node := a.nodes[int(id)]
	if node.kind == .field_decl {
		fields << id
		return
	}
	if node.kind != .block {
		return
	}
	for i in 0 .. node.children_count {
		append_struct_field_nodes(a, a.child(&node, i), mut fields)
	}
}

fn struct_text(a &flat.FlatAst, node flat.Node, declaration_attrs []string, source_is_public bool) string {
	kind := if node.typ_text().split(',').contains('union') { 'union' } else { 'struct' }
	visibility := if source_is_public { 'pub ' } else { '' }
	mut head := '${visibility}${kind} ${node.value}${generic_suffix(node.generic_params())}'
	for part in node.typ_text().split(',') {
		if part.starts_with('implements=') {
			head += ' implements ' + part.all_after('=').replace('|', ', ')
		}
	}
	if node.typ_text().split(',').contains('params')
		&& !cached_declaration_has_attr(declaration_attrs, 'params') {
		head = '@[params]\n${head}'
	}
	if node.children_count == 0 {
		// Only a C or JS struct may be declared without a body.
		if node.value.starts_with('C.') || node.value.starts_with('JS.') {
			return head
		}
		return '${head} {\n}'
	}
	mut out := strings.new_builder(256)
	out.writeln('${head} {')
	mut section := ''
	mut field_ids := []flat.NodeId{}
	for i in 0 .. node.children_count {
		append_struct_field_nodes(a, a.child(&node, i), mut field_ids)
	}
	for field_id in field_ids {
		field := a.node(field_id)
		field_params := field.generic_params()
		flags := if field_params.len > 0 { field_params[0] } else { '' }
		wanted := if flags.contains('g') {
			'__global'
		} else if flags.contains('p') && flags.contains('m') {
			'pub mut'
		} else if flags.contains('p') {
			'pub'
		} else if flags.contains('m') {
			'mut'
		} else {
			''
		}
		if wanted != section && wanted.len > 0 {
			out.writeln('${wanted}:')
			section = wanted
		}
		if field_params.len > 1 {
			attrs := cached_field_attribute_sources(field, field_params[1..])
			out.writeln('\t@[${attrs.join('; ')}]')
		}
		mut line := '\t${field.value}'
		if field.typ != 0 && !flags.contains('e') {
			line += ' ${field.typ_text()}'
		}
		if field.children_count > 0 {
			value := expr_text(a, a.child(field, 0))
			if value.len > 0 {
				line += ' = ${value}'
			}
		}
		out.writeln(line)
	}
	out.write_string('}')
	return out.str()
}

fn global_text(a &flat.FlatAst, tc &types.TypeChecker, module_name string, node flat.Node) string {
	mut out := strings.new_builder(128)
	out.writeln('__global (')
	for i in 0 .. node.children_count {
		field := a.child_node(&node, i)
		// The qualifiers the parser recorded have to survive the round trip. The
		// cached header is reparsed, so a dropped `volatile` produces a global
		// whose C declaration no longer says what the V one did -- and only for
		// consumers of a cached module, which is the worst way for it to differ.
		// `const` was being lost the same way.
		mut line := '\t'
		qualifiers := field.generic_params()
		if 'const' in qualifiers {
			line += 'const '
		}
		if 'volatile' in qualifiers {
			line += 'volatile '
		}
		line += field.value
		mut field_type := field.typ
		if field_type == 0 {
			field_type = cached_global_source_type_id(tc, module_name, field.value)
		}
		if field_type != 0 {
			line += ' ${cached_type_source_text(tc, field_type)}'
		}
		if field.children_count > 0 {
			value := expr_text(a, a.child(field, 0))
			if value.len > 0 {
				line += ' = ${value}'
			}
		}
		out.writeln(line)
	}
	out.write_string(')')
	return out.str()
}

fn cached_global_source_type_id(tc &types.TypeChecker, module_name string, name string) u32 {
	for candidate in [name, '${module_name}.${name}', '${module_name.all_after_last('.')}.${name}'] {
		if typ := tc.file_scope.lookup_id(flat.source_type_id(candidate)) {
			source_id := typ.source_type_id()
			if source_id in [flat.source_type_nil, flat.source_type_none, flat.source_type_unknown] {
				return flat.source_type_voidptr
			}
			if flat.source_type_shape(source_id).has(.pointer)
				&& flat.source_type_shape(source_id).has(.bracketed) {
				syntax := flat.source_type_syntax(source_id)
				if syntax.generic_base() == source_type_void_pointer_head {
					return flat.source_type_composition_two(.concat, flat.source_type_voidptr, syntax.bracket_from())
				}
			}
			return source_id
		}
	}
	return 0
}

fn cached_type_source_text(tc &types.TypeChecker, source_id u32) string {
	typ := tc.parse_resolution_type(source_id)
	if typ is types.ArrayFixed {
		len_text := if typ.len_expr.len > 0 { typ.len_expr } else { typ.len.str() }
		return '[${len_text}]${cached_type_source_name(typ.elem_type)}'
	}
	return flat.source_type_name(source_id)
}

fn cached_type_source_name(typ types.Type) string {
	if typ is types.ArrayFixed {
		len_text := if typ.len_expr.len > 0 { typ.len_expr } else { typ.len.str() }
		return '[${len_text}]${cached_type_source_name(typ.elem_type)}'
	}
	return typ.name()
}

fn const_initializer_is_stored(a &flat.FlatAst, expr_id flat.NodeId, typ types.Type) bool {
	return typ is types.Array || typ is types.ArrayFixed || typ is types.Map
		|| typ is types.Struct || typ is types.Pointer || typ is types.Interface
		|| typ is types.SumType || typ is types.OptionType || typ is types.ResultType
		|| (a.node(expr_id).kind == .call && typ !is types.FnType)
}

// type_name_with_module returns the type spelling `name` with the prefix `module_name` before the
// types that this module declares. The checker leaves it out for some of them, depending on what
// else the program made it look at.
fn type_name_with_module(tc &types.TypeChecker, name string, module_name string) string {
	mut out := strings.new_builder(name.len + module_name.len + 1)
	mut i := 0
	for i < name.len {
		mut end := i
		for end < name.len && (name[end].is_letter() || name[end].is_digit() || name[end] in [
			`_`,
			`.`,
		]) {
			end++
		}
		if end == i {
			out.write_u8(name[i])
			i++
			continue
		}
		word := name[i..end]
		if word[0].is_capital() && !word.contains('.')
			&& tc.is_locally_declared_bare_type(flat.source_type_id('${module_name}.${word}')) {
			out.write_string('${module_name}.')
		}
		out.write_string(word)
		i = end
	}
	return out.str()
}

fn const_text(a &flat.FlatAst, tc &types.TypeChecker, module_name string, node flat.Node, source_is_public bool) string {
	mut lines := []string{cap: node.children_count}
	for i in 0 .. node.children_count {
		field := a.child_node(&node, i)
		mut line := field.value
		if field.children_count > 0 {
			expr_id := a.child(field, 0)
			typ := tc.resolve_type(expr_id)
			if const_initializer_is_stored(a, expr_id, typ) {
				// Stored constants belong to the module object. Its interface needs
				// the checked type, not the table or the code that initializes it.
				lines << '${line} ${type_name_with_module(tc, cached_type_source_name(typ), module_name)}'
				continue
			}
			value := expr_text(a, expr_id)
			if value.len > 0 {
				line += ' = ${value}'
			} else {
				line += ' int'
			}
		} else if field.typ != 0 {
			line += ' ${field.typ_text()}'
		} else {
			line += ' int'
		}
		lines << line
	}
	if source_is_public && lines.len == 1 {
		return 'pub const ${lines[0]}'
	}
	mut out := strings.new_builder(128)
	visibility := if source_is_public { 'pub ' } else { '' }
	out.writeln('${visibility}const (')
	for line in lines {
		out.writeln('\t${line}')
	}
	out.write_string(')')
	return out.str()
}

fn enum_text(a &flat.FlatAst, node flat.Node, declaration_attrs []string, source_is_public bool) string {
	mut out := strings.new_builder(128)
	if node.typ_text() == 'flag' && !cached_declaration_has_attr(declaration_attrs, 'flag') {
		out.writeln('@[flag]')
	}
	params := node.generic_params()
	if params.contains('json_as_number')
		&& !cached_declaration_has_attr(declaration_attrs, 'json_as_number') {
		out.writeln('@[json_as_number]')
	}
	visibility := if source_is_public { 'pub ' } else { '' }
	mut head := '${visibility}enum ${node.value}'
	backing := node.enum_backing_type_id()
	if backing != 0 {
		head += ' as ${flat.source_type_name(backing)}'
	}
	out.writeln('${head} {')
	for i in 0 .. node.children_count {
		field := a.child_node(&node, i)
		for attr in cached_field_attribute_sources(field, field.generic_params()) {
			out.writeln('\t@[${attr}]')
		}
		mut line := '\t${field.value}'
		if field.children_count > 0 {
			value := expr_text(a, a.child(field, 0))
			if value.len > 0 {
				line += ' = ${value}'
			}
		}
		out.writeln(line)
	}
	out.write_string('}')
	return out.str()
}

fn type_text(a &flat.FlatAst, node flat.Node, source_is_public bool) string {
	visibility := if source_is_public { 'pub ' } else { '' }
	head := '${visibility}type ${node.value}${generic_suffix(node.generic_params())} = '
	if node.children_count == 0 {
		return head + node.typ_text()
	}
	mut variants := []string{}
	for i in 0 .. node.children_count {
		variants << a.child_node(&node, i).value_text()
	}
	return head + variants.join(' | ')
}

fn interface_text(a &flat.FlatAst, node flat.Node, source_is_public bool) string {
	mut out := strings.new_builder(128)
	visibility := if source_is_public { 'pub ' } else { '' }
	out.writeln('${visibility}interface ${node.value}${generic_suffix(node.generic_params())} {')
	mut has_mut_fields := false
	for i in 0 .. node.children_count {
		field := a.child_node(&node, i)
		if !field.is_mut {
			out.writeln(interface_field_text(a, field))
		} else {
			has_mut_fields = true
		}
	}
	if has_mut_fields {
		out.writeln('mut:')
		for i in 0 .. node.children_count {
			field := a.child_node(&node, i)
			if field.is_mut {
				out.writeln(interface_field_text(a, field))
			}
		}
	}
	out.write_string('}')
	return out.str()
}

fn interface_field_text(a &flat.FlatAst, field &flat.Node) string {
	if field.op == .dot {
		mut params := []string{}
		for pi in 0 .. field.children_count {
			param := a.child_node(field, pi)
			mut prefix := ''
			mut param_type := param.typ
			if param.is_mut {
				prefix = 'mut '
				if param.op == .amp {
					if !flat.source_type_shape(param_type).has(.pointer) {
						param_type = flat.source_type_composition_one(.pointer, param_type)
					}
				} else if flat.source_type_shape(param_type).has(.pointer) {
					param_type = flat.source_type_syntax(flat.source_type_syntax(param_type).raw_base()).trimmed()
				}
			}
			params << '${prefix}arg${pi} ${flat.source_type_name(param_type)}'
		}
		ret := if field.typ != 0 { ' ${field.typ_text()}' } else { '' }
		attr := if field.flags & flat.node_flag_unsafe_interface_method != 0 {
			'\t@[unsafe]\n'
		} else {
			''
		}
		return '${attr}\t${field.value}(${params.join(', ')})${ret}'
	}
	if field.typ != 0 {
		return '\t${field.value} ${field.typ_text()}'
	}
	return '\t${field.value}'
}

fn expr_text(a &flat.FlatAst, id flat.NodeId) string {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return ''
	}
	node := a.nodes[int(id)]
	return match node.kind {
		.int_literal, .float_literal, .bool_literal {
			node.value_text()
		}
		.ident {
			flat.written_import_name(node.value_text())
		}
		.char_literal {
			if node.value.starts_with('c:') {
				c_string_expr_text(node.value[2..])
			} else {
				'`${escape_v_char(node.value)}`'
			}
		}
		.string_literal {
			"'${escape_v_string(node.value)}'"
		}
		.nil_literal {
			'nil'
		}
		.none_expr {
			'none'
		}
		.paren {
			'(${expr_text(a, a.child(&node, 0))})'
		}
		.prefix {
			'${op_text(node.op)}${expr_text(a, a.child(&node, 0))}'
		}
		.postfix {
			'${expr_text(a, a.child(&node, 0))}${op_text(node.op)}'
		}
		.infix {
			'${expr_text(a, a.child(&node, 0))} ${op_text(node.op)} ${expr_text(a, a.child(&node, 1))}'
		}
		.selector {
			if node.children_count > 0 {
				'${expr_text(a, a.child(&node, 0))}.${node.value_text()}'
			} else {
				node.value_text()
			}
		}
		.enum_val {
			if node.value.starts_with('.') {
				node.value
			} else {
				'.${node.value}'
			}
		}
		.call {
			call_expr_text(a, node)
		}
		.cast_expr, .as_expr {
			target := if node.typ != 0 { node.typ_text() } else { node.value_text() }
			'${target}(${expr_text(a, a.child(&node, 0))})'
		}
		.sizeof_expr {
			'sizeof(${node.value_text()})'
		}
		.typeof_expr {
			'typeof(${expr_text(a, a.child(&node, 0))})'
		}
		.array_literal {
			list_expr_text(a, node, '[', ']')
		}
		.array_init {
			array_init_expr_text(a, node)
		}
		.map_init {
			map_expr_text(a, node)
		}
		.struct_init {
			struct_init_expr_text(a, node)
		}
		.field_init {
			if node.children_count > 0 {
				value := expr_text(a, a.child(&node, 0))
				if node.value.len > 0 {
					'${node.value}: ${value}'
				} else {
					value
				}
			} else {
				node.value
			}
		}
		.block {
			if node.children_count == 1 {
				expr_text(a, a.child(&node, 0))
			} else {
				''
			}
		}
		else {
			''
		}
	}
}

fn expr_can_serialize(a &flat.FlatAst, id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return false
	}
	node := a.nodes[int(id)]
	return match node.kind {
		.int_literal, .float_literal, .bool_literal, .ident, .char_literal, .string_literal,
		.nil_literal, .none_expr, .enum_val, .sizeof_expr {
			true
		}
		.paren, .prefix, .postfix, .typeof_expr {
			node.children_count == 1 && expr_can_serialize(a, a.child(&node, 0))
		}
		.infix {
			node.children_count == 2 && expr_children_can_serialize(a, node)
		}
		.selector {
			node.children_count == 0
				|| (node.children_count == 1 && expr_can_serialize(a, a.child(&node, 0)))
		}
		.call, .array_literal, .array_init, .struct_init {
			expr_children_can_serialize(a, node)
		}
		.map_init {
			(node.source_value_id() != 0 || node.typ != 0) && node.children_count % 2 == 0
				&& expr_children_can_serialize(a, node)
		}
		.cast_expr, .as_expr {
			node.children_count == 1 && expr_can_serialize(a, a.child(&node, 0))
		}
		.field_init {
			node.children_count == 0
				|| (node.children_count == 1 && expr_can_serialize(a, a.child(&node, 0)))
		}
		.block {
			node.children_count == 1 && expr_can_serialize(a, a.child(&node, 0))
		}
		else {
			false
		}
	}
}

fn expr_children_can_serialize(a &flat.FlatAst, node flat.Node) bool {
	for i in 0 .. node.children_count {
		if !expr_can_serialize(a, a.child(&node, i)) {
			return false
		}
	}
	return true
}

fn array_init_expr_text(a &flat.FlatAst, node flat.Node) string {
	mut values := []string{}
	for i in 0 .. node.children_count {
		values << expr_text(a, a.child(&node, i))
	}
	typ := if node.typ != 0 { node.typ_text() } else { node.value_text() }
	return '${typ}{${values.join(', ')}}'
}

fn call_expr_text(a &flat.FlatAst, node flat.Node) string {
	if node.children_count == 0 {
		return '${node.value_text()}()'
	}
	callee := expr_text(a, a.child(&node, 0))
	mut args := []string{}
	for i in 1 .. node.children_count {
		args << expr_text(a, a.child(&node, i))
	}
	return '${callee}(${args.join(', ')})'
}

fn list_expr_text(a &flat.FlatAst, node flat.Node, open string, close string) string {
	mut values := []string{}
	for i in 0 .. node.children_count {
		values << expr_text(a, a.child(&node, i))
	}
	prefix := if node.typ != 0 { node.typ_text() } else { '' }
	return '${prefix}${open}${values.join(', ')}${close}'
}

fn map_expr_text(a &flat.FlatAst, node flat.Node) string {
	mut values := []string{}
	for i := 0; i + 1 < node.children_count; i += 2 {
		values << '${expr_text(a, a.child(&node, i))}: ${expr_text(a, a.child(&node, i + 1))}'
	}
	prefix := if node.source_value_id() != 0 {
		node.value_text()
	} else if node.typ != 0 {
		node.typ_text()
	} else {
		'map[string]string'
	}
	return '${prefix}{${values.join(', ')}}'
}

fn struct_init_expr_text(a &flat.FlatAst, node flat.Node) string {
	mut values := []string{}
	for i in 0 .. node.children_count {
		values << expr_text(a, a.child(&node, i))
	}
	return '${node.value_text()}{${values.join(', ')}}'
}

fn op_text(op flat.Op) string {
	return match op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		.eq { '==' }
		.ne { '!=' }
		.lt { '<' }
		.gt { '>' }
		.le { '<=' }
		.ge { '>=' }
		.amp { '&' }
		.pipe { '|' }
		.xor { '^' }
		.left_shift { '<<' }
		.right_shift { '>>' }
		.right_shift_unsigned { '>>>' }
		.logical_and { '&&' }
		.logical_or { '||' }
		.not { '!' }
		.bit_not { '~' }
		else { '' }
	}
}

fn escape_v_string(value string) string {
	mut out := strings.new_builder(value.len)
	for i, c in value.bytes() {
		match c {
			`\\` {
				out.write_u8(`\\`)
				out.write_u8(`\\`)
			}
			`'` {
				out.write_u8(`\\`)
				out.write_u8(`'`)
			}
			`\n` {
				out.write_string('\\n')
			}
			`\r` {
				out.write_string('\\r')
			}
			`\t` {
				out.write_string('\\t')
			}
			`$` {
				if i + 1 < value.len && (value[i + 1] == `{` || value[i + 1].is_letter()
					|| value[i + 1] == `_`) {
					out.write_u8(`\\`)
				}
				out.write_u8(c)
			}
			else {
				out.write_u8(c)
			}
		}
	}
	return out.str()
}

fn escape_v_char(value string) string {
	// The scanner keeps the original spelling between the backticks, including
	// escape sequences. Escaping it again would turn `\\` into `\\\\` in a
	// cached header and change the rune's value when that header is parsed.
	return value
}

// C-string nodes retain escape spellings. Preserve those escapes while using a
// double-quoted delimiter, including strings originally written with single quotes.
fn c_string_expr_text(value string) string {
	mut out := strings.new_builder(value.len + 4)
	out.write_string('c"')
	mut escaped := false
	for ch in value {
		if escaped {
			if ch != `\'` { out.write_u8(`\\`) }
			out.write_u8(ch)
			escaped = false
		} else if ch == `\\` {
			escaped = true
		} else if ch == `"` {
			out.write_string('\\"')
		} else {
			out.write_u8(ch)
		}
	}
	if escaped { out.write_string('\\\\') }
	out.write_u8(`"`)
	return out.str()
}

// source_contains_spec_contracts reports whether `source` declares a `spec fn` or a
// `spec interface`. It reads the tokens that the parser reads and applies the test of
// the parser, so comments and strings neither hide a declaration nor look like one.
// Declaration-only cache headers cannot yet carry inherited contract metadata.
fn source_contains_spec_contracts(source string) bool {
	if !source_may_contain_spec_contracts(source) {
		return false
	}
	// The facts of a file are shared by builds with and without `-ownership`, which read
	// an expression like `f['a](x)` differently, so a declaration in either reading counts.
	for defines in [[]string{}, ['ownership']] {
		prefs := pref.Preferences{
			user_defines: defines
		}
		// `.skip_interpolation` would count the braces of a string inside `${}`, and
		// could run past the end of the outer string.
		mut tokens := scanner.new_scanner(&prefs, .normal)
		tokens.init(&vtoken.File{}, source)
		mut after_spec := false
		for {
			tok := tokens.scan()
			if tok == .eof {
				break
			}
			if after_spec && tok in [.key_fn, .key_interface] {
				return true
			}
			after_spec = tok == .name && tokens.lit == 'spec'
		}
	}
	return false
}

// source_may_contain_spec_contracts reports whether the word `spec` occurs in `source`
// before a comment or a word with the first letter of `fn` or of `interface`. A source
// without that needs no scan.
fn source_may_contain_spec_contracts(source string) bool {
	mut pos := 0
	for {
		start := source.index_after('spec', pos) or { return false }
		pos = start + 4
		if start > 0 && signature_name_char(source[start - 1]) {
			continue
		}
		mut next := pos
		for next < source.len && source[next] in [` `, `\t`, `\r`, `\n`] {
			next++
		}
		if next >= source.len {
			return false
		}
		if source[next] == `/` || (next > pos && source[next] in [`f`, `i`]) {
			return true
		}
	}
	return false
}
