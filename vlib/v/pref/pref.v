module pref

import os
import strings
import time
import v.cmdexec
import v.vmod

const macos_v_caller_vexe_env = 'V_MACOS_V3_CALLER_VEXE'
const macos_v_caller_vexe_present_env = 'V_MACOS_V3_CALLER_VEXE_PRESENT'
const macos_v_caller_vchild_env = 'V_MACOS_V3_CALLER_VCHILD'
const macos_v_caller_vchild_present_env = 'V_MACOS_V3_CALLER_VCHILD_PRESENT'
const macos_v_private_environment_names = [
	'V_MACOS_V3_VHASH',
	'V_MACOS_V3_VCURRENT_HASH',
	'V_MACOS_V3_EMBEDDED',
	'V3_CRUN_BUILD_IDENTITY',
	'V3_INTERNAL_RESTART',
	'V3_INTERNAL_CACHE_RECOVERY',
	'V3_INTERNAL_CACHE_FORCE_SOURCE',
	'V3_INTERNAL_CACHE_EARLY_PROGRAM',
	macos_v_caller_vexe_env,
	macos_v_caller_vexe_present_env,
	macos_v_caller_vchild_env,
	macos_v_caller_vchild_present_env,
]

// Subsystem selects the Windows executable subsystem.
pub enum Subsystem {
	auto
	console
	windows
}

// Preferences represents preferences data used by pref.
pub struct Preferences {
pub mut:
	verbose bool
	// partial_eval runs the flat-AST partial evaluator before transform lowers
	// structured control flow.
	partial_eval bool
	// show_regalloc_stats asks the native backends to report register
	// allocation statistics after code generation.
	show_regalloc_stats bool
	no_parallel         bool
	output_file         string
	target              Target = host_target()
	user_defines        []string
	compile_values      map[string]string
	backend             string = 'c'
	// Directory of the explicitly selected in-process backend.
	backend_source string
	// ext_backend_command is the program of `-b ext:<command>`. The C backend
	// still generates the C; the program replaces the final C compile/link step.
	// It is one executable path, never a shell command line.
	ext_backend_command string
	// fastc_native_bridge selects separate native ownership for executable output.
	fastc_native_bridge bool
	// ownership_mode marks an explicit `-ownership` user build, as opposed to a
	// compiler built with `-d ownership` to provide the checker.
	ownership_mode bool
	ccompiler      string = 'gcc'
	// c_std is the selected ISO or GNU C standard, e.g. "c11" or "gnu11".
	// Empty keeps the historical gnu11 default.
	c_std string
	// c_extensions overrides the extension mode of c_std: "iso" or "gnu".
	// Empty means the extension mode is taken from c_std itself.
	c_extensions string
	// cxx_std is the C++ standard used for C++ helper objects, e.g. "gnu++17".
	// Empty keeps the historical gnu++17 default.
	cxx_std string
	// error_c_std_downgrade promotes per-compiler standard downgrades to errors.
	error_c_std_downgrade bool
	// no_std suppresses V's language-standard switch for C and C++ units.
	no_std                bool
	force_bounds_checking bool
	// checked_unsafe keeps runtime bounds checks inside `unsafe` blocks and
	// `[direct_array_access]` functions, for auditing and hardening builds.
	checked_unsafe bool
	check_overflow bool // require panic-on-overflow semantics for integer arithmetic
	// static_analysis enables the opt-in `-static-analysis` constant-integer lint pass.
	static_analysis     bool
	enable_globals      bool
	vroot               string = detect_vroot()
	vexe                string = detect_vexe()
	vhash               string
	vcurrent_hash       string
	selfhost            bool
	building_v          bool // compiling the V compiler itself: no generics, skip monomorphization
	is_prod             bool
	warn_about_allocs   bool
	is_debug            bool
	is_test             bool // at least one compatible user test file is being compiled
	is_fmt              bool // preserve source-only syntax needed by the V formatter
	meta_limit          u64 = 1_000_000 // maximum interpreter steps per compile-time expression
	migrate_json2       bool // rewrite supported legacy json calls while formatting
	is_livemain         bool
	is_liveshared       bool
	is_shared           bool
	subsystem           Subsystem
	no_builtin          bool
	no_preludes         bool
	module_search_paths []string
	// module_resolution_root is the directory that owns the entry sources. It
	// distinguishes a project's retired `modules/` lookup level from a project
	// whose own root happens to carry that name.
	module_resolution_root string
	thread_stack_size      int = 8 * 1024 * 1024
	// target_libc_headers marks a target that supplies the C library headers
	// itself, so the generated C must include them rather than restate what they
	// declare. A kernel, compiling `-nostdinc` against its own header tree, is the
	// case. It cannot be inferred from the target OS, which also hosts ordinary
	// programs that link the host's libc. Distinct from V1's `-freestanding`,
	// which means no libc at all.
	target_libc_headers bool
	// V3 backends currently do not lower V inline-assembly nodes. Keep this an
	// explicit capability so guarded stdlib assembly selects its software path.
	supports_inline_asm            bool
	preserve_comptime_conditionals bool
	// preserve_fn_contracts retains source clauses for verification tools. Normal
	// compilation lowers them to assertions after validating their restricted scope.
	preserve_fn_contracts bool
	// exclude holds the `-exclude` glob patterns, already expanded for `@vroot`,
	// `@vlib` and `@vmodules`. A source file whose path matches one of them is
	// dropped from every directory listing, e.g. `-exclude @vlib/math/*.c.v`
	// selects the pure V implementations of the math module.
	exclude []string
	// output_cross_c requests portable C that is not tied to one target OS,
	// architecture or C compiler (`-os cross`). Target-dependent `$if` branches
	// are all kept and decided by the C preprocessor instead of by the checker.
	output_cross_c bool
	// raw_vsh_file is the real path of an input without the `.vsh` extension that
	// is still compiled as a V script (`-raw-vsh-tmp-prefix`).
	raw_vsh_file string
	// orm_schema_file is the database schema snapshot that `-orm-schema` names.
	// When set, ORM statements are checked against the columns of that snapshot.
	orm_schema_file string
	// max_generic_instances caps distinct generic specializations in one compilation.
	max_generic_instances u64 = 4096
	// target_spec_file is the target manifest named by `-target`, if any.
	target_spec_file string
	// dump_target prints the resolved target specification and exits (`-dump-target`).
	dump_target bool
pub:
	build_date      string
	build_time      string
	build_timestamp string
pub mut:
	// hot_fn extracts raw machine code for a single function only (hot reload).
	hot_fn string
	// wasm_cabi enables canonical-ABI strings for wasm exports (`-d wasm_cabi`, `-component`).
	wasm_cabi bool
}

// without_excluded returns files minus explicit exclusions and hosted math
// overrides that a syscall-only freestanding C build cannot link.
pub fn (p &Preferences) without_excluded(files []string) []string {
	pure_math := p.backend == 'c' && (p.target.os == 'linux' || (p.target.os == 'macos' && p.target.arch == 'amd64')) && 'freestanding' in p.user_defines
	if p.exclude.len == 0 && !pure_math {
		return files
	}
	math_dir := if pure_math { os.join_path(p.vroot, 'vlib', 'math') } else { '' }
	mut kept := []string{cap: files.len}
	for file in files {
		if pure_math && file.ends_with('.c.v') && os.dir(file) == math_dir {
			continue
		}
		mut is_excluded := false
		for pattern in p.exclude {
			if file.match_glob(pattern) {
				is_excluded = true
				break
			}
		}
		if !is_excluded {
			kept << file
		}
	}
	return kept
}

// Target is the canonical description of the platform for which code is generated.
// Host properties must not be used for target-dependent source selection or semantics.
pub struct Target {
pub:
	os            string
	arch          string
	abi           string
	endian        string
	pointer_bits  int
	object_format string
}

// host_arch returns the normalized architecture of the compiler process.
pub fn host_arch() string {
	$if arm64 {
		return 'arm64'
	} $else $if amd64 {
		return 'amd64'
	} $else $if arm32 {
		return 'arm32'
	} $else $if rv32 {
		return 'riscv32'
	} $else $if rv64 {
		return 'riscv64'
	} $else $if s390x {
		return 's390x'
	} $else $if ppc64le {
		return 'ppc64le'
	} $else $if ppc64 {
		return 'ppc64'
	} $else $if ppc {
		return 'ppc'
	} $else $if loongarch64 {
		return 'loongarch64'
	} $else $if mips64le {
		return 'mips64le'
	} $else $if sparc64 {
		return 'sparc64'
	} $else $if wasm32 {
		return 'wasm32'
	} $else $if i386 {
		return 'x86'
	} $else $if x32 {
		return 'x86'
	} $else {
		// Runtime fallback for hosts whose architecture was unknown when this
		// compiler was built (e.g. bootstrapping a new port with an older vc).
		// `normalized_arch` maps common `uname -m` spellings such as `mips64`
		// to the canonical `mips64le`; unknown machines still report `unknown`
		// so `host_target()` keeps failing for genuinely unsupported hosts.
		machine := os.uname().machine.to_lower()
		canonical := normalized_arch(machine)
		if is_supported_arch(canonical) {
			return canonical
		}
		return 'unknown'
	}
}

// native_backend returns the native backend for the compiler's host architecture.
pub fn native_backend() string {
	return native_backend_for_arch(host_arch())
}

// native_backend_for_arch returns the native backend for the requested architecture.
// Unsupported architectures retain `native` so the driver can diagnose the target.
pub fn native_backend_for_arch(arch string) string {
	return match normalized_arch(arch.trim_space().to_lower()) {
		'amd64' { 'amd64' }
		'arm64' { 'arm64' }
		else { 'native' }
	}
}

// host_target returns the platform on which the compiler process is running.
pub fn host_target() Target {
	return target_from(os.user_os(), host_arch()) or {
		panic('unsupported compiler host target ${os.user_os()}/${host_arch()}')
	}
}

// default_thread_stack_size returns the target-specific spawned-thread stack size.
pub fn (target Target) default_thread_stack_size() int {
	return default_thread_stack_size_for_bits(target.pointer_bits)
}

// default_thread_stack_size_for_bits returns the spawned-thread stack size for a
// target with `pointer_bits`-bit pointers.
pub fn default_thread_stack_size_for_bits(pointer_bits int) int {
	return if pointer_bits == 32 { 2 * 1024 * 1024 } else { 8 * 1024 * 1024 }
}

// is_supported_arch reports whether `arch` is a canonical architecture name that a target
// can be built for; spellings such as `x86_64` must be passed through normalized_arch first.
pub fn is_supported_arch(arch string) bool {
	return arch in ['amd64', 'arm64', 'x86', 'arm32', 'riscv32', 'riscv64', 'ppc', 'ppc64', 'ppc64le',
		's390x', 'loongarch64', 'mips64le', 'sparc64', 'wasm32']
}

// target_supports_capturing_closures reports whether the target has executable thunk
// bytes for runtime closures that carry a capture context. MIPS64LE does not yet: the
// closure runtime's architecture negation guards select PowerPC32 instructions for it,
// so a captured closure would jump to PPC bytes on MIPS. Keep this policy here so every
// frontend that asks about the target gets the same answer.
pub fn target_supports_capturing_closures(target Target) bool {
	return target.arch != 'mips64le'
}

// target_from validates and canonicalizes an OS/architecture pair.
pub fn target_from(os_name string, arch_name string) !Target {
	target_os := normalized_os(os_name.trim_space().to_lower())
	target_arch := normalized_arch(arch_name.trim_space().to_lower())
	if target_os !in ['windows', 'macos', 'linux', 'freebsd', 'openbsd', 'netbsd', 'dragonfly',
		'android', 'termux', 'ios', 'solaris', 'qnx', 'haiku', 'serenity', 'vinix', 'wasm32_emscripten'] {
		return error('unsupported target OS `${os_name}`')
	}
	if !is_supported_arch(target_arch) {
		return error('unsupported target architecture `${arch_name}`')
	}
	if target_os == 'wasm32_emscripten' && target_arch != 'wasm32' {
		return error('target OS `wasm32_emscripten` requires architecture `wasm32`')
	}
	endian := if target_arch in ['ppc', 'ppc64', 's390x', 'sparc64'] { 'big' } else { 'little' }
	pointer_bits := if target_arch in ['x86', 'arm32', 'riscv32', 'ppc', 'wasm32'] {
		32
	} else {
		64
	}
	abi := match target_os {
		'windows' { 'windows' }
		'macos', 'ios' { 'darwin' }
		'android', 'termux' { 'android' }
		'wasm32_emscripten' { 'emscripten' }
		else { 'gnu' }
	}

	object_format := match target_os {
		'windows' { 'coff' }
		'macos', 'ios' { 'macho' }
		'wasm32_emscripten' { 'wasm' }
		else { 'elf' }
	}

	return Target{
		os:            target_os
		arch:          target_arch
		abi:           abi
		endian:        endian
		pointer_bits:  pointer_bits
		object_format: object_format
	}
}

// new_preferences supports new preferences handling for pref.
pub fn new_preferences() &Preferences {
	build_time := target_build_time()
	// Formatted by hand: the first C strftime call of a process initializes
	// the timezone data, which costs about half a millisecond per compile.
	return &Preferences{
		build_date:      '${build_time.year}-${two_digits(build_time.month)}-${two_digits(build_time.day)}'
		build_time:      '${two_digits(build_time.hour)}:${two_digits(build_time.minute)}:${two_digits(build_time.second)}'
		build_timestamp: build_time.unix().str()
	}
}

// c_standard_values is the complete set of accepted -std values. ISO spellings
// select strict C; GNU spellings select the same standard with GNU extensions.
pub fn c_standard_values() []string {
	return ['c89', 'c90', 'c99', 'c11', 'c17', 'c23', 'gnu89', 'gnu90', 'gnu99', 'gnu11', 'gnu17',
		'gnu23']
}

// cxx_standard_values is the complete set of accepted -cxx-std values.
pub fn cxx_standard_values() []string {
	return ['c++11', 'c++14', 'c++17', 'c++20', 'c++23', 'gnu++11', 'gnu++14', 'gnu++17', 'gnu++20',
		'gnu++23']
}

// cxx_std_is_valid reports whether a -cxx-std value is accepted.
pub fn cxx_std_is_valid(cxx_std string) bool {
	return cxx_std.to_lower() in cxx_standard_values()
}

// c_extension_values is the complete set of accepted -c-extensions values.
pub fn c_extension_values() []string {
	return ['iso', 'gnu']
}

// c_std_is_valid reports whether a -std value is accepted.
pub fn c_std_is_valid(c_std string) bool {
	return c_std.to_lower() in c_standard_values()
}

// c_extensions_is_valid reports whether a -c-extensions value is accepted.
pub fn c_extensions_is_valid(c_extensions string) bool {
	return c_extensions.to_lower() in c_extension_values()
}

// c_std_is_strict reports whether extensions are disabled for the selection.
// An empty selection keeps the historical gnu11 default.
pub fn c_std_is_strict(c_std string, c_extensions string) bool {
	if c_extensions == 'iso' {
		return true
	}
	if c_extensions == 'gnu' {
		return false
	}
	return c_std != '' && !c_std.to_lower().starts_with('gnu')
}

// c_std_version returns the numeric year of a C standard. Both "c89" and
// "gnu89" report 89. An empty or unknown selection reports 0.
pub fn c_std_version(c_std string) int {
	mut text := c_std.trim_space().to_lower()
	if text !in c_standard_values() {
		return 0
	}
	if text.starts_with('gnu') {
		text = text[3..]
	} else if text.starts_with('c') {
		text = text[1..]
	}
	return if text.is_int() { text.int() } else { 0 }
}

// c_effective_standard combines the selected standard and extension mode into
// the spelling passed to the C compiler. An empty selection keeps gnu11.
pub fn c_effective_standard(c_std string, c_extensions string) string {
	selected := if c_std.trim_space() == '' { 'gnu11' } else { c_std.trim_space().to_lower() }
	version := c_std_version(selected)
	mut gnu := selected.starts_with('gnu')
	if c_extensions == 'gnu' {
		gnu = true
	} else if c_extensions == 'iso' {
		gnu = false
	}
	prefix := if gnu { 'gnu' } else { 'c' }
	return '${prefix}${version}'
}

// c_runtime_standard returns the same effective dialect for every C translation unit.
// Native helpers must never silently use a newer language standard than the program.
pub fn c_runtime_standard(c_std string, c_extensions string) string {
	return c_effective_standard(c_std, c_extensions)
}

// option_may_consume_value reports whether an option can consume the following argument.
pub fn option_may_consume_value(option string) bool {
	return option in ['-wasm-stack-top', '-arch', '-assert', '-e', '-subsystem', '-icon', '--icon',
		'-seticon', '--seticon', '-gc', '-print_autofree_vars_in_fn', '-trace-fns', '-prof', '-profile',
		'-cov', '-coverage', '-profile-fns', '-run-only', '-exclude', '-file-list', '-test-runner',
		'-dump-c-flags', '-dump-modules', '-dump-files', '-dump-defines', '-generate-c-project',
		'-macosx-version-min', '-os', '-printfn', '-cflags', '-ldflags', '-d', '-define',
		'-message-limit', '-meta-limit', '-thread-stack-size', '-hot-fn', '-cc', '-c++', '-std',
		'-c-extensions', '-cxx-std', '-checker-match-exhaustive-cutoff-limit', '-o', '-output',
		'-b', '-backend', '-es', '--es', '-compile-backend', '--compile-backend', '-backend-source',
		'-path', '-bare-builtin-dir', '-target', '-platform', '-custom-prelude', '-raw-vsh-tmp-prefix',
		'-cmain', '-line-info', '-memory-limit', '--memory-limit', '-orm-schema',
		'-print-v-files-manifest', '-wit']
}

fn two_digits(value int) string {
	if value < 10 {
		return '0' + value.str()
	}
	return value.str()
}

// has_macos_v_caller_environment reports whether the macOS driver transported
// the environment that should remain visible to compiled programs.
pub fn has_macos_v_caller_environment() bool {
	return os.getenv(macos_v_caller_vexe_present_env) in ['0', '1']
		&& os.getenv(macos_v_caller_vchild_present_env) in ['0', '1']
}

// macos_v_caller_env_value returns the caller-visible value for compile-time `$env`.
pub fn macos_v_caller_env_value(name string) string {
	if name in macos_v_private_environment_names {
		return ''
	}
	if !has_macos_v_caller_environment() {
		return os.getenv(name)
	}
	if name == 'VEXE' {
		return if os.getenv(macos_v_caller_vexe_present_env) == '1' {
			os.getenv(macos_v_caller_vexe_env)
		} else {
			''
		}
	}
	if name == 'VCHILD' {
		return if os.getenv(macos_v_caller_vchild_present_env) == '1' {
			os.getenv(macos_v_caller_vchild_env)
		} else {
			''
		}
	}
	return os.getenv(name)
}

// macos_v_caller_environment returns the environment that delegated run children should see.
pub fn macos_v_caller_environment() map[string]string {
	mut environment := os.environ()
	if has_macos_v_caller_environment() {
		restore_macos_v_caller_environment_value(mut environment, 'VEXE', macos_v_caller_vexe_env, macos_v_caller_vexe_present_env)
		restore_macos_v_caller_environment_value(mut environment, 'VCHILD', macos_v_caller_vchild_env, macos_v_caller_vchild_present_env)
	}
	for name in macos_v_private_environment_names {
		environment.delete(name)
	}
	return environment
}

fn restore_macos_v_caller_environment_value(mut environment map[string]string, name string, value_name string, present_name string) {
	if os.getenv(present_name) == '1' {
		environment[name] = os.getenv(value_name)
	} else {
		environment.delete(name)
	}
}

fn target_build_time() time.Time {
	source_date_epoch := os.getenv('SOURCE_DATE_EPOCH')
	if source_date_epoch.len == 0 {
		return time.utc()
	}
	return time.unix_nanosecond(source_date_epoch.i64(), 0)
}

// detect_vroot uses the build checkout for cached tools and the installed checkout for compilers.
fn detect_vroot() string {
	baked_root := @VMODROOT
	$if v_cached_tool ? {
		// A cache may be inside an unrelated checkout. Its ancestors are not
		// the source tree that supplied this tool's compiler and standard library.
		if baked_root.len > 0 {
			return baked_root
		}
	}
	executable := os.executable()
	if executable.len > 0 {
		vroot := detect_vroot_from(os.real_path(executable))
		if vroot.len > 0 {
			return vroot
		}
	}
	if baked_root.len > 0 {
		return baked_root
	}
	if os.args.len > 0 && os.args[0].len > 0 {
		vroot := detect_vroot_from(os.args[0])
		if vroot.len > 0 {
			return vroot
		}
	}
	return detect_vroot_from(os.getwd())
}

fn detect_vexe() string {
	env_vexe := os.getenv('VEXE')
	if env_vexe.len > 0 {
		return os.real_path(env_vexe)
	}
	exe := os.executable()
	if exe.len > 0 {
		return os.real_path(exe)
	}
	if os.args.len > 0 && os.args[0].len > 0 {
		return os.real_path(os.args[0])
	}
	vroot := detect_vroot()
	if vroot.len > 0 {
		return os.join_path_single(vroot, 'v')
	}
	return ''
}

// detect_vroot_from resolves detect vroot from information for pref.
fn detect_vroot_from(start string) string {
	if start.len == 0 {
		return ''
	}
	mut dir := start
	if !os.is_abs_path(dir) {
		cwd := os.getwd()
		if cwd.len > 0 {
			dir = os.join_path_single(cwd, dir)
		}
	}
	if !os.is_dir(dir) {
		dir = os.dir(dir)
	}
	for _ in 0 .. 8 {
		if os.is_dir(os.join_path_single(os.join_path_single(dir, 'vlib'), 'builtin')) {
			return dir
		}
		// See nearest_vroot_for_path in v.driver: walking with `os.dir` escapes a
		// bare Windows drive into the relative `.`, which then matches the current
		// directory instead of the directory the input actually lives in.
		parent := os.parent_dir(dir)
		if parent.len == 0 {
			break
		}
		dir = parent
	}
	return ''
}

// expand_module_search_paths expands the value of `-path`: the search roots are
// separated by `|` (or the OS path delimiter), `@vlib` and `@vmodules` stand for the
// vlib folder and the global module folders, and `@vroot` for the V root folder.
pub fn expand_module_search_paths(spec string, vroot string) []string {
	if spec.len == 0 {
		return []
	}
	mut expanded := []string{}
	for path in spec.replace('|', os.path_delimiter).split(os.path_delimiter) {
		match path {
			'@vlib' { expanded << os.join_path_single(vroot, 'vlib') }
			'@vmodules' { expanded << os.vmodules_paths() }
			else { expanded << path.replace('@vroot', vroot) }
		}
	}
	return expanded
}

// get_vlib_module_path returns get vlib module path data for Preferences.
pub fn (p &Preferences) get_vlib_module_path(mod string) string {
	mod_path := vlib_module_path(mod)
	return os.join_path_single(os.join_path_single(p.vroot, 'vlib'), mod_path)
}

// get_module_path returns get module path data for Preferences.
pub fn (p &Preferences) get_module_path(mod string, importing_file_path string) string {
	mod_path := mod.replace('.', os.path_separator)
	// Absolutize the importer like V1's Builder.find_module_path does
	// (`os.real_path(fpath)`). When the input is given as a relative path (e.g.
	// `v3 -o out .`), the parsed file paths are relative too (`./doka.v`), and a
	// parent-directory walk starting from `.` could never climb above the project
	// dir to find sibling modules.
	abs_importer := os.real_path(importing_file_path)
	importer_dir := os.dir(abs_importer)
	// 1. relative to the importing file's directory
	if relative_path := module_path_from_search_root(mod, mod_path, importer_dir) {
		return relative_path
	}
	// 2. explicitly ordered module search paths, when supplied with `-path`
	if p.module_search_paths.len > 0 {
		for search_root in p.module_search_paths {
			if explicit_path := module_path_from_search_root(mod, mod_path, search_root) {
				return explicit_path
			}
		}
		return ''
	}
	// 3. vlib
	vlib_root := os.join_path_single(p.vroot, 'vlib')
	if vlib_path := module_path_from_search_root(mod, mod_path, vlib_root) {
		return vlib_path
	}
	// 4. workspace siblings: explicitly selected members take precedence over
	// ambient installed modules, so a local edit is what the workspace builds.
	sibling_path := workspace_sibling_module_path(mod, importing_file_path)
	if sibling_path != '' {
		return sibling_path
	}
	// 5. the platform module directory (or $VMODULES)
	if vmodules_path := module_path_from_search_root(mod, mod_path, vmodules_dir()) {
		return vmodules_path
	}
	// 6. walk up the parent directories of the importing file, like V1's
	// Builder.find_module_path. This finds sibling projects: e.g. importing
	// `viper` from ~/code/doka/doka.v resolves to ~/code/viper.
	// The retired `modules/` namespace is passed by on the way: what it holds is
	// `modules.<name>` even to the files inside it, and stopping there would keep
	// the virtual layout alive between the modules left in it.
	mut current_dir := importer_dir
	for {
		if !is_retired_modules_namespace(current_dir, p.module_resolution_root) {
			if try_path := module_path_from_search_root(mod, mod_path, current_dir) {
				return own_checkout_module_path(mod, try_path, importer_dir)
			}
		}
		// An explicit `.v.mod.stop` marker ends the walk: what lies above it is
		// not part of this project, so a module up there is not what the import
		// means.
		if is_module_search_stop_dir(current_dir) {
			break
		}
		parent_dir := os.dir(current_dir)
		if parent_dir == current_dir {
			break
		}
		current_dir = parent_dir
	}
	return ''
}

// module_search_stop_marker is the file that explicitly ends the module search
// in a directory: the module lookups that walk up from a file do not continue
// above a directory that holds it. It is what a test session's temp directory
// carries, so that tests never resolve against whatever contains that directory.
pub const module_search_stop_marker = '.v.mod.stop'

// is_module_search_stop_dir reports whether `dir` holds the
// module_search_stop_marker.
pub fn is_module_search_stop_dir(dir string) bool {
	return os.exists(os.join_path_single(dir, module_search_stop_marker))
}

// is_retired_modules_namespace reports whether a directory is the `modules/` a
// project used to keep its modules in -- the virtual lookup root this compiler no
// longer searches. `module_resolution_root` is the root holding the active entry
// sources. A `modules` ancestor of that root is a project which merely carries
// the name; a sibling beneath the same project root is the retired namespace.
pub fn is_retired_modules_namespace(dir string, module_resolution_root string) bool {
	if !module_resolution_dir_matches_modules_namespace(dir) {
		return false
	}
	if os.is_file(os.join_path_single(dir, 'v.mod')) {
		return false
	}
	if module_resolution_root != '' {
		resolved_dir := canonical_module_resolution_path(dir)
		resolved_root := canonical_module_resolution_path(module_resolution_root)
		if module_resolution_path_is_within(resolved_root, resolved_dir) {
			return false
		}
		if module_resolution_path_is_within(resolved_root, canonical_module_resolution_path(os.dir(dir))) {
			return true
		}
	}
	return os.is_file(os.join_path_single(os.dir(dir), 'v.mod'))
}

fn module_resolution_dir_matches_modules_namespace(dir string) bool {
	name := os.file_name(dir)
	if name == 'modules' {
		return true
	}
	if name.to_lower_ascii() != 'modules' {
		return false
	}
	// A case variant is `modules` only when the filesystem resolves the literal
	// spelling to this same directory. This keeps `Modules` distinct on a
	// case-sensitive filesystem while covering Windows and case-insensitive macOS.
	literal_path := os.join_path_single(os.dir(dir), 'modules')
	if !os.is_dir(literal_path) {
		return false
	}
	dir_stat := os.stat(dir) or { return false }
	literal_stat := os.stat(literal_path) or { return false }
	if dir_stat.inode != 0 && literal_stat.inode != 0 {
		return dir_stat.dev == literal_stat.dev && dir_stat.inode == literal_stat.inode
	}
	$if windows {
		return true
	}
	return canonical_module_resolution_path(dir) == canonical_module_resolution_path(literal_path)
}

fn canonical_module_resolution_path(path string) string {
	mut resolved := os.real_path(path).replace('\\', '/')
	if resolved != '/' && !(resolved.len == 3 && resolved[1] == `:` && resolved[2] == `/`) {
		resolved = resolved.trim_right('/')
	}
	$if windows {
		resolved = resolved.to_lower()
	}
	return resolved
}

fn module_resolution_path_is_within(path string, root string) bool {
	if path == root {
		return true
	}
	if root == '' {
		return false
	}
	if root == '/' || (root.len == 3 && root[1] == `:` && root[2] == `/`) {
		return path.starts_with(root)
	}
	return path.starts_with(root + '/')
}

fn module_path_from_search_root(mod string, mod_path string, search_root string) ?string {
	if alias_path := resolve_module_alias_path(search_root, mod) {
		return alias_path
	}
	path := os.join_path_single(search_root, mod_path)
	if dir_is_module(path) {
		return path
	}
	// A `base_url` manifest moves the module's sources (submodules included)
	// under its source folder, so `foo.bar` lives at `foo/src/bar`.
	redirected := base_url_redirected_module_candidate(search_root, mod)
	if redirected != '' {
		if dir_is_module(redirected) {
			return redirected
		}
	}
	return none
}

// base_url_redirected_module_candidate maps `mod` to the directory its submodule
// would live in when the top-level module below `search_root` redirects its
// sources with `base_url` in its `v.mod`. It returns '' when no manifest below
// `search_root` owns a prefix of `mod`. The longest prefix wins, so a dotted
// manifest name resolves before a shorter one.
pub fn base_url_redirected_module_candidate(search_root string, mod string) string {
	if !mod.contains('.') {
		return ''
	}
	parts := mod.split('.')
	for prefix_len := parts.len - 1; prefix_len >= 1; prefix_len-- {
		top_dir := os.join_path_single(search_root, parts[..prefix_len].join(os.path_separator))
		candidate := base_url_submodule_candidate(top_dir, mod)
		if candidate != '' {
			if os.is_dir(candidate) {
				return candidate
			}
		}
	}
	return ''
}

// base_url_submodule_candidate maps `mod` into the `base_url` source folder of
// the module in `top_dir`. It returns '' when `top_dir` holds no `v.mod` with a
// `base_url` that owns a prefix of `mod`.
pub fn base_url_submodule_candidate(top_dir string, mod string) string {
	if !mod.contains('.') {
		return ''
	}
	vmod_path := os.join_path_single(top_dir, 'v.mod')
	if !os.is_file(vmod_path) {
		return ''
	}
	manifest := vmod.from_file(vmod_path) or { return '' }
	if manifest.base_url == '' || manifest.name == '' {
		return ''
	}
	tail := mod_tail_after_manifest_name(mod, manifest.name) or { return '' }
	if tail == '' {
		return ''
	}
	return os.join_path_single(manifest.source_root(top_dir), tail.replace('.', os.path_separator))
}

// mod_tail_after_manifest_name strips the owning manifest name from `mod`:
// `foo.bar` under manifest `foo` leaves `bar`. Anything else is not owned by
// that manifest.
fn mod_tail_after_manifest_name(mod string, manifest_name string) ?string {
	if mod == manifest_name {
		return ''
	}
	if mod.starts_with(manifest_name + '.') {
		return mod[manifest_name.len + 1..]
	}
	return none
}

// resolve_module_alias_path resolves `@[alias: 'path'] module name` declarations
// stored in `alias.v`. An alias applies to submodules as well.
pub fn resolve_module_alias_path(search_root string, mod string) ?string {
	parts := mod.split('.')
	for part_count := parts.len; part_count > 0; part_count-- {
		alias_dir := os.join_path_single(search_root, parts[..part_count].join(os.path_separator))
		alias_file := os.join_path_single(alias_dir, 'alias.v')
		if !os.is_file(alias_file) {
			continue
		}
		source := os.read_file(alias_file) or { continue }
		mut target_dir := module_alias_target_from_source(source) or { continue }
		if target_dir.contains('@VMODROOT') {
			vmod_root := vmod_root_for_dir(alias_dir) or { continue }
			target_dir = target_dir.replace('@VMODROOT', vmod_root)
		}
		if !os.is_abs_path(target_dir) {
			target_dir = os.join_path_single(alias_dir, target_dir)
		}
		if part_count < parts.len {
			target_dir = os.join_path_single(target_dir, parts[part_count..].join(os.path_separator))
		}
		target_dir = os.real_path(target_dir)
		if dir_is_module(target_dir) {
			return target_dir
		}
	}
	return none
}

fn module_alias_target_from_source(source string) ?string {
	marker := '@[alias'
	marker_pos := source.index(marker) or { return none }
	mut rest := source[marker_pos + marker.len..].trim_space()
	if !rest.starts_with(':') {
		return none
	}
	rest = rest[1..].trim_space()
	if rest.len < 2 || rest[0] !in [`'`, `"`] {
		return none
	}
	quote := rest[0]
	mut end := 1
	for end < rest.len && rest[end] != quote {
		end++
	}
	if end >= rest.len {
		return none
	}
	target := rest[1..end]
	if target.len == 0 {
		return none
	}
	rest = rest[end + 1..].trim_space()
	if !rest.starts_with(']') {
		return none
	}
	rest = rest[1..].trim_space()
	if !rest.starts_with('module ') {
		return none
	}
	return target
}

// vmod_root_for_dir returns the nearest directory at or above `start` that holds a `v.mod`.
// A `.v.mod.stop` marker or a `.git`, `.hg` or `.svn` entry ends the walk.
pub fn vmod_root_for_dir(start string) ?string {
	mut dir := os.real_path(start)
	for dir.len > 0 {
		if os.is_file(os.join_path_single(dir, 'v.mod')) {
			return dir
		}
		if is_module_search_stop_dir(dir) || ['.git', '.hg', '.svn'].any(os.exists(os.join_path_single(dir,
			it))) {
			return none
		}
		dir = os.parent_dir(dir)
	}
	return none
}

// check_vprod_requirement rejects a project that requires a production build of V
// when this compiler was built without -prod.
pub fn check_vprod_requirement(input string) ! {
	$if !prod {
		dir := if os.is_dir(input) { input } else { os.dir(input) }
		root := vmod_root_for_dir(dir) or { return }
		path := os.join_path_single(root, 'v.mod')
		manifest := vmod.from_file(path) or { return }
		if manifest.require_vprod {
			return error('${path}: require_vprod requires a V compiler built with -prod. Rebuild V with `v -prod self`.')
		}
	}
}

// workspace_sibling_module_path resolves `mod` against the members of the
// nearest workspace root above the importing file, matched by manifest name.
// It returns '' when the importer sits outside a workspace, when no member
// declares the name, or when the match holds no usable sources. Directory
// layout matches are left to the other search steps; this covers members whose
// directory does not mirror their import name, and root files importing
// members by name.
pub fn workspace_sibling_module_path(mod string, importing_file_path string) string {
	if importing_file_path.len == 0 {
		return ''
	}
	root := vmod.nearest_workspace_root(os.dir(os.real_path(importing_file_path)))
	if root == '' {
		return ''
	}
	manifest := vmod.from_file(os.join_path_single(root, 'v.mod')) or { return '' }
	if manifest.workspaces.len == 0 {
		return ''
	}
	for member_dir in vmod.workspace_member_dirs(root, manifest) {
		member_manifest := vmod.from_file(os.join_path_single(member_dir, 'v.mod')) or {
			continue
		}
		if member_manifest.name == '' {
			continue
		}
		if member_manifest.name == mod {
			if dir_is_module(member_dir) {
				return member_dir
			}
			continue
		}
		if mod.starts_with(member_manifest.name + '.') {
			remainder := mod[member_manifest.name.len + 1..].replace('.', os.path_separator)
			candidate := os.join_path_single(member_dir, remainder)
			if dir_is_module(candidate) {
				return candidate
			}
		}
	}
	return ''
}

// own_checkout_module_path returns the directory of the module `mod` for a file in
// `importer_dir`, when walking up from it found the directory `found`. A checkout
// can be inside another checkout of the same project, like a git worktree or a
// vendored copy. When `found` is in the outer one, the import means the module of
// the checkout that is nearest to the file. A project in that checkout with another
// name, like a `tests` folder with its own `v.mod`, does not change that. Every
// other `found` is returned unchanged.
pub fn own_checkout_module_path(mod string, found string, importer_dir string) string {
	outer_root := vmod_root_for_dir(found) or { return found }
	mut dir := os.real_path(importer_dir)
	if !dir.starts_with(outer_root.trim_right(os.path_separator) + os.path_separator) {
		return found
	}
	mut project_name := ''
	for dir.len > outer_root.len {
		if manifest := vmod.from_file(os.join_path_single(dir, 'v.mod')) {
			if project_name == '' {
				outer := vmod.from_file(os.join_path_single(outer_root, 'v.mod')) or {
					return found
				}
				project_name = outer.name
			}
			if manifest.name == project_name {
				if own_path := checkout_module_path(mod, manifest, dir) {
					return own_path
				}
			}
		}
		dir = os.dir(dir)
	}
	return found
}

// checkout_module_path returns the directory of the module `mod` in the project
// that `manifest` describes, when the project in `project_root` has that module.
fn checkout_module_path(mod string, manifest vmod.Manifest, project_root string) ?string {
	module_name := mod.all_after_last('.')
	source_root := manifest.source_root(project_root)
	module_dir := project_module_dir(mod, manifest.name, project_root)?
	if module_dir == project_root {
		if dir_is_module(project_root) && dir_declares_module(source_root, module_name) {
			return project_root
		}
		return none
	}
	for path in [module_dir, project_module_dir(mod, manifest.name, source_root)?] {
		if dir_is_module(path) && dir_declares_module(path, module_name) {
			return path
		}
	}
	return none
}

// is_project_module_dir reports whether `dir` is where the project in
// `project_root` keeps the module `mod`, by the name in its `v.mod`. The checkout
// directory does not have to carry that name.
pub fn is_project_module_dir(mod string, dir string, project_root string) bool {
	manifest := vmod.from_file(os.join_path_single(project_root, 'v.mod')) or { return false }
	module_dir := project_module_dir(mod, manifest.name, project_root) or { return false }
	if module_dir == dir {
		return true
	}
	// A base_url can put the module under a separate source directory.
	source_root := manifest.source_root(project_root)
	if source_root == project_root {
		return false
	}
	source_dir := project_module_dir(mod, manifest.name, source_root) or { return false }
	return source_dir == dir
}

fn project_module_dir(mod string, project_name string, root string) ?string {
	if project_name == '' {
		return none
	}
	tail := mod_tail_after_manifest_name(mod, project_name)?
	if tail == '' {
		return root
	}
	return os.join_path_single(root, tail.replace('.', os.path_separator))
}

// dir_declares_module reports whether a source file in `dir` declares the module
// `name`. The folder of a program does not, even when the program carries the name
// of the library that it imports. A `v.mod` in a directory without source files of
// its own can collect them from `subdirs`.
fn dir_declares_module(dir string, name string) bool {
	files := (os.ls(dir) or { return false }).filter(it.ends_with('.v') && !it.ends_with('_test.v'))
	for file in files {
		content := os.read_file(os.join_path_single(dir, file)) or { continue }
		if declared_module_in_source(content) == name {
			return true
		}
	}
	return files.len == 0 && os.is_file(os.join_path_single(dir, 'v.mod'))
}

// declared_module_in_source returns the module that the source text `content`
// declares, or an empty string when it declares none.
pub fn declared_module_in_source(content string) string {
	mut in_block_comment := false
	mut in_attr := false
	mut line_start := 0
	for line_start < content.len {
		// The lines that `split_into_lines` makes of the file, one at a time: the
		// declaration is among the first of them, and the rest is never looked at.
		mut line_end := line_start
		for line_end < content.len && content[line_end] != `\n` && content[line_end] != `\r` {
			line_end++
		}
		raw_line := content[line_start..line_end]
		line_start = if line_end + 1 < content.len && content[line_end] == `\r`
			&& content[line_end + 1] == `\n` {
			line_end + 2
		} else {
			line_end + 1
		}
		mut line := raw_line.trim_space()
		if in_block_comment {
			if end := line.index('*/') {
				line = line[end + 2..].trim_space()
				in_block_comment = false
			} else {
				continue
			}
		}
		if in_attr {
			if line.contains(']') {
				in_attr = false
			}
			continue
		}
		for line.starts_with('/*') {
			if end := line.index('*/') {
				line = line[end + 2..].trim_space()
			} else {
				in_block_comment = true
				line = ''
				break
			}
		}
		if line.len == 0 || line.starts_with('//') {
			continue
		}
		if line.starts_with('@[') || line.starts_with('[') {
			if !line.contains(']') {
				in_attr = true
			}
			continue
		}
		if line.starts_with('module ') || line.starts_with('module\t') {
			mut module_name := line[7..]
			if comment := module_name.index('//') {
				module_name = module_name[..comment]
			}
			if comment := module_name.index('/*') {
				module_name = module_name[..comment]
			}
			module_name = module_name.trim_space()
			return module_name
		}
		return ''
	}
	return ''
}

// own_name_import_in_source returns the path of the import that takes the name of the
// module `name` in the source text `content` of one of its files: `lib.zone` for
// `import lib.zone` and `lib.other` for `import lib.other as zone` in `module zone`. It
// returns an empty string when there is none. Imports come before every other
// declaration, so the scan ends at the first one.
@[direct_array_access]
pub fn own_name_import_in_source(content string, name string) string {
	if name.len == 0 || name == 'main' {
		return ''
	}
	mut in_block_comment := false
	mut line_start := 0
	for line_start < content.len {
		mut line_end := line_start
		for line_end < content.len && content[line_end] != `\n` {
			line_end++
		}
		for line_start < line_end && content[line_start] in [` `, `\t`] {
			line_start++
		}
		// Most lines are only compared: do not copy them.
		line := unsafe { content.substr_unsafe(line_start, line_end) }
		line_start = line_end + 1
		if in_block_comment || line.starts_with('/*') {
			in_block_comment = !line.contains('*/')
			continue
		}
		if !line.starts_with('import ') && !line.starts_with('import\t') {
			if own_name_import_scan_ends(line) {
				break
			}
			continue
		}
		// trim_space also drops the carriage return of a file with Windows line endings.
		words := line[7..].trim_space().all_before('//').all_before('/*').all_before('{').fields()
		if words.len == 0 || words[0] == name {
			continue
		}
		alias := if words.len > 2 && words[1] == 'as' {
			words[2]
		} else {
			words[0].all_after_last('.')
		}
		if alias == name {
			return words[0]
		}
	}
	return ''
}

// own_name_import_scan_ends reports whether `line` starts a declaration that no import follows.
fn own_name_import_scan_ends(line string) bool {
	return line.starts_with('pub ') || line.starts_with('fn ') || line.starts_with('const ')
		|| line.starts_with('struct ') || line.starts_with('type ') || line.starts_with('enum ')
		|| line.starts_with('interface ') || line.starts_with('union ')
		|| line.starts_with('__global')
}

// vlib_module_path maps an import name to its directory below vlib.
fn vlib_module_path(mod string) string {
	return mod.replace('.', os.path_separator)
}

// dir_is_module reports whether `dir` is a usable module directory: it must exist
// and contain at least one `.v` source file. V1 applies the same `.v`-files guard
// (`module_path_has_v_files`); without it the parent-directory walk could match an
// unrelated directory that merely shares a module's name (e.g. `~/code/util`),
// shadowing the real module.
fn dir_is_module(dir string) bool {
	if dir.len == 0 || !os.is_dir(dir) {
		return false
	}
	if dir_has_v_entry(dir) or { return false } {
		return true
	}
	manifest := vmod.from_file(os.join_path_single(dir, 'v.mod')) or { return false }
	source_root := manifest.source_root(dir)
	mut source_dirs := [source_root]
	for subdir in manifest.unknown['subdirs'] or { []string{} } {
		source_dirs << os.join_path_single(source_root, subdir)
	}
	for source_dir in source_dirs {
		for entry in os.ls(source_dir) or { continue } {
			if entry.ends_with('.v') && os.is_file(os.join_path_single(source_dir, entry)) {
				return true
			}
		}
	}
	return false
}

// installed_module_roots returns the directories modules are installed into:
// vlib and the user's vmodules directories. Explicit `-path` roots are not
// included because they may contain modules owned by the current project.
pub fn (p &Preferences) installed_module_roots() []string {
	mut roots := []string{}
	roots << os.join_path_single(p.vroot, 'vlib')
	// $VMODULES takes a list, the same as it does when modules are resolved.
	roots << vmodules_dir().split(os.path_delimiter).filter(it.len > 0)
	return roots
}

// vmodules_dir preserves an explicit module search list and uses the OS default otherwise.
fn vmodules_dir() string {
	env_dir := os.getenv('VMODULES')
	if env_dir.len > 0 {
		return env_dir
	}
	return os.vmodules_dir()
}

// file_has_incompatible_os_suffix converts file has incompatible os suffix data for pref.
pub fn file_has_incompatible_os_suffix(file string, current_os string) bool {
	return file_has_incompatible_target_suffix(file, target_from(current_os, host_arch()) or {
		host_target()
	})
}

// file_has_incompatible_target_suffix reports whether an OS or architecture suffix excludes
// file from target.
// file_name_has_marker reports whether `file` contains `marker`. File names
// are short, so a direct scan beats the general substring search, and it
// allocates nothing.
@[direct_array_access]
fn file_name_has_marker(file string, marker string) bool {
	if marker.len == 0 || marker.len > file.len {
		return false
	}
	first := marker[0]
	for i := 0; i + marker.len <= file.len; i++ {
		if file[i] != first {
			continue
		}
		mut j := 1
		for j < marker.len && file[i + j] == marker[j] {
			j++
		}
		if j == marker.len {
			return true
		}
	}
	return false
}

// file_name_has_arch_marker reports whether `file` contains `.arch.` or
// `_arch.` without building those marker strings.
@[direct_array_access]
fn file_name_has_arch_marker(file string, arch string) bool {
	for i := 0; i + arch.len + 2 <= file.len; i++ {
		c := file[i]
		if (c != `.` && c != `_`) || file[i + arch.len + 1] != `.` {
			continue
		}
		mut j := 0
		for j < arch.len && file[i + 1 + j] == arch[j] {
			j++
		}
		if j == arch.len {
			return true
		}
	}
	return false
}

pub fn file_has_incompatible_target_suffix(file string, target Target) bool {
	if file_has_incompatible_os_only_suffix(file, target.os) {
		return true
	}
	for arch in ['amd64', 'x64', 'x86_64', 'arm64', 'aarch64', 'x86', 'i386', 'i486', 'i586', 'i686',
		'x32', 'x86_32', 'ia-32', 'ia32', 'arm32', 'rv32', 'riscv32', 'rv64', 'riscv64', 'ppc',
		'ppc64', 'ppc64le', 's390x', 'loongarch64', 'mips64le', 'mips64', 'mips64el', 'sparc64',
		'wasm32'] {
		if normalized_arch(arch) != target.arch && file_name_has_arch_marker(file, arch) {
			return true
		}
	}
	return false
}

fn file_has_incompatible_os_only_suffix(file string, current_os string) bool {
	os_name := normalized_os(current_os)
	if os_name == 'windows' && file_name_has_marker(file, '_nix.') {
		return true
	}
	if os_name != 'windows' && file_name_has_marker(file, '_windows.') {
		return true
	}
	if os_name != 'linux' && file_name_has_marker(file, '_linux.') {
		return true
	}
	if os_name != 'macos' && (file_name_has_marker(file, '_macos.')
		|| file_name_has_marker(file, '_darwin.')) {
		return true
	}
	if os_name != 'macos' && os_name != 'freebsd' && os_name != 'openbsd' && os_name != 'netbsd'
		&& os_name != 'dragonfly' && file_name_has_marker(file, '_bsd.') {
		return true
	}
	if file_name_has_marker(file, '_android_outside_termux.') {
		if os_name != 'android' {
			return true
		}
	} else if file_name_has_marker(file, '_termux.') {
		if os_name != 'termux' {
			return true
		}
	} else if file_name_has_marker(file, '_android.') && os_name !in ['android', 'termux'] {
		return true
	}
	if os_name != 'ios' && file_name_has_marker(file, '_ios.') {
		return true
	}
	if os_name != 'freebsd' && file_name_has_marker(file, '_freebsd.') {
		return true
	}
	if os_name != 'openbsd' && file_name_has_marker(file, '_openbsd.') {
		return true
	}
	if os_name != 'netbsd' && file_name_has_marker(file, '_netbsd.') {
		return true
	}
	if os_name != 'dragonfly' && file_name_has_marker(file, '_dragonfly.') {
		return true
	}
	if os_name != 'solaris' && file_name_has_marker(file, '_solaris.') {
		return true
	}
	for target_os in ['qnx', 'haiku', 'serenity', 'vinix'] {
		if os_name != target_os && file_name_has_marker(file, '_${target_os}.') {
			return true
		}
	}
	if os_name != 'wasm32_emscripten' && file_name_has_marker(file, '_wasm32_emscripten.') {
		return true
	}
	return false
}

// get_v_files_from_dir returns get v files from dir data for pref.
pub fn get_v_files_from_dir(dir string, user_defines []string, target_os string) []string {
	return get_v_files_from_dir_for_backend_target(dir, user_defines, '', target_from(target_os,
		host_arch()) or { host_target() })
}

// get_v_files_from_dir_for_target returns sources compatible with the complete
// target and the default (C) backend. It keeps the original three-argument
// signature so existing callers and tests are unaffected.
pub fn get_v_files_from_dir_for_target(dir string, user_defines []string, target Target) []string {
	return get_v_files_from_dir_for_backend_target(dir, user_defines, '', target)
}

// wasm_source_file_matches_backend reports whether `path` names a source of the
// WASM backend's own file family, the counterpart of FastC's own backend
// filter: a plain `.v` file, a `.wasm.v` file, or one of the `_nix.`/`_default.`
// styled files the wasm target accepts anyway. Another backend's family
// (`.c.v`, `.js.v`, `.native.v`) and a file qualified with another architecture
// (`.arm64.v`, `.amd64.v`, `.rv64.v`) is foreign, exactly as those are foreign
// to FastC.
fn wasm_source_file_matches_backend(path string) bool {
	return !path.ends_with('.c.v') && !path.ends_with('.js.v') && !path.ends_with('.native.v')
		&& !path.ends_with('.arm64.v') && !path.ends_with('.amd64.v') && !path.ends_with('.rv64.v')
}

// get_v_files_from_dir_for_backend_target returns sources compatible with the
// complete target and with the file family of `backend`. The empty `backend`
// has no family of its own and keeps every candidate, which is the list the
// callers that do not know the backend had before. A `.js.v` source is only
// compiled for the JS/TS backends and a `.ts.v` source only for the TS backend.
pub fn get_v_files_from_dir_for_backend_target(dir string, user_defines []string, backend string,
	target Target) []string {
	if dir == '' || !os.is_dir(dir) {
		return []string{}
	}
	all_files := os.ls(dir) or { return []string{} }
	mut sorted_files := all_files.clone()
	sorted_files.sort()
	// The target-dependent parts of the per-file checks are computed once per
	// directory: the architectures a file suffix may name that are not the
	// target's, and the OS-specific suffixes of the target OS.
	mut incompatible_archs := []string{}
	for arch in ['amd64', 'x64', 'x86_64', 'arm64', 'aarch64', 'x86', 'i386', 'i486', 'i586', 'i686',
		'x32', 'x86_32', 'ia-32', 'ia32', 'arm32', 'rv32', 'riscv32', 'rv64', 'riscv64', 'ppc',
		'ppc64', 'ppc64le', 's390x', 'loongarch64', 'mips64le', 'mips64', 'mips64el', 'sparc64',
		'wasm32'] {
		if normalized_arch(arch) != target.arch {
			incompatible_archs << arch
		}
	}
	os_suffixes := os_specific_suffixes(target.os)
	// Each file is classified once; both emission groups below reuse the result.
	mut candidates := []VFileCandidate{cap: sorted_files.len}
	mut has_os_specific := map[string]bool{}
	for file in sorted_files {
		if !file.ends_with('.v') || file_name_has_marker(file, '_test.') {
			continue
		}
		// Backend-specific source files are only compiled for their own backend.
		// `.c.v` stays available everywhere (the previous behaviour); only the
		// JS/TS suffixes are gated so `-b js`/`-b ts` pick up their files and
		// other backends never see them.
		if file.ends_with('.js.v') && backend !in ['js', 'ts'] {
			continue
		}
		if file.ends_with('.ts.v') && backend != 'ts' {
			continue
		}
		// A file qualified with a backend suffix belongs to the backend that
		// spelled it, so a wasm build compiles `foo.wasm.v` instead of pulling in
		// `foo.c.v` beside it. Every other backend keeps the one shared family it
		// compiled before, because this branch is only taken for `wasm`.
		if backend == 'wasm' && !wasm_source_file_matches_backend(file) {
			continue
		}
		// Everything after `_d_`/`_notd_` names a compile-time define, even when
		// that define is also an OS or architecture name. The define selector must
		// own that suffix instead of the platform filters below.
		is_define_specific := file_name_has_marker(file, '_d_')
			|| file_name_has_marker(file, '_notd_')
		if !is_define_specific && file_has_incompatible_os_only_suffix(file, target.os) {
			continue
		}
		mut incompatible := false
		if !is_define_specific {
			for arch in incompatible_archs {
				if file_name_has_arch_marker(file, arch) {
					incompatible = true
					break
				}
			}
		}
		if incompatible {
			continue
		}
		if !is_define_specific {
			if base := os_specific_base_for(file, os_suffixes) {
				has_os_specific[base] = true
			}
		}
		candidates << VFileCandidate{
			file: file
			is_c: file.ends_with('.c.v')
		}
	}
	mut v_files := []string{}
	for backend_specific in [false, true] {
		for candidate in candidates {
			if candidate.is_c != backend_specific {
				continue
			}
			file := candidate.file
			if base := default_file_base(file) {
				if has_os_specific[base] {
					continue
				}
			}
			if file_name_has_marker(file, '_notd_') {
				feature := extract_define_feature(file, '_notd_')
				if feature.len > 0 && feature in user_defines {
					continue
				}
			} else if file_name_has_marker(file, '_d_') {
				feature := extract_define_feature(file, '_d_')
				if feature.len == 0 || feature !in user_defines {
					continue
				}
			}
			v_files << os.join_path_single(dir, file)
		}
	}
	return v_files
}

// VFileCandidate is a source file of a directory that passed the
// target-independent and target-suffix filters, with its backend group.
struct VFileCandidate {
	file string
	is_c bool
}

// get_test_v_files_from_dir returns backend/target/define-compatible test files in dir.
pub fn get_test_v_files_from_dir(dir string, user_defines []string, backend string, target_os string) []string {
	return get_test_v_files_from_dir_for_target(dir, user_defines, backend, target_from(target_os, host_arch()) or { host_target() })
}

// get_test_v_files_from_dir_for_target returns tests compatible with the complete target.
pub fn get_test_v_files_from_dir_for_target(dir string, user_defines []string, backend string, target Target) []string {
	if dir == '' || !os.is_dir(dir) {
		return []string{}
	}
	mut files := os.ls(dir) or { return []string{} }
	files.sort()
	mut result := []string{}
	for file in files {
		path := os.join_path_single(dir, file)
		if !is_test_file_for_platform(path, backend, target) {
			continue
		}
		if file.contains('_notd_') {
			feature := extract_test_define_feature(file, '_notd_')
			if feature.len > 0 && feature in user_defines {
				continue
			}
		} else if file.contains('_d_') {
			feature := extract_test_define_feature(file, '_d_')
			if feature.len > 0 && feature !in user_defines {
				continue
			}
		}
		result << path
	}
	return result
}

fn extract_test_define_feature(file string, marker string) string {
	idx := file.index(marker) or { return '' }
	rest := file[idx + marker.len..]
	test_idx := rest.last_index('_test') or { return '' }
	return rest[..test_idx]
}

pub fn is_test_file_for_backend(path string, backend string) bool {
	file := os.file_name(path)
	if file.ends_with('_test.v') {
		return true
	}
	if file.ends_with('_test.c.v') {
		return backend == 'c'
	}
	if file.ends_with('_test.js.v') {
		return backend == 'js'
	}
	if file.ends_with('_test.ts.v') {
		return backend == 'ts'
	}
	if !file.ends_with('.v') {
		return false
	}
	base := file[..file.len - 2]
	if !base.contains('.') {
		return false
	}
	backend_suffix := base.all_after_last('.')
	test_base := base.all_before_last('.')
	if !test_base.ends_with('_test') {
		return false
	}
	if suffix_is_backend_name(backend_suffix) {
		// A backend name wins over an architecture alias: `wasm` spells both, and
		// `foo_test.wasm.v` is a WASM backend test, not an amd64/arm64 one.
		if backend_suffix == 'native' {
			// `.native.v` is the backend-specific file suffix shared by the
			// architecture code generators.
			return backend in ['native', 'arm64', 'amd64', 'x64']
		}
		return backend_suffix == backend
	}
	if _ := arch_from_string(backend_suffix) {
		// `foo_test.arm64.v` names an architecture, not a backend. Whether this host
		// can run it is decided by is_test_file_for_platform; every such test is a
		// C-backend test.
		return backend == 'c'
	}
	return backend_suffix == backend
}

// is_test_file_for_target reports whether path is a test file for backend that is compatible
// with target_os. Platform-qualified tests use names such as `foo_windows_test.v` and must not
// be added to a non-Windows test harness.
pub fn is_test_file_for_target(path string, backend string, target_os string) bool {
	return is_test_file_for_platform(path, backend, target_from(target_os, host_arch()) or {
		host_target()
	})
}

// is_test_file_for_platform reports whether path is a test for backend and target.
pub fn is_test_file_for_platform(path string, backend string, target Target) bool {
	if !is_test_file_for_backend(path, backend) {
		return false
	}
	file := os.file_name(path)
	mut probe := file
	for marker in ['_test.c.v', '_test.js.v', '_test.ts.v', '_test.v'] {
		if file.ends_with(marker) {
			probe = file[..file.len - marker.len] + marker.all_after_first('_test')
			break
		}
	}
	// Generic backend-suffixed tests (`foo_test.arm64.v`) are not covered by the fixed
	// markers above; strip `_test.<backend>` so the os-suffix probe sees only the base
	// and does not misread the backend as an incompatible os/arch suffix.
	if probe == file && file.ends_with('.v') {
		base := file[..file.len - 2]
		if base.contains('.') {
			test_base := base.all_before_last('.')
			if test_base.ends_with('_test') {
				suffix := base.all_after_last('.')
				// A backend-qualified test (`foo_test.wasm.v`) is not architecture
				// qualified, even when the backend name is also an architecture alias.
				if !suffix_is_backend_name(suffix) {
					if arch := arch_from_string(suffix) {
						// An architecture-qualified test only belongs to that architecture.
						if arch != target.arch {
							return false
						}
					}
				}
				probe = test_base.all_before_last('_test') + '.v'
			}
		}
	}
	return !file_has_incompatible_target_suffix(probe, target)
}

// default_file_base supports default file base handling for pref.
fn default_file_base(file string) ?string {
	for marker in ['_default.c.v', '_default.v'] {
		if file.ends_with(marker) {
			return file[..file.len - marker.len]
		}
	}
	return none
}

// os_specific_base supports os specific base handling for pref.
fn os_specific_base(file string, target_os string) ?string {
	return os_specific_base_for(file, os_specific_suffixes(target_os))
}

// os_specific_suffixes lists the file name suffixes (`_nix`, `_macos`, ...)
// that mark a file as specific to `target_os`.
fn os_specific_suffixes(target_os string) []string {
	mut suffixes := []string{}
	os_name := normalized_os(target_os)
	if os_name != 'windows' {
		suffixes << '_nix'
	}
	match os_name {
		'windows' {
			suffixes << '_windows'
		}
		'macos' {
			suffixes << '_macos'
			suffixes << '_darwin'
		}
		'linux' {
			suffixes << '_linux'
		}
		'android' {
			suffixes << '_android_outside_termux'
			suffixes << '_android'
		}
		'termux' {
			suffixes << '_termux'
			suffixes << '_android'
		}
		'ios' {
			suffixes << '_ios'
		}
		'freebsd' {
			suffixes << '_freebsd'
			suffixes << '_bsd'
		}
		'openbsd' {
			suffixes << '_openbsd'
			suffixes << '_bsd'
		}
		'netbsd' {
			suffixes << '_netbsd'
			suffixes << '_bsd'
		}
		'dragonfly' {
			suffixes << '_dragonfly'
			suffixes << '_bsd'
		}
		'solaris' {
			suffixes << '_solaris'
		}
		'qnx', 'haiku', 'serenity', 'vinix' {
			suffixes << '_${os_name}'
		}
		'wasm32_emscripten' {
			suffixes << '_wasm32_emscripten'
		}
		else {}
	}

	return suffixes
}

// os_specific_base_for returns the base name of an OS-specific file whose
// suffix is one of `suffixes` (see os_specific_suffixes).
fn os_specific_base_for(file string, suffixes []string) ?string {
	if _ := default_file_base(file) {
		return none
	}
	for suffix in suffixes {
		for ext in ['.c.v', '.v'] {
			marker := suffix + ext
			if file.ends_with(marker) {
				return file[..file.len - marker.len]
			}
		}
	}
	return none
}

// extract_define_feature supports extract define feature handling for pref.
fn extract_define_feature(file string, marker string) string {
	idx := file.index(marker) or { return '' }
	rest := file[idx + marker.len..]
	if rest.ends_with('.c.v') {
		return rest[..rest.len - 4]
	}
	if rest.ends_with('.v') {
		return rest[..rest.len - 2]
	}
	return rest
}

// normalized_os supports normalized os handling for pref.
pub fn normalized_os(target_os string) string {
	return match target_os {
		'darwin' { 'macos' }
		'mac' { 'macos' }
		'win32' { 'windows' }
		'emscripten' { 'wasm32_emscripten' }
		else { target_os }
	}
}

// normalized_arch canonicalizes common architecture aliases.
pub fn normalized_arch(target_arch string) string {
	return match target_arch {
		'x64', 'x86_64' { 'amd64' }
		'aarch64' { 'arm64' }
		'i386', 'i486', 'i586', 'i686', 'x32', 'x86_32', 'ia-32', 'ia32' { 'x86' }
		'aarch32', 'arm', 'armv7', 'armv7l' { 'arm32' }
		'rv32', 'risc-v32' { 'riscv32' }
		'rv64', 'risc-v64', 'riscv', 'risc-v' { 'riscv64' }
		'ppc32', 'powerpc' { 'ppc' }
		'mips64', 'mips64el' { 'mips64le' }
		'wasm' { 'wasm32' }
		else { target_arch }
	}
}

// directive_target_os returns the operating system a `#flag` or `#include` target
// prefix (`#flag linux -lm`) names, or none when the word is not such a prefix.
pub fn directive_target_os(prefix string) ?string {
	normalized := normalized_os(prefix)
	if normalized in ['windows', 'macos', 'linux', 'freebsd', 'openbsd', 'netbsd', 'dragonfly',
		'android', 'termux', 'ios', 'solaris', 'qnx', 'haiku', 'serenity', 'vinix', 'wasm32_emscripten'] {
		return normalized
	}
	return none
}

// directive_target_arch returns the architecture a `#flag` or `#include` target
// prefix (`#flag amd64 -msse2`) names, or none when the word is not such a prefix.
pub fn directive_target_arch(prefix string) ?string {
	normalized := normalized_arch(prefix)
	if normalized in ['amd64', 'arm64', 'x86', 'arm32', 'riscv32', 'riscv64', 'ppc', 'ppc64', 'ppc64le',
		's390x', 'loongarch64', 'mips64le', 'sparc64', 'wasm32'] {
		return normalized
	}
	return none
}

// ccompiler_can_assemble reports whether `ccompiler` is a GCC or Clang compatible
// driver, one that preprocesses and assembles a `.S` file with `-c`. tcc and MSVC
// cannot; a `cc` or `gcc` name is trusted only after its version output rules
// out an alias for tcc.
pub fn ccompiler_can_assemble(ccompiler string) bool {
	real_name := os.file_name(os.real_path(ccompiler)).to_lower_ascii()
	if tinycc_file_name(real_name) || real_name.contains('msvc')
		|| real_name in ['cl', 'cl.exe'] {
		return false
	}
	for version_flag in ['--version', '-v'] {
		res := os.exec([ccompiler, '${version_flag}'])
		output := res.output.to_lower_ascii()
		if ccompiler_version_is_tinycc(output)
			|| output.contains('microsoft c/c++') || output.contains('msvc') {
			return false
		}
		if output.contains('clang') || output.contains('gcc version') || output.contains('(gcc)')
			|| output.contains('free software foundation') || output.contains('gcc ') {
			return true
		}
	}
	return false
}

// tcc_with_prod_requested reports whether a production C build selects TinyCC.
// Compiler option values are skipped and the last compiler/backend options win.
// Executable aliases follow ccompiler_is_tinycc in the caller's working directory.
pub fn tcc_with_prod_requested(args []string) bool {
	return tcc_with_prod_requested_in(args, '')
}

// tcc_with_prod_requested_in reports whether a production C build selects TinyCC in cwd.
// Relative compiler paths and wrapper version queries use cwd without changing the caller's
// working directory. Compiler option values are skipped and the last compiler/backend win.
pub fn tcc_with_prod_requested_in(args []string, cwd string) bool {
	mut prod := false
	mut ccompiler := ''
	mut backend := 'c'
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg == '-prod' {
			prod = true
		} else if arg == '-native' {
			backend = 'native'
		} else if arg in ['-cc', '-b', '-backend'] && i + 1 < args.len {
			i++
			if arg == '-cc' { ccompiler = args[i] } else { backend = args[i] }
		} else if arg.starts_with('-cc=') {
			ccompiler = arg['-cc='.len..]
		} else if arg.starts_with('-b=') {
			backend = arg['-b='.len..]
		} else if arg.starts_with('-backend=') {
			backend = arg['-backend='.len..]
		} else if arg in ['-prof', '-profile'] {
			if prod_profile_consumes_value(args, i) { i++ }
		} else if arg == '-cf' || option_may_consume_value(arg) {
			i++
		}
		i++
	}
	return prod && backend == 'c' && ccompiler != '' && ccompiler_is_tinycc_in(ccompiler, cwd)
}

// prod_profile_consumes_value follows the launcher's optional profiling output rule.
fn prod_profile_consumes_value(args []string, index int) bool {
	next := args[index + 1] or { return false }
	if next == '-' { return true }
	if next.starts_with('-') || next in ['run', 'build', 'test', 'doc']
		|| next.ends_with('.v') || next.ends_with('.vv') || next.ends_with('.vsh') || os.is_dir(next) {
		return false
	}
	return args[index + 2..].any(!it.starts_with('-'))
}

// ccompiler_is_tinycc reports whether `ccompiler` is TinyCC. It resolves the path and any
// symlink, then checks the file name with tinycc_file_name. Any other executable is asked for
// its version banner, so a copy of tcc under another name is still recognised. Mentions of
// TinyCC in metadata such as an installed directory do not identify a compiler. A name that
// does not resolve to an executable is judged by its name alone.
// Local launchable files precede PATH. Windows also permits loadable PE files with other extensions.
pub fn ccompiler_is_tinycc(ccompiler string) bool {
	return ccompiler_is_tinycc_in(ccompiler, os.getwd())
}

// ccompiler_is_tinycc_knowing is ccompiler_is_tinycc, for callers that asked compilers for their
// version already: `versions` has what `--version` answered, by the resolved path of the compiler.
pub fn ccompiler_is_tinycc_knowing(ccompiler string, versions map[string]os.Result) bool {
	return ccompiler_is_tinycc_in_knowing(ccompiler, os.getwd(), versions)
}

fn ccompiler_is_tinycc_in(ccompiler string, cwd string) bool {
	return ccompiler_is_tinycc_in_knowing(ccompiler, cwd, map[string]os.Result{})
}

fn ccompiler_is_tinycc_in_knowing(ccompiler string, cwd string, versions map[string]os.Result) bool {
	work_folder := if cwd == '' { os.getwd() } else { cwd }
	path := ccompiler_path_in(ccompiler, work_folder)
	if path == '' {
		mut name := ccompiler
		$if windows {
			name = ccompiler_windows_expand_env_vars(name)
		}
		return tinycc_file_name(os.file_name(name))
	}
	resolved := os.real_path(path)
	if tinycc_file_name(os.file_name(resolved)) {
		return true
	}
	if !os.is_file(resolved) {
		return false
	}
	$if !windows {
		if !os.is_executable(resolved) { return false }
	}
	for flag in ['--version', '-v'] {
		version := if flag == '--version' && resolved in versions {
			versions[resolved].output
		} else {
			cmdexec.run_in(resolved, [flag], work_folder).output
		}
		if ccompiler_version_is_tinycc(version) {
			return true
		}
		if ccompiler_version_is_gcc_or_clang(version) {
			return false
		}
	}
	return false
}

// ccompiler_version_is_gcc_or_clang reports whether `output` has the version line of Clang, or
// the copyright line of GCC. A TinyCC has neither of them.
fn ccompiler_version_is_gcc_or_clang(output string) bool {
	for line in output.split_into_lines() {
		banner := line.trim_space()
		if banner.starts_with('clang version ') || banner.contains(' clang version ')
			|| (banner.starts_with('Copyright (C) ')
				&& banner.ends_with(' Free Software Foundation, Inc.')) {
			return true
		}
	}
	return false
}

// ccompiler_path_in resolves explicit paths and PATH entries in the requested directory.
// Match cmdexec's local-file and explicit-path rules before searching PATH.
pub fn ccompiler_path_in(ccompiler string, cwd string) string {
	mut program := ccompiler
	$if windows {
		program = ccompiler_windows_expand_env_vars(program)
	}
	path := if os.is_abs_path(program) { program } else { os.join_path(cwd, program) }
	if os.is_file(path) && os.is_executable(path) { return path }
	mut explicit_path := os.is_abs_path(program) || program.contains('/')
	$if windows {
		explicit_path = explicit_path || program.contains('\\')
	}
	if explicit_path {
		$if windows {
			return ccompiler_windows_executable_path(path)
		} $else {
			return path
		}
	}
	mut suffixes := ['']
	$if windows {
		suffixes = ['.com', '.exe', '.bat', '.cmd', '']
		if os.file_ext(program).to_lower_ascii() in suffixes && os.file_ext(program) != '' {
			suffixes = ['']
		}
	}
	for suffix in suffixes {
		for entry in os.getenv('PATH').split(os.path_delimiter) {
			directory := if os.is_abs_path(entry) { entry } else { os.join_path(cwd, entry) }
			candidate := os.join_path(directory, program + suffix)
			if os.is_file(candidate) && os.is_executable(candidate) { return candidate }
		}
	}
	return ''
}

// Explicit Windows paths have CreateProcessW's single implicit `.exe` suffix.
// Nonstandard extensions can still contain a loadable PE image.
fn ccompiler_windows_executable_path(candidate string) string {
	if os.is_file(candidate) && os.is_executable(candidate) { return candidate }
	if os.file_ext(candidate) != '' { return candidate }
	probed := candidate + '.exe'
	if os.is_file(probed) && os.is_executable(probed) { return probed }
	return candidate
}

// Keep the same single-pass percent expansion as cmdexec's Windows launch path.
fn ccompiler_windows_expand_env_vars(text string) string {
	if !text.contains('%') { return text }
	parts := text.split('%')
	mut out := strings.new_builder(text.len)
	for i in 0 .. parts.len {
		if i % 2 == 0 {
			out.write_string(parts[i])
			continue
		}
		if i == parts.len - 1 {
			out.write_string('%')
			out.write_string(parts[i])
			continue
		}
		name := parts[i]
		value := if name == '' { '' } else { os.getenv(name) }
		if value != '' {
			out.write_string(value)
			continue
		}
		out.write_string('%')
		out.write_string(name)
		out.write_string('%')
	}
	return out.str()
}

// ccompiler_version_is_tinycc reports whether output contains a TinyCC version or branding
// banner line. Paths and other metadata containing the compiler's name are ignored.
pub fn ccompiler_version_is_tinycc(output string) bool {
	for line in output.to_lower_ascii().split_into_lines() {
		banner := line.trim_space()
		if banner in ['tcc', 'tinycc', 'tiny c compiler']
			|| banner.starts_with('tcc version ') || banner.starts_with('tinycc version ')
			|| banner.starts_with('tiny c compiler ') {
			return true
		}
	}
	return false
}

// tinycc_file_name reports whether `file_name` is tcc or tinyc, with an optional `.exe` and an
// optional target prefix such as `x86_64-w64-mingw32-tcc`. A name that only contains tcc, such
// as `distcc` or `notcc`, is not TinyCC.
pub fn tinycc_file_name(file_name string) bool {
	mut name := file_name.to_lower_ascii()
	if name.ends_with('.exe') {
		name = name[..name.len - '.exe'.len]
	}
	return name in ['tcc', 'tinyc', 'tinycc'] || name.ends_with('-tcc') || name.ends_with('-tinycc')
}

// find_system_assembler returns a GCC or Clang compatible compiler driver found
// on PATH, one that can assemble a preprocessed `.S` file, or none.
pub fn find_system_assembler() ?string {
	for candidate in ['clang', 'gcc', 'cc'] {
		path := os.find_abs_path_of_executable(candidate) or { continue }
		if ccompiler_can_assemble(path) {
			return path
		}
	}
	return none
}

pub fn (p &Preferences) normalized_target_os() string {
	return p.target.os
}

// normalized_target_arch returns the canonical target architecture.
pub fn (p &Preferences) normalized_target_arch() string {
	return p.target.arch
}

// comptime_platform returns the established @PLATFORM name for the selected target.
pub fn (p &Preferences) comptime_platform() string {
	return match p.target.arch {
		'x86' { 'i386' }
		'riscv32' { 'rv32' }
		'riscv64' { 'rv64' }
		else { p.target.arch }
	}
}

// is_cross_target reports whether is cross target applies in pref.
pub fn (p &Preferences) is_cross_target() bool {
	host := host_target()
	return p.target.os != host.os || p.target.arch != host.arch
}

// comptime_flag_value supports comptime flag value handling for pref.
pub fn comptime_flag_value(p &Preferences, name string) bool {
	match name {
		'macos', 'darwin', 'mac' {
			return p.normalized_target_os() == 'macos'
		}
		'ios' {
			return p.normalized_target_os() == 'ios'
		}
		'linux' {
			return p.normalized_target_os() == 'linux'
		}
		'windows' {
			return p.normalized_target_os() == 'windows'
		}
		'freebsd' {
			return p.normalized_target_os() == 'freebsd'
		}
		'openbsd' {
			return p.normalized_target_os() == 'openbsd'
		}
		'netbsd' {
			return p.normalized_target_os() == 'netbsd'
		}
		'dragonfly' {
			return p.normalized_target_os() == 'dragonfly'
		}
		'android' {
			return p.normalized_target_os() == 'android'
		}
		'termux' {
			return p.normalized_target_os() == 'termux'
		}
		'solaris' {
			return p.normalized_target_os() == 'solaris'
		}
		'qnx', 'haiku', 'serenity', 'vinix' {
			return p.normalized_target_os() == name
		}
		'wasm32_emscripten' {
			return p.normalized_target_os() == 'wasm32_emscripten'
		}
		'posix', 'unix' {
			return p.normalized_target_os() != 'windows'
		}
		'bsd' {
			tos := p.normalized_target_os()
			return tos == 'macos' || tos == 'freebsd' || tos == 'openbsd' || tos == 'netbsd'
				|| tos == 'dragonfly'
		}
		'x64' {
			return p.target.pointer_bits == 64
		}
		'x32' {
			return p.target.pointer_bits == 32
		}
		'amd64' {
			return p.target.arch == 'amd64'
		}
		'arm64', 'aarch64' {
			return p.target.arch == 'arm64'
		}
		'arm32' {
			return p.target.arch == 'arm32'
		}
		'i386', 'x86' {
			return p.target.arch == 'x86'
		}
		'rv64', 'riscv64' {
			return p.target.arch == 'riscv64'
		}
		'rv32', 'riscv32' {
			return p.target.arch == 'riscv32'
		}
		'mips64', 'mips64el', 'mips64le' {
			return p.target.arch == 'mips64le'
		}
		's390x', 'ppc', 'ppc64', 'ppc64le', 'loongarch64', 'sparc64', 'wasm32' {
			return p.target.arch == name
		}
		'little_endian' {
			return p.target.endian == 'little'
		}
		'big_endian' {
			return p.target.endian == 'big'
		}
		'debug' {
			return p.is_debug
		}
		'prod' {
			return p.is_prod
		}
		'test' {
			return p.is_test
		}
		'native', 'builtin_write_buf_to_fd_should_use_c_write' {
			return p.backend in ['arm64', 'amd64', 'x64']
		}
		'gcc', 'clang', 'mingw', 'msvc', 'cplusplus' {
			return p.backend == 'c' && p.ccompiler == name
		}
		'tinyc' {
			return p.backend in ['arm64', 'amd64', 'x64']
				|| (p.backend in ['c', 'fastc'] && p.ccompiler == 'tinyc')
		}
		'no_backtrace' {
			return p.backend in ['arm64', 'amd64', 'x64'] || name in p.user_defines
		}
		else {
			return name in p.user_defines
		}
	}
}

// cross_target_c_macros maps a target-dependent `$if` flag to the single C
// preprocessor macro that decides it. Flags whose C spelling needs more than one
// macro (because a compiler defines several of them at once) are handled in
// `cross_target_c_condition` instead. The architecture and word-size macros are
// the ones `write_arch_macros` derives from the C compiler's own target, so one
// portable snapshot stays correct on every platform it is later compiled on.
//
// Only flags that `comptime_flag_value` itself decides from the target belong
// here: everything else (`$if glibc`, `$if mach`, ...) is a user define there and
// must stay resolved while generating, or portable output would give it a
// different meaning than an ordinary build does.
pub const cross_target_c_macros = {
	'windows':           '_WIN32'
	'qnx':               '__QNX__'
	'serenity':          '__serenity__'
	'vinix':             '__vinix__'
	'freebsd':           '__FreeBSD__'
	'openbsd':           '__OpenBSD__'
	'netbsd':            '__NetBSD__'
	'dragonfly':         '__DragonFly__'
	'termux':            '__TERMUX__'
	'solaris':           '__sun'
	'haiku':             '__HAIKU__'
	'wasm32_emscripten': '__EMSCRIPTEN__'
	'wasm32':            '__wasm32__'
	'tinyc':             '__TINYC__'
	'clang':             '__clang__'
	'mingw':             '__MINGW32__'
	'msvc':              '_MSC_VER'
	'cplusplus':         '__cplusplus'
	'amd64':             '__V_amd64'
	'aarch64':           '__V_arm64'
	'arm64':             '__V_arm64'
	'arm32':             '__V_arm32'
	'i386':              '__V_x86'
	'x86':               '__V_x86'
	'rv64':              '__V_rv64'
	'riscv64':           '__V_rv64'
	'rv32':              '__V_rv32'
	'riscv32':           '__V_rv32'
	's390x':             '__V_s390x'
	'ppc64le':           '__V_ppc64le'
	'ppc64':             '__V_ppc64'
	'ppc':               '__V_ppc'
	'loongarch64':       '__V_loongarch64'
	'mips64le':          '__V_mips64le'
	'mips64el':          '__V_mips64le'
	'mips64':            '__V_mips64le'
	'sparc64':           '__V_sparc64'
	'x64':               'TARGET_IS_64BIT'
	'x32':               'TARGET_IS_32BIT'
	'little_endian':     'TARGET_ORDER_IS_LITTLE'
	'big_endian':        'TARGET_ORDER_IS_BIG'
}

// ios_c_macro is the macro Clang defines from an iOS deployment target
// (`-miphoneos-version-min`), for both devices and the simulator. It is what
// tells iOS apart from macOS, which shares `__APPLE__`.
const ios_c_macro = '__ENVIRONMENT_IPHONE_OS_VERSION_MIN_REQUIRED__'

// cross_target_c_condition returns the C preprocessor expression deciding a
// target-dependent `$if` flag, or none when the flag is target independent and
// can still be resolved while generating portable C.
//
// The expressions mirror `comptime_flag_value`, mutual exclusions included. A C
// compiler targeting Android defines `__linux__` next to `__ANDROID__`, and the
// iOS SDK defines `__APPLE__` next to the iOS marker, but V treats those as
// distinct targets, so each broader guard excludes the narrower one. Without
// that, `os.user_os()` - which tests `$if linux` before `$if android` - would
// report `linux` on Android and select Linux-only code everywhere else.
pub fn cross_target_c_condition(name string) ?string {
	match name {
		'linux' {
			return '(defined(__linux__) && !defined(__ANDROID__))'
		}
		'android' {
			return '(defined(__ANDROID__) && !defined(__TERMUX__))'
		}
		'macos', 'darwin', 'mac' {
			return '(defined(__APPLE__) && !defined(${ios_c_macro}))'
		}
		'ios' {
			// Clang defines `__APPLE__` for iOS as well; what separates the two is
			// the deployment-target macro it sets from `-miphoneos-version-min`.
			// There is no `__TARGET_IOS__`.
			return 'defined(${ios_c_macro})'
		}
		'gcc' {
			// GCC defines `__GNUC__`, which clang and tcc define as well; V counts
			// those as different compilers. `__V_GCC__` is not defined by anything
			// that compiles a portable snapshot, so it cannot be used here.
			return '(defined(__GNUC__) && !defined(__clang__) && !defined(__TINYC__))'
		}
		'posix', 'unix' {
			return '!defined(_WIN32)'
		}
		'bsd' {
			// `comptime_flag_value` counts macOS but not iOS as BSD.
			return '((defined(__APPLE__) && !defined(${ios_c_macro})) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__) || defined(__DragonFly__))'
		}
		else {}
	}
	if macro := cross_target_c_macros[name] {
		return 'defined(${macro})'
	}
	return none
}

// comptime_flag_is_target_dependent reports whether a `$if` flag is decided by
// the target rather than by the build, i.e. whether portable C has to defer it
// to the C preprocessor.
pub fn comptime_flag_is_target_dependent(name string) bool {
	if _ := cross_target_c_condition(name) {
		return true
	}
	return false
}

// comptime_optional_flag_value supports comptime optional flag value handling for pref.
pub fn comptime_optional_flag_value(p &Preferences, name string) bool {
	if name == 'new_int' {
		// SSA lowers `int` to the target pointer width, just like the C backend.
		if p.backend in ['arm64', 'amd64', 'x64'] {
			return p.target.pointer_bits == 64
		}
		return p.target.pointer_bits == 64 || name in p.user_defines
	}
	// Test mode is added internally to `user_defines`, but `$if test ?` only asks
	// whether the user supplied `-d test`. Explicit `-d` values are recorded in
	// `compile_values`.
	if name == 'test' && name !in p.compile_values {
		return false
	}
	// Builtin spells its native backend check `$if native ?`, because the portable
	// bootstrap knows `native` only as a define. Here it also names the backend, as in `$if native`.
	if name == 'native' {
		return comptime_flag_value(p, name) || name in p.user_defines
	}
	return name in p.user_defines
}

// comptime_pkgconfig_value supports comptime pkgconfig value handling for pref.
// Only plain package names are accepted, so a `$pkgconfig(...)` condition cannot
// inject pkg-config options or file paths into the query.
pub fn comptime_pkgconfig_value(name string) bool {
	packages := cmdexec.split_args(name) or { return false }
	if packages.len == 0 {
		return false
	}
	for package in packages {
		if !is_safe_pkgconfig_name(package) {
			return false
		}
	}
	// The module cache keys a source only by the answers its conditions asked for.
	note_pkgconfig_condition(name)
	for package in packages {
		note_pkgconfig_condition(package)
	}
	mut args := ['--exists']
	args << packages
	result := cmdexec.run('pkg-config', args)
	return result.exit_code == 0
}

fn is_safe_pkgconfig_name(name string) bool {
	if name.len == 0 || !pkgconfig_name_char_is_alnum(name[0]) {
		return false
	}
	for ch in name {
		if pkgconfig_name_char_is_alnum(ch) || ch == `_` || ch == `-` || ch == `.` || ch == `+` {
			continue
		}
		return false
	}
	return true
}

fn pkgconfig_name_char_is_alnum(ch u8) bool {
	return (ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`) || (ch >= `0` && ch <= `9`)
}
