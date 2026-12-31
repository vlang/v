module main

import compute
import crypto.sha256
import os

// BuildOptions carries one parsed `vcompute build` invocation.
struct BuildOptions {
	manifest_path  string
	out_dir        string
	slangc         string
	wgsl_validator string
	cache_dir      string
	use_cache      bool = true
	// dep_dir is set internally when collecting Slang dependencies.
	dep_dir string
}

// BuildSummary reports how many programs were compiled and how many were
// restored from the artifact cache.
struct BuildSummary {
pub mut:
	built  int
	cached int
}

// cache_format_version is bumped whenever the cache layout or key inputs
// change.
const cache_format_version = 2

// target_extension returns the artifact file extension for a Slang target.
fn target_extension(target string) string {
	return match target {
		'spirv' { '.spv' }
		'wgsl' { '.wgsl' }
		'hlsl' { '.hlsl' }
		'glsl' { '.glsl' }
		'metal' { '.metal' }
		'cuda' { '.cu' }
		'ptx' { '.ptx' }
		'dxil' { '.dxil' }
		'dxbc' { '.dxbc' }
		else { '.' + target }
	}
}

// resolve_tool finds an external tool from an explicit flag, an environment
// variable, or PATH, in that order. The error names the tool and every way to
// provide it.
fn resolve_tool(flag_value string, env_name string, executable string, flag_name string) !string {
	if flag_value != '' {
		return flag_value
	}
	env_value := os.getenv(env_name)
	if env_value != '' {
		return env_value
	}
	path := os.find_abs_path_of_executable(executable) or {
		return error('${executable} not found; install ${executable}, pass ${flag_name} <path>, ' +
			'or set ${env_name}')
	}
	return path
}

// tool_version runs a tool's version command and returns its first output line.
fn tool_version(tool string, version_args []string) !string {
	mut args := [tool]
	args << version_args
	result := os.exec(args)
	if result.exit_code != 0 {
		return error('${tool} ${version_args.join(' ')} failed (exit ${result.exit_code}): ' +
			tool_output(result.output))
	}
	lines := result.output.trim_space().split_into_lines()
	if lines.len == 0 {
		return ''
	}
	return lines[0].trim_space()
}

// tool_output renders a tool's captured output for an error message.
fn tool_output(output string) string {
	trimmed := output.trim_space()
	if trimmed == '' {
		return '(no output)'
	}
	return trimmed
}

// source_info describes a shader source and the compiler that built it.
fn source_info(language string, compiler string, compiler_version string,
	source_path string) !compute.SourceInfo {
	return compute.SourceInfo{
		language:         language
		compiler:         compiler
		compiler_version: compiler_version
		source_hash:      sha256.hexhash(os.read_file(source_path)!)
	}
}

// target_info describes one built artifact. Its metadata path is relative to
// the program.vmeta directory and uses forward slashes on every platform.
fn target_info(format string, artifact_name string, artifact_path string) !compute.TargetInfo {
	return compute.TargetInfo{
		format:        format
		artifact_path: '${format}/${artifact_name}'
		artifact_hash: sha256.hexhash(os.read_file(artifact_path)!)
	}
}

// build_manifest builds every program declared in the manifest and reports
// how many were compiled or restored from cache. Sources are resolved against
// the manifest directory; the default output directory is build/compute beside
// it.
fn build_manifest(opts BuildOptions) !BuildSummary {
	manifest := compute.read_manifest(opts.manifest_path)!
	manifest_dir := os.dir(os.abs_path(opts.manifest_path))
	out_root := output_root(opts.manifest_path, opts.out_dir)
	os.mkdir_all(out_root)!
	mut summary := BuildSummary{}
	for program in manifest.programs {
		if build_program(program, manifest_dir, out_root, opts)! {
			summary.built++
		} else {
			summary.cached++
		}
	}
	return summary
}

// output_root returns the --out directory, or build/compute beside the
// manifest when no output directory was given.
fn output_root(manifest_path string, out_dir string) string {
	if out_dir != '' {
		return os.abs_path(out_dir)
	}
	return os.join_path(os.dir(os.abs_path(manifest_path)), 'build', 'compute')
}

// build_program builds one program, writes its program.vmeta, and prints a
// one-line summary. It returns true when the program was compiled and false
// when it was restored from cache.
fn build_program(program compute.ProgramSpec, manifest_dir string, out_root string,
	opts BuildOptions) !bool {
	source_path := os.join_path(manifest_dir, program.source)
	if !os.exists(source_path) {
		return error('source of program ${program.name} does not exist: ${source_path}')
	}
	program_dir := os.join_path(out_root, program.name)
	os.mkdir_all(program_dir)!
	cache_root := cache_directory(program, source_path, out_root, opts)
	mut cache_dir := artifact_cache_directory(cache_root, program, source_path)
	if cache_dir != '' && os.is_dir(cache_dir) {
		copy_tree(cache_dir, program_dir)!
		cached_meta_path := os.join_path(program_dir, 'program.vmeta')
		if _ := compute.load_program(cached_meta_path) {
			println('${program.name}: cached')
			return false
		} else {
			eprintln('${program.name}: ignoring damaged cache entry: ${err.msg()}')
		}
	}
	meta := match os.file_ext(program.source) {
		'.slang' {
			if cache_root != '' {
				os.mkdir_all(cache_root)!
			}
			built := build_slang_program(program, source_path, program_dir, BuildOptions{
				...opts
				dep_dir: cache_root
			})!
			cache_dir = artifact_cache_directory(cache_root, program, source_path)
			built
		}
		'.wgsl' { build_wgsl_program(program, source_path, program_dir, opts)! }
		else { return error('unsupported source ${program.source}') }
	}
	meta_path := os.join_path(program_dir, 'program.vmeta')
	meta.validate()!
	os.write_file(meta_path, meta.encode_pretty())!
	if cache_dir != '' {
		copy_tree(program_dir, cache_dir)!
	}
	println('${program.name}: ${meta.entry_points.len} entry point(s), ${meta.targets.len} target(s)')
	return true
}

// cache_directory returns the cache folder for one program, or an empty string
// when caching is disabled. The key covers the program declaration, its source
// contents and the version of the tool that compiles it.
fn cache_directory(program compute.ProgramSpec, source_path string, out_root string,
	opts BuildOptions) string {
	if !opts.use_cache {
		return ''
	}
	root := if opts.cache_dir != '' {
		os.abs_path(opts.cache_dir)
	} else {
		os.join_path(out_root, '.cache')
	}
	tool := if os.file_ext(program.source) == '.slang' {
		slangc := resolve_tool(opts.slangc, 'SLANGC', 'slangc', '--slangc') or { '' }
		version := if slangc != '' { tool_version(slangc, ['-version']) or { '' } } else { '' }
		// Relative imports can resolve differently in another project.
		[version, source_path, os.getwd()].join('\n')
	} else {
		naga := resolve_tool(opts.wgsl_validator, 'NAGA', 'naga', '--wgsl-validator') or { '' }
		if naga != '' { wgsl_validator_version(naga) } else { '' }
	}
	source_hash := sha256.hexhash(os.read_file(source_path) or { '' })
	key := sha256.hexhash([cache_format_version.str(), program.name, program.source,
		program.entries.join(','), program.targets.join(','), source_hash, tool].join('\n'))
	return os.join_path(root, key)
}

// artifact_cache_directory keys Slang artifacts by every target's compiler
// dependencies. Missing or incomplete depfiles disable reuse and publication.
fn artifact_cache_directory(root string, program compute.ProgramSpec, source_path string) string {
	if root == '' || os.file_ext(program.source) != '.slang' {
		return root
	}
	mut hashes := []string{}
	for i, _ in program.targets {
		deps := os.read_file(os.join_path(root, '${i}.d')) or { return '' }
		hashes << sha256.hexhash(deps)
		rule := deps.replace('\r\n', '\n').replace('\\\n', ' ').trim_space()
		separator := rule.index(': ') or { return '' }
		if separator == 0 || rule.contains('\n') {
			return ''
		}
		mut found_source := false
		// Preserve escaped spaces while splitting Makefile prerequisites.
		for word in rule[separator + 2..].replace(r'\ ', '\x00').fields() {
			path := word.replace('\x00', ' ')
			if !os.is_file(path) {
				return ''
			}
			found_source = found_source || os.abs_path(path) == os.abs_path(source_path)
			hashes << sha256.hexhash(os.read_file(path) or { return '' })
		}
		if !found_source {
			return ''
		}
	}
	return os.join_path(root, sha256.hexhash(hashes.join('')))
}

// copy_tree copies `source` into `target`, keeping files whose content is
// already identical so a cache hit does not rewrite unchanged artifacts.
fn copy_tree(source string, target string) ! {
	os.mkdir_all(target)!
	for name in os.ls(source)! {
		source_path := os.join_path(source, name)
		target_path := os.join_path(target, name)
		if os.is_dir(source_path) {
			copy_tree(source_path, target_path)!
			continue
		}
		content := os.read_file(source_path)!
		if os.exists(target_path) && os.read_file(target_path)! == content {
			continue
		}
		os.write_file(target_path, content)!
	}
}

// build_slang_program compiles every entry point of a Slang program for every
// target and assembles its metadata. The metadata has one target record per
// target format, pointing at the first entry point's artifact, because the
// schema allows one artifact per format.
fn build_slang_program(program compute.ProgramSpec, source_path string, program_dir string,
	opts BuildOptions) !compute.ProgramMetadata {
	if program.entries.len > 1 {
		return error('program ${program.name}: a Slang program supports one entry point; ' +
			'split them into separate programs')
	}
	slangc := resolve_tool(opts.slangc, 'SLANGC', 'slangc', '--slangc')!
	version := tool_version(slangc, ['-version'])!
	mut reflections := map[string]string{}
	mut first_artifacts := map[string]string{}
	for i, target in program.targets {
		target_dir := os.join_path(program_dir, target)
		os.mkdir_all(target_dir)!
		for entry in program.entries {
			artifact_name := entry + target_extension(target)
			artifact_path := os.join_path(target_dir, artifact_name)
			reflection_path := os.join_path(target_dir, entry + '.reflection.json')
			mut args := [slangc, source_path, '-entry', entry, '-stage', 'compute', '-target',
				target, '-o', artifact_path, '-reflection-json', reflection_path]
			if opts.dep_dir != '' {
				depfile := os.join_path(opts.dep_dir, '${i}.d')
				// An older compiler may not produce a depfile. Never reuse a stale one.
				os.write_file(depfile, '')!
				args << ['-depfile', depfile]
			}
			mut result := os.exec(args)
			if result.exit_code != 0 && opts.dep_dir != '' {
				os.write_file(args.last(), '')!
				if result.output.contains('-depfile') {
					result = os.exec(args[..args.len - 2])
				}
			}
			if result.exit_code != 0 {
				return error('slangc failed for ${program.name} entry ${entry} target ${target} ' +
					'(exit ${result.exit_code}): ${tool_output(result.output)}')
			}
			if entry !in reflections {
				reflections[entry] = os.read_file(reflection_path)!
			}
			if target !in first_artifacts {
				first_artifacts[target] = artifact_name
			}
		}
	}
	mut entry_points := []compute.EntryPointInfo{cap: program.entries.len}
	for entry in program.entries {
		parsed := parse_slang_reflection(reflections[entry])!
		mut found := false
		for info in parsed {
			if info.name == entry {
				entry_points << info
				found = true
			}
		}
		if !found {
			return error('slang reflection for ${program.name} has no entry point ${entry}')
		}
	}
	mut targets := []compute.TargetInfo{cap: program.targets.len}
	for target in program.targets {
		artifact_name := first_artifacts[target]
		artifact_path := os.join_path(program_dir, target, artifact_name)
		targets << target_info(target, artifact_name, artifact_path)!
	}
	return compute.ProgramMetadata{
		schema_version: compute.metadata_schema_version
		source:         source_info('slang', 'slangc', version, source_path)!
		targets:        targets
		entry_points:   entry_points
	}
}

// build_wgsl_program validates and translates a WGSL program with naga,
// records its explicitly declared bindings and workgroup sizes, and assembles
// its metadata. WGSL sources support the wgsl and spirv targets.
fn build_wgsl_program(program compute.ProgramSpec, source_path string, program_dir string,
	opts BuildOptions) !compute.ProgramMetadata {
	for target in program.targets {
		if target !in ['wgsl', 'spirv'] {
			return error('program ${program.name}: a wgsl source supports the wgsl and spirv ' +
				'targets, not ${target}')
		}
	}
	validator := resolve_tool(opts.wgsl_validator, 'NAGA', 'naga', '--wgsl-validator')!
	version := wgsl_validator_version(validator)
	source_text := os.read_file(source_path)!
	reflection := wgsl_reflection_source(source_text)!
	resources := parse_wgsl_bindings(reflection)!
	mut targets := []compute.TargetInfo{cap: program.targets.len}
	if 'spirv' in program.targets {
		spirv_dir := os.join_path(program_dir, 'spirv')
		os.mkdir_all(spirv_dir)!
		spirv_name := 'program.spv'
		spirv_path := os.join_path(spirv_dir, spirv_name)
		compile_wgsl(validator, source_path, spirv_path)!
		targets << target_info('spirv', spirv_name, spirv_path)!
	}
	mut entry_points := []compute.EntryPointInfo{cap: program.entries.len}
	for entry in program.entries {
		dimensions := parse_wgsl_workgroup_size(reflection, entry)
		if dimensions.len != 3 {
			return error('WGSL: expected a compute entry ${entry} with a literal @workgroup_size')
		}
		entry_points << compute.EntryPointInfo{
			name:                  entry
			stage:                 'compute'
			workgroup_size:        dimensions
			resources:             resources
			required_capabilities: []string{}
		}
	}
	if 'wgsl' in program.targets {
		target_dir := os.join_path(program_dir, 'wgsl')
		os.mkdir_all(target_dir)!
		for entry in program.entries {
			os.write_file(os.join_path(target_dir, entry + '.wgsl'), source_text)!
		}
		first_entry := program.entries[0]
		artifact_name := first_entry + '.wgsl'
		targets << target_info('wgsl', artifact_name,
			os.join_path(target_dir, artifact_name))!
	}
	return compute.ProgramMetadata{
		schema_version: compute.metadata_schema_version
		source:         source_info('wgsl', 'naga', version, source_path)!
		targets:        targets
		entry_points:   entry_points
	}
}
