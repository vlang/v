module script

import os
import time
import v.pref
import v.util

// FallbackCompileError distinguishes compiler or infrastructure failures from script exits.
pub struct FallbackCompileError {
	Error
pub:
	detail   string
	is_infra bool
}

// msg returns the diagnostic message for FallbackCompileError.
pub fn (e FallbackCompileError) msg() string {
	return e.detail
}

fn fb_err(detail string, is_infra bool) IError {
	return IError(FallbackCompileError{
		detail:   detail
		is_infra: is_infra
	})
}

fn effective_vsh_input(input SourceInput) bool {
	return input.is_vsh || input.canonical_path.ends_with('.vsh')
		|| input.logical_name.ends_with('.vsh')
}

fn effective_base_dir(input SourceInput) string {
	if input.canonical_path.len > 0 && os.exists(input.canonical_path) {
		return os.dir(os.real_path(input.canonical_path))
	}
	if input.base_dir.len > 0 {
		return os.real_path(input.base_dir)
	}
	if input.canonical_path.len > 0 && os.dir(input.canonical_path) !in ['', '.'] {
		return os.real_path(os.dir(input.canonical_path))
	}
	return os.real_path(os.getwd())
}

fn safe_snapshot_filename(input SourceInput, effective_vsh bool) string {
	raw := if input.canonical_path.len > 0 {
		os.base(input.canonical_path)
	} else {
		input.logical_name
	}
	fb := if effective_vsh { 'entry.vsh' } else { 'entry.v' }
	if raw.len == 0 || raw in ['.', '..'] || raw.starts_with('-')
		|| raw.contains_any('<>:/\\|"*?\x00\r\n') {
		return fb
	}
	if effective_vsh {
		return if (raw.ends_with('.vsh') && raw.len > 4) || !raw.contains('.') { raw } else { fb }
	}
	return if raw.ends_with('.v') && raw.len > 2 { raw } else { fb }
}

fn append_search_path_specs(mut paths []string, specs []string) {
	for spec in specs {
		for part in spec.replace('|', os.path_delimiter).split(os.path_delimiter) {
			if part.len == 0 {
				continue
			}
			entry := if part in ['@vlib', '@vmodules'] || part.starts_with('@vroot') {
				part
			} else {
				os.abs_path(part)
			}
			if entry !in paths {
				paths << entry
			}
		}
	}
}

fn validate_paired_target(config ProgramConfig, allow_foreign bool) !pref.Target {
	host, t := pref.host_target(), config.target
	os_s := if t.os.len > 0 { t.os } else { host.os }
	arch_s := if t.arch.len > 0 { t.arch } else { host.arch }
	exp := pref.target_from(os_s, arch_s) or { return fb_err('v.script: ${err.msg()}', true) }
	if (t.abi.len > 0 && t.abi != exp.abi) || (t.endian.len > 0 && t.endian != exp.endian)
		|| (t.pointer_bits != 0 && t.pointer_bits != exp.pointer_bits)
		|| (t.object_format.len > 0 && t.object_format != exp.object_format) {
		return fb_err('v.script: target fields cannot be represented by paired compiler flags',
			true)
	}
	if !allow_foreign && (exp.os != host.os || exp.arch != host.arch) {
		return fb_err('v.script: cannot execute foreign target ${exp.os}/${exp.arch} on ${host.os}/${host.arch}',
			true)
	}
	return exp
}

// build_paired_v_command constructs the argv for invoking the paired V compiler.
pub fn build_paired_v_command(vexe string, subcmd string, input SourceInput, config ProgramConfig, source_path string, needs_base bool, out_bin string) []string {
	mut cmd := if subcmd.len > 0 { [vexe, subcmd] } else { [vexe] }
	host := pref.host_target()
	os_in := if config.target.os.len > 0 { config.target.os } else { host.os }
	arch_in := if config.target.arch.len > 0 { config.target.arch } else { host.arch }
	norm_os := pref.normalized_os(os_in.trim_space().to_lower())
	norm_arch := pref.normalized_arch(arch_in.trim_space().to_lower())
	if norm_os.len > 0 {
		cmd << ['-os', norm_os]
	}
	if norm_arch.len > 0 {
		cmd << ['-arch', norm_arch]
	}
	mut paths := []string{}
	if needs_base {
		base := effective_base_dir(input)
		// Keep resource paths relative to the original entry, even though the
		// paired compiler reads the captured bytes in its private directory.
		if input.source.contains('embed_file') {
			cmd << ['-vsh-resource-dir', base]
		}
		if vrm := util.nearest_vmod_root(base) {
			if vrm.len > 0 && vrm !in paths {
				paths << vrm
			}
		}
		if base.len > 0 && os.is_dir(base) && base !in paths {
			paths << base
		}
		if config.module_search_paths.len == 0 {
			paths << ['@vlib', '@vmodules']
		} else {
			append_search_path_specs(mut paths, config.module_search_paths)
		}
	} else {
		append_search_path_specs(mut paths, config.module_search_paths)
	}
	if paths.len > 0 {
		cmd << ['-path', paths.join('|')]
	}
	for d in config.user_defines {
		if d.len > 0 {
			cmd << ['-d', d]
		}
	}
	if effective_vsh_input(input) && !source_path.ends_with('.vsh') {
		cmd << ['-raw-vsh-tmp-prefix', 'vsh_raw_']
	}
	if out_bin.len > 0 {
		cmd << ['-o', out_bin]
	}
	cmd << source_path
	return cmd
}

fn prepare_fallback_env(input SourceInput, config ProgramConfig, allow_foreign bool) !(string, string, string, bool) {
	validate_paired_target(config, allow_foreign)!
	vexe := resolve_paired_v_exe(config)
	if vexe.len == 0 || !os.is_file(vexe) || !os.is_executable(vexe) {
		return fb_err('v.script: paired V compiler not found or not executable: `${config.paired_v_exe}`',
			true)
	}
	tmp := os.abs_path(os.vtmp_dir())
	os.mkdir_all(tmp) or {}
	pid := os.getpid()
	for attempt in 0 .. 32 {
		work_dir := os.join_path(tmp, 'v_script_fb_${pid}_${time.now().unix_nano()}_${attempt}')
		os.mkdir(work_dir) or { continue }
		if !input.is_inline && !input.is_stdin && input.canonical_path.len > 0
			&& os.is_file(input.canonical_path) {
			if disk_src := os.read_file(input.canonical_path) {
				if disk_src == input.source {
					return vexe, work_dir, os.abs_path(input.canonical_path), false
				}
			}
		}
		tmp_src := os.join_path(work_dir, safe_snapshot_filename(input, effective_vsh_input(input)))
		os.write_file(tmp_src, input.source) or {
			os.rmdir_all(work_dir) or {}
			return fb_err('v.script: failed to write fallback snapshot: ${err.msg()}', true)
		}
		return vexe, work_dir, tmp_src, true
	}
	return fb_err('v.script: failed to create exclusive fallback temp dir', true)
}

fn run_compiler_in_dir(vexe string, args []string, work_dir string) !(int, string) {
	$if windows {
		mut full := []string{cap: args.len + 1}
		full << vexe
		full << args
		res := os.exec(full)
		if res.output.starts_with('exec failed (') {
			return fb_err('v.script: failed to launch paired compiler `${vexe}`: ${res.output.trim_space()}',
				true)
		}
		return res.exit_code, res.output
	}
	empty_stdin := os.join_path(work_dir, 'compiler_stdin.empty')
	os.write_file(empty_stdin, '') or {
		return fb_err('v.script: failed to prepare compiler stdin: ${err.msg()}', true)
	}
	mut p := os.new_process(vexe)
	p.set_args(args)
	p.set_work_folder(work_dir)
	p.set_stdin_path(empty_stdin)
	p.set_redirect_stdio_merged()
	defer {
		p.close()
	}
	p.run()
	if p.pid <= 0 || p.status == .not_started {
		return fb_err('v.script: failed to launch paired compiler `${vexe}`: ${p.err}', true)
	}
	out := p.stdout_slurp()
	p.wait()
	if p.status != .exited && p.status != .aborted {
		return fb_err('v.script: failed to wait on paired compiler `${vexe}`: ${p.err}', true)
	}
	if out.starts_with('os: failed to execute ') {
		return fb_err('v.script: failed to launch paired compiler `${vexe}`: ${out.trim_space()}',
			true)
	}
	return p.code, out
}

// check_with_paired_compiler validates input via `v -check` without building or running it.
pub fn check_with_paired_compiler(input SourceInput, config ProgramConfig) !(int, string) {
	vexe, work_dir, source_path, needs_base := prepare_fallback_env(input, config, true)!
	defer {
		os.rmdir_all(work_dir) or {}
	}
	cmd := build_paired_v_command(vexe, '-check', input, config, source_path, needs_base, '')
	return run_compiler_in_dir(vexe, cmd[1..], work_dir)
}

// run_with_paired_compiler compiles input once via `v build` in a disposable dir and executes it
// with inherited standard streams, returning the child exit code.
pub fn run_with_paired_compiler(input SourceInput, config ProgramConfig) !int {
	vexe, work_dir, source_path, needs_base := prepare_fallback_env(input, config, false)!
	defer {
		os.rmdir_all(work_dir) or {}
	}
	out_bin := os.join_path(work_dir, $if windows { 'vsh_run.exe' } $else { 'vsh_run' })
	cmd := build_paired_v_command(vexe, 'build', input, config, source_path, needs_base, out_bin)
	rc, out := run_compiler_in_dir(vexe, cmd[1..], work_dir)!
	if rc != 0 {
		msg := out.trim_space()
		err_msg := if msg.len > 0 {
			msg
		} else {
			'v.script: paired compiler exited with code ${rc}'
		}
		return fb_err(err_msg, false)
	}
	if !os.is_file(out_bin) {
		return fb_err('v.script: paired compiler exited 0 without producing `${out_bin}`', true)
	}
	mut p := os.new_process(out_bin)
	p.set_args(input.args)
	defer {
		p.close()
	}
	p.wait()
	if p.status != .exited && p.status != .aborted {
		detail := if p.err.len > 0 { p.err } else { 'process failed to start' }
		return fb_err('v.script: failed to run `${out_bin}`: ${detail}', true)
	}
	return p.code
}
