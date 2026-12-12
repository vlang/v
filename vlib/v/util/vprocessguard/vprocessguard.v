// vprocessguard finds running V processes whose executable is a V-managed binary,
// asks before stopping them, and reports what was stopped.
//
// On Windows a running executable cannot be deleted or replaced. `v up`,
// `v wipe-cache`, `v clean`, `v ls` and `v build-tools` all delete or replace
// binaries, so an editor-owned `vmcp.exe` or `vls.exe` makes them fail with a
// permission error. This module is the one place that decides which processes
// are in scope and how they are stopped. It never kills anything on its own
// without a positive answer or an explicit auto-kill flag.
module vprocessguard

import os
import strconv

pub const no_mcp_flag = '--no-mcp'

pub const kill_mcp_flag = '--kill-mcp'

// Options are the caller's answers to the two guard flags.
pub struct Options {
pub:
	skip_check bool
	auto_kill  bool
}

// Parsed is the guard options together with the arguments that are left for
// the caller's own option parser.
pub struct Parsed {
pub:
	opts Options
	rest []string
}

// Running is one process holding a V-managed binary open.
pub struct Running {
pub:
	pid  int
	name string
	path string
}

// Result describes what the guard decided and did.
pub struct Result {
pub mut:
	stopped         []Running
	failed          []Running
	declined        bool
	skipped         bool
	non_interactive bool
}

// AskFn asks the user whether the listed processes may be stopped.
pub type AskFn = fn (list []Running) bool

// KillFn stops one process and reports whether it succeeded.
pub type KillFn = fn (pid int) bool

// parse_options removes the guard flags from args. Both flags at once is an
// error, so an automation that asks for both has to make up its mind. Scanning
// stops at the first `--`: the delimiter and everything after it stays in
// rest for the caller's own option parser, which treats them as positional
// arguments rather than options.
pub fn parse_options(args []string) !Parsed {
	mut rest := []string{}
	mut skip := false
	mut kill := false
	mut closed := false
	for arg in args {
		if closed {
			rest << arg
			continue
		}
		if arg == '--' {
			closed = true
			rest << arg
		} else if arg == no_mcp_flag {
			skip = true
		} else if arg == kill_mcp_flag {
			kill = true
		} else {
			rest << arg
		}
	}
	if skip && kill {
		return error('${no_mcp_flag} and ${kill_mcp_flag} cannot be used together')
	}
	return Parsed{
		opts: Options{
			skip_check: skip
			auto_kill:  kill
		}
		rest: rest
	}
}

// managed_roots lists the directories whose executables belong to V. An extra
// path, such as a binary `v clean` is about to remove, is matched too.
pub fn managed_roots(extra []string) []string {
	mut roots := []string{}
	if root := os.getenv_opt('VTOOLS_CACHE_DIR') {
		if root.trim_space() != '' {
			roots << os.abs_path(root)
		}
	}
	for root in [
		os.join_path(os.cache_dir(), 'v', 'tools'),
		os.join_path(os.vtmp_dir(), 'tools'),
		os.join_path(os.home_dir(), '.vtools'),
		os.join_path(os.home_dir(), '.v', 'tools'),
		os.join_path(os.home_dir(), '.vls', 'bin'),
	] {
		roots << os.abs_path(root)
	}
	for root in extra {
		if root.trim_space() != '' {
			roots << os.abs_path(root)
		}
	}
	return roots
}

// normalize_managed_path lowercases a path for comparison. Both WMI executable
// paths and V roots may use either separator, and a stored root may carry a
// trailing one.
fn normalize_managed_path(path string) string {
	mut p := path.trim_space().replace('/', '\\').to_lower()
	for p.len > 1 && p.ends_with('\\') {
		p = p[..p.len - 1]
	}
	return p
}

// path_in_roots reports whether exe is one of roots or lies directly under one
// of them. A bare prefix match is not enough: a managed root `...\tools` must
// not select `...\tools-backup\editor.exe`, and an extra binary `...\app.exe`
// must not select `...\app.exe-helper.exe`.
pub fn path_in_roots(exe string, roots []string) bool {
	norm_exe := normalize_managed_path(exe)
	if norm_exe == '' {
		return false
	}
	for root in roots {
		norm_root := normalize_managed_path(root)
		if norm_root == '' {
			continue
		}
		if norm_exe == norm_root || norm_exe.starts_with(norm_root + '\\') {
			return true
		}
	}
	return false
}

// discover returns the running processes whose executable is under one of the
// managed roots. A failed enumeration is reported on stderr and yields an
// empty list: a failed look must never take the destructive branch.
pub fn discover(extra []string) []Running {
	$if !windows {
		return []
	} $else {
		roots := managed_roots(extra)
		os.setenv('VPROCESSGUARD_ROOTS', roots.join(';'), true)
		script := '$ErrorActionPreference = "Stop"; $sep = [char]124; $roots = @($env:VPROCESSGUARD_ROOTS -split ";"); Get-CimInstance Win32_Process | Where-Object { $exe = $_.ExecutablePath; if (-not $exe) { return $false }; $lower = $exe.ToLowerInvariant(); @($roots | Where-Object { $r = $_.ToLowerInvariant().TrimEnd("\\", "/"); $lower -eq $r -or $lower.StartsWith($r + "\\", [System.StringComparison]::Ordinal) -or $lower.StartsWith($r + "/", [System.StringComparison]::Ordinal) }).Count -gt 0 } | ForEach-Object { $_.ProcessId.ToString() + $sep + $_.Name + $sep + $_.ExecutablePath }'
		result := os.exec(['powershell.exe', '-NoProfile', '-NonInteractive', '-Command', script])
		if result.exit_code != 0 {
			eprintln('v process guard: could not list running processes: ${result.output.trim_space()}')
			return []
		}
		mut found := []Running{}
		for line in result.output.split_into_lines() {
			fields := line.trim_space().split('|')
			if fields.len < 3 {
				continue
			}
			pid := strconv.atoi(fields[0].trim_space()) or { continue }
			if pid == os.getpid() || pid <= 0 {
				continue
			}
			found << Running{
				pid:  pid
				name: fields[1].trim_space()
				path: fields[2..].join('|')
			}
		}
		// Enforce the same boundary in V: only executables equal to or directly
		// under a managed root are in scope, whatever the enumeration matched.
		return found.filter(path_in_roots(it.path, roots))
	}
}

// rebuild_marker_env names the file a stopped MCP server leaves for the launcher.
// On Windows the launcher wipes caches after `v up` exits, so only it can rebuild
// the cached server after that wipe.
pub const rebuild_marker_env = 'VUP_MCP_REBUILD_MARKER'

// request_rebuild asks the launcher to rebuild the cached MCP server after a
// deferred Windows cache wipe. It is a no-op when no marker was provided.
pub fn request_rebuild() {
	marker := os.getenv_opt(rebuild_marker_env) or { return }
	if marker.trim_space() == '' {
		return
	}
	os.write_file(marker, '1') or {
		eprintln('v process guard: could not record the MCP rebuild request: ${err.msg()}')
	}
}

// pending_rebuild reports whether the launcher was asked to rebuild the server.
pub fn pending_rebuild() bool {
	marker := os.getenv_opt(rebuild_marker_env) or { return false }
	return marker.trim_space() != '' && os.is_file(marker)
}

// clear_rebuild removes a consumed marker.
pub fn clear_rebuild() {
	marker := os.getenv_opt(rebuild_marker_env) or { return }
	if marker.trim_space() != '' && os.is_file(marker) {
		os.rm(marker) or {}
	}
}

// rebuild_mcp_tool rebuilds the cached `v mcp serve` binary with a short-lived
// invocation. No server is left running: stdio cannot be reattached here.
pub fn rebuild_mcp_tool(vexe string) {
	result := os.exec([vexe, 'mcp', 'tools'])
	if result.exit_code != 0 {
		eprintln('v process guard: could not rebuild the cached MCP server: ${result.output.trim_space()}')
	}
}

// reconnect_hint tells the user what stopping the server means.
pub fn reconnect_hint() {
	eprintln('The V MCP server was stopped. Restart your MCP client to reconnect;')
	eprintln('its cached binary has been rebuilt for the updated V.')
}

// ask_default is the interactive prompt. Killing is opt-in: only y or yes
// proceeds, and an empty answer means no.
pub fn ask_default(list []Running) bool {
	eprintln('These running V processes may keep a V binary locked on Windows:')
	for p in list {
		eprintln('  ${p.pid}  ${p.name}  ${p.path}')
	}
	answer := os.input('Stop all of them? [y/N] ')
	return answer.trim_space().to_lower() in ['y', 'yes']
}

// kill_default stops one process with taskkill. It does not kill the process
// tree, so an editor that owns the process is left running.
pub fn kill_default(pid int) bool {
	result := os.exec(['taskkill.exe', '/PID', pid.str(), '/F'])
	if result.exit_code != 0 {
		eprintln('v process guard: could not stop process ${pid}: ${result.output.trim_space()}')
		return false
	}
	return true
}

// stop_managed applies the guard to a discovered list. The ask and kill
// functions are parameters so tests can exercise every branch without
// prompting or killing a real process.
pub fn stop_managed(list []Running, opts Options, interactive bool, ask AskFn, kill KillFn) Result {
	mut result := Result{ skipped: opts.skip_check }
	if opts.skip_check || list.len == 0 {
		return result
	}
	result.non_interactive = !interactive
	if !interactive && !opts.auto_kill {
		eprintln('v process guard: not stopping them; pass ${kill_mcp_flag} to allow it')
		return result
	}
	confirmed := if opts.auto_kill {
		true
	} else {
		ask(list)
	}
	if !confirmed {
		result.declined = true
		return result
	}
	for p in list {
		if kill(p.pid) {
			result.stopped << p
		} else {
			result.failed << p
		}
	}
	return result
}
