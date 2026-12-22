// vtest build: !musl? // legacy gg import needs X11/GL headers on Linux
module gg

import os
import time

const legacy_host_gg_headers_available = check_legacy_host_gg_headers()

fn test_multiwindow_enabled_and_disabled_renderer_capability_signatures_match() {
	signature := 'pub fn capabilities_for_backend_with_renderer(backend MultiWindowBackend) !Capabilities'
	enabled_source := os.read_file(os.join_path(@DIR, 'multiwindow_d_gg_multiwindow.v')) or {
		panic(err)
	}
	disabled_source := os.read_file(os.join_path(@DIR, 'multiwindow_notd_gg_multiwindow.v')) or {
		panic(err)
	}

	assert enabled_source.contains(signature)
	assert disabled_source.contains(signature)
	assert !enabled_source.contains('pub fn capabilities_for_backend_with_renderer(backend MultiWindowBackend,')
	assert !disabled_source.contains('pub fn capabilities_for_backend_with_renderer(backend MultiWindowBackend,')
}

fn test_multiwindow_plain_capability_probe_does_not_start_native_app_source_guard() {
	enabled_source := os.read_file(os.join_path(@DIR, 'multiwindow_d_gg_multiwindow.v')) or {
		panic(err)
	}
	plain_source :=
		enabled_source.all_after('// capabilities_for_backend reports capabilities for a backend policy.').all_before('// capabilities_for_backend_with_renderer')
	render_source :=
		enabled_source.all_after('// capabilities_for_backend_with_renderer reports capabilities while requiring').all_before('// create_window creates')

	assert plain_source.contains('multiwindow.capabilities_for_backend(backend_to_core(backend))!')
	assert !plain_source.contains('multiwindow.new_app')
	assert !plain_source.contains('capabilities_for_app_config')
	assert !plain_source.contains('.start(')
	assert !plain_source.contains('require_renderer: true')
	assert render_source.contains('multiwindow.capabilities_for_backend_with_renderer')
	assert render_source.contains('backend_to_core(backend)')
	assert render_source.contains('true')
}

fn test_legacy_import_gg_does_not_pull_multiwindow_core() {
	unique := 'gg_legacy_import_no_multiwindow_${os.getpid()}_${time.now().unix_nano()}'
	source_path := os.join_path(os.temp_dir(), '${unique}.v')
	source := 'import gg

fn main() {
	ctx := gg.new_context(width: 1, height: 1, create_window: false)
	assert ctx.width == 1
	assert ctx.height == 1
}
'
	os.write_file(source_path, source) or { panic(err) }
	defer {
		os.rm(source_path) or {}
	}

	check_legacy_targets(source_path, unique, '', [])
}

fn test_legacy_context_event_source_has_no_multiwindow_input_dependency() {
	legacy_source := os.read_file(os.join_path(@DIR, 'gg.c.v')) or { panic(err) }

	assert !legacy_source.contains('x.multiwindow')
	assert !legacy_source.contains('WindowInputEvent')
	assert !legacy_source.contains('drain_input_events')
	assert !legacy_source.contains('input_fn')
}

fn test_legacy_context_callbacks_do_not_pull_multiwindow_input_markers() {
	unique := 'gg_legacy_callbacks_no_multiwindow_${os.getpid()}_${time.now().unix_nano()}'
	source_path := os.join_path(os.temp_dir(), '${unique}.v')
	mut bin_path := os.join_path(os.temp_dir(), '${unique}_bin')
	$if windows {
		bin_path += '.exe'
	}
	source := 'import gg

fn on_event(e &gg.Event, data voidptr) {
	_ = e
	_ = data
}

fn on_keydown(key gg.KeyCode, modifier gg.Modifier, data voidptr) {
	_ = key
	_ = modifier
	_ = data
}

fn on_keyup(key gg.KeyCode, modifier gg.Modifier, data voidptr) {
	_ = key
	_ = modifier
	_ = data
}

fn on_char(code u32, data voidptr) {
	_ = code
	_ = data
}

fn on_move(x f32, y f32, data voidptr) {
	_ = x
	_ = y
	_ = data
}

fn on_click(x f32, y f32, button gg.MouseButton, data voidptr) {
	_ = x
	_ = y
	_ = button
	_ = data
}

fn on_unclick(x f32, y f32, button gg.MouseButton, data voidptr) {
	_ = x
	_ = y
	_ = button
	_ = data
}

fn main() {
	ctx := gg.new_context(
		width:         1
		height:        1
		create_window: false
		event_fn:      on_event
		keydown_fn:    on_keydown
		keyup_fn:      on_keyup
		char_fn:       on_char
		move_fn:       on_move
		click_fn:      on_click
		unclick_fn:    on_unclick
		scroll_fn:     on_event
		enter_fn:      on_event
		leave_fn:      on_event
		resized_fn:    on_event
		quit_fn:       on_event
	)
	assert ctx.width == 1
	assert ctx.height == 1
}
'
	os.write_file(source_path, source) or { panic(err) }
	defer {
		os.rm(source_path) or {}
		os.rm(bin_path) or {}
	}

	check_legacy_targets(source_path, unique, bin_path, [])
	if legacy_host_gg_headers_available {
		run_result := os.exec([bin_path])
		assert run_result.exit_code == 0, 'legacy callbacks smoke run failed
command: ${bin_path}
exit_code: ${run_result.exit_code}
output:
${run_result.output}'
	}
}

fn test_multiwindow_api_without_define_reports_opt_in_error() {
	unique := 'gg_disabled_multiwindow_api_${os.getpid()}_${time.now().unix_nano()}'
	source_path := os.join_path(os.temp_dir(), '${unique}.v')
	mut bin_path := os.join_path(os.temp_dir(), unique)
	$if windows {
		bin_path += '.exe'
	}
	source := "import gg

const expected = 'gg.multiwindow: compile with `-d gg_multiwindow` to enable gg.App'

fn expect_opt_in_error(err IError) {
	assert err.msg() == expected
}

fn expect_new_app_requires_opt_in() {
	gg.new_app() or {
		expect_opt_in_error(err)
		println(err.msg())
		return
	}
	assert false, 'gg.new_app unexpectedly succeeded without -d gg_multiwindow'
}

fn main() {
	expect_new_app_requires_opt_in()
	gg.capabilities_for_backend(.auto) or { expect_opt_in_error(err) }
	gg.capabilities_for_backend_with_renderer(.auto) or { expect_opt_in_error(err) }
	gg.new_app(require_renderer: true) or { expect_opt_in_error(err) }
	mut app := gg.App{}
	app.create_window(gg.WindowConfig{ title: 'disabled' }) or { expect_opt_in_error(err) }
	id := gg.WindowId{}
	app.set_window_title(id, 'disabled') or { expect_opt_in_error(err) }
	app.resize_window(id, 1, 1) or { expect_opt_in_error(err) }
	app.set_window_cursor(id, gg.WindowCursorShape.pointer) or { expect_opt_in_error(err) }
	app.begin_window_move(id) or { expect_opt_in_error(err) }
	app.begin_window_resize(id, gg.WindowResizeEdge.bottom_right) or { expect_opt_in_error(err) }
	app.window_info(id) or { expect_opt_in_error(err) }
	app.window_ids() or { expect_opt_in_error(err) }
	app.window_infos() or { expect_opt_in_error(err) }
	app.drain_events() or { expect_opt_in_error(err) }
	app.drain_input_events() or { expect_opt_in_error(err) }
	app.poll_events() or { expect_opt_in_error(err) }
	app.drain_pending(1) or { expect_opt_in_error(err) }
	app.run(event_fn: fn (_ gg.WindowEvent, mut _ gg.App) ! {}) or { expect_opt_in_error(err) }
	app.run(input_fn: fn (_ gg.WindowInputEvent, mut _ gg.App) ! {}) or { expect_opt_in_error(err) }
	app.stop() or { expect_opt_in_error(err) }
}
"
	os.write_file(source_path, source) or { panic(err) }
	defer {
		os.rm(source_path) or {}
		os.rm(bin_path) or {}
	}

	check_legacy_targets(source_path, unique, bin_path, ['-subsystem', 'console'])
	if legacy_host_gg_headers_available {
		run_result := os.exec([bin_path])
		assert run_result.exit_code == 0, 'disabled gg multiwindow API smoke failed at runtime
command: ${bin_path}
exit_code: ${run_result.exit_code}
output:
${run_result.output}'
		assert run_result.output.contains('compile with `-d gg_multiwindow`'), run_result.output
	}
}

fn test_legacy_generated_code_filter_preserves_non_line_worktree_paths() {
	worktree_dir := os.dir(os.dir(@DIR))
	generated := '#line 1 "${worktree_dir}/vlib/x/multiwindow/app.v"
#include "${worktree_dir}/vlib/builtin/gc_debugger_linux.h"
#include "${worktree_dir}/vlib/x/multiwindow/wayland_backend.c.v"
'
	filtered := legacy_generated_code_without_path_metadata(generated)

	assert !filtered.contains('#line ')
	assert !filtered.contains(worktree_dir)
	assert filtered.contains('#include "<worktree>/vlib/builtin/gc_debugger_linux.h"')
	assert filtered.contains('vlib/x/multiwindow/wayland_backend.c.v')
}

// Each target reads the same fixture and writes a separate output. Join all
// compilers before checking results so a failure cannot race fixture cleanup.
fn check_legacy_targets(source_path string, unique string, bin_path string, extra_flags []string) {
	path := os.dir(@DIR) + '|@vlib|@vmodules'
	mut targets := {
		'windows_tcc': ['-os', 'windows', '-cc', 'tcc']
		'darwin':      ['-os', 'macos', '-cc', 'clang']
	}
	host_flags := os.split_args(legacy_child_host_v_flags()) or { panic(err) }
	if !legacy_host_gg_headers_available {
		legacy_skip_host_gg_import_probe(if bin_path == '' {
			'${unique}_host'
		} else {
			'${unique}_host_smoke'
		})
	} else if bin_path == '' {
		targets['host'] = host_flags
	}
	mut jobs := []thread os.Result{}
	mut outputs := []string{}
	defer {
		for output in outputs {
			os.rm(output) or {}
		}
	}
	for target, flags in targets {
		output := os.join_path(os.temp_dir(), '${unique}_${target}.c')
		outputs << output
		jobs << spawn os.exec([@VEXE, ...flags, '-b', 'c', '-path', path, '-o', output, source_path])
	}
	if legacy_host_gg_headers_available && bin_path != '' {
		args := [@VEXE, ...host_flags, ...extra_flags, '-keepc', '-path', path, '-o', bin_path,
			source_path]
		result := os.exec(args)
		results := jobs.wait()
		check_legacy_host_markers(bin_path, args, result)
		check_legacy_outputs(outputs, results)
	} else {
		check_legacy_outputs(outputs, jobs.wait())
	}
}

fn check_legacy_outputs(outputs []string, results []os.Result) {
	for i, result in results {
		assert result.exit_code == 0, 'legacy gg import C generation failed for ${outputs[i]}: ${result.output}'
		assert_legacy_c_has_no_multiwindow_markers(outputs[i], os.file_name(outputs[i]))
	}
}

fn check_legacy_host_markers(bin_path string, args []string, result os.Result) {
	// Each binary name includes the PID and timestamp. A compiler retry can leave multiple files.
	tmp := os.vtmp_dir()
	prefix := os.file_name(bin_path) + '.'
	kept := (os.ls(tmp) or { panic(err) }).filter(it.starts_with(prefix) && it.ends_with('.tmp.c'))
	defer {
		for name in kept {
			os.rm(os.join_path(tmp, name)) or {}
		}
	}
	assert result.exit_code == 0, 'legacy gg host compile failed: ${args}
${result.output}'
	assert kept.len > 0, 'no retained C for ${bin_path} in ${tmp}'
	for name in kept {
		assert_legacy_c_has_no_multiwindow_markers(os.join_path(tmp, name), name)
	}
}

fn assert_legacy_c_has_no_multiwindow_markers(c_path string, label string) {
	// Removing line directives and masking paths cannot introduce a forbidden marker.
	generated := os.read_file(c_path) or { panic(err) }
	for forbidden in legacy_multiwindow_forbidden_markers() {
		assert !generated.contains(forbidden) || !legacy_generated_code_without_path_metadata(generated).contains(forbidden), '${label} legacy gg import leaked `${forbidden}` into generated C'
	}
}

fn legacy_generated_code_without_path_metadata(generated string) string {
	worktree_dir := os.dir(os.dir(@DIR))
	worktree_dir_slashes := worktree_dir.replace('\\', '/')
	mut lines := []string{cap: generated.len / 80}
	for line in generated.split_into_lines() {
		if line.starts_with('#line ') {
			continue
		}
		mut cleaned := line.replace(worktree_dir, '<worktree>')
		if worktree_dir_slashes != worktree_dir {
			cleaned = cleaned.replace(worktree_dir_slashes, '<worktree>')
		}
		lines << cleaned
	}
	return lines.join('\n')
}

fn legacy_child_host_v_flags() string {
	mut flags := ''
	$if gcc {
		flags += ' -cc gcc'
	}
	$if msvc {
		flags += ' -cc msvc'
	}
	return flags
}

fn check_legacy_host_gg_headers() bool {
	$if linux {
		source_path := os.join_path(os.temp_dir(), 'gg_legacy_headers_${os.getpid()}.c')
		os.write_file(source_path, '#include <X11/Xlib.h>
#include <X11/extensions/Xrandr.h>
#include <X11/extensions/XInput2.h>
#include <X11/Xcursor/Xcursor.h>
#include <GL/gl.h>
') or { return false }
		defer { os.rm(source_path) or {} }
		cc := if os.getenv('CC') == '' { 'cc' } else { os.getenv('CC') }
		result := os.exec([cc, '-fsyntax-only', source_path])
		return result.exit_code == 0
	} $else {
		return true
	}
}

fn legacy_skip_host_gg_import_probe(label string) {
	eprintln('skip ${label}: legacy gg host import requires host X11/GL headers')
}

fn legacy_multiwindow_forbidden_markers() []string {
	return [
		'x.multiwindow',
		'vlib/x/multiwindow',
		'multiwindow__App',
		'multiwindow__Backend',
		'multiwindow__InputEvent',
		'multiwindow__InputEventKind',
		'multiwindow__QueuedEvent',
		'X11Backend',
		'WaylandBackend',
		'AppKitBackend',
		'Win32Backend',
		'v_multiwindow_',
		'win32_backend_helpers.h',
		'win32_d3d11_backend_helpers.h',
		'x11_backend.c.v',
		'wayland_backend.c.v',
		'appkit_backend.c.v',
		'win32_backend.c.v',
	]
}
