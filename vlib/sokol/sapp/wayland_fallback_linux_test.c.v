// vtest build: linux
module sapp

import os
import time

fn C.XGetClassHint(display &C.Display, window Window, class_hints_return &C.XClassHint) int
fn C.eglQueryContext(dpy voidptr, ctx voidptr, attribute int, value &int) u32
fn C.eglGetConfigs(dpy voidptr, configs &voidptr, config_size int, num_config &int) u32
fn C.eglGetConfigAttrib(dpy voidptr, config voidptr, attribute int, value &int) u32
fn C.sapp_set_present_on_demand(enabled bool) bool
fn C.sapp_request_present()
fn C.sapp_set_frame_deadline_cb(cb fn () f64)
fn C.sapp_wake()

struct RuntimeProbeState {
mut:
	frames         int
	wayland_active bool
	x11_disp       voidptr
	x11_win        voidptr
	egl_disp       voidptr
	egl_ctx        voidptr
	wm_res_name    string
	wm_res_class   string
	egl_alpha_bits int
}

fn query_active_egl_alpha_bits(egl_disp voidptr, egl_ctx voidptr) int {
	if egl_disp == unsafe { nil } || egl_ctx == unsafe { nil } {
		return -1
	}
	mut cfg_id := 0
	// EGL_CONFIG_ID = 0x3028
	if C.eglQueryContext(egl_disp, egl_ctx, 0x3028, &cfg_id) == 0 {
		return -1
	}
	mut cfgs := []voidptr{len: 256, init: unsafe { nil }}
	mut num_cfg := 0
	if C.eglGetConfigs(egl_disp, &cfgs[0], cfgs.len, &num_cfg) == 0 || num_cfg <= 0 {
		return -1
	}
	for i in 0 .. num_cfg {
		mut id := -1
		if C.eglGetConfigAttrib(egl_disp, cfgs[i], 0x3028, &id) != 0 && id == cfg_id {
			mut alpha_bits := -1
			// EGL_ALPHA_SIZE = 0x3021
			if C.eglGetConfigAttrib(egl_disp, cfgs[i], 0x3021, &alpha_bits) != 0 {
				return alpha_bits
			}
		}
	}
	return -1
}

fn probe_init_cb(user_data voidptr) {
	mut st := unsafe { &RuntimeProbeState(user_data) }
	st.wayland_active = is_wayland_active()
	st.x11_disp = x11_get_display()
	st.x11_win = x11_get_window()
	st.egl_disp = C.sapp_egl_get_display()
	st.egl_ctx = C.sapp_egl_get_context()
	st.egl_alpha_bits = query_active_egl_alpha_bits(st.egl_disp, st.egl_ctx)
	if !st.wayland_active && st.x11_disp != unsafe { nil } && st.x11_win != unsafe { nil } {
		mut hint := C.XClassHint{}
		if C.XGetClassHint(&C.Display(st.x11_disp), Window(st.x11_win), &hint) != 0 {
			if hint.res_name != unsafe { nil } {
				st.wm_res_name = unsafe { cstring_to_vstring(hint.res_name) }
				C.XFree(hint.res_name)
			}
			if hint.res_class != unsafe { nil } {
				st.wm_res_class = unsafe { cstring_to_vstring(hint.res_class) }
				C.XFree(hint.res_class)
			}
		}
	}
	set_window_title('Wayland Fallback Test')
	set_resizable(false)
	set_resizable(true)
}

fn probe_frame_cb(user_data voidptr) {
	mut st := unsafe { &RuntimeProbeState(user_data) }
	st.frames++
	if st.frames >= 2 {
		quit()
	}
}

fn test_resolve_app_id_priority_and_fallbacks() {
	saved_app_id := os.getenv('SAPP_APP_ID')
	defer {
		if saved_app_id == '' {
			os.unsetenv('SAPP_APP_ID')
		} else {
			os.setenv('SAPP_APP_ID', saved_app_id, true)
		}
		set_app_id('')
	}

	// 1. Desc.app_id takes highest priority
	os.setenv('SAPP_APP_ID', 'env.app.id', true)
	set_app_id('pending.app.id')
	mut desc := Desc{
		window_title: c'Title Fallback'
		app_id:       c'desc.app.id'
	}
	sapp_init_state(&desc)
	assert unsafe { cstring_to_vstring(sapp_resolve_app_id()) } == 'desc.app.id'
	sapp_discard_state()

	// 2. Pending set_app_id takes priority over SAPP_APP_ID and window_title
	desc = Desc{
		window_title: c'Title Fallback'
	}
	sapp_init_state(&desc)
	assert unsafe { cstring_to_vstring(sapp_resolve_app_id()) } == 'pending.app.id'
	sapp_discard_state()

	// 3. SAPP_APP_ID environment variable takes priority over window_title
	set_app_id('')
	sapp_init_state(&desc)
	assert unsafe { cstring_to_vstring(sapp_resolve_app_id()) } == 'env.app.id'
	sapp_discard_state()

	// 4. window_title fallback when app_id and SAPP_APP_ID are empty
	os.unsetenv('SAPP_APP_ID')
	sapp_init_state(&desc)
	assert unsafe { cstring_to_vstring(sapp_resolve_app_id()) } == 'Title Fallback'
	sapp_discard_state()
}

fn test_wayland_env_disabled_detection() {
	saved_wl := os.getenv('WAYLAND_DISPLAY')
	defer {
		if saved_wl == '' {
			os.unsetenv('WAYLAND_DISPLAY')
		} else {
			os.setenv('WAYLAND_DISPLAY', saved_wl, true)
		}
	}

	os.setenv('WAYLAND_DISPLAY', '', true)
	assert sapp_wayland_env_disabled()

	os.setenv('WAYLAND_DISPLAY', 'wayland-1', true)
	assert !sapp_wayland_env_disabled()

	os.unsetenv('WAYLAND_DISPLAY')
	assert !sapp_wayland_env_disabled()
}

fn test_egl_alpha_size_matches_desc_alpha() {
	assert sapp_egl_alpha_size(true) == EGLint(8)
	assert sapp_egl_alpha_size(false) == EGLint(0)
}

fn test_is_wayland_active_is_false_before_run() {
	assert !is_wayland_active()
}

@[noalloc]
fn zero_buffer_noalloc(ptr voidptr, size int) {
	unsafe {
		vmemset(ptr, 0, size)
	}
}

fn test_noalloc_vmemset_compatible_with_sokol_sapp() {
	mut buf := [16]u8{init: u8(0x5a)}
	zero_buffer_noalloc(&buf[0], buf.len)
	for b in buf {
		assert b == 0
	}
}

fn test_sokol_wayland_x11_fallback_and_wayland_runtime() {
	$if !sokol_wayland ? {
		return
	}
	saved_wl := os.getenv('WAYLAND_DISPLAY')
	defer {
		if saved_wl == '' {
			os.unsetenv('WAYLAND_DISPLAY')
		} else {
			os.setenv('WAYLAND_DISPLAY', saved_wl, true)
		}
	}

	// Test X11 fallback when WAYLAND_DISPLAY is empty and DISPLAY is present
	if os.getenv('DISPLAY') != '' {
		os.setenv('WAYLAND_DISPLAY', '', true)
		mut x11_state := RuntimeProbeState{}
		mut x11_desc := Desc{
			user_data:         &x11_state
			init_userdata_cb:  probe_init_cb
			frame_userdata_cb: probe_frame_cb
			width:             160
			height:            120
			alpha:             true
			high_dpi:          true
			window_title:      c'X11 Fallback'
			app_id:            c'org.vlang.sapp.x11fallback'
		}
		run(&x11_desc)
		assert !x11_state.wayland_active
		assert x11_state.x11_disp != unsafe { nil }
		assert x11_state.x11_win != unsafe { nil }
		assert x11_state.egl_disp != unsafe { nil }
		assert x11_state.egl_ctx != unsafe { nil }
		assert x11_state.egl_alpha_bits == 8
		assert x11_state.wm_res_name == 'org.vlang.sapp.x11fallback'
		assert x11_state.wm_res_class == 'org.vlang.sapp.x11fallback'
		assert x11_state.frames >= 2
	}

	// Test native Wayland path when WAYLAND_DISPLAY is available
	if saved_wl != '' {
		os.setenv('WAYLAND_DISPLAY', saved_wl, true)
		mut wl_state := RuntimeProbeState{}
		mut wl_desc := Desc{
			user_data:         &wl_state
			init_userdata_cb:  probe_init_cb
			frame_userdata_cb: probe_frame_cb
			width:             160
			height:            120
			alpha:             true
			high_dpi:          true
			window_title:      c'Wayland Native'
			app_id:            c'org.vlang.sapp.wayland'
		}
		run(&wl_desc)
		assert wl_state.wayland_active
		assert wl_state.x11_disp == unsafe { nil }
		assert wl_state.x11_win == unsafe { nil }
		assert wl_state.egl_disp != unsafe { nil }
		assert wl_state.egl_ctx != unsafe { nil }
		assert wl_state.egl_alpha_bits == 8
		assert wl_state.frames >= 2
	}
}

fn test_headless_no_display_exits_cleanly_without_segfault() {
	saved_wl := os.getenv('WAYLAND_DISPLAY')
	saved_x11 := os.getenv('DISPLAY')
	defer {
		if saved_wl == '' {
			os.unsetenv('WAYLAND_DISPLAY')
		} else {
			os.setenv('WAYLAND_DISPLAY', saved_wl, true)
		}
		if saved_x11 == '' {
			os.unsetenv('DISPLAY')
		} else {
			os.setenv('DISPLAY', saved_x11, true)
		}
	}
	os.unsetenv('WAYLAND_DISPLAY')
	os.unsetenv('DISPLAY')
	mut state := RuntimeProbeState{}
	mut desc := Desc{
		user_data:         &state
		init_userdata_cb:  probe_init_cb
		frame_userdata_cb: probe_frame_cb
		width:             120
		height:            90
		window_title:      c'Headless Probe'
	}
	run(&desc)
	assert !isvalid()
	assert state.frames == 0
}

fn idle_test_deadline_cb() f64 {
	return -1.0
}

fn idle_test_wake_worker(ch chan bool) {
	time.sleep(60 * time.millisecond)
	ch <- true
	C.sapp_wake()
}

struct IdleProbeState {
mut:
	frames         int
	present_ok     bool
	wayland_active bool
	woke           bool
	wake_ch        chan bool = chan bool{cap: 1}
}

fn idle_test_init_cb(user_data voidptr) {
	mut st := unsafe { &IdleProbeState(user_data) }
	st.wayland_active = is_wayland_active()
	st.present_ok = C.sapp_set_present_on_demand(true)
	C.sapp_set_frame_deadline_cb(idle_test_deadline_cb)
	C.sapp_request_present()
	spawn idle_test_wake_worker(st.wake_ch)
}

fn idle_test_frame_cb(user_data voidptr) {
	mut st := unsafe { &IdleProbeState(user_data) }
	st.frames++
	if st.frames == 1 {
		C.sapp_request_present()
		return
	}
	mut ready := false
	if st.wake_ch.try_pop(mut ready) == .success && ready {
		st.woke = true
		quit()
	}
}

fn test_wayland_present_on_demand_and_wake() {
	$if !sokol_wayland ? {
		return
	}
	if os.getenv('WAYLAND_DISPLAY') == '' {
		return
	}
	mut st := IdleProbeState{}
	mut desc := Desc{
		user_data:         &st
		init_userdata_cb:  idle_test_init_cb
		frame_userdata_cb: idle_test_frame_cb
		width:             120
		height:            90
		alpha:             true
		window_title:      c'Wayland Idle Probe'
		app_id:            c'org.vlang.sapp.wayland.idle'
	}
	run(&desc)
	assert st.wayland_active
	assert st.present_ok
	assert st.woke
	assert st.frames >= 2 && st.frames <= 4, 'expected idle sleep without spin, got ${st.frames} frames'
}
