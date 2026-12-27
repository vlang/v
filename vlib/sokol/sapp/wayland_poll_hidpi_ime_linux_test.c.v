// vtest build: linux && sokol_wayland?
module sapp

struct WaylandImeCapture {
mut:
	events []WaylandCapturedImeEvent
}

struct WaylandCapturedImeEvent {
	typ        EventType
	ime_kind   int
	ime_text   string
	ime_cursor int
	ime_length int
}

fn wayland_test_event_cb(e &Event, user_data voidptr) {
	mut capture := unsafe { &WaylandImeCapture(user_data) }
	capture.events << WaylandCapturedImeEvent{
		typ:        e.@type
		ime_kind:   e.ime_kind
		ime_text:   if e.ime_text != unsafe { nil } {
			unsafe { cstring_to_vstring(e.ime_text) }
		} else {
			''
		}
		ime_cursor: e.ime_cursor
		ime_length: e.ime_length
	}
}

fn test_wayland_hidpi_scale_and_pointer_coordinates() {
	mut saved := g_sapp_state
	defer {
		g_sapp_state = saved
	}

	g_sapp_state = SappState{}
	g_sapp_state.desc.high_dpi = true
	g_sapp_state.wl.width = 800
	g_sapp_state.wl.height = 600
	g_sapp_state.wl.scale_numerator = 180 // 1.5x

	wl_recompute_scale(false)
	assert g_sapp_state.wl.scale == f32(1.5)
	assert g_sapp_state.dpi_scale == f32(1.5)
	assert g_sapp_state.wl.fb_width == 1200
	assert g_sapp_state.wl.fb_height == 900
	assert g_sapp_state.framebuffer_width == 1200
	assert g_sapp_state.framebuffer_height == 900

	// Viewport pointer scaling converts logical surface coordinates to framebuffer space.
	g_sapp_state.wl.viewport = unsafe { &C.wp_viewport(voidptr(1)) }
	assert wl_scale_pointer_coord(100.0) == f32(150.0)
	assert wl_scale_pointer_coord(200.0) == f32(300.0)
	g_sapp_state.wl.viewport = unsafe { nil }

	// Odd logical sizes round to nearest framebuffer integer cleanly.
	g_sapp_state.wl.width = 801
	g_sapp_state.wl.height = 601
	g_sapp_state.wl.scale_numerator = 150 // 1.25x
	wl_recompute_scale(false)
	assert g_sapp_state.dpi_scale == f32(1.25)
	assert g_sapp_state.wl.fb_width == 1001
	assert g_sapp_state.wl.fb_height == 751

	// Integer wl_output scale fallback when wp_fractional_scale_v1 is absent.
	g_sapp_state.wl.viewport = unsafe { nil }
	g_sapp_state.wl.scale_numerator = 0
	g_sapp_state.wl.output_scale = 2
	g_sapp_state.wl.width = 800
	g_sapp_state.wl.height = 600
	wl_recompute_scale(false)
	assert g_sapp_state.wl.scale == f32(2.0)
	assert g_sapp_state.dpi_scale == f32(2.0)
	assert g_sapp_state.wl.fb_width == 1600
	assert g_sapp_state.wl.fb_height == 1200

	wl_pointer_handle_enter(unsafe { nil }, unsafe { &C.wl_pointer(nil) }, 1,
		unsafe { &C.wl_surface(nil) }, i32(100 << 8), i32(200 << 8))
	assert g_sapp_state.mouse.x == f32(200.0)
	assert g_sapp_state.mouse.y == f32(400.0)

	wl_pointer_handle_motion(unsafe { nil }, unsafe { &C.wl_pointer(nil) }, 2, i32(40 << 8),
		i32(50 << 8))
	assert g_sapp_state.mouse.x == f32(80.0)
	assert g_sapp_state.mouse.y == f32(100.0)

	// Disabling high_dpi keeps scale locked to 1.0.
	g_sapp_state.desc.high_dpi = false
	g_sapp_state.wl.scale_numerator = 240
	wl_recompute_scale(false)
	assert g_sapp_state.wl.scale == f32(1.0)
	assert g_sapp_state.dpi_scale == f32(1.0)
	assert g_sapp_state.wl.fb_width == 800
	assert g_sapp_state.wl.fb_height == 600
}

fn test_wayland_wakeup_pipe_signals_and_drains() {
	mut saved := g_sapp_state
	defer {
		wl_close_wakeup_pipe()
		g_sapp_state = saved
	}

	g_sapp_state = SappState{}
	wl_init_wakeup_pipe()
	assert g_sapp_state.wl.wakeup_fd[0] >= 0
	assert g_sapp_state.wl.wakeup_fd[1] >= 0
	assert g_sapp_state.wl.wakeup_fd[0] != g_sapp_state.wl.wakeup_fd[1]

	wl_wake()

	mut pfd := C.pollfd{
		fd:     g_sapp_state.wl.wakeup_fd[0]
		events: i16(C.POLLIN)
	}
	assert C.poll(&pfd, 1, 100) == 1
	assert (pfd.revents & i16(C.POLLIN)) != 0

	mut drain_buf := [64]u8{}
	assert C.read(g_sapp_state.wl.wakeup_fd[0], &drain_buf[0], uint(drain_buf.len)) == 1
	assert drain_buf[0] == 1
	assert C.poll(&pfd, 1, 0) == 0

	wl_close_wakeup_pipe()
	assert g_sapp_state.wl.wakeup_fd[0] == -1
	assert g_sapp_state.wl.wakeup_fd[1] == -1
}

fn test_wayland_text_input_ime_preedit_commit_clear_and_cursor_rect() {
	mut saved := g_sapp_state
	mut capture := WaylandImeCapture{}
	defer {
		wl_ime_clear_pending()
		g_sapp_state = saved
	}

	g_sapp_state = SappState{}
	g_sapp_state.desc.event_userdata_cb = wayland_test_event_cb
	g_sapp_state.desc.user_data = voidptr(&capture)

	wl_set_ime_cursor_rect(120.5, 240.5, 2.0, 20.0)
	assert g_sapp_state.wl.ime_has_cursor_rect
	assert g_sapp_state.wl.ime_cursor_x == 120
	assert g_sapp_state.wl.ime_cursor_y == 240
	assert g_sapp_state.wl.ime_cursor_w == 2
	assert g_sapp_state.wl.ime_cursor_h == 20

	ti := unsafe { &C.zwp_text_input_v3(nil) }
	wl_text_input_handle_preedit_string(unsafe { nil }, ti, c'nihao', 2, 5)
	wl_text_input_handle_done(unsafe { nil }, ti, 0)

	wl_text_input_handle_commit_string(unsafe { nil }, ti, c'你好')
	wl_text_input_handle_done(unsafe { nil }, ti, 0)

	wl_text_input_handle_preedit_string(unsafe { nil }, ti, c'abc', 0, 1)
	wl_text_input_handle_done(unsafe { nil }, ti, 0)
	wl_text_input_handle_preedit_string(unsafe { nil }, ti, c'', 0, 0)
	wl_text_input_handle_done(unsafe { nil }, ti, 0)

	assert capture.events.len == 5
	assert capture.events[0] == WaylandCapturedImeEvent{
		typ:        .ime
		ime_kind:   wl_ime_kind_preedit
		ime_text:   'nihao'
		ime_cursor: 2
		ime_length: 3
	}
	assert capture.events[1] == WaylandCapturedImeEvent{
		typ:        .ime
		ime_kind:   wl_ime_kind_clear
		ime_text:   ''
		ime_cursor: 0
		ime_length: 0
	}
	assert capture.events[2] == WaylandCapturedImeEvent{
		typ:        .ime
		ime_kind:   wl_ime_kind_commit
		ime_text:   '你好'
		ime_cursor: 0
		ime_length: 6
	}
	assert capture.events[3] == WaylandCapturedImeEvent{
		typ:        .ime
		ime_kind:   wl_ime_kind_preedit
		ime_text:   'abc'
		ime_cursor: 0
		ime_length: 1
	}
	assert capture.events[4] == WaylandCapturedImeEvent{
		typ:        .ime
		ime_kind:   wl_ime_kind_clear
		ime_text:   ''
		ime_cursor: 0
		ime_length: 0
	}

	wl_set_ime_cursor_rect(0, 0, 0, 0)
	assert !g_sapp_state.wl.ime_has_cursor_rect
}
