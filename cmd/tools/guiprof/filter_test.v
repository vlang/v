module main

import gg
import v.profiler

fn test_allocation_filters_apply_to_navigation_and_frame_clicks() {
	mut app := App{
		gg:            &gg.Context{ width: 280 }
		cached_frames: [profiler.FrameData{ frame_num: 201 }, profiler.FrameData{ frame_num: 202 }]
		cached_allocs: [
			profiler.AllocRecord{ frame: 201, freed: true },
			profiler.AllocRecord{ frame: 201, size: 32 },
			profiler.AllocRecord{ frame: 202, freed: true, size: 1024 },
			profiler.AllocRecord{ frame: 201, size: 2048 },
		]
	}
	down := &gg.Event{ key_code: .down }
	handle_key_down(down, mut app)
	assert app.selected_alloc == 0
	handle_key_down(&gg.Event{ key_code: .f }, mut app)
	assert app.selected_alloc == -1
	handle_histogram_click(90, 100, mut app)
	assert app.selected_alloc == 1
	handle_key_down(down, mut app)
	assert app.selected_alloc == 3
	handle_key_down(&gg.Event{ key_code: .up }, mut app)
	assert app.selected_alloc == 1
	handle_histogram_click(190, 100, mut app)
	assert app.selected_alloc == -1
	handle_controls_click(230, 350, mut app)
	handle_key_down(down, mut app)
	assert app.selected_alloc == 2
	handle_controls_click(300, 350, mut app)
	assert app.selected_alloc == 2
	assert app.get_filtered_allocs().len == 1
	handle_key_down(down, mut app)
	assert app.selected_alloc == 2
	handle_key_down(&gg.Event{ key_code: .left }, mut app)
	assert app.selected_alloc == -1
	handle_key_down(down, mut app)
	assert app.selected_alloc == 0
}

fn test_live_allocation_stops_matching_leaks_when_freed() {
	mut app := App{
		filter_mode:    .new_not_freed
		selected_alloc: 0
		cached_allocs:  [profiler.AllocRecord{ size: 32 }]
	}
	assert app.selection_visible()
	app.cached_allocs[0].freed = true
	assert !app.selection_visible()
	handle_key_down(&gg.Event{ key_code: .down }, mut app)
	assert app.selected_alloc == -1
}
