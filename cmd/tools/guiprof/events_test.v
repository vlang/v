// vtest build: !musl? && !self_ubuntu_musl_ci? && !freebsd && !openbsd // gg needs X11/GL headers
module main

import gg
import v.profiler

fn test_clicking_frame_with_only_frees_clears_selected_allocation() {
	mut app := App{
		gg:            &gg.Context{
			width: 280
		}
		cached_frames: [
			profiler.FrameData{ frame_num: 0, new_allocs: [0] },
			profiler.FrameData{ frame_num: 1, freed_idxs: [0] },
		]
		cached_allocs: [profiler.AllocRecord{ frame: 0, freed: true, free_frame: 1 }]
	}
	handle_histogram_click(90, 100, mut app)
	assert app.selected_frame == 0
	assert app.selected_alloc == 0
	handle_histogram_click(190, 100, mut app)
	assert app.selected_frame == 1
	assert app.selected_alloc == -1
}

fn test_timeline_click_matches_snapshot_frame_number() {
	mut app := App{
		gg:            &gg.Context{
			width: 280
		}
		cached_frames: [profiler.FrameData{ frame_num: 201 }, profiler.FrameData{ frame_num: 202 }]
		cached_allocs: [profiler.AllocRecord{ frame: 0 }, profiler.AllocRecord{ frame: 201 }]
	}
	handle_timeline_click(90, 280, mut app)
	assert app.selected_frame == 0
	assert app.selected_alloc == 1
}
