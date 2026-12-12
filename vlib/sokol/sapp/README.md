## Description

`sokol.sapp` binds [sokol_app](https://github.com/floooh/sokol), the
window, input and application shell used by sokol programs. It covers the
event loop (`run`, `quit`, `cancel_quit`, `consume_event`), window state
(`width`, `height`, `dpi_scale`, `is_fullscreen`, `high_dpi`, `frame_count`,
`frame_duration`), mouse and clipboard helpers (`lock_mouse`, `mouse_locked`,
`get_clipboard_string`), dropped files (`get_num_dropped_files`,
`get_dropped_file_path`), and `create_desc()` / `create_default_pass()` /
`glue_environment()` / `glue_swapchain()` to bootstrap `sokol.gfx`.
Platform handles are exposed as `macos_get_window()`, `ios_get_window()` and
`android_get_native_activity()`.

```v
import sokol.sapp

fn main() {
	println('${sapp.width()}x${sapp.height()} @ ${sapp.dpi_scale()} dpi')
}
```
