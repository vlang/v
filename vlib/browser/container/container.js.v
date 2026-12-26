module container

import browser.fs
import browser.internal.jsvalue as _

// container_create starts the main-thread controller for a WASI container
// worker. `worker_url` points at container_worker.js and `wasm_url` at the
// WASI module.
pub fn container_create(worker_url string, wasm_url string) JS.Any {
	JS.eval('globalThis.__vbrowser_container_create = (w, m) => globalThis.VBrowserContainer.createContainer(w, m)')
	return JS.__vbrowser_container_create(worker_url, wasm_url)
}

// container_start launches the guest. The three strings are JSON:
// an array of args, an array of "K=V" env entries, and an object of files.
pub fn container_start(handle JS.Any, args_json string, env_json string, files_json string) {
	JS.eval('globalThis.__vbrowser_container_start = (h, a, e, f) => h.start(a ? JSON.parse(a) : [], e ? JSON.parse(e) : [], f ? JSON.parse(f) : {})')
	JS.__vbrowser_container_start(handle, args_json, env_json, files_json)
}

// container_start_rootfs launches the guest with files from an extracted OCI
// rootfs. The two strings are JSON arrays of args and "K=V" env entries.
pub fn container_start_rootfs(handle JS.Any, args_json string, env_json string, vfs &fs.MemoryFileSystem) {
	container_start(handle, args_json, env_json, rootfs_files_json(vfs))
}

// container_write sends text to the guest's standard input.
pub fn container_write(handle JS.Any, text string) {
	JS.eval('globalThis.__vbrowser_container_write = (h, t) => h.write(t)')
	JS.__vbrowser_container_write(handle, text)
}

// container_on_stdout registers a standard-output callback.
pub fn container_on_stdout(handle JS.Any, cb fn (string)) {
	JS.eval('globalThis.__vbrowser_container_on_stdout = (h, cb) => h.on("stdout", cb)')
	JS.__vbrowser_container_on_stdout(handle, cb)
}

// container_on_stderr registers a standard-error callback.
pub fn container_on_stderr(handle JS.Any, cb fn (string)) {
	JS.eval('globalThis.__vbrowser_container_on_stderr = (h, cb) => h.on("stderr", cb)')
	JS.__vbrowser_container_on_stderr(handle, cb)
}

// container_on_exit registers an exit-code callback.
pub fn container_on_exit(handle JS.Any, cb fn (int)) {
	JS.eval('globalThis.__vbrowser_container_on_exit = (h, cb) => h.on("exit", cb)')
	JS.__vbrowser_container_on_exit(handle, cb)
}

// container_on_error registers a runtime-error callback.
pub fn container_on_error(handle JS.Any, cb fn (string)) {
	JS.eval('globalThis.__vbrowser_container_on_error = (h, cb) => h.on("error", cb)')
	JS.__vbrowser_container_on_error(handle, cb)
}

// container_stop terminates the worker.
pub fn container_stop(handle JS.Any) {
	JS.eval('globalThis.__vbrowser_container_stop = (h) => h.stop()')
	JS.__vbrowser_container_stop(handle)
}
