module worker

import browser.internal.jsvalue as _

fn install_worker_helpers() {
	JS.eval('globalThis.__vbrowser_worker_spawn = (url, kind, name) => new Worker(url, { type: kind, name: name });')
	JS.eval('globalThis.__vbrowser_worker_post = (w, message) => w.postMessage(message);')
	JS.eval('globalThis.__vbrowser_worker_on_message = (w, cb) => { w.onmessage = (event) => cb(String(event.data)); };')
	JS.eval('globalThis.__vbrowser_worker_on_error = (w, cb) => { w.onerror = (event) => cb(String(event.message)); };')
	JS.eval('globalThis.__vbrowser_worker_terminate = (w) => w.terminate();')
}

// worker_spawn starts a worker and returns its JS handle. `kind` is
// "module" or "classic"; use worker_js_type to map the enum.
pub fn worker_spawn(url string, kind string, name string) JS.Any {
	install_worker_helpers()
	return JS.__vbrowser_worker_spawn(url, kind, name)
}

// worker_post sends a structured-cloneable value to the worker.
pub fn worker_post(handle JS.Any, message JS.Any) {
	install_worker_helpers()
	JS.__vbrowser_worker_post(handle, message)
}

// worker_on_message installs a text callback for messages from the worker.
pub fn worker_on_message(handle JS.Any, cb fn (string)) {
	install_worker_helpers()
	JS.__vbrowser_worker_on_message(handle, cb)
}

// worker_on_error installs a text callback for worker errors.
pub fn worker_on_error(handle JS.Any, cb fn (string)) {
	install_worker_helpers()
	JS.__vbrowser_worker_on_error(handle, cb)
}

// worker_terminate stops the worker immediately.
pub fn worker_terminate(handle JS.Any) {
	install_worker_helpers()
	JS.__vbrowser_worker_terminate(handle)
}
