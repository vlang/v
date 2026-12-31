module fs

import browser.internal.jsvalue as _

// opfs_supported reports whether the browser exposes the Origin Private File
// System.
pub fn opfs_supported() bool {
	return bool(JS.eval('!!(navigator.storage && navigator.storage.getDirectory)'))
}

fn install_opfs_helpers() {
	JS.eval('globalThis.__vbrowser_opfs_read = async (path) => { let d = await navigator.storage.getDirectory(); const p = String(path).split("/").filter(Boolean); const n = p.pop(); for (const x of p) d = await d.getDirectoryHandle(x); const f = await d.getFileHandle(n); return await (await f.getFile()).text(); };')
	JS.eval('globalThis.__vbrowser_opfs_write = async (path, text) => { let d = await navigator.storage.getDirectory(); const p = String(path).split("/").filter(Boolean); const n = p.pop(); for (const x of p) d = await d.getDirectoryHandle(x, { create: true }); const f = await d.getFileHandle(n, { create: true }); const w = await f.createWritable(); await w.write(text); await w.close(); };')
	JS.eval('globalThis.__vbrowser_opfs_exists = async (path) => { try { let d = await navigator.storage.getDirectory(); const p = String(path).split("/").filter(Boolean); const n = p.pop(); for (const x of p) d = await d.getDirectoryHandle(x); await d.getFileHandle(n); return true; } catch (e) { return false; } };')
	JS.eval('globalThis.__vbrowser_opfs_remove = async (path) => { let d = await navigator.storage.getDirectory(); const p = String(path).split("/").filter(Boolean); const n = p.pop(); for (const x of p) d = await d.getDirectoryHandle(x); await d.removeEntry(n); };')
	JS.eval('globalThis.__vbrowser_opfs_list = async (path) => { let d = await navigator.storage.getDirectory(); const p = String(path).split("/").filter(Boolean); for (const x of p) d = await d.getDirectoryHandle(x); const out = []; for await (const [name] of d) out.push(name); return out; };')
	JS.eval('globalThis.__vbrowser_then_text = (p, cb) => { p.then((v) => cb(String(v))); };')
	JS.eval('globalThis.__vbrowser_then_bool = (p, cb) => { p.then((v) => cb(!!v)); };')
	JS.eval('globalThis.__vbrowser_then_done = (p, cb) => { p.then(() => cb()); };')
}

// opfs_read_text returns a promise resolving to the file text.
pub fn opfs_read_text(path string) JS.Any {
	install_opfs_helpers()
	return JS.__vbrowser_opfs_read(path)
}

// opfs_write_text returns a promise that resolves after the file is written.
pub fn opfs_write_text(path string, text string) JS.Any {
	install_opfs_helpers()
	return JS.__vbrowser_opfs_write(path, text)
}

// opfs_exists returns a promise resolving to a boolean.
pub fn opfs_exists(path string) JS.Any {
	install_opfs_helpers()
	return JS.__vbrowser_opfs_exists(path)
}

// opfs_remove returns a promise that resolves after the file is removed.
pub fn opfs_remove(path string) JS.Any {
	install_opfs_helpers()
	return JS.__vbrowser_opfs_remove(path)
}

// opfs_list returns a promise resolving to an array of entry names.
pub fn opfs_list(path string) JS.Any {
	install_opfs_helpers()
	return JS.__vbrowser_opfs_list(path)
}

// opfs_then_text attaches a text callback to a browser promise.
pub fn opfs_then_text(promise JS.Any, cb fn (string)) {
	install_opfs_helpers()
	JS.__vbrowser_then_text(promise, cb)
}

// opfs_then_bool attaches a boolean callback to a browser promise.
pub fn opfs_then_bool(promise JS.Any, cb fn (bool)) {
	install_opfs_helpers()
	JS.__vbrowser_then_bool(promise, cb)
}

// opfs_then_done attaches a completion callback to a browser promise.
pub fn opfs_then_done(promise JS.Any, cb fn ()) {
	install_opfs_helpers()
	JS.__vbrowser_then_done(promise, cb)
}
