module network

import browser.internal.jsvalue as _

fn install_net_helpers() {
	JS.eval('globalThis.__vbrowser_fetch_text = (url, cb) => { fetch(url).then((r) => r.text()).then((t) => cb(String(t))).catch((e) => cb("error: " + e)); };')
	JS.eval('globalThis.__vbrowser_fetch_text_promise = (url) => fetch(url).then((r) => r.text());')
	JS.eval('globalThis.__vbrowser_ws_open = (url, cb) => { const ws = new WebSocket(url); ws.onmessage = (event) => cb(String(event.data)); return ws; };')
	JS.eval('globalThis.__vbrowser_ws_send = (ws, text) => ws.send(text);')
	JS.eval('globalThis.__vbrowser_ws_close = (ws) => ws.close();')
	JS.eval('globalThis.__vbrowser_webtransport_open = (url) => new WebTransport(url);')
}

// fetch_text fetches a URL and delivers the response body to `cb`. Network
// failures are delivered as an "error: ..." string.
pub fn fetch_text(url string, cb fn (string)) {
	install_net_helpers()
	JS.__vbrowser_fetch_text(url, cb)
}

// fetch_text_promise returns a browser promise resolving to the response text.
pub fn fetch_text_promise(url string) JS.Any {
	install_net_helpers()
	return JS.__vbrowser_fetch_text_promise(url)
}

// websocket_open opens a WebSocket and installs a text message callback.
pub fn websocket_open(url string, on_message fn (string)) JS.Any {
	install_net_helpers()
	return JS.__vbrowser_ws_open(url, on_message)
}

// websocket_send sends a text frame.
pub fn websocket_send(handle JS.Any, text string) {
	install_net_helpers()
	JS.__vbrowser_ws_send(handle, text)
}

// websocket_close closes a WebSocket.
pub fn websocket_close(handle JS.Any) {
	install_net_helpers()
	JS.__vbrowser_ws_close(handle)
}

// webtransport_supported reports whether the browser exposes WebTransport.
pub fn webtransport_supported() bool {
	return bool(JS.eval('typeof WebTransport !== "undefined"'))
}

// webtransport_open opens a WebTransport session.
pub fn webtransport_open(url string) JS.Any {
	install_net_helpers()
	return JS.__vbrowser_webtransport_open(url)
}
