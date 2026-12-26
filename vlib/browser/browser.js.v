module browser

import browser.internal.jsvalue as _

// detect_capabilities inspects the current browser and returns the surfaces
// available to this page.
pub fn detect_capabilities() Capabilities {
	mut c := Capabilities{}
	c.canvas_2d = has_canvas_2d()
	c.webgl1 = has_webgl1()
	c.webgl2 = has_webgl2()
	c.webgpu = has_webgpu()
	c.offscreen_canvas = has_offscreen_canvas()
	c.webxr = has_webxr()
	c.webnn = has_webnn()
	c.wasm = has_wasm()
	c.wasm_simd = has_wasm_simd()
	c.wasm_threads = has_wasm_threads()
	c.shared_array_buffer = has_shared_array_buffer()
	c.atomics = has_atomics()
	c.workers = has_workers()
	c.shared_workers = has_shared_workers()
	c.service_workers = has_service_workers()
	c.worklets = has_worklets()
	c.dom = has_dom()
	c.svg = has_svg()
	c.web_components = has_web_components()
	c.css_houdini = has_css_houdini()
	c.fullscreen = has_fullscreen()
	c.pointer_lock = has_pointer_lock()
	c.drag_and_drop = has_drag_and_drop()
	c.clipboard = has_clipboard()
	c.notifications = has_notifications()
	c.opfs = has_opfs()
	c.indexed_db = has_indexed_db()
	c.cache_storage = has_cache_storage()
	c.file_system_access = has_file_system_access()
	c.storage_buckets = has_storage_buckets()
	c.storage_persist = has_storage_persist()
	c.local_storage = has_local_storage()
	c.file_api = has_file_api()
	c.web_codecs = has_web_codecs()
	c.web_audio = has_web_audio()
	c.audio_worklet = has_audio_worklet()
	c.media_recorder = has_media_recorder()
	c.media_stream = has_media_stream()
	c.screen_capture = has_screen_capture()
	c.webrtc = has_webrtc()
	c.web_speech = has_web_speech()
	c.fetch = has_fetch()
	c.streams = has_streams()
	c.websocket = has_websocket()
	c.server_sent_events = has_server_sent_events()
	c.webtransport = has_web_transport()
	c.web_rtc_data = has_web_rtc_data()
	c.gamepad = has_gamepad()
	c.webusb = has_webusb()
	c.webserial = has_webserial()
	c.webhid = has_webhid()
	c.webbluetooth = has_webbluetooth()
	c.webmidi = has_webmidi()
	c.webnfc = has_webnfc()
	c.geolocation = has_geolocation()
	c.wake_lock = has_wake_lock()
	c.vibration = has_vibration()
	c.battery = has_battery()
	c.ambient_light = has_ambient_light()
	c.device_motion = has_device_motion()
	c.web_authn = has_web_authn()
	c.credentials = has_credentials()
	c.payment_request = has_payment_request()
	c.web_share = has_web_share()
	c.contacts = has_contacts()
	c.push = has_push()
	c.manifest = has_manifest()
	c.file_handling = has_file_handling()
	c.share_target = has_share_target()
	c.protocol_handler = has_protocol_handler()
	return c
}

// canvas returns the DOM element with the given id. The result is a JS.Any
// because the V3 JavaScript backend does not yet expose the full DOM type
// hierarchy. Use canvas_exists when a null check is needed.
pub fn canvas(id string) JS.Any {
	JS.eval('globalThis.__vbrowser_get_element = (id) => document.getElementById(id)')
	return JS.__vbrowser_get_element(id)
}

// canvas_exists reports whether an element with the given id is in the DOM.
pub fn canvas_exists(id string) bool {
	JS.eval('globalThis.__vbrowser_has_element = (id) => !!document.getElementById(id)')
	return bool(JS.__vbrowser_has_element(id))
}

// is_secure_context reports whether the page runs in a secure context, which
// most modern browser APIs require.
pub fn is_secure_context() bool {
	return bool(JS.eval('window.isSecureContext'))
}

// device_pixel_ratio returns the current display scale factor.
pub fn device_pixel_ratio() f64 {
	return f64(JS.eval('window.devicePixelRatio || 1'))
}

fn has_canvas_2d() bool {
	return bool(JS.eval('!!document.createElement("canvas").getContext("2d")'))
}

fn has_webgl1() bool {
	return bool(JS.eval('!!document.createElement("canvas").getContext("webgl")'))
}

fn has_webgl2() bool {
	return bool(JS.eval('!!document.createElement("canvas").getContext("webgl2")'))
}

fn has_webgpu() bool {
	return bool(JS.eval('!!navigator.gpu'))
}

fn has_offscreen_canvas() bool {
	return bool(JS.eval('typeof OffscreenCanvas !== "undefined"'))
}

fn has_webxr() bool {
	return bool(JS.eval('!!navigator.xr'))
}

fn has_webnn() bool {
	return bool(JS.eval('!!navigator.ml'))
}

fn has_wasm() bool {
	return bool(JS.eval('typeof WebAssembly === "object"'))
}

fn has_wasm_simd() bool {
	return bool(JS.eval('(() => { try { return WebAssembly.validate(new Uint8Array([0,97,115,109,1,0,0,0,1,5,1,96,0,1,123,3,2,1,0,10,10,1,8,0,65,0,253,15,253,98,11])) } catch (e) { return false } })()'))
}

fn has_wasm_threads() bool {
	return bool(JS.eval('typeof SharedArrayBuffer !== "undefined" && typeof Atomics !== "undefined"'))
}

fn has_shared_array_buffer() bool {
	return bool(JS.eval('typeof SharedArrayBuffer !== "undefined"'))
}

fn has_atomics() bool {
	return bool(JS.eval('typeof Atomics !== "undefined"'))
}

fn has_workers() bool {
	return bool(JS.eval('typeof Worker !== "undefined"'))
}

fn has_shared_workers() bool {
	return bool(JS.eval('typeof SharedWorker !== "undefined"'))
}

fn has_service_workers() bool {
	return bool(JS.eval('"serviceWorker" in navigator'))
}

fn has_worklets() bool {
	return bool(JS.eval('(typeof CSS !== "undefined" && !!CSS.paintWorklet) || typeof AudioWorkletNode !== "undefined"'))
}

fn has_dom() bool {
	return bool(JS.eval('typeof document !== "undefined"'))
}

fn has_svg() bool {
	return bool(JS.eval('!!document.createElementNS && !!document.createElementNS("http://www.w3.org/2000/svg", "svg")'))
}

fn has_web_components() bool {
	return bool(JS.eval('typeof customElements !== "undefined" && typeof HTMLElement !== "undefined"'))
}

fn has_css_houdini() bool {
	return bool(JS.eval('typeof CSS !== "undefined" && !!CSS.paintWorklet'))
}

fn has_fullscreen() bool {
	return bool(JS.eval('!!document.documentElement.requestFullscreen'))
}

fn has_pointer_lock() bool {
	return bool(JS.eval('!!(document.body && document.body.requestPointerLock)'))
}

fn has_drag_and_drop() bool {
	return bool(JS.eval('"ondragstart" in document.createElement("div")'))
}

fn has_clipboard() bool {
	return bool(JS.eval('!!(navigator.clipboard && navigator.clipboard.writeText)'))
}

fn has_notifications() bool {
	return bool(JS.eval('typeof Notification !== "undefined"'))
}

fn has_opfs() bool {
	return bool(JS.eval('!!(navigator.storage && navigator.storage.getDirectory)'))
}

fn has_indexed_db() bool {
	return bool(JS.eval('typeof indexedDB !== "undefined"'))
}

fn has_cache_storage() bool {
	return bool(JS.eval('typeof caches !== "undefined"'))
}

fn has_file_system_access() bool {
	return bool(JS.eval('typeof window.showOpenFilePicker === "function"'))
}

fn has_storage_buckets() bool {
	return bool(JS.eval('!!navigator.storage && !!navigator.storage.buckets'))
}

fn has_storage_persist() bool {
	return bool(JS.eval('!!navigator.storage && !!navigator.storage.persist'))
}

fn has_local_storage() bool {
	return bool(JS.eval('(() => { try { return !!window.localStorage } catch (e) { return false } })()'))
}

fn has_file_api() bool {
	return bool(JS.eval('typeof File !== "undefined" && typeof FileReader !== "undefined"'))
}

fn has_web_codecs() bool {
	return bool(JS.eval('typeof VideoEncoder !== "undefined"'))
}

fn has_web_audio() bool {
	return bool(JS.eval('typeof AudioContext !== "undefined" || typeof webkitAudioContext !== "undefined"'))
}

fn has_audio_worklet() bool {
	return bool(JS.eval('typeof AudioWorkletNode !== "undefined"'))
}

fn has_media_recorder() bool {
	return bool(JS.eval('typeof MediaRecorder !== "undefined"'))
}

fn has_media_stream() bool {
	return bool(JS.eval('!!navigator.mediaDevices && !!navigator.mediaDevices.getUserMedia'))
}

fn has_screen_capture() bool {
	return bool(JS.eval('!!navigator.mediaDevices && !!navigator.mediaDevices.getDisplayMedia'))
}

fn has_webrtc() bool {
	return bool(JS.eval('typeof RTCPeerConnection !== "undefined"'))
}

fn has_web_speech() bool {
	return bool(JS.eval('typeof SpeechRecognition !== "undefined" || typeof webkitSpeechRecognition !== "undefined"'))
}

fn has_fetch() bool {
	return bool(JS.eval('typeof fetch === "function"'))
}

fn has_streams() bool {
	return bool(JS.eval('typeof ReadableStream !== "undefined"'))
}

fn has_websocket() bool {
	return bool(JS.eval('typeof WebSocket !== "undefined"'))
}

fn has_server_sent_events() bool {
	return bool(JS.eval('typeof EventSource !== "undefined"'))
}

fn has_web_transport() bool {
	return bool(JS.eval('typeof WebTransport !== "undefined"'))
}

fn has_web_rtc_data() bool {
	return bool(JS.eval('typeof RTCDataChannel !== "undefined"'))
}

fn has_gamepad() bool {
	return bool(JS.eval('!!navigator.getGamepads'))
}

fn has_webusb() bool {
	return bool(JS.eval('!!navigator.usb'))
}

fn has_webserial() bool {
	return bool(JS.eval('!!navigator.serial'))
}

fn has_webhid() bool {
	return bool(JS.eval('!!navigator.hid'))
}

fn has_webbluetooth() bool {
	return bool(JS.eval('!!navigator.bluetooth'))
}

fn has_webmidi() bool {
	return bool(JS.eval('!!navigator.requestMIDIAccess'))
}

fn has_webnfc() bool {
	return bool(JS.eval('typeof NDEFReader !== "undefined"'))
}

fn has_geolocation() bool {
	return bool(JS.eval('!!navigator.geolocation'))
}

fn has_wake_lock() bool {
	return bool(JS.eval('!!navigator.wakeLock'))
}

fn has_vibration() bool {
	return bool(JS.eval('!!navigator.vibrate'))
}

fn has_battery() bool {
	return bool(JS.eval('!!navigator.getBattery'))
}

fn has_ambient_light() bool {
	return bool(JS.eval('"AmbientLightSensor" in window'))
}

fn has_device_motion() bool {
	return bool(JS.eval('"DeviceMotionEvent" in window'))
}

fn has_web_authn() bool {
	return bool(JS.eval('!!window.PublicKeyCredential'))
}

fn has_credentials() bool {
	return bool(JS.eval('!!navigator.credentials'))
}

fn has_payment_request() bool {
	return bool(JS.eval('!!window.PaymentRequest'))
}

fn has_web_share() bool {
	return bool(JS.eval('!!navigator.share'))
}

fn has_contacts() bool {
	return bool(JS.eval('!!navigator.contacts'))
}

fn has_push() bool {
	return bool(JS.eval('"PushManager" in window'))
}

fn has_manifest() bool {
	return bool(JS.eval('!!document.querySelector("link[rel=manifest]")'))
}

fn has_file_handling() bool {
	return bool(JS.eval('typeof launchQueue !== "undefined"'))
}

fn has_share_target() bool {
	return bool(JS.eval('!!navigator.share'))
}

fn has_protocol_handler() bool {
	return bool(JS.eval('!!navigator.registerProtocolHandler'))
}
