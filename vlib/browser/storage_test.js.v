// vtest build: present_node?
module main

import browser

fn test_storage_buckets_detection() {
	JS.eval('globalThis.window = {}')
	JS.eval('globalThis.document = { documentElement: {}, createElement: () => ({ getContext: () => null }), querySelector: () => null }')
	JS.eval('Object.defineProperty(globalThis, "navigator", { configurable: true, value: { storageBuckets: {} } })')
	assert browser.detect_capabilities().storage_buckets
	JS.eval('delete navigator.storageBuckets')
	assert !browser.detect_capabilities().storage_buckets
	JS.eval('navigator.storage = { buckets: {} }')
	assert !browser.detect_capabilities().storage_buckets
}
