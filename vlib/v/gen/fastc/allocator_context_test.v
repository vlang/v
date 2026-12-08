module fastc

import v.pref

fn test_fastc_rejects_allocator_contexts() {
	prefs := &pref.Preferences{}
	for source in [
		'@[allocator]\nfn allocate() {}\nfn main() {}',
		'@[inline; allocator]\nfn allocate() {}\nfn main() {}',
		'@[allocator]\ntype Callback = fn ()\nfn main() {}',
	] {
		generate(source, 'allocator_context.v', prefs) or {
			assert err.msg().contains('@[allocator] contexts; use the C backend'), err.msg()
			continue
		}
		assert false, 'FastC must reject allocator contexts before emitting a contextless ABI'
	}
}
