module fastc

import v.pref

fn test_fastc_rejects_errdefer() {
	prefs := &pref.Preferences{}
	source := "fn main() {\n\terrdefer { println('cleanup') }\n\tprintln('ok')\n}\n"
	generate(source, 'errdefer_stmt.v', prefs) or {
		assert err.msg().contains('`errdefer`; use the C backend'), err.msg()
		return
	}
	assert false, 'FastC must reject errdefer until it can check error exits'
}
