module fastc

import v.pref

@[unsafe]
fn test_fastc_function_field_nil_assignment_requires_unsafe() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	for source in [
		'module main\nstruct Handles { mut: callback fn () = unsafe { nil } }\nfn main() { mut handles := Handles{}; handles.callback = nil }\n',
		'module main\nstruct Handles { callback fn () = unsafe { nil } }\nfn main() { handles := Handles{callback: nil}; println(isnil(handles.callback)) }\n',
	] {
		mut message := ''
		_ := generate(source, 'callback_nil.v', prefs) or {
			message = err.msg()
			''
		}
		assert message.contains('`nil` outside an `unsafe` block'), message
	}
}
