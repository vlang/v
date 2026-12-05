module fastc

import v.pref

const voidptr_nil_source = $embed_file('testdata/voidptr_reset.vv').to_string()

fn test_fastc_voidptr_assignments_emit_null() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate(voidptr_nil_source, 'voidptr_nil.v', prefs) or { panic(err) }
	assert c_source.contains('->mapping=NULL'), c_source
	assert c_source.contains('->file_handle=NULL'), c_source
}

fn test_fastc_typed_pointer_nil_still_requires_unsafe() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	for source in [
		'module main\nfn main() { value := 42; mut pointer := &value; pointer = nil }\n',
		'module main\nstruct Handles { mut: mapping voidptr }\nfn accept(pointer &int) voidptr { return voidptr(pointer) }\nfn main() { mut handles := Handles{}; handles.mapping = accept(nil) }\n',
	] {
		mut message := ''
		_ := generate(source, 'typed_pointer_nil.v', prefs) or {
			message = err.msg()
			''
		}
		assert message.contains('`nil` outside an `unsafe` block'), message
	}
}
