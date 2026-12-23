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

fn test_fastc_generator_rejects_nil_in_scalar_callback_and_pointer_contexts() {
	$if macos || linux {
		mut prefs := pref.new_preferences()
		prefs.building_v = true
		prefs.backend = 'fastc'
		prefs.user_defines = ['gc_none', 'v3_backend']
		for name, source in {
			'integer_compare.v':    $embed_file('testdata/nil_rejections/integer_compare.vv').to_string()
			'pointer_arithmetic.v': $embed_file('testdata/nil_rejections/pointer_arithmetic.vv').to_string()
			'callback_field.v':     $embed_file('testdata/nil_rejections/callback_field.vv').to_string()
			'function_alias.v':     $embed_file('testdata/nil_rejections/function_alias.vv').to_string()
			'grouped_argument.v':   $embed_file('testdata/nil_rejections/grouped_argument.vv').to_string()
		} {
			if _ := generate(source, name, prefs) {
				assert false, '${name}: FastC accepted nil'
			} else {
				assert err.msg().contains('`nil` outside an `unsafe` block'), err.msg()
			}
		}
	}
}

// The CLI fixture keeps the imported-call case. These cases use only the local declarations.
fn test_fastc_generator_rejects_nil_for_typed_arguments_and_fields() {
	$if macos || linux {
		prelude := $embed_file('testdata/nil_context_main.vv').to_string().replace_once('import util\n', '')
		mut prefs := pref.new_preferences()
		prefs.building_v = true
		prefs.backend = 'fastc'
		for name, statement in {
			'reference_argument':           'println(take(nil))'
			'reference_field':              'h.node = nil'
			'fn_field':                     'h.cb = nil'
			'reference_literal':            'h = Handle{node: nil}'
			'positional_reference_literal': 'println(isnil(Slots{nil, nil, nil}.ptr))'
		} {
			source := prelude + '
fn main() {
	mut h := Handle{}
	${statement}
	println(isnil(h.ptr))
}
'
			if _ := generate(source, '${name}.v', prefs) {
				assert false, '${name}: FastC accepted nil'
			} else {
				assert err.msg().contains('`nil` outside an `unsafe` block'), err.msg()
			}
		}
	}
}

fn test_fastc_generator_rejects_invalid_nil_in_assignments_and_initializers() {
	$if macos || linux {
		mut prefs := pref.new_preferences()
		prefs.backend = 'fastc'
		prefs.building_v = true
		prefs.user_defines = ['gc_none', 'v3_backend']
		for name, source in {
			'tuple_return.v':    $embed_file('testdata/nil_rejections/tuple_return.vv').to_string()
			'function_value.v':  $embed_file('testdata/nil_rejections/function_value.vv').to_string()
			'struct_argument.v': $embed_file('testdata/nil_rejections/struct_argument.vv').to_string()
		} {
			_ := generate(source, name, prefs) or { continue }
			assert false, '${name}: FastC accepted nil'
		}
	}
}

// V3 accepts a bare `nil` as the default of a fn-typed field, also through a fn type alias,
// and any `nil` in a `.c.v` file (vlib/toml and vlib/sync rely on both since #34723/#34736).
fn test_fastc_accepts_nil_where_v_does() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	fn_defaults := generate('module main\ntype Callback = fn ()\nstruct Handles {\n\tcallback Callback = nil\n\tfunction fn () = nil\n}\nfn main() { handles := Handles{}; println(isnil(handles.callback)); println(isnil(handles.function)) }\n',
		'fn_field_default_nil.v', prefs) or { panic(err) }
	assert fn_defaults.contains('NULL'), fn_defaults
	c_interop := generate('module main\nstruct Node { next &Node = nil }\nfn take(p &int) bool { return p == nil }\nfn main() { mut node := &Node{}; node.next = nil; println(take(nil)) }\n',
		'pointer_nil.c.v', prefs) or { panic(err) }
	assert c_interop.contains('NULL'), c_interop
	for source in [
		'module main\nstruct Node { next &Node = nil }\nfn main() { println(isnil(Node{}.next)) }\n',
		'module main\ntype Callback = fn ()\nstruct Handles { mut: callback Callback = nil }\nfn main() { mut handles := Handles{}; handles.callback = nil }\n',
	] {
		mut message := ''
		_ := generate(source, 'typed_nil_default.v', prefs) or {
			message = err.msg()
			''
		}
		assert message.contains('`nil` outside an `unsafe` block'), message
	}
}
