module fastc

import v.flat
import v.pref
import v.scanner

fn test_fastc_collects_unsafe_interface_method_signature() ! {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate('module main

interface Reader {
	@[unsafe]
	read() int
}

struct Device {}

@[unsafe]
fn (d Device) read() int {
	return 7
}

fn read(reader Reader) int {
	return unsafe { reader.read() }
}

fn main() {
	assert read(Device{}) == 7
}
', 'unsafe_interface_method.v', prefs)!
	assert c_source.contains('Reader_read(reader)'), c_source
}

fn test_shared_interface_method_index_keeps_exact_owners_and_empty_interfaces() {
	reader := flat.source_type_id('fixture.Reader')
	empty := flat.source_type_id('fixture.Empty')
	structure := flat.source_type_id('fixture.Value')
	index := fastc_interface_method_names({
		'fixture.Reader.read':          FastcFunctionSignature{}
		'fixture.Reader.read_more':     FastcFunctionSignature{}
		'fixture.Reader.nested.helper': FastcFunctionSignature{}
		'fixture.ReaderExtra.read':     FastcFunctionSignature{}
		'fixture.Value.read':           FastcFunctionSignature{}
		'fixture.free_function':        FastcFunctionSignature{}
	}, {
		reader:    FastcDeclaredTypeKind.interface_
		empty:     FastcDeclaredTypeKind.interface_
		structure: FastcDeclaredTypeKind.struct_
	})
	mut methods := index[reader].clone()
	methods.sort()
	assert methods == ['read', 'read_more']
	assert empty in index && index[empty].len == 0
	assert structure !in index
	assert index.len == 2
}

fn test_interface_implementation_memo_keeps_canonical_types_across_modules() ! {
	prefs := pref.new_preferences()
	iface := flat.source_type_id('fixture.Reader')
	declared := {
		iface:                              true
		flat.source_type_id('alpha.Value'): true
		flat.source_type_id('beta.Value'):  true
	}
	mut g := Parser{
		prefs:                     prefs
		s:                         scanner.new_scanner(prefs, .normal)
		module_name:               'alpha'
		declared_types:            declared
		declared_type_c_names:     fastc_declared_type_c_names(declared)
		declared_type_key_by_name: fastc_declared_type_key_by_name(declared)
		functions:                 {
			'fixture.Reader.read': FastcFunctionSignature{}
			'alpha.Value.read':    FastcFunctionSignature{}
		}
		interface_method_names:    {
			iface: ['read']
		}
	}
	present := flat.source_type_id('alpha.Value')
	missing := flat.source_type_id('beta.Value')
	assert g.type_implements_interface(present, iface)
	assert !g.type_implements_interface(missing, iface)
	assert g.interface_implementation_memo.len == 2
	g.parse_mono_instance(FastcSourceFile{
		path:   'interface_memo_beta.v'
		header: FastcSourceHeader{ module_name: 'beta' }
	})!
	assert !g.type_implements_interface(missing, iface)
	assert g.type_implements_interface(present, iface)
	g.parse_mono_instance(FastcSourceFile{
		path:   'interface_memo_alpha.v'
		header: FastcSourceHeader{ module_name: 'alpha' }
	})!
	assert g.type_implements_interface(present, iface)
	assert !g.type_implements_interface(missing, iface)
}
