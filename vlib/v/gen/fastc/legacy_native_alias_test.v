module fastc

fn test_fastc_legacy_native_aliases_require_a_unique_marked_free_function() {
	mut functions := map[string]FastcFunctionSignature{}
	for module_name in ['left.port', 'right.port'] {
		functions['${module_name}.send'] = FastcFunctionSignature{
			module_name: module_name
			is_markused: true
		}
	}
	functions['C.port__send'] = FastcFunctionSignature{}
	functions['dev.port.receive'] = FastcFunctionSignature{ module_name: 'dev.port' }
	functions['C.port__receive'] = FastcFunctionSignature{}
	functions['dev.port.Packet.flush'] = FastcFunctionSignature{
		module_name: 'dev.port'
		is_markused: true
	}
	functions['C.port__flush'] = FastcFunctionSignature{}
	functions['dev.port.explicit'] = FastcFunctionSignature{
		module_name: 'dev.port'
		is_markused: true
		export_name: 'chosen_export'
	}
	functions['C.port__explicit'] = FastcFunctionSignature{}
	functions['dev.port.disabled'] = FastcFunctionSignature{
		module_name: 'dev.port'
		is_markused: true
		is_disabled: true
	}
	functions['C.port__disabled'] = FastcFunctionSignature{}
	functions['dev.port.unbound'] = FastcFunctionSignature{
		module_name: 'dev.port'
		is_markused: true
	}
	fastc_bind_legacy_native_aliases(mut functions)
	for key in ['left.port.send', 'right.port.send', 'dev.port.receive', 'dev.port.Packet.flush',
		'dev.port.disabled', 'dev.port.unbound'] {
		assert functions[key].export_name == '', key
	}
	assert functions['dev.port.explicit'].export_name == 'chosen_export'
	functions.delete('right.port.send')
	fastc_bind_legacy_native_aliases(mut functions)
	assert functions['left.port.send'].export_name == 'port__send'
}
