module ssa

import v.flat
import v.types

fn test_native_channel_try_pop_preserves_pointer_destination_storage() {
	mut a := flat.FlatAst.new()
	mut m := Module.new()
	mut tc := types.TypeChecker.new(a)
	mut b := Builder{
		a:        &a
		m:        m
		tc:       &tc
		i64_type: m.type_store.get_int(64)
	}
	function := m.new_function('pointer_channel_pop', b.void_type)
	b.cur_block = m.add_block(function, 'entry')
	element_name := flat.source_type_id('&int')
	element := b.resolve_type(element_name)
	slot_type := m.type_store.get_ptr(element)
	destination := a.add_node(flat.Node{ kind: .ident, value: 'destination', typ: element_name })
	slot := b.emit0(.alloca, slot_type)
	b.vars.set('destination', slot)
	b.var_type_names.set_id('destination', element_name)
	// The runtime must write the received pointer into the local's slot, not
	// through the pointer value currently stored there (which may be nil).
	assert b.build_channel_try_pop_arg(destination, element, element_name) == slot

	start := a.children.len
	a.children << destination
	parenthesized := a.add_node(flat.Node{
		kind:           .paren
		children_start: start
		children_count: 1
	})
	assert b.build_channel_try_pop_arg(parenthesized, element, element_name) == slot
	address := a.add_node(flat.Node{
		kind:           .prefix
		op:             .amp
		typ:            flat.source_type_id('&&int')
		children_start: start
		children_count: 1
	})
	assert b.build_channel_try_pop_arg(address, element, element_name) == slot

	storage := a.add_node(flat.Node{
		kind:  .ident
		value: 'storage'
		typ:   flat.source_type_id('&&int')
	})
	storage_slot := b.emit0(.alloca, m.type_store.get_ptr(slot_type))
	b.emit2(.store, b.void_type, slot, storage_slot)
	b.vars.set('storage', storage_slot)
	loaded_storage := b.build_channel_try_pop_arg(storage, element, element_name)
	storage_load := m.instrs[m.values[loaded_storage].index]
	assert storage_load.op == .load
	assert storage_load.operands == [storage_slot]
	assert m.values[loaded_storage].typ == slot_type

	// A mutable pointer parameter already receives its caller's pointer slot.
	b.vars.set('destination', storage_slot)
	b.mut_param_names['destination'] = true
	forwarded := b.build_channel_try_pop_arg(destination, element, element_name)
	forward_load := m.instrs[m.values[forwarded].index]
	assert forward_load.op == .load
	assert forward_load.operands == [storage_slot]
	assert m.values[forwarded].typ == slot_type
}
