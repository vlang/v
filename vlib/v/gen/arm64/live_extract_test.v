module arm64

import v.ssa

fn test_extract_function_rejects_symbol_past_text() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	g.macho.text_data = [u8(0xAA), 0xBB, 0xCC, 0xDD]
	g.macho.add_symbol('_foo', 8, false, 1)
	assert g.extract_function('foo').len == 0
}

fn test_extract_function_rejects_page_address_instruction() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	// adrp x0, #0 followed by ret: the page address cannot move with a copy.
	adrp := asm_adrp(Reg(0))
	g.macho.text_data = [u8(adrp), u8(adrp >> 8), u8(adrp >> 16), u8(adrp >> 24), 0xC0, 0x03, 0x5F,
		0xD6]
	g.macho.add_symbol('_foo', 0, false, 1)
	g.macho.add_symbol('_bar', 8, false, 1)
	assert g.extract_function('foo').len == 0
}
