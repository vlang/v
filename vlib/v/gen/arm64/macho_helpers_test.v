module arm64

// read_u64_le_at reads a little-endian u64 independently of the writer.
fn read_u64_le_at(data []u8, off int) u64 {
	return u64(read_u32_le(data, off)) | (u64(read_u32_le(data, off + 4)) << 32)
}

fn test_symbol_tables_merge_definitions_and_undefined_references() {
	mut m := MachOObject.new()
	assert m.add_undefined('_foo') == 0
	assert m.add_undefined('_bar') == 1
	// Defining a name that was first referenced updates that entry instead of
	// adding a second one, so calls and definitions share one symbol index.
	assert m.add_symbol('_foo', 12, true, 1) == 0
	assert m.add_symbol('_bar', 4, false, 1) == 1
	assert m.symbols.len == 2
	assert m.symbols[0].type_ == 0x0f // N_SECT | N_EXT
	assert m.symbols[0].sect == 1
	assert m.symbols[0].value == 12
	assert m.symbols[1].type_ == 0x0e // N_SECT
	assert m.sym_by_name['_foo'] == 0
	assert m.sym_by_name['_bar'] == 1
	// The string table starts with a NUL and holds each name once.
	assert m.str_table[0] == 0
	assert m.str_table.bytestr().split('\0').filter(it != '') == ['_foo', '_bar']
}

fn test_got_address_pairs_convert_undefined_page_pairs() {
	mut m := MachOObject.new()
	// adrp x1, #0 / add x1, x1, #0
	m.text_data = [u8(0x21), 0x00, 0x00, 0x90, 0x21, 0x00, 0x00, 0x91]
	external := m.add_undefined('_external')
	m.add_reloc(0, external, arm64_reloc_page21, true)
	m.add_reloc(4, external, arm64_reloc_pageoff12, false)
	pairs := m.got_address_pairs([external])
	assert pairs == [true, true]
	// The ADD becomes a GOT load, keeping its offset field.
	text := m.text_with_got_addresses(pairs)
	assert read_u32_le(text, 4) == asm_ldr_pageoff(Reg(1))
	// Both relocations are re-typed for the GOT. They are written by
	// descending address, so the page-offset one comes first.
	relocs := m.object_reloc_bytes(pairs, [0, 0])
	assert read_u32_le(relocs, 0) == 4
	assert read_u32_le(relocs, 4) >> 28 == u32(arm64_reloc_got_load_pageoff12)
	assert read_u32_le(relocs, 8) == 0
	assert read_u32_le(relocs, 12) >> 28 == u32(arm64_reloc_got_load_page21)
}

fn test_got_address_pairs_ignore_defined_or_mismatched_pairs() {
	mut m := MachOObject.new()
	m.text_data = [u8(0x21), 0x00, 0x00, 0x91, 0x21, 0x00, 0x40, 0xF9]
	defined := m.add_symbol('_defined', 0, true, 1)
	m.add_reloc(0, defined, arm64_reloc_page21, true)
	m.add_reloc(4, defined, arm64_reloc_pageoff12, false)
	// A defined symbol is reached directly, not through the GOT.
	assert m.got_address_pairs([defined]) == [false, false]
	// The page relocation must target the same symbol as the offset one.
	other := m.add_undefined('_other')
	m.relocs = []
	m.add_reloc(0, other, arm64_reloc_page21, true)
	m.add_reloc(4, defined, arm64_reloc_pageoff12, false)
	assert m.got_address_pairs([other]) == [false, false]
	// A MOV is not an address materialization and must not be rewritten.
	m.relocs = []
	m.text_data = [u8(0x21), 0x00, 0x00, 0x90, 0xE1, 0x03, 0x02, 0xAA]
	m.add_reloc(0, other, arm64_reloc_page21, true)
	m.add_reloc(4, other, arm64_reloc_pageoff12, false)
	assert m.got_address_pairs([other]) == [false, false]
}

fn test_data_file_len_trims_trailing_zeros_and_aligns() {
	mut m := MachOObject.new()
	m.data_data = [u8(1), 2, 3, 0, 0]
	// Trailing zeros are dropped; the result never exceeds the stored bytes.
	assert m.data_file_len() == 5
	m.data_data = []u8{len: 24}
	m.data_data[17] = 9
	// 18 meaningful bytes round to 32, capped by what the section holds.
	assert m.data_file_len() == 24
	m.data_data = []u8{len: 40}
	m.data_data[16] = 1
	assert m.data_file_len() == 32
	m.data_data = []u8{len: 16}
	assert m.data_file_len() == 0
}

fn test_compact_unwind_encodes_saved_pairs_and_frameless_leaves() {
	mut m := MachOObject.new()
	m.text_data = []u8{len: 32}
	m.add_symbol('_framed', 0, true, 1)
	m.add_symbol('_leaf', 16, true, 1)
	m.unwind_saved_pairs['_framed'] = 0x21 // one integer and two float pairs
	m.unwind_saved_pairs['_leaf'] = unwind_frameless
	functions := m.compact_unwind_functions([]bool{len: m.symbols.len})
	assert functions.len == 2
	assert functions[0].length == 16
	assert functions[1].length == 16
	entries, relocs := m.compact_unwind(functions, [0, 1])
	assert entries.len == 2 * compact_unwind_entry_size
	assert relocs.len == 16
	// Each entry is: function addend, length, encoding, personality, LSDA.
	assert read_u32_le(entries, 8) == 16
	// One integer and two float pairs: x_pairs=1, d_pairs=2.
	assert read_u32_le(entries, 12) == 0x04000301
	assert read_u32_le(entries, 8 + compact_unwind_entry_size) == 16
	assert read_u32_le(entries, 12 + compact_unwind_entry_size) == 0x02000000
	assert read_u64_le_at(entries, 16) == 0 // personality
}
