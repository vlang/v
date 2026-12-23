module fastc

import v.flat
import v.pref
import v.scanner
import v.token

fn test_fastc_compound_fixed_array_dimensions_keep_identifier_safe_markers() {
	for dimension in ['16', 'main__count', '(main__count * main__count)', '((main__count | 2) + 2)',
		'(0x1e + 2)'] {
		typ := fastc_fixed_array_type(dimension, 'u64')
		assert typ.bytes().all(fastc_identifier_byte(it))
		assert fastc_fixed_array_length(typ) or { '' } == dimension
		initializer := fastc_array_initializer_c_type(flat.source_type_id(typ))
		assert initializer.bytes().all(fastc_identifier_byte(it))
	}
}

fn test_fastc_compound_fixed_array_dimension_scanner_keeps_type_boundaries() {
	prefs := pref.new_preferences()
	for source in ['[4]u64', '[count]u64', '[4 * 4]u64', '[(4 + 1) * 2]u8', '[4 * 4][2 + 1]u8',
		r"[$d('capacity', 8)]u64", '[]u64'] {
		file := token.File.unindexed('dimension', source.len)
		mut scan := scanner.new_scanner(prefs, .normal)
		scan.init(file, source)
		first := scan.scan()
		type_id, next := fastc_scan_type(mut scan, first, 'dimension', 'main', map[string]string{},
			map[u32]bool{}, false) or { panic(err) }
		assert next in [.eof, .semicolon]
		if source == '[]u64' {
			assert type_id == flat.source_type_id('Array_u64')
		} else {
			typ := flat.source_type_name(type_id)
			assert typ.starts_with('FixedArray_')
			assert typ.bytes().all(fastc_identifier_byte(it))
		}
	}
	for source in ['[true]u64', '[4 > 2]u64', '[4 && 2]u64', '[call()]u64', '[4 +]u64', '[(4 + 1]u64'] {
		file := token.File.unindexed('dimension', source.len)
		mut scan := scanner.new_scanner(prefs, .normal)
		scan.init(file, source)
		first := scan.scan()
		if _, _ := fastc_scan_type(mut scan, first, 'dimension', 'main', map[string]string{},
			map[u32]bool{}, false) {
			assert false, source
		}
	}
}
