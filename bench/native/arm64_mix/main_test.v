module main

import io

fn listing_from(s string) !Listing {
	mut reader := io.new_buffered_reader(reader: io.new_string_reader(s))
	return parse(mut reader)
}

fn test_text_and_instruction_mix() {
	listing := listing_from('app: file format mach-o arm64
Disassembly of section __TEXT,__text:
0000 <_scanner__Scanner__scan>:
0: stp x29, x30, [sp, #-16]!
4: ldur x1, [x29, #-8]
8: ldr w0, [x1]
c: b.ne 0x10
10: cbz w0, 0
14: tbnz w3, #1, 0
18: blr x2
1c: cset w0, ne
20: mov x2, x0
24: b 0
28: nop
2c: <unknown>
30: .word 0
Disassembly of section __TEXT,__stubs:
34: br x0')!
	assert listing.total == Counts{
		instructions:         11
		loads:                2
		stores:               1
		stack_accesses:       2
		pairs:                1
		conditional_branches: 3
		jumps:                1
		calls:                1
		selects:              1
		moves:                1
		nops:                 1
		unknown:              2
	}
	assert listing.symbols['scanner.Scanner.scan'] == listing.total
}

fn test_duplicate_normalized_names() {
	listing := listing_from('app: file format elf64-littleaarch64
Disassembly of section .text:
00 <a.b>:
0: ret
04 <a__b>:
4: ret')!
	assert listing.total.instructions == 2
	assert 'a.b' in listing.duplicates
}

fn test_invalid_listings() {
	for data in [
		'app: file format mach-o x86_64\nDisassembly of section __TEXT,__text:\n0: ret',
		'app: file format mach-o arm64\nDisassembly of section __TEXT,__text:\n0: d503201f nop',
		'app: file format mach-o arm64\nDisassembly of section __TEXT,__text:\n0: ret\n\t\t...',
		'app: file format mach-o arm64',
	] {
		listing_from(data) or { continue }
		assert false, data
	}
}
