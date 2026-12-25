// Compare LLVM objdump -d -z --no-show-raw-insn output for two ARM64 binaries.
module main

import io
import os

const labels = ['Decoded instructions', 'Loads', 'Stores', 'SP/FP memory operations', 'Load/store pairs',
	'Conditional branches', 'Unconditional branches', 'Calls', 'Conditional selects', 'Moves',
	'NOPs', 'Unknown/data entries']

struct Counts {
mut:
	instructions         int
	loads                int
	stores               int
	stack_accesses       int
	pairs                int
	conditional_branches int
	jumps                int
	calls                int
	selects              int
	moves                int
	nops                 int
	unknown              int
}

fn (mut c Counts) add(other Counts) {
	$for field in Counts.fields {
		c.$(field.name) += other.$(field.name)
	}
}

fn (mut c Counts) record(op string, operands string) {
	if op.starts_with('.') || op == '<unknown>' {
		c.unknown++
		return
	}
	c.instructions++
	if op.starts_with('ld') || op.starts_with('st') {
		if op.starts_with('ld') {
			c.loads++
		} else {
			c.stores++
		}
		if operands.contains('[sp') || operands.contains('[x29') || operands.contains('[fp') {
			c.stack_accesses++
		}
		if op in ['ldp', 'ldpsw', 'stp', 'ldnp', 'stnp'] {
			c.pairs++
		}
	} else if op.starts_with('b.') || op in ['cbz', 'cbnz', 'tbz', 'tbnz'] {
		c.conditional_branches++
	} else if op in ['b', 'br'] {
		c.jumps++
	} else if op in ['bl', 'blr'] {
		c.calls++
	} else if op in ['csel', 'csinc', 'csinv', 'csneg', 'cset', 'csetm', 'cinc', 'cinv', 'cneg',
		'fcsel'] {
		c.selects++
	} else if op in ['mov', 'movk', 'movn', 'movz', 'fmov'] {
		c.moves++
	} else if op == 'nop' {
		c.nops++
	}
}

struct Listing {
mut:
	total      Counts
	symbols    map[string]Counts
	duplicates map[string]bool
}

fn (mut listing Listing) finish(name string, counts Counts) {
	listing.total.add(counts)
	if name == '' || counts.instructions == 0 {
		return
	}
	if name in listing.symbols {
		listing.duplicates[name] = true
	}
	listing.symbols[name] = counts
}

fn parse(mut reader io.BufferedReader) !Listing {
	mut listing := Listing{}
	mut active := false
	mut arm64 := false
	mut macho := false
	mut name := ''
	mut counts := Counts{}
	for {
		line := reader.read_line() or {
			if err is io.Eof { break }
			return err
		}
		if line.contains('file format ') {
			macho = line.ends_with('mach-o arm64')
			arm64 = macho || line.ends_with('elf64-littleaarch64')
		}
		if line.starts_with('Disassembly of section ') {
			listing.finish(name, counts)
			name = ''
			counts = Counts{}
			active = line.ends_with('__TEXT,__text:') || line.ends_with(' .text:')
			continue
		}
		if !active || line == '' { continue }
		if line.ends_with('>:') && line.contains(' <') {
			listing.finish(name, counts)
			counts = Counts{}
			name = line.all_after(' <').all_before_last('>:')
			if macho { name = name.trim_string_left('_') }
			name = name.replace('__', '.')
			continue
		}
		row := line.trim_left(' \t')
		if row == '...' {
			return error('objdump skipped zeroes, rerun with -z')
		}
		if row == '' || !row[0].is_hex_digit() || !row.contains(':') { continue }
		body := row.all_after(':').trim_left(' \t')
		op := body.all_before('\t').all_before(' ')
		if op == '' || (op != 'dc' && op.len in [2, 8] && op.bytes().all(it.is_hex_digit())) {
			return error('expected objdump -d -z --no-show-raw-insn, got ${line}')
		}
		counts.record(op, body[op.len..])
	}
	listing.finish(name, counts)
	if !arm64 || listing.total.instructions == 0 {
		return error('expected an ARM64 disassembly with a nonempty text section')
	}
	return listing
}

fn read_listing(path string) !Listing {
	mut file := os.open(path)!
	defer { file.close() }
	mut reader := io.new_buffered_reader(reader: file)
	return parse(mut reader)
}

struct Difference {
	name   string
	native int
	clang  int
	delta  int
}

fn report(title string, native Counts, clang Counts) {
	println('## ${title}\n')
	println('| Metric | ARM64 | Clang | ARM64 vs Clang | ARM64/1k | Clang/1k |')
	println('| --- | ---: | ---: | ---: | ---: | ---: |')
	mut i := 0
	$for field in Counts.fields {
		label := labels[i]
		i++
		a, b := native.$(field.name), clang.$(field.name)
		diff := if b == 0 { 'n/a' } else { '${100.0 * (a - b) / b:.1f}%' }
		left := 1000.0 * a / native.instructions
		right := 1000.0 * b / clang.instructions
		println('| ${label} | ${a} | ${b} | ${diff} | ${left:.1f} | ${right:.1f} |')
	}
	println('')
}

fn main() {
	if os.args.len != 3 {
		eprintln('usage: arm64_mix native.s clang.s')
		exit(1)
	}
	native := read_listing(os.args[1]) or {
		eprintln(err)
		exit(1)
	}
	clang := read_listing(os.args[2]) or {
		eprintln(err)
		exit(1)
	}
	report('All text', native.total, clang.total)
	mut a := Counts{}
	mut b := Counts{}
	mut rows := []Difference{}
	for name, left in native.symbols {
		if name in native.duplicates || name in clang.duplicates { continue }
		right := clang.symbols[name] or { continue }
		a.add(left)
		b.add(right)
		rows << Difference{name, left.instructions, right.instructions, left.instructions - right.instructions}
	}
	if rows.len == 0 {
		println('No unique shared symbols.')
		return
	}
	report('${rows.len} shared symbols', a, b)
	rows.sort_with_compare(fn (x &Difference, y &Difference) int {
		if x.delta == y.delta { return compare_strings(x.name, y.name) }
		return y.delta - x.delta
	})
	println('## Largest ARM64 instruction excesses\n')
	println('| Symbol | ARM64 | Clang | Extra |')
	println('| --- | ---: | ---: | ---: |')
	for i, row in rows {
		if i == 10 || row.delta <= 0 { break }
		println('| ${row.name} | ${row.native} | ${row.clang} | ${row.delta} |')
	}
}
