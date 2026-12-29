module arm64

import crypto.sha256
import encoding.binary
import strings
import v.ssa

// Only body edits are admitted by the resident compiler. Keep the sorted
// dispatch slots and the ABI computed from its own checked module.
struct LiveLayout {
mut:
	digest  string
	imports map[string]int
	slots   []int
	params  [][]ssa.TypeID
}

struct LiveEntry {
	name string
	fi   int
	body int
}

// After merging code ranges, references from rebuilt bodies are visible as
// unresolved symbols. Preserve every table slot, but only emit dispatch code
// for referenced functions and exports that can also be called by alias.
fn (mut g Gen) emit_live_references() {
	for fi, reuse in g.live_reuse {
		if !reuse { continue }
		name := g.m.funcs[fi].name
		symbol := '_' + name
		if symbol in g.macho.sym_by_name || name in g.m.export_aliases {
			g.macho.add_symbol(symbol, u64(g.text_offset()), true, 1)
			g.emit_live_entry(fi)
		} else {
			g.live_functions << fi
			g.live_entries << -1
		}
	}
	// Even a comment-only edit needs a nonempty, aligned image for the loader.
	if g.text_offset() == 0 { g.emit32(asm_ret()) }
}

// Generic functions can be discovered in different orders when the worker
// count changes. Assign slots by symbol after merging all code ranges.
fn (mut g Gen) assign_live_slots() {
	mut entries := []LiveEntry{cap: g.live_functions.len}
	for i, fi in g.live_functions {
		entries << LiveEntry{g.m.funcs[fi].name, fi, g.live_entries[i]}
	}
	entries.sort(a.name < b.name)
	for slot, entry in entries {
		g.live_functions[slot] = entry.fi
		g.live_entries[slot] = entry.body
		if entry.body < 0 { continue }
		// mov x17, slot is the third instruction back from the body.
		binary.little_endian_put_u32(mut g.macho.text_data[entry.body - 12..], 0xd2800011 | (u32(slot) << 5))
	}
}

// The host and every generation use the same entry sequence. The acquire
// pairs with one release store publishing the entire new function table.
// x16 and x17 are the ABI's intra-procedure-call scratch registers.
fn (mut g Gen) emit_live_entry(fi int) {
	// A helper introduced by this patch has no slot in the running host.
	// Its symbol points directly to its body in this generation.
	if g.live_local.len > 0 && g.live_local[fi] { return }
	sym := g.macho.add_undefined('_v_arm64_live_table')
	g.macho.add_reloc(g.text_offset(), sym, arm64_reloc_got_load_page21, true)
	g.emit32(asm_adrp(Reg(16)))
	g.macho.add_reloc(g.text_offset(), sym, arm64_reloc_got_load_pageoff12, false)
	g.emit32(asm_ldr_pageoff(Reg(16)))
	g.emit32(0xc8dffe10) // ldar x16, [x16]
	g.emit32(0xb4000090) // cbz x16, +16
	g.emit32(0xd2800011) // mov x17, slot (filled by assign_live_slots)
	g.emit32(0xf8717a10) // ldr x16, [x16, x17, lsl #3]
	g.emit32(0xd61f0200) // br x16
	g.live_entries << g.text_offset()
	g.live_functions << fi
}

// Number types in signature traversal order. The compiler's own type IDs
// depend on the order in which workers encounter temporary types.
struct LiveTypes {
mut:
	ids   []int
	order []ssa.TypeID
}

fn (mut types LiveTypes) number(id ssa.TypeID) int {
	if types.ids[id] == 0 {
		types.order << id
		types.ids[id] = types.order.len
	}
	return types.ids[id]
}

fn (g &Gen) live_layout(functions []int, mut abi strings.Builder) LiveTypes {
	mut types := LiveTypes{ ids: []int{len: g.m.type_store.types.len} }
	for fi in functions {
		f := g.m.funcs[fi]
		abi.write_string('fn ${f.name}:${types.number(f.typ)}')
		for arg in f.params {
			abi.write_string(',${types.number(g.m.values[arg].typ)}')
		}
		abi.writeln('')
	}
	for glob in g.m.globals {
		abi.writeln('global ${glob.name}:${types.number(glob.typ)}:${glob.alignment}')
	}
	g.live_type_layout(0, mut types, mut abi)
	return types
}

fn (g &Gen) live_type_layout(start int, mut types LiveTypes, mut abi strings.Builder) {
	// The queue grows as each field or pointee is visited. Recursive types
	// already have a number when an edge leads back to them.
	for i := start; i < types.order.len; i++ {
		t := g.m.type_store.types[types.order[i]]
		abi.write_string('${int(t.kind)}:${t.width}:${t.is_unsigned}:${t.integer_bits}:${t.size}:${t.alignment}:${t.is_packed}:${t.is_union}')
		match t.kind {
			.ptr_t, .array_t { abi.write_string(':${types.number(t.elem_type)}:${t.len}') }
			.struct_t {
				abi.write_string(':${t.field_names}:${t.field_offsets}')
				for field in t.fields { abi.write_string(',${types.number(field)}') }
			}
			.func_t {
				abi.write_string(':${types.number(t.ret_type)}')
				for param in t.params { abi.write_string(',${types.number(param)}') }
			}
			else {}
		}
		abi.writeln('')
	}
}

// live_program returns the host's link-time address references and a
// position-independent image. No symbol lookup in the process is needed.
pub fn (mut g Gen) live_program(patch bool) !(string, []u8) {
	if g.live_entries.len == 0 || g.live_entries.len > 65536 {
		return error('unsupported live function count')
	}
	g.assign_live_slots()
	mut used := map[string]bool{}
	for r in g.macho.relocs {
		s := g.macho.symbols[r.sym_idx]
		if s.sect in [0, 3] || s.name in force_external_syms { used[s.name] = true }
	}
	// Keep unused host slots so removing the last call to a native helper
	// cannot shift later imports. Additional names still change the ABI.
	if patch {
		for name in g.live_host_imports {
			used[name] = true
		}
	}
	mut names := used.keys()
	names.sort()
	mut imports := map[string]int{}
	mut refs := strings.new_builder(1024)
	mut abi := strings.new_builder(1024)
	for i, name in names {
		imports[name] = i
		abi.writeln(name)
		if !patch {
			idx := g.macho.sym_by_name[name]
			link_name := if g.macho.symbols[idx].sect == 3 {
				'_v_arm64_live_data_${idx}'
			} else {
				name
			}
			escaped := link_name.replace('\\', '\\\\').replace('"', '\\"')
			refs.writeln('extern char v_ref_${i} __asm__("${escaped}");')
		}
	}
	mut types := g.live_layout(g.live_functions, mut abi)
	digest := sha256.hexhash(abi.str())
	if !patch {
		refs.writeln('static const char live_abi[] = "${digest}";')
		refs.writeln('static const unsigned live_count = ${g.live_entries.len};')
		refs.writeln('extern unsigned char v_arm64_live_text[];')
		refs.writeln('static const unsigned live_offsets[] = {')
		for offset in g.live_entries { refs.writeln('${offset},') }
		refs.writeln('};')
		refs.writeln('static const char live_imports[] =')
		refs.writeln('"@restore1\\n"')
		refs.writeln('"@sparse1\\n"')
		for name in names {
			escaped := name.replace('\\', '\\\\').replace('"', '\\"')
			refs.writeln('"${escaped}\\n"')
		}
		mut values := LiveValues{ ids: []int{len: g.m.values.len} }
		for fi in g.live_functions {
			name := g.m.funcs[fi].name.replace('\\', '\\\\').replace('"', '\\"')
			refs.writeln('"@slot1:${name}\\n"')
			key := g.live_body_key(fi, mut types, mut values)
			if key != '' { refs.writeln('"@body1:${key}\\n"') }
		}
		refs.writeln('"";')
		refs.writeln('static void *const live_refs[] = {')
		for i in 0 .. imports.len { refs.writeln('&v_ref_${i},') }
		refs.writeln('};')
		return refs.str(), []u8{}
	}
	return '', g.live_patch_image(digest, imports)!
}

fn (g &Gen) live_patch_image(digest string, imports map[string]int) ![]u8 {
	// The image starts on a page boundary. All references to host storage
	// use nearby pointer slots, even if mmap placed us beyond ADRP range.
	base := (g.macho.text_data.len + g.macho.str_data.len + 15) & ~15
	if base + imports.len * 16 >= 1 << 27 { return error('live image exceeds ARM64 branch range') }
	// Reserve the entire wire image once and relocate the text in place.
	// The original Mach-O bytes remain available for subsequent builds.
	// Bit zero of the aligned size selects a count and sorted (slot, offset)
	// pairs. Older hosts and large changes use the full offset table.
	mut changed := g.live_entries.len
	if g.live_sparse && g.live_reuse.len > 0 {
		for fi in g.live_functions {
			if g.live_reuse[fi] { changed-- }
		}
	}
	sparse := 1 + 2 * changed < g.live_entries.len
	header := if sparse { 72 + 8 * changed } else { 68 + 4 * g.live_entries.len }
	mut image := []u8{len: header, cap: header + base}
	copy(mut image, digest.bytes())
	binary.little_endian_put_u32_at(mut image, u32(base) | u32(sparse), 64)
	mut pos := 68
	if sparse {
		binary.little_endian_put_u32_at(mut image, u32(changed), pos)
		pos += 4
	}
	for i, entry in g.live_entries {
		reuse := g.live_reuse.len > 0 && g.live_reuse[g.live_functions[i]]
		if sparse {
			if reuse { continue }
			binary.little_endian_put_u32_at(mut image, u32(i), pos)
			pos += 4
		}
		binary.little_endian_put_u32_at(mut image, if reuse { u32(0xffffffff) } else { u32(entry) }, pos)
		pos += 4
	}
	image << g.macho.text_data
	image << g.macho.str_data
	for image.len < header + base { image << u8(0) }
	for r in g.macho.relocs {
		s := g.macho.symbols[r.sym_idx]
		host := s.sect in [0, 3] || s.name in force_external_syms
		if host && s.name !in imports { return error('new live import ${s.name}') }
		target := if host { base + imports[s.name] * 16 } else { int(s.value) }
		at := r.addr
		mut word := binary.little_endian_u32_at(image, header + at)
		match r.type_ {
			arm64_reloc_branch26 {
				word = (word & 0xfc000000) | (u32((target - at) >> 2) & 0x03ffffff)
			}
			arm64_reloc_page21, arm64_reloc_got_load_page21 {
				pages := u32((target >> 12) - (at >> 12))
				word = (word & 0x9f00001f) | ((pages & 3) << 29) | (((pages >> 2) & 0x7ffff) << 5)
			}
			arm64_reloc_pageoff12, arm64_reloc_got_load_pageoff12 {
				if host {
					word = 0xf9400000 | (word & 1023) | (u32(((target + 8) & 4095) >> 3) << 10)
				} else {
					word = (word & 0xffc003ff) | (u32(target & 4095) << 10)
				}
			}
			else { return error('unsupported live relocation ${r.type_}') }
		}
		binary.little_endian_put_u32_at(mut image, word, header + at)
	}
	return image
}

// live_function emits a sparse image from the newly lowered function.
pub fn (g &Gen) live_function(fi int) ![]u8 {
	if fi < 0 || fi >= g.live_reuse.len || !g.live_reuse[fi]
		|| g.m.funcs.len != g.live_reuse.len || g.live_functions.len > 65536 {
		return error('unexpected live function')
	}
	params := g.m.funcs[fi].params
	expected := g.live_session.params[fi]
	if expected.len != params.len { return error('changed live parameters') }
	for i, arg in params {
		if g.m.values[arg].typ != expected[i] { return error('changed live parameter type') }
	}
	mut patch := Gen.new(g.m)
	patch.live_image = true
	patch.live_sparse = true
	patch.live_host_imports = g.live_host_imports
	patch.live_reuse = g.live_reuse.clone()
	patch.live_local = g.live_local
	patch.gc_runtime = g.gc_runtime
	patch.live_reuse[fi] = false
	patch.gen_pre_pass()
	patch.gen_func(fi)
	patch.emit_live_references()
	patch.materialize_text()
	patch.gen_post_pass()
	// Place the generated entries in the same slots as a full image, without
	// sorting every function or serializing the entire type graph on each save.
	if patch.live_entries.len != g.live_functions.len { return error('changed live slots') }
	mut offsets := []int{len: g.live_functions.len, init: -1}
	for i, body in patch.live_entries {
		if body < 0 { continue }
		slot := g.live_session.slots[patch.live_functions[i]]
		offsets[slot] = body
		binary.little_endian_put_u32(mut patch.macho.text_data[body - 12..], 0xd2800011 | (u32(slot) << 5))
	}
	patch.live_functions = g.live_functions
	patch.live_entries = offsets
	return patch.live_patch_image(g.live_session.digest, g.live_session.imports)!
}

// prepare_live_session binds the host imports. The watcher verifies the entire
// baseline source digest before requesting a single-function image.
pub fn (mut g Gen) prepare_live_session(manifest []string) {
	for line in manifest {
		if !line.starts_with('@') { g.live_host_imports << line }
	}
	g.live_session.slots = []int{len: g.m.funcs.len}
	g.live_session.params = [][]ssa.TypeID{len: g.m.funcs.len}
	g.live_reuse = []bool{len: g.m.funcs.len}
	for i, f in g.m.funcs {
		if f.is_c_extern || f.blocks.len == 0 { continue }
		g.live_reuse[i] = true
		g.live_functions << i
		g.live_entries << -1
		for arg in f.params { g.live_session.params[i] << g.m.values[arg].typ }
	}
	g.assign_live_slots()
	for slot, fi in g.live_functions { g.live_session.slots[fi] = slot }
	mut abi := strings.new_builder(1024)
	g.live_host_imports.sort()
	for i, name in g.live_host_imports {
		g.live_session.imports[name] = i
		abi.writeln(name)
	}
	g.live_layout(g.live_functions, mut abi)
	g.live_session.digest = sha256.hexhash(abi.str())
}
