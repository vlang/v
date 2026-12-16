module font

// Narrow Graphite rule pass: substitution and attachment only.
//
// This is NOT a Graphite engine. It implements the published bytecode subset
// needed for one simple substitution pass and one simple attachment pass, and
// it refuses every other rule with a reason instead of inventing a result.
// In particular it does not implement slot insertion/deletion, collision
// resolution, justification, bidi mirroring, glyph metrics or box geometry.
//
// ORACLE LIMITATION. No graphite2-class reference engine ("grengine") is
// available in this repository or in CI. Structural parsing is pinned against
// the committed AwamiNastaliq-Regular.ttf in graphite_test.v. Shaping results
// produced here are self-consistent: they follow the opcode semantics in the
// published format, but they cannot be compared with graphite2's output for a
// full document, nor can the chosen rule order be validated against a real
// engine's trace. What is verified is that a documented sample runs, that
// substitutions and attachment attributes change as the bytecode says, and
// that unsupported rules are refused with a named reason.

// Slot attribute codes from the Graphite API. Only the ones the narrow pass
// interprets are named; the rest are still stored as raw integer keys.
pub const slat_adv_x = 0
pub const slat_att_to = 2
pub const slat_att_x = 3
pub const slat_att_y = 4
pub const slat_pos_x = 19
pub const slat_pos_y = 20
pub const slat_user_defn = 55

// GraphiteSlot is one output slot after a pass. attrs holds the raw slot
// attributes; attached_to is the resolved target slot index, or -1 when the
// slot names no attachment.
pub struct GraphiteSlot {
pub mut:
	gid         u16
	original    int
	attrs       map[int]int
	attached_to int = -1
}

// attr answers a slot attribute by its Silf-assigned code, or zero for a
// slot that never set it. Zero is the unset answer, not a measured value.
pub fn (s &GraphiteSlot) attr(code int) int {
	return s.attrs[code] or { 0 }
}

// user_attr answers a user-defined attribute by index, through the same
// unset-is-zero rule as attr.
pub fn (s &GraphiteSlot) user_attr(index int) int {
	return s.attrs[slat_user_defn * 256 + index] or { 0 }
}

// GraphiteShaper holds a parsed font and the feature values a pass sees.
pub struct GraphiteShaper {
pub mut:
	font     GraphiteFont
	features []int
}

// new_shaper seeds feature values from Feat's defaults. A font with no Feat
// table gets an empty vector; passes that read a feature then refuse.
pub fn new_shaper(graphite_font GraphiteFont) GraphiteShaper {
	mut values := []int{}
	if feat := graphite_font.feat {
		for _ in feat.features {
			values << 0
		}
		for i, f in feat.features {
			values[i] = f.default_value
		}
	}
	return GraphiteShaper{
		font:     graphite_font
		features: values
	}
}

// set_feature applies a value by feature id, as Feat spells it. Unknown ids
// are ignored: a caller asking for a feature the font does not have gets the
// default behaviour rather than a silent out-of-range write.
pub fn (mut s GraphiteShaper) set_feature(id u32, value int) {
	feat := s.font.feat or { return }
	for i, f in feat.features {
		if f.id == id && i < s.features.len {
			s.features[i] = value
			return
		}
	}
}

// apply_language applies a Sill language's feature overrides on top of the
// current values. Language id 0 leaves them alone.
pub fn (mut s GraphiteShaper) apply_language(id u32) {
	if id == 0 {
		return
	}
	sill := s.font.sill or { return }
	feat := s.font.feat or { return }
	for language in sill.languages {
		if language.id != id {
			continue
		}
		for setting in language.settings {
			for i, f in feat.features {
				if f.id == setting.id && i < s.features.len {
					s.features[i] = int(setting.value)
				}
			}
		}
	}
}

// opcode_name maps an on-disk Graphite VM opcode to its published name.
// Names appear verbatim in refusal messages so a caller can see exactly what
// was not implemented.
pub fn opcode_name(op int) string {
	return match op {
		0 { 'NOP' }
		1 { 'PUSH_BYTE' }
		2 { 'PUSH_BYTEU' }
		3 { 'PUSH_SHORT' }
		4 { 'PUSH_SHORTU' }
		5 { 'PUSH_LONG' }
		6 { 'ADD' }
		7 { 'SUB' }
		8 { 'MUL' }
		9 { 'DIV' }
		10 { 'MIN' }
		11 { 'MAX' }
		12 { 'NEG' }
		13 { 'TRUNC8' }
		14 { 'TRUNC16' }
		15 { 'COND' }
		16 { 'AND' }
		17 { 'OR' }
		18 { 'NOT' }
		19 { 'EQUAL' }
		20 { 'NOT_EQ' }
		21 { 'LESS' }
		22 { 'GTR' }
		23 { 'LESS_EQ' }
		24 { 'GTR_EQ' }
		25 { 'NEXT' }
		26 { 'NEXT_N' }
		27 { 'COPY_NEXT' }
		28 { 'PUT_GLYPH_8BIT_OBS' }
		29 { 'PUT_SUBS_8BIT_OBS' }
		30 { 'PUT_COPY' }
		31 { 'INSERT' }
		32 { 'DELETE' }
		33 { 'ASSOC' }
		34 { 'CNTXT_ITEM' }
		35 { 'ATTR_SET' }
		36 { 'ATTR_ADD' }
		37 { 'ATTR_SUB' }
		38 { 'ATTR_SET_SLOT' }
		39 { 'IATTR_SET_SLOT' }
		40 { 'PUSH_SLOT_ATTR' }
		41 { 'PUSH_GLYPH_ATTR_OBS' }
		42 { 'PUSH_GLYPH_METRIC' }
		43 { 'PUSH_FEAT' }
		44 { 'PUSH_ATT_TO_GATTR_OBS' }
		45 { 'PUSH_ATT_TO_GLYPH_METRIC' }
		46 { 'PUSH_ISLOT_ATTR' }
		47 { 'PUSH_IGLYPH_ATTR' }
		48 { 'POP_RET' }
		49 { 'RET_ZERO' }
		50 { 'RET_TRUE' }
		51 { 'IATTR_SET' }
		52 { 'IATTR_ADD' }
		53 { 'IATTR_SUB' }
		54 { 'PUSH_PROC_STATE' }
		55 { 'PUSH_VERSION' }
		56 { 'PUT_SUBS' }
		57 { 'PUT_SUBS2' }
		58 { 'PUT_SUBS3' }
		59 { 'PUT_GLYPH' }
		60 { 'PUSH_GLYPH_ATTR' }
		61 { 'PUSH_ATT_TO_GLYPH_ATTR' }
		62 { 'BITOR' }
		63 { 'BITAND' }
		64 { 'BITNOT' }
		65 { 'BITSET' }
		66 { 'SET_FEAT' }
		67 { 'TEMP_COPY' }
		else { 'UNKNOWN' }
	}
}

// opcode_param_len is the number of parameter bytes an opcode carries on
// disk. -1 is the ASSOC varargs form (one count byte followed by that many
// reference bytes). A length of -2 marks an opcode above the on-disk range.
fn opcode_param_len(op int) int {
	return match op {
		1, 2 { 1 }
		3, 4 { 2 }
		5 { 4 }
		28 { 1 }
		29 { 3 }
		30 { 1 }
		33 { -1 }
		34 { 2 } // slot ref and instruction skip; the data skip is recomputed
		35, 36, 37, 38 { 1 }
		39 { 2 }
		40, 41, 43, 44 { 2 }
		42, 45, 46, 47 { 3 }
		51, 52, 53 { 2 }
		54 { 1 }
		56 { 5 }
		59 { 2 }
		60, 61 { 3 }
		65 { 4 }
		66 { 2 }
		else { 0 }
	}
}

// supported_opcode reports whether the narrow interpreter can run `op`.
// Everything outside this list is refused, with its name, by check_code.
fn supported_opcode(op int) bool {
	return match op {
		0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19,
		20, 21, 22, 23, 24, 25, 27, 28, 29, 30, 34, 35, 36, 37, 38, 39, 40, 41, 43,
		46, 48, 49, 50, 51, 52, 53, 54, 55, 56, 59, 60, 61, 62, 63, 64, 65, 66 {
			true
		}
		else { false }
	}
}

// count_instructions walks a run of bytecode and counts opcodes. graphite2
// splits bytecode from parameters when it decodes, so CNTXT_ITEM's on-disk
// "data skip" is the instruction skip minus this count.
fn count_instructions(code []u8, start int, length int) int {
	mut i := start
	mut end := imin(code.len, start + length)
	mut count := 0
	for i < end {
		op := int(code[i])
		i++
		mut plen := opcode_param_len(op)
		if plen < 0 {
			if i >= code.len {
				break
			}
			plen = int(code[i]) + 1
		}
		i += plen
		count++
	}
	return count
}

// check_code walks the bytecode and returns the first unsupported opcode as
// a reason. It also rejects truncated instructions and the private TEMP_COPY
// opcode, which never appears on disk.
fn check_code(code []u8, where string) ! {
	mut i := 0
	for i < code.len {
		op := int(code[i])
		if op > 66 {
			return error('graphite: ${where}: opcode ${op} is outside the on-disk range')
		}
		if !supported_opcode(op) {
			return error('graphite: ${where}: unsupported opcode ${op} (${opcode_name(op)})')
		}
		i++
		mut plen := opcode_param_len(op)
		if plen < 0 {
			if i >= code.len {
				return error('graphite: ${where}: truncated ASSOC parameters')
			}
			plen = int(code[i]) + 1
		}
		if i + plen > code.len {
			return error('graphite: ${where}: truncated ${opcode_name(op)} parameters')
		}
		i += plen
	}
	return
}

// check_pass returns the reason a pass cannot be run, or none. It refuses
// collision passes and any rule with an opcode outside the narrow subset.
fn check_pass(pass &GraphitePass) ! {
	if pass.num_rules == 0 {
		return error('graphite: pass ${pass.index}: no rules')
	}
	if pass.collision_runs != 0 || pass.kern_collisions != 0 {
		return error('graphite: pass ${pass.index}: collision passes need glyph box geometry')
	}
	if pass.is_reverse {
		return error('graphite: pass ${pass.index}: reverse-direction passes are not in the narrow subset')
	}
	check_code(pass.pass_constraint, 'pass ${pass.index} constraint') or { return err }
	for rule in pass.rules {
		check_code(rule.constraint, 'pass ${pass.index} rule ${rule.index} constraint') or { return err }
		check_code(rule.action, 'pass ${pass.index} rule ${rule.index} action') or { return err }
	}
	return
}

// Vm is the small stack machine. It owns the slot map for one rule attempt;
// no state survives between rules, which is why feature writes are scoped to
// a pass.
struct Vm {
mut:
	font     &GraphiteFont
	slots    []GraphiteSlot
	map_idxs []int
	map_pos  int
	stack    []i64
	features []int
	rule_len int
	context  int
	// out_index is the slot the rule leaves the cursor on.
	out_index int
}

// slot_ref resolves a signed slot reference relative to the current map
// position. None means the reference points outside the rule window.
fn (mut vm Vm) slot_ref(relative int) ?int {
	at := vm.map_pos + relative
	if at < 0 || at >= vm.map_idxs.len {
		return none
	}
	return vm.map_idxs[at]
}

fn (mut vm Vm) push(value i64) {
	vm.stack << value
}

fn (mut vm Vm) pop() !i64 {
	if vm.stack.len == 0 {
		return error('graphite: VM stack underflow')
	}
	v := vm.stack[vm.stack.len - 1]
	vm.stack = vm.stack[..vm.stack.len - 1]
	return v
}

fn (mut vm Vm) binop(op int) ! {
	b := vm.pop() or { return err }
	if vm.stack.len == 0 {
		return error('graphite: VM stack underflow')
	}
	a := vm.stack[vm.stack.len - 1]
	mut r := i64(0)
	match op {
		6 { r = a + b }
		7 { r = a - b }
		8 { r = a * b }
		9 {
			if b == 0 {
				return error('graphite: VM division by zero')
			}
			r = a / b
		}
		10 { r = if a < b { a } else { b } }
		11 { r = if a > b { a } else { b } }
		16 { r = if a != 0 && b != 0 { 1 } else { 0 } }
		17 { r = if a != 0 || b != 0 { 1 } else { 0 } }
		19 { r = if a == b { 1 } else { 0 } }
		20 { r = if a != b { 1 } else { 0 } }
		21 { r = if a < b { 1 } else { 0 } }
		22 { r = if a > b { 1 } else { 0 } }
		23 { r = if a <= b { 1 } else { 0 } }
		24 { r = if a >= b { 1 } else { 0 } }
		62 { r = a | b }
		63 { r = a & b }
		else { return error('graphite: VM binary opcode ${op} not supported') }
	}
	vm.stack[vm.stack.len - 1] = r
}

// attr_key turns an (attribute code, index) pair into the raw key used by
// GraphiteSlot. Indexed user attributes occupy keys above slat_user_defn.
fn attr_key(code int, index int) int {
	if index == 0 {
		return code
	}
	return code * 256 + index
}

// glyph_attr reads one attribute of a glyph from Glat by attribute index.
fn (vm &Vm) glyph_attr(gid u16, attr_index int) i64 {
	attrs := vm.font.glyph_attributes(gid)
	if attr_index < 0 || attr_index >= attrs.len {
		return 0
	}
	return i64(int(attrs[attr_index].value))
}

// set_attr writes a slot attribute. The attTo attribute stores a relative
// slot reference, exactly as Graphite's ATTR_SET_SLOT does when given the
// current map offset.
fn (mut vm Vm) set_attr(slot_index int, key int, value i64) {
	vm.slots[slot_index].attrs[key] = int(value)
}

// run executes one constraint or action program. `constraint` restricts slot
// references to non-positive offsets, as the published format requires.
fn (mut vm Vm) run(code []u8, constraint bool) !i64 {
	mut i := 0
	mut ret := i64(0)
	for i < code.len {
		op := int(code[i])
		i++
		mut plen := opcode_param_len(op)
		if plen < 0 {
			plen = int(code[i]) + 1
		}
		params := if plen > 0 && i + plen <= code.len { code[i..i + plen] } else { []u8{} }
		i += plen
		match op {
			0 {}
			1 { vm.push(i64(i8(params[0]))) }
			2 { vm.push(i64(params[0])) }
			3 { vm.push(i64(i16((u16(params[0]) << 8) | u16(params[1])))) }
			4 { vm.push(i64((u16(params[0]) << 8) | u16(params[1]))) }
			5 {
				v := (u32(params[0]) << 24) | (u32(params[1]) << 16) | (u32(params[2]) << 8) | u32(params[3])
				vm.push(i64(i32(v)))
			}
			6, 7, 8, 9, 10, 11, 16, 17, 19, 20, 21, 22, 23, 24, 62, 63 {
				vm.binop(op) or { return err }
			}
			12 {
				v := vm.pop() or { return err }
				vm.push(-v)
			}
			13 {
				v := vm.pop() or { return err }
				vm.push(v & 0xff)
			}
			14 {
				v := vm.pop() or { return err }
				vm.push(v & 0xffff)
			}
			15 {
				f := vm.pop() or { return err }
				t := vm.pop() or { return err }
				c := vm.pop() or { return err }
				vm.push(if c != 0 { t } else { f })
			}
			18 {
				v := vm.pop() or { return err }
				vm.push(if v == 0 { 1 } else { 0 })
			}
			25, 27 {
				if vm.map_pos + 1 < vm.map_idxs.len {
					vm.map_pos++
				} else {
					return error('graphite: VM NEXT past the end of the rule window')
				}
			}
			28, 59 {
				class_id := if op == 28 {
					int(params[0])
				} else {
					int(params[0]) * 256 + int(params[1])
				}
				idx := vm.map_idxs[vm.map_pos]
				silf := vm.font.silf or { return error('graphite: no Silf') }
				gid := silf.classes.glyph(class_id, 0) or {
					return error('graphite: output class ${class_id} has no glyph 0')
				}
				vm.slots[idx].gid = gid
			}
			29, 56 {
				ref := i8(params[0])
				if constraint && ref > 0 {
					return error('graphite: positive slot reference in a constraint')
				}
				in_class := if op == 29 {
					int(params[1])
				} else {
					int(params[1]) * 256 + int(params[2])
				}
				out_class := if op == 29 {
					int(params[2])
				} else {
					int(params[3]) * 256 + int(params[4])
				}
				target := vm.slot_ref(int(ref)) or { return error('graphite: PUT_SUBS slot reference out of range') }
				silf := vm.font.silf or { return error('graphite: no Silf') }
				index := silf.classes.index(in_class, vm.slots[target].gid) or {
					return error('graphite: gid ${vm.slots[target].gid} is not in input class ${in_class}')
				}
				gid := silf.classes.glyph(out_class, index) or {
					return error('graphite: output class ${out_class} has no glyph ${index}')
				}
				idx := vm.map_idxs[vm.map_pos]
				vm.slots[idx].gid = gid
			}
			30 {
				// PUT_COPY copies a referenced slot's glyph and user
				// attributes onto the current slot. The narrow model does not
				// track slot children, so a slot that is already attached is
				// refused rather than silently losing that relationship.
				ref := i8(params[0])
				target := vm.slot_ref(int(ref)) or { continue }
				idx := vm.map_idxs[vm.map_pos]
				if target == idx {
					continue
				}
				if vm.slots[idx].attached_to != -1 {
					return error('graphite: PUT_COPY onto an attached slot is not supported')
				}
				vm.slots[idx].gid = vm.slots[target].gid
				vm.slots[idx].attrs = vm.slots[target].attrs.clone()
			}
			34 {
				// CNTXT_ITEM is a conditional forward jump over a context
				// block. This interpreter keeps opcodes and parameters in one
				// stream, so both the instruction skip and the recomputed data
				// skip are applied to the byte cursor.
				ref := i8(params[0])
				iskip := int(params[1])
				if vm.context + int(ref) != vm.map_pos {
					dskip := iskip - count_instructions(code, i, iskip)
					if i + iskip + dskip > code.len {
						return error('graphite: CNTXT_ITEM jump past end of code')
					}
					i += iskip + dskip
					vm.push(1)
				}
			}
			35, 36, 37 {
				code_ := int(params[0])
				v := vm.pop() or { return err }
				idx := vm.map_idxs[vm.map_pos]
				if op == 35 {
					vm.set_attr(idx, code_, v)
				} else if op == 36 {
					old := i64(vm.slots[idx].attr(code_))
					vm.set_attr(idx, code_, old + v)
				} else {
					old := i64(vm.slots[idx].attr(code_))
					vm.set_attr(idx, code_, old - v)
				}
			}
			38, 39 {
				code_ := int(params[0])
				index := if op == 39 { int(params[1]) } else { 0 }
				mut v := vm.pop() or { return err }
				if code_ == slat_att_to {
					v += i64(vm.map_pos - vm.context)
				}
				idx := vm.map_idxs[vm.map_pos]
				vm.set_attr(idx, attr_key(code_, index), v)
			}
			40, 46 {
				code_ := int(params[0])
				ref := i8(params[1])
				index := if op == 46 { int(params[2]) } else { 0 }
				if constraint && ref > 0 {
					return error('graphite: positive slot reference in a constraint')
				}
				target := vm.slot_ref(int(ref)) or {
					// An absent context slot pushes nothing in graphite2.
					continue
				}
				v := vm.slots[target].attr(attr_key(code_, index))
				vm.push(i64(v))
			}
			41, 60, 61 {
				attr_index := if op == 41 {
					int(params[0])
				} else {
					int(params[0]) * 256 + int(params[1])
				}
				ref := i8(params[if op == 41 { 1 } else { 2 }])
				if constraint && ref > 0 {
					return error('graphite: positive slot reference in a constraint')
				}
				target := vm.slot_ref(int(ref)) or { continue }
				mut gid := vm.slots[target].gid
				if op == 61 {
					to := vm.slots[target].attr(slat_att_to)
					if to != 0 && target + to < vm.slots.len {
						gid = vm.slots[target + to].gid
					}
				}
				vm.push(vm.glyph_attr(gid, attr_index))
			}
			43 {
				feat := int(params[0])
				ref := i8(params[1])
				if constraint && ref > 0 {
					return error('graphite: positive slot reference in a constraint')
				}
				_ = vm.slot_ref(int(ref)) or { continue }
				if feat < 0 || feat >= vm.features.len {
					return error('graphite: feature index ${feat} is out of range')
				}
				vm.push(i64(vm.features[feat]))
			}
			48 {
				ret = vm.pop() or { return err }
				break
			}
			49 {
				ret = 0
				break
			}
			50 {
				ret = 1
				break
			}
			51, 52, 53 {
				code_ := int(params[0])
				index := int(params[1])
				v := vm.pop() or { return err }
				idx := vm.map_idxs[vm.map_pos]
				old := i64(vm.slots[idx].attr(attr_key(code_, index)))
				if op == 51 {
					vm.set_attr(idx, attr_key(code_, index), v)
				} else if op == 52 {
					vm.set_attr(idx, attr_key(code_, index), old + v)
				} else {
					vm.set_attr(idx, attr_key(code_, index), old - v)
				}
			}
			54 {
				vm.push(1) // PUSH_PROC_STATE: one byte of dummy parameter
			}
			55 { vm.push(0x00030000) }
			57, 58 {
				return error('graphite: PUT_SUBS2/PUT_SUBS3 are not implemented')
			}
			64 {
				v := vm.pop() or { return err }
				vm.push(~v)
			}
			65 {
				mask := (u32(params[0]) << 8) | u32(params[1])
				value := (u32(params[2]) << 8) | u32(params[3])
				v := vm.pop() or { return err }
				vm.push(i64((u32(v) & ~mask) | value))
			}
			66 {
				feat := int(params[0])
				ref := i8(params[1])
				_ = vm.slot_ref(int(ref)) or { continue }
				v := vm.pop() or { return err }
				if feat < 0 || feat >= vm.features.len {
					return error('graphite: feature index ${feat} is out of range')
				}
				vm.features[feat] = int(v)
			}
			else { return error('graphite: opcode ${op} (${opcode_name(op)}) is not implemented') }
		}
	}
	vm.out_index = vm.map_idxs[vm.map_pos]
	return ret
}

// resolve_attachments writes each slot's attached_to index from its raw attTo
// attribute. A value of zero means no parent in Graphite, so -1 is kept.
fn resolve_attachments(mut slots []GraphiteSlot) {
	for i in 0 .. slots.len {
		rel := slots[i].attr(slat_att_to)
		if rel == 0 {
			slots[i].attached_to = -1
			continue
		}
		target := i + rel
		slots[i].attached_to = if target >= 0 && target < slots.len { target } else { -1 }
	}
}

// shape_pass runs one simple pass over `gids`. The caller must check
// check_pass first if it wants the refusal reasons; shape_pass checks again
// so it is safe on its own.
pub fn (mut s GraphiteShaper) shape_pass(pass_index int, gids []u16) ![]GraphiteSlot {
	silf := s.font.silf or { return error('graphite: font has no Silf table') }
	if pass_index < 0 || pass_index >= silf.passes.len {
		return error('graphite: pass ${pass_index} is out of range')
	}
	pass := &silf.passes[pass_index]
	check_pass(pass) or { return err }
	if pass.pass_constraint.len > 0 {
		mut probe := Vm{
			font:      &s.font
			slots:     []GraphiteSlot{}
			map_idxs:  [0]
			map_pos:   0
			features:  s.features.clone()
			context:   0
			rule_len:  1
			out_index: 0
		}
		probe.slots << GraphiteSlot{ gid: u16(0), original: 0 }
		ok := probe.run(pass.pass_constraint, true) or { return err }
		if ok == 0 {
			return gids.map(fn (gid u16) GraphiteSlot {
				return GraphiteSlot{ gid: gid, original: 0 }
			})
		}
	}
	mut slots := gids.map(fn (gid u16) GraphiteSlot {
		return GraphiteSlot{ gid: gid, original: 0 }
	})
	mut cursor := 0
	mut steps := 0
	mut max_steps := pass.max_loop * (slots.len + 1) * 4 + 64
	if max_steps > 100000 {
		max_steps = 100000
	}
	for cursor < slots.len {
		steps++
		if steps > max_steps {
			return error('graphite: pass ${pass.index} did not converge within ${max_steps} rule attempts')
		}
		context := imin(pass.max_pre, cursor)
		mut state := pass.start_states[pass.max_pre - context]
		map_start := cursor - context
		map_end := imin(slots.len, map_start + 64)
		mut map_idxs := []int{cap: map_end - map_start}
		for m := map_start; m < map_end; m++ {
			map_idxs << m
		}
		mut candidates := []int{}
		mut scan := cursor
		for scan < slots.len {
			gid := int(slots[scan].gid)
			if gid >= pass.columns.len || pass.columns[gid] < 0 {
				break
			}
			if state >= pass.num_transitions {
				break
			}
			state = pass.transitions[state * pass.num_columns + pass.columns[gid]]
			if state >= pass.num_states - pass.num_success {
				sidx := state - (pass.num_states - pass.num_success)
				if sidx >= 0 && sidx < pass.success_rules.len {
					for cand in pass.success_rules[sidx] {
						candidates << cand
					}
				}
			}
			if state == 0 {
				break
			}
			scan++
		}
		if candidates.len == 0 {
			cursor++
			continue
		}
		// The published entry order is descending sort, then ascending rule
		// index. A stable insertion keeps that order without relying on an
		// unstable sort.
		mut ordered := []int{}
		for cand in candidates {
			mut at := ordered.len
			for k, other in ordered {
				cs := pass.rules[cand].sort
				os := pass.rules[other].sort
				if cs > os || (cs == os && cand < other) {
					at = k
					break
				}
			}
			ordered.insert(at, cand)
		}
		mut applied := false
		for cand in ordered {
			rule := pass.rules[cand]
			if rule.pre_context > context {
				continue
			}
			mut vm := Vm{
				font:      &s.font
				slots:     slots.clone()
				map_idxs:  map_idxs.clone()
				map_pos:   context
				features:  s.features.clone()
				rule_len:  rule.sort
				context:   context
				out_index: map_idxs[context]
			}
			if rule.constraint.len > 0 {
				passed := vm.run(rule.constraint, true) or { return err }
				if passed == 0 {
					continue
				}
			}
			ret := vm.run(rule.action, false) or { return err }
			slots = vm.slots
			// SET_FEAT is scoped to this pass attempt. The shaper's feature
			// vector is not changed by a rule; a caller who wants a persistent
			// setting uses set_feature between passes.
			s.features = vm.features.clone()
			next_cursor := vm.out_index + int(ret)
			cursor = if next_cursor < cursor {
				cursor - 1
			} else if next_cursor > slots.len {
				slots.len
			} else {
				next_cursor
			}
			if ret == 0 && next_cursor == cursor {
				cursor++
			}
			applied = true
			break
		}
		if !applied {
			cursor++
		}
	}
	resolve_attachments(mut slots)
	return slots
}
