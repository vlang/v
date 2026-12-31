// Each function has a private instruction range and a separate error slot.
// x29 points at 64 eight-byte locals. Expression temporaries use 16-byte
// pushes so calls always observe Apple's required stack alignment.
enum Insn : uint {
    Push = 0xf81f0fe0, Pop = 0xf84107e0, Load = 0xf94003a0, Store = 0xf90003a0,
    Call = 0x94000000, Branch = 0x14000000, Literal = 0x10000040,
    AddressLow = 0xfe000000, AddressHigh = 0xfe010000,
    CallPuts = 0xff000001, CallPrintf, CallMalloc, CallStrcmp, CallStrlen, CallErrno,
    CallCreate, CallJoin, CallDetach, CallSemaphore, CallWait, CallSignal, CallMutexInit
};

struct Builder {
    Input b;
    uint i, pc, limit, error, locals, reloc_count, file;
    uint names[64];
    bool writable[64];
    uint types[64];
    uint type, mut_args;
    uint fallible, unsafe_depth, guard, function_id;
};

GPU_NOINLINE void emit(LOCAL Builder &c, uint insn) {
    if (c.pc == c.limit) c.error = 11;
    else c.b.code[c.pc++] = insn;
}

// A value just materialized in w0 can be consumed without a stack round trip.
// Use this only for expression operands, never across control flow or varargs.
GPU void pop_value(LOCAL Builder &c, uint reg) {
    if (!c.error && c.b.code[c.pc-1] == Push) {
        c.pc--;
        if (reg) emit(c, 0xaa0003e0 | reg); // mov xN, x0
    } else emit(c, Pop | reg);
}

GPU void epilogue(LOCAL Builder &c) {
    emit(c, 0x910803bf); // add sp, x29, #512 (also discard pending operands)
    emit(c, 0xa8c17bfd); // ldp x29, x30, [sp], #16
    emit(c, 0xd65f03c0); // ret
}

GPU void return_none(LOCAL Builder &c) {
    emit(c, 0xd2800028); // mov x8, #1
    emit(c, 0x52800000);
    epilogue(c);
}

GPU int lookup(LOCAL Builder &c, uint name) {
    for (uint j = c.locals; j; j--)
        if (same(c.b, name, c.names[j-1]) ||
            (c.b.tokens[c.names[j-1]].kind == ':' && word(c.b, name, "index"))) return int(j-1);
    return -1;
}

GPU bool indirect(LOCAL Builder &c, uint slot) {
    return slot < 32 && (c.mut_args & (1u << slot));
}

GPU void load_local(LOCAL Builder &c, uint slot, uint reg) {
    // A native output argument can overwrite just the low word of a slot.
    bool word_slot = underlying_integer(c.types[slot]) == I32;
    if (word_slot && !indirect(c, slot)) {
        emit(c, 0xb98003a0 | (slot << 11) | reg); // ldrsw xN, [x29, #slot*8]
        return;
    }
    emit(c, Load | (slot << 10) | reg);
    if (indirect(c, slot)) emit(c, (word_slot ? 0xb9800000 : 0xf9400000) | (reg << 5) | reg);
}

GPU void store_local(LOCAL Builder &c, uint slot) {
    if (indirect(c, slot)) {
        emit(c, Load | (slot << 10) | 9);
        emit(c, 0xf9000120); // str x0, [x9]
    } else emit(c, Store | (slot << 10));
}

enum { Negate = 512, Not, Complement, Dereference, Receive, Capacity, Fill, RowCount, Group, IsNil, Selected, UnsafeExpr, TakeAddress, Invoke, SpawnInvoke, Spread, InvokePointer, Index, Prefix, ArrayLiteral, Fallback, ErrorFallback, MakeError, RequiredFields, Instance, CastValue, Contains, NotContains };
GPU uint precedence(uint op) {
    switch (op) {
        case Or: return 1;
        case And: return 2;
        case Contains: case NotContains: case Eq: case Ne: case '<': case '>': case Le: case Ge: return 3;
        case '+': case '-': case '|': case '^': return 4;
        case '*': case '/': case '%': case '&': case Append: case RightShift: return 5;
        default: return 0;
    }
}

struct Operator {
    uint kind, target, commas;
};

GPU void library_call(LOCAL Builder &c, uint call) {
    c.reloc_count++;
    emit(c, call);
}

// Search backwards through the array. Save both operands and the index
// across calls to strcmp. x0 is the needle and x1 the string array.
GPU_NOINLINE void contains_string(LOCAL Builder &c) {
    emit(c, 0xd10083ff); // sub sp, sp, #32
    emit(c, 0xa90007e0); // stp x0, x1, [sp]
    emit(c, 0xf9400022); // ldr x2, [x1]
    emit(c, 0xf9000be2);
    emit(c, 0xf9400be2); // loop: ldr x2, [sp, #16]
    emit(c, 0xb4000142); // cbz x2, missing
    emit(c, 0xd1000442);
    emit(c, 0xf9000be2);
    emit(c, 0xa94007e0);
    emit(c, 0x8b020c21);
    emit(c, 0xf9400421); // ldr x1, [x1, #8]
    library_call(c, CallStrcmp);
    emit(c, 0x35ffff00); // cbnz w0, loop
    emit(c, 0x52800020);
    emit(c, Branch | 2);
    emit(c, 0x52800000);
    emit(c, 0x910083ff);
}

// Each map has a head pointer and count. Nodes hold a key, value and next pointer.
GPU void empty_map(LOCAL Builder &c) {
    emit(c, 0x52800200); // mov w0, #16
    library_call(c, CallMalloc);
    emit(c, 0xf900001f);
    emit(c, 0xf900041f);
}

// Search for key x0 in map x1. Return the value in x0, the node (or null)
// in x1 and the address of its incoming link in x2 for deletion.
GPU_NOINLINE void find_key(LOCAL Builder &c, uint key) {
    emit(c, Push);
    emit(c, 0xf90007e1); // loop: str x1, [sp, #8]
    emit(c, 0xf9400021); // ldr x1, [x1]
    emit(c, 0xb4000121); // cbz x1, missing
    emit(c, 0xf94003e0);
    emit(c, 0xf9400021);
    if (key == Str) library_call(c, CallStrcmp);
    else emit(c, 0xca010000); // eor x0, x0, x1
    emit(c, 0xf94007e2); // ldr x2, [sp, #8]
    emit(c, 0xf9400041); // ldr x1, [x2]
    emit(c, key == Str ? 0x340000a0 : 0xb40000a0); // cbz w0 or x0, found
    emit(c, 0x91004021); // add x1, x1, #16
    emit(c, 0x17fffff6); // b loop
    emit(c, 0x52800000);
    emit(c, Branch | 2);
    emit(c, 0xf9400420); // found: ldr x0, [x1, #8]
    emit(c, 0xf94007e2); // incoming link, including the tail link on a miss
    emit(c, 0x910043ff);
}

GPU void delete_key(LOCAL Builder &c, uint slot, uint field, uint key) {
    load_local(c, slot, 1);
    if (field < EmbeddedOffset) emit(c, 0xf9400021 | (field << 10));
    emit(c, Push | 1);
    find_key(c, key);
    emit(c, Pop | 3);
    emit(c, 0xb40000c1); // cbz x1, done
    emit(c, 0xf9400820); // ldr x0, [x1, #16]
    emit(c, 0xf9000040); // str x0, [x2]
    emit(c, 0xf9400460); // ldr x0, [x3, #8]
    emit(c, 0xd1000400); // sub x0, x0, #1
    emit(c, 0xf9000460); // str x0, [x3, #8]
}

GPU_NOINLINE void set_key(LOCAL Builder &c, uint key) {
    // [sp] holds the key. Save the value while looking it up.
    emit(c, Push);
    emit(c, 0xf9400be0);
    emit(c, 0xf9400fe1); // map saved alongside the key
    find_key(c, key);
    emit(c, 0xb50001c1); // cbnz x1, update
    emit(c, Push | 2);
    emit(c, 0x52800300); // mov w0, #24
    library_call(c, CallMalloc);
    emit(c, Pop | 2);
    // Append at the link found by the lookup to preserve insertion order.
    emit(c, 0xf9400fe1); // ldr x1, [sp, #24]
    emit(c, 0xf900081f); // node.next = null
    emit(c, 0xf9000040); // *link = node
    emit(c, 0xf9400423);
    emit(c, 0x91000463);
    emit(c, 0xf9000423); // count++
    emit(c, 0xf9400be2);
    emit(c, 0xf9000002); // node.key = key
    emit(c, 0xaa0003e1);
    emit(c, Pop); // update: value
    emit(c, 0xf9000420);
    emit(c, 0x910043ff);
}

GPU bool index_type(uint type) {
    type = underlying_integer(type);
    return type == Int || type == I32;
}

GPU bool narrow_type(uint type) {
    type = underlying_integer(type);
    return type == U8 || type == I8 || type == I16 || type == U16;
}

// Keep signed values sign-extended in every eight-byte expression slot.
GPU void narrow_integer(LOCAL Builder &c, uint type) {
    type = underlying_integer(type);
    if (type == U8) emit(c, 0x12001c00);
    if (type == I8) emit(c, 0x93401c00); // sxtb x0, w0
    if (type == I16) emit(c, 0x93403c00); // sxth x0, w0
    if (type == I32) emit(c, 0x93407c00); // sxtw x0, w0
    if (type == U16) emit(c, 0x53003c00); // uxth w0, w0
}

// All lookup paths put the key in x0. Normalize untyped integers to
// the declared width before comparing or storing the full eight-byte slot.
GPU bool prepare_key(LOCAL Builder &c, uint key, uint actual) {
    if (underlying_integer(actual) == underlying_integer(key)) return true;
    if (actual != Int || !integer_alias(key)) return false;
    if (underlying_integer(key) == U32) emit(c, 0x2a0003e0); // mov w0, w0
    else narrow_integer(c, key);
    return true;
}

// Plain scalar fields have canonical eight-byte slots. A reference comparison
// can compare their contents directly without following nested pointers.
GPU_NOINLINE void compare_record_fields(LOCAL Builder &c, Function f) {
    if (!record_fields(f) || (f.attributes & (EmbedsRecord | EmbedsError | UnionStorage | HasPinnedField))) return;
    uint i = f.body;
    for (uint j = 0; j < record_fields(f); j++) {
        field_section(c.b, i, false);
        i++;
        uint type = read_type(c.b, i, false, f.file);
        if (!signed_type(type) && !unsigned_type(type) && type != Bool && !enum_type(type)) return;
        i = after_field(c.b, field_default(c.b, i, type));
    }
    // The caller compared the addresses. Preserve those flags for aliases
    // and nil. Otherwise leave Z set only if every pair of fields matched.
    emit(c, 0x54000140); // b.eq done
    emit(c, 0xb4000120); // cbz x0, done
    emit(c, 0xb4000101); // cbz x1, done
    emit(c, 0x52800002 | (record_fields(f) << 5));
    emit(c, 0xf8408403); // loop: ldr x3, [x0], #8
    emit(c, 0xf8408424); // ldr x4, [x1], #8
    emit(c, 0xeb04007f); // cmp x3, x4
    emit(c, 0x54000061); // b.ne done
    emit(c, 0x71000442); // subs w2, w2, #1
    emit(c, 0x54ffff61); // b.ne loop
}

GPU void emit_call(LOCAL Builder &c, uint fn) {
    if (c.b.functions[fn].external) c.reloc_count++;
    emit(c, Call | fn);
}

// V calls and stack slots carry the IEEE bits in general-purpose registers.
// Only the generated arithmetic uses the arm64 scalar floating-point unit.
GPU void float_operand(LOCAL Builder &c, uint from, uint to, uint reg) {
    uint pair = reg * 33; // source and destination have the same register number
    if (float_type(from)) {
        emit(c, (from == F64 ? 0x9e670000 : 0x1e270000) | pair); // fmov
        if (from != to) emit(c, (to == F64 ? 0x1e22c000 : 0x1e624000) | pair); // fcvt
    } else {
        // Signed integer slots are already sign extended, even for i16 and i32.
        emit(c, 0x9e220000 | (to == F64 ? 1u << 22 : 0) |
                (unsigned_type(from) ? 1u << 16 : 0) | pair); // scvtf or ucvtf
    }
}

GPU void float_result(LOCAL Builder &c, uint type) {
    emit(c, type == F64 ? 0x9e660000 : 0x1e260000); // fmov x0, d0 or w0, s0
    c.type = type;
}

GPU_NOINLINE uint float_binary(LOCAL Builder &c, Operator pending) {
    uint left = pending.target, right = c.type, op = pending.kind;
    if ((!float_type(left) && !signed_type(left) && !unsigned_type(left)) ||
        (!float_type(right) && !signed_type(right) && !unsigned_type(right))) return 18;
    uint type = left == F64 || right == F64 ? F64 : F32;
    uint precision = type == F64 ? 1u << 22 : 0;
    pop_value(c, 1);
    pop_value(c, 0);
    float_operand(c, left, type, 0);
    float_operand(c, right, type, 1);
    if (precedence(op) == 3) {
        // Invert for CSET. MI and LS exclude unordered comparisons with NaN.
        uint cond = op == Eq ? 1 : op == Ne ? 0 : op == '<' ? 5 :
                    op == '>' ? 13 : op == Le ? 8 : 11;
        emit(c, 0x1e212000 | precision); // fcmp
        emit(c, 0x1a9f07e0 | (cond << 12));
        c.type = Bool;
    } else {
        if (op != '+' && op != '-' && op != '*' && op != '/') return 18;
        uint operation = op == '*' ? 0 : op == '/' ? 1 : op == '+' ? 2 : 3;
        emit(c, 0x1e210800 | precision | (operation << 12));
        float_result(c, type);
    }
    return c.error;
}

// The stack holds either one string for replacement or two for concatenation.
// Both operations return a fresh NUL-terminated value, leaving the inputs intact.
GPU_NOINLINE void copy_string(LOCAL Builder &c, uint from = 0, uint to = 0) {
    emit(c, 0xf94003e0); // ldr x0, [sp]
    library_call(c, CallStrlen);
    if (!from) {
        emit(c, Push);
        emit(c, 0xf94013e0); // ldr x0, [sp, #32]
        library_call(c, CallStrlen);
        emit(c, Pop | 1);
        emit(c, 0x8b010000); // add x0, x0, x1
    }
    emit(c, 0x91000400); // add x0, x0, #1
    library_call(c, CallMalloc);
    emit(c, 0xaa0003e3); // mov x3, x0
    if (!from) emit(c, Pop | 2);
    emit(c, Pop | 1);
    if (!from) {
        emit(c, 0x38401424); // left: ldrb w4, [x1], #1
        emit(c, 0x34000064); // cbz w4, right
        emit(c, 0x38001464); // strb w4, [x3], #1
        emit(c, 0x17fffffd); // b left
        emit(c, 0xaa0203e1); // right: mov x1, x2
    }
    emit(c, 0x38401424); // loop: ldrb w4, [x1], #1
    if (from) {
        emit(c, 0x7100009f | (from << 10)); // cmp w4, #from
        emit(c, 0x52800005 | (to << 5)); // mov w5, #to
        emit(c, 0x1a8400a4); // csel w4, w5, w4, eq
    }
    emit(c, 0x38001464); // strb w4, [x3], #1
    emit(c, from ? 0x35ffff64 : 0x35ffffc4); // cbnz w4, loop
}

static_assert(Push == push && Pop == pop && CallMalloc == call_malloc, "array instruction ABI");

// Transfer the body worker's instruction range to the V array emitter.
GPU ArrayCode array_code(LOCAL Builder &c) {
    return ArrayCode{c.b.code, c.pc, c.limit, c.error, c.reloc_count};
}

GPU void finish_array(LOCAL Builder &c, ArrayCode a) {
    c.pc = a.pc;
    c.error = a.err;
    c.reloc_count = a.relocs;
}

GPU_NOINLINE uint reduce_op(LOCAL Builder &c, Operator pending) {
    uint op = pending.kind;
    if (op == Dereference) {
        if (record_link(c.type) || slot_value(c.type)) {
            if (!c.unsafe_depth) return 21;
            pop_value(c, 0);
            ArrayCode a = array_code(c);
            union_load(a, slot_layout(c.b, c.type));
            finish_array(c, a);
            emit(c, Push);
            c.type = record_link(c.type) ? link_target(c.type) : slot_value(c.type);
            return c.error;
        }
        if (map_reference(c.type)) {
            c.type = map_read_type(c.type);
            return 0;
        }
        if (!sum_ref(c.type)) return 18;
        c.type = SumBase + sum_id(c.type);
        return 0;
    }
    if (op == RightShift) {
        uint left = underlying_integer(pending.target);
        if ((left != U32 && left != U64 && left != Int && left != I32 && left != Wide) ||
            (!unsigned_type(c.type) && !signed_type(c.type))) return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        ArrayCode a = array_code(c);
        shift_right(a, is_wide(left), signed_type(left));
        finish_array(c, a);
        c.type = pending.target;
        narrow_integer(c, c.type);
    } else if (op == Negate && float_type(c.type)) {
        pop_value(c, 0);
        emit(c, c.type == F64 ? 0xd2410000 : 0x52010000); // flip the IEEE sign bit
    } else if (op == Complement) {
        if (!signed_type(c.type) && !unsigned_type(c.type)) return 18;
        pop_value(c, 0);
        emit(c, is_wide(c.type) ? 0xaa2003e0 : 0x2a2003e0); // mvn
        narrow_integer(c, c.type);
    } else if (op == Negate || op == Not) {
        if (op == Not ? c.type != Bool : !signed_type(c.type)) return 18;
        pop_value(c, 0);
        emit(c, op == Not ? 0x52000000 : is_wide(c.type) ? 0xcb0003e0 : 0x4b0003e0);
        c.type = underlying_integer(c.type);
        narrow_integer(c, c.type);
    } else if (optional_payload(pending.target) || optional_payload(c.type)) {
        if ((op != Eq && op != Ne) || (pending.target != NoneValue && c.type != NoneValue))
            return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        emit(c, 0xeb01001f); // cmp x0, x1
        emit(c, op == Eq ? 0x1a9f17e0 : 0x1a9f07e0);
        c.type = Bool;
    } else if (pending.target == c.type && c.type >= Record && c.type < Reference) {
        if (op != '-' && precedence(op) != 3) return 18;
        uint slot = function_slot(c.b, Token{}, ArrayUnit + record_id(c.type), false,
                                  op == '-' ? "-" : op == Eq || op == Ne ? "==" : "<");
        if (slot == table_size(c.b) || !c.b.object[slot]) return 18;
        uint fn = c.b.object[slot]-1;
        // a > b and a <= b use b < a. Evaluate both operands before swapping.
        bool swap = op == '>' || op == Le;
        pop_value(c, swap ? 0 : 1);
        pop_value(c, swap ? 1 : 0);
        emit_call(c, fn);
        if (op == Ne || op == Le || op == Ge) emit(c, 0x52000000); // eor w0, w0, #1
        c.type = c.b.functions[fn].result;
    } else if (pointer_type(pending.target) || pointer_type(c.type)) {
        // Two boxed sums would need a value comparison.
        if ((sum_ref(pending.target) || sum_ref(c.type)) && pending.target != Nil && c.type != Nil)
            return 18;
        bool sentinel = (handler_type(pending.target) && c.type == SignalError) ||
                        (pending.target == SignalError && handler_type(c.type));
        if ((op != Eq && op != Ne) || (!sentinel && !assignable(c.b, pending.target, c.type) &&
            !(pending.target == Nil && pointer_type(c.type)))) return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        emit(c, 0xeb01001f); // cmp x0, x1
        if (record_ref(c.type) && pending.target == c.type)
            compare_record_fields(c, c.b.functions[c.type - Reference]);
        emit(c, op == Eq ? 0x1a9f17e0 : 0x1a9f07e0);
        c.type = Bool;
    } else if (op == Contains || op == NotContains) {
        c.type = map_read_type(c.type);
        uint needle = pending.target;
        // ASCII rune literals use Int slots, including in literal arrays.
        bool rune_list = needle == U8 && c.type == ArrayUnit + Int;
        if (!map_type(c.type) && (!array_type(c.type) ||
            (!rune_list && element_type(c.type) != needle))) return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        if (map_type(c.type)) {
            if (!prepare_key(c, map_key(c.b, c.type), needle)) return 18;
            find_key(c, needle);
            emit(c, 0xf100003f); // cmp x1, #0
            emit(c, 0x1a9f07e0); // cset w0, ne
        } else if (needle == Str) contains_string(c);
        else if (signed_type(needle) || unsigned_type(needle) || enum_type(needle)) {
            // The length is in slot zero. Scan slots len through 1.
            emit(c, 0xf9400022); // ldr x2, [x1]
            if (fixed_i32(c.type)) emit(c, 0x91001021); // index 1 starts at byte 8
            emit(c, 0xb4000102); // cbz x2, missing
            emit(c, fixed_i32(c.type) ? 0xb8a27823 : 0xf8627823); // ldrsw or ldr
            emit(c, is_wide(needle) ? 0xeb03001f : 0x6b03001f);
            emit(c, 0x54000060); // b.eq found
            emit(c, 0xd1000442); // sub x2, x2, #1
            emit(c, 0x17fffffb); // b loop
            emit(c, 0x52800020);
            emit(c, Branch | 2);
            emit(c, 0x52800000);
        } else return 18;
        if (op == NotContains) emit(c, 0x52000000);
        c.type = Bool;
    } else if (op == And || op == Or) {
        if (c.type != Bool) return 18;
        pop_value(c, 0);
        if (c.error || c.pc - pending.commas >= (1u << 18)) return 11;
        c.b.code[pending.commas] |= (c.pc - pending.commas) << 5;
    } else if (op == '+' && pending.target == Str && c.type == Str) {
        copy_string(c);
    } else if (float_type(pending.target) || float_type(c.type)) {
        uint err = float_binary(c, pending);
        if (err) return err;
    } else {
        bool compare = precedence(op) == 3;
        pending.target = underlying_integer(pending.target);
        c.type = underlying_integer(c.type);
        if (compare && ((narrow_type(pending.target) && c.type == Int) ||
                        (pending.target == Int && narrow_type(c.type)))) {
            // Narrow operands already fit in a signed int.
            pending.target = c.type = Int;
        }
        // Mach ticks are u64 and the timebase numerator and denominator are u32.
        if ((pending.target == U64 && c.type == U32) || (pending.target == U32 && c.type == U64))
            pending.target = c.type = U64;
        bool uns = unsigned_type(c.type);
        if (pending.target != c.type) {
            if (pending.target == Bool || c.type == Bool) return 14;
            if (!signed_type(pending.target) || !signed_type(c.type) ||
                narrow_type(pending.target) || narrow_type(c.type)) return 18;
            // A mixed operation must preserve the full signed operand.
            c.type = pending.target == Wide || c.type == Wide ? Wide : Int;
        }
        if (enum_type(c.type) || c.type == Bool) {
            if (op != Eq && op != Ne) return 18;
        } else if (!uns && !signed_type(c.type) && !(compare && c.type == Str)) return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        uint sf = is_wide(c.type) ? 0x80000000 : 0;
        if (c.type == Str) {
            library_call(c, CallStrcmp);
            emit(c, 0x52800001); // compare the signed result against zero
        }
        if (compare) c.type = Bool;
        switch (op) {
            case '+': emit(c, sf | 0x0b010000); break;
            case '-': emit(c, sf | 0x4b010000); break;
            case '*': emit(c, sf | 0x1b017c00); break;
            case '&': emit(c, sf | 0x0a010000); break;
            case '|': emit(c, sf | 0x2a010000); break;
            case '^': emit(c, sf | 0x4a010000); break;
            case '/': emit(c, sf | (uns ? 0x1ac10800 : 0x1ac10c00)); break;
            case '%':
                emit(c, sf | (uns ? 0x1ac10802 : 0x1ac10c02));
                emit(c, sf | 0x1b018040); // msub w0, w2, w1, w0
                break;
            default: {
                // CSET uses the inverse condition in the CSINC encoding.
                uint cond = op == Eq ? 1 : op == Ne ? 0 : op == '<' ? 10 :
                            op == '>' ? 13 : op == Le ? 12 : 11;
                if (uns && op != Eq && op != Ne)
                    cond = op == '<' ? 2 : op == '>' ? 9 : op == Le ? 8 : 3;
                emit(c, sf | 0x6b01001f);
                emit(c, 0x1a9f07e0 | (cond << 12));
            }
        }
        narrow_integer(c, c.type);
    }
    emit(c, Push);
    return c.error;
}

// Keep the original byte span for the optional suffix. Without a suffix,
// the single '@' token represents just the verbatim compiler root.
GPU Token path_literal(Input b, uint first, uint last) {
    Token value = b.tokens[last];
    if (value.kind != StringLit) return b.tokens[first];
    value.kind = '@';
    return value;
}

// Resolve a braced string constant directly from its source span. A local
// with the same spelling must never silently interpolate the global value.
GPU_NOINLINE uint string_constant(LOCAL Builder &c, LOCAL uint &p, LOCAL Token &value, LOCAL uint &next) {
    Input b = c.b;
    uint mod = file_module(b, c.file);
    if (b.src[++p] != '{' || !letter(b.src[++p])) return 15;
    uint first = p;
    while (letter(b.src[p]) || digit(b.src[p])) p++;
    Token name = {first, p, Name};
    for (uint j = 0; j < c.locals; j++)
        if (same_name(b, name, c.names[j])) return 15;
    bool qualified = b.src[p] == '.';
    if (qualified) {
        Function caller = b.functions[c.function_id];
        if (caller.specialization && same_name(b, name, caller.name+2)) {
            uint prop = ++p;
            while (letter(b.src[p]) || digit(b.src[p])) p++;
            if (b.src[p] != '}' || !spelling(b.src, Token{prop, p, Name}, KernelText{"name", 4})) return 15;
            value = b.tokens[caller.reloc_start];
            return 0;
        }
        mod = qualifier_module(b, c.file, name);
        if (!mod || !letter(b.src[++p])) return 9;
        first = p;
        while (letter(b.src[p]) || digit(b.src[p])) p++;
        name = Token{first, p, Name};
    }
    if (b.src[p] != '}') return 15;
    uint slot = function_slot(b, name, mod, false);
    if (slot == table_size(b) || !b.object[slot]) return 9;
    Function f = b.functions[b.object[slot]-1];
    if (qualified && !is_exported(f)) return 9;
    if (f.kind != ConstantDecl || f.result != Str) return 15;
    value = b.tokens[f.body];
    if (value.kind == '$') return 15; // embedded strings are not source literals
    if (value.kind == '@') value = path_literal(b, f.body, f.end-1);
    else next = next_literal(b.tokens, f.body);
    return 0;
}

GPU uint single_byte(Input b, Token s) {
    bool raw = b.src[s.start] == 'r';
    uint p = s.start + 1 + uint(raw);
    uint ch = b.src[p++];
    if (!raw && ch == '\\' && p < s.end-1) ch = escaped_byte(b.src[p++]);
    else if (!raw && ch == '$') return 0;
    return p == s.end-1 && ch <= 127 ? ch : 0;
}

GPU void literal_byte(LOCAL Builder &c, uint ch, LOCAL uint &data, LOCAL uint &shift) {
    data |= ch << shift;
    shift += 8;
    if (shift == 32) { emit(c, data); data = shift = 0; }
}

// Decode escapes only in the source literal. Paths may contain '$' or backslashes.
GPU uint begin_string(LOCAL Builder &c, Token part, LOCAL bool &raw,
                      LOCAL uint &data, LOCAL uint &shift) {
    if (part.kind == '@') {
        uint root = c.b.files[c.b.state->file_count];
        while (!c.error && c.b.src[root]) literal_byte(c, c.b.src[root++], data, shift);
        if (part.end == part.start+1) return part.start;
    }
    raw = c.b.src[part.start] == 'r';
    return part.start+1+uint(raw);
}

// ADR x0, .+8, followed by a branch over a padded NUL-terminated literal.
// The object pass recognizes this pair and skips data when resolving BLs.
GPU_NOINLINE uint string_literal(LOCAL Builder &c, Token s, bool interpolate = true, uint next = 0) {
    emit(c, Literal);
    uint branch = c.pc;
    emit(c, Branch);
    uint data = 0, shift = 0, resume = 0, nested = 0;
    Token part = s;
    bool raw = false;
    uint p = begin_string(c, part, raw, data, shift);
    while (!c.error) {
        if (p == part.end-1) {
            // Stream all operands into one literal, including any sum
            // referenced by an interpolation inside the current operand.
            if (nested || (!resume && next)) {
                uint at = nested ? nested : next;
                part = c.b.tokens[at];
                if (nested) nested = next_literal(c.b.tokens, at);
                else {
                    s = part;
                    next = next_literal(c.b.tokens, at);
                }
                p = begin_string(c, part, raw, data, shift);
                continue;
            }
            if (!resume) break;
            p = resume;
            part = s;
            raw = false; // only ordinary strings interpolate
            resume = 0;
            continue;
        }
        uint ch = c.b.src[p];
        if (!ch) return 15;
        if (!raw && ch == '\\') {
            ch = escaped_byte(c.b.src[++p]);
            if (ch > 255) return 15;
        } else if (!raw && ch == '$') {
            if (!interpolate || resume) return 15;
            uint err = string_constant(c, p, part, nested);
            if (err) return err;
            if (part.kind == Name) {
                for (uint j = part.start; j < part.end; j++) literal_byte(c, c.b.src[j], data, shift);
                part = s;
                p++;
                continue;
            }
            resume = p+1;
            p = begin_string(c, part, raw, data, shift);
            continue;
        }
        literal_byte(c, ch, data, shift);
        p++;
    }
    emit(c, data);
    if (!c.error) c.b.code[branch] |= c.pc - branch;
    return c.error;
}

GPU bool qualified_name(Input b, uint i) {
    return b.tokens[i+1].kind == '.' && b.tokens[i+2].kind == Name;
}

// The object writer fills the signed byte displacement from this ADR.
// It may span the entire text section, beyond ADR's own +/-1 MiB range.
GPU void function_address(LOCAL Builder &c, uint fn) {
    emit(c, 0x10000000); // adr x0, .
    emit(c, AddressLow | fn);
    emit(c, AddressHigh | fn);
    emit(c, 0x8b29c000); // add x0, x0, w9, sxtw
}

GPU void default_error_property(LOCAL Builder &c, bool message) {
    if (message) {
        emit(c, Literal);
        emit(c, Branch | 2);
        emit(c, 0);
    } else emit(c, 0x52800000);
}

// An IError holds two values and two optional method addresses. For an
// overridden property the value is its receiver. Defer the call until read.
GPU_NOINLINE uint box_error(LOCAL Builder &c) {
    if (c.type < Record || c.type >= ArrayUnit) return 18;
    uint owner = record_id(c.type);
    if (!(c.b.functions[owner].attributes & EmbedsError)) return 18;
    emit(c, Push); // receiver
    emit(c, 0x52800400); // mov w0, #32
    library_call(c, CallMalloc);
    emit(c, Pop | 2);
    emit(c, 0xaa0003e1); // mov x1, x0
    for (uint j = 0; j < 2; j++) {
        uint slot = function_slot(c.b, Token{}, ArrayUnit + owner, false, j ? "code" : "msg");
        if (slot == table_size(c.b)) return 11;
        if (c.b.object[slot]) {
            uint fn = c.b.object[slot]-1;
            Function f = c.b.functions[fn];
            if (f.argc != 1 || f.result != (j ? Int : Str) || error_kind(f) ||
                f.specialization || f.second || f.mut_args || f.attributes || !is_exported(f)) return 18;
            function_address(c, fn);
            emit(c, 0xf9000820 | (j << 10)); // method
            emit(c, 0xf9000022 | (j << 10)); // receiver
        } else {
            default_error_property(c, !j);
            emit(c, 0xf900083f | (j << 10)); // no override
            emit(c, 0xf9000020 | (j << 10));
        }
    }
    emit(c, 0xaa0103e0); // mov x0, x1
    c.type = ErrorValue;
    return c.error;
}

GPU void call_pointer(LOCAL Builder &c) {
    pop_value(c, 16); // saved below x0..x15 on the expression stack
    emit(c, 0xd63f0200); // blr x16
}

GPU void local_address(LOCAL Builder &c, uint slot) {
    if (indirect(c, slot)) emit(c, Load | (slot << 10));
    else emit(c, 0x910003a0 | (slot << 13)); // add x0, x29, #offset
}

// Arrays are a count followed by pointers to strings or other arrays.
// Elements are evaluated left to right and consumed from the stack in reverse.
GPU_NOINLINE void make_array(LOCAL Builder &c, uint count, bool words = false) {
    emit(c, 0x52800000 | ((8 + count * (words ? 4 : 8)) << 5));
    library_call(c, CallMalloc);
    emit(c, 0x52800001 | (count << 5));
    emit(c, 0xf9000001); // str x1, [x0]
    if (words) emit(c, 0x91002002); // add x2, x0, #8
    while (count && !c.error) {
        emit(c, Pop | 1);
        count--;
        emit(c, words ? 0xb9000041 | (count << 10) : 0xf9000001 | ((count+1) << 10));
    }
}

// Internal array parameters expose a contiguous native buffer. Ordinary
// arrays keep eight-byte slots, so pack the elements only at this boundary.
// The snapshot holds len and element_size followed by the payload.
GPU_NOINLINE uint pack_array(LOCAL Builder &c) {
    if (!array_type(c.type) || fixed_length(c.type)) return 10;
    uint elem = underlying_integer(element_type(c.type));
    if (!signed_type(elem) && !unsigned_type(elem) && elem != Bool) return 10;
    uint shift = is_wide(elem) ? 3 : elem == I32 || elem == U32 ? 2 :
                 elem == I16 || elem == U16 ? 1 : 0;
    // Keep the original array on the expression stack across malloc.
    emit(c, 0xf94003e0); // ldr x0, [sp]
    emit(c, 0xf9400001); // ldr x1, [x0]
    emit(c, 0xd2800200); // mov x0, #16
    emit(c, 0x8b010000 | (shift << 10)); // add x0, x0, x1, lsl #shift
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    emit(c, 0xf8408422); // ldr x2, [x1], #8
    emit(c, 0xd2800003 | (32u << shift)); // mov x3, #element_size
    emit(c, 0xa9000c02); // stp x2, x3, [x0]
    emit(c, 0x91004003); // add x3, x0, #16
    emit(c, 0xf1000442); // loop: subs x2, x2, #1
    emit(c, 0x54000083); // b.lo done
    emit(c, 0xf8627824); // ldr x4, [x1, x2, lsl #3]
    emit(c, shift ? 0x38227864 | (shift << 30) : 0x38226864); // str[b/h] [x3, x2, lsl #shift]
    emit(c, 0x17fffffc); // b loop
    emit(c, Push);
    c.type = RawArray;
    return c.error;
}

GPU void load_u32(LOCAL Builder &c, uint value) {
    emit(c, 0x52800000 | ((value & 65535) << 5));
    if (value >> 16) emit(c, 0x72a00000 | ((value >> 16) << 5));
}

GPU_NOINLINE void fixed_storage(LOCAL Builder &c, uint type, bool copy) {
    uint item = element_type(type);
    uint row = fixed_length(item) ? item : type;
    ArrayCode a = array_code(c);
    if (record_array(type)) {
        Function f = c.b.functions[array_record_id(type)];
        if ((f.attributes & (EmbedsRecord | EmbedsError | NeedsConstructor)) || f.mut_args || f.offset) {
            c.error = 18;
            return;
        }
        record_storage(a, fixed_length(type), record_fields(f), f.second, copy);
    } else fixed_storage(a, type, row, element_type(row) == Str, copy);
    finish_array(c, a);
}

// The type follows the name of a writable global. Inferred bindings and
// constants have an intervening '=' and stay read-only.
GPU bool typed_storage(Function f) {
    return f.kind == StartupDecl && f.body == f.name+1;
}

// Array writes and indirect stores use the actual field address. Give each
// value binding its own backing storage before it can be mutated.
GPU_NOINLINE void copy_owned_fields(LOCAL Builder &c, uint type, bool snapshot = false) {
    if (type < Record || type >= Reference) return;
    Function f = c.b.functions[type - Record];
    if (f.attributes & HasPinnedField) { c.error = 18; return; }
    if (!snapshot && !(f.second & owns_fixed_arrays) && !(f.attributes & HasReference)) return;
    ArrayCode a = array_code(c);
    copy_record(a, record_fields(f), f.second);
    if (!(f.second & owns_fixed_arrays)) { finish_array(c, a); return; }
    uint i = f.body;
    for (uint j = 0; j < record_fields(f); j++) {
        field_section(c.b, i, false);
        if (j || !(f.attributes & EmbedsRecord)) i++;
        uint field = read_field(c.b, i, f.file);
        if (record_array(field)) {
            Function item = c.b.functions[array_record_id(field)];
            copy_fixed_field(a, j, field, record_fields(item), item.second);
        } else if (fixed_length(field)) copy_fixed_field(a, j, field, 0, 0);
        i = after_field(c.b, field_default(c.b, i, field));
    }
    finish_array(c, a);
}

// An indexed value and a loop variable both outlive writes to the array.
GPU void copy_array_item(LOCAL Builder &c, uint type) {
    Function f = c.b.functions[array_record_id(type)];
    ArrayCode a = array_code(c);
    copy_record(a, record_fields(f), f.second);
    finish_array(c, a);
}

GPU void copy_elements(LOCAL Builder &c, uint src, bool words = false) {
    if (words) emit(c, 0x91001000 | (src << 5) | src); // skip half the length slot
    emit(c, 0xb40000a4); // cbz x4, done
    emit(c, (words ? 0xb8804c05 : 0xf8408c05) | (src << 5)); // ldrsw #4 or ldr #8
    emit(c, 0xf8008c65); // str x5, [x3, #8]!
    emit(c, 0xf1000484); // subs x4, x4, #1
    emit(c, 0x54ffffa1); // b.ne loop
}

// Keep the sequence and bounds on the expression stack across strlen.
GPU void sequence_bounds(LOCAL Builder &c, bool bytes, bool explicit_end) {
    if (bytes) {
        emit(c, explicit_end ? 0xf94013e0 : 0xf9400be0); // ldr x0, [sp, #32 or #16]
        library_call(c, CallStrlen);
        emit(c, explicit_end ? 0xaa0003e3 : 0xaa0003e2);
    }
    if (explicit_end) pop_value(c, 2);
    pop_value(c, 1);
    pop_value(c, 0);
    if (!bytes) emit(c, explicit_end ? 0xf9400003 : 0xf9400002);
}

// Unsigned comparisons reject negative bounds. Strings need a fresh terminator
// because the end of the slice can be in the middle of the source.
GPU_NOINLINE void slice_sequence(LOCAL Builder &c, bool bytes, bool explicit_end) {
    bool words = fixed_i32(c.type);
    if (fixed_length(c.type)) c.type = ArrayUnit + element_type(c.type);
    sequence_bounds(c, bytes, explicit_end);
    if (explicit_end) {
        emit(c, 0xeb03005f); // cmp x2, x3
        emit(c, 0x54000049); // b.ls valid
        emit(c, 0xd4200020);
    }
    emit(c, 0xeb02003f); // cmp x1, x2
    emit(c, 0x54000049);
    emit(c, 0xd4200020);
    emit(c, bytes ? 0x8b010000 : words ? 0x8b010800 : 0x8b010c00); // add scaled offset
    emit(c, Push);
    emit(c, 0xcb010040); // sub x0, x2, x1
    emit(c, Push);
    emit(c, 0x91000400);
    if (!bytes) emit(c, 0xd37df000);
    library_call(c, CallMalloc);
    emit(c, Pop | 4);
    emit(c, Pop | 2);
    if (bytes) {
        emit(c, 0x3824681f); // strb wzr, [x0, x4]
        emit(c, 0xf1000484); // loop: subs x4, x4, #1
        emit(c, 0x54000083); // b.lo done
        emit(c, 0x38646841); // ldrb w1, [x2, x4]
        emit(c, 0x38246801); // strb w1, [x0, x4]
        emit(c, 0x17fffffc); // b loop
        return;
    }
    emit(c, 0xf9000004);
    emit(c, 0xaa0003e3);
    copy_elements(c, 2, words);
}

GPU_NOINLINE void append_strings(LOCAL Builder &c, uint slot) {
    bool many = c.type == c.types[slot];
    emit(c, Push);
    load_local(c, slot, 2);
    emit(c, 0xf9400040); // ldr x0, [x2]
    if (many) {
        emit(c, 0xf94003e1); // ldr x1, [sp]
        emit(c, 0xf9400021);
        emit(c, 0x8b010000);
    }
    emit(c, many ? 0x91000400 : 0x91000800);
    emit(c, 0xd37df000); // lsl x0, x0, #3
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    load_local(c, slot, 2);
    emit(c, 0xaa0003e3); // mov x3, x0
    emit(c, 0xf9400044); // ldr x4, [x2]
    if (many) emit(c, 0xf9400025);
    emit(c, many ? 0x8b0400a5 : 0x91000485);
    emit(c, 0xf9000005); // str x5, [x0]
    copy_elements(c, 2);
    if (many) {
        emit(c, 0xf9400024);
        copy_elements(c, 1);
    } else emit(c, 0xf9000461);
    c.type = c.types[slot];
}

GPU_NOINLINE uint numeric_literal(LOCAL Builder &c, uint type, bool negative) {
    ulong value = 0;
    uint err = float_type(type) ? float_bits(c.b, c.i, type, value) :
               parse_integer(c.b, c.i, type, negative, value);
    if (err) return err;
    bool wide = is_wide(type);
    emit(c, (wide ? 0xd2800000 : 0x52800000) | ((uint(value) & 65535) << 5));
    for (uint j = 1; j < (wide ? 4u : 2u); j++) {
        uint part = uint(value >> (16*j)) & 65535;
        if (part) emit(c, (wide ? 0xf2800000 : 0x72800000) | (j << 21) | (part << 5));
    }
    if (negative) narrow_integer(c, type);
    c.type = type;
    return c.error;
}

GPU uint enum_index(LOCAL Builder &c, Function decl) {
    uint j = 0;
    while (j < decl.end - decl.body && !same(c.b, c.i, c.b.code[decl.base+2*j])) j++;
    return j;
}

GPU uint enum_member(LOCAL Builder &c, uint type) {
    if (!enum_type(type)) return 18;
    Function decl = c.b.functions[type - EnumBase];
    uint j = enum_index(c, decl);
    if (j == decl.end - decl.body) return 9;
    load_u32(c, c.b.code[decl.base + 2*j + 1]);
    c.type = type;
    return c.error;
}

// Darwin arm64 uses x0..x7 for fixed arguments. Further fixed arguments
// have natural size and alignment on the stack. Each variadic argument
// occupies an eight-byte slot, even if a register is still available.
// Values have already been popped into x0..x15 in source order.
GPU_NOINLINE uint stack_arguments(LOCAL Builder &c, Function f, uint count) {
    uint site = c.pc, bytes = 0;
    emit(c, 0xd10003ff); // sub sp, sp, #bytes
    for (uint j = min(uint(f.argc), 8u); j < count; j++) {
        uint shift = 3;
        if (j < f.argc) {
            uint type = param_type(c.b, f, j);
            if (type == Bool || type == U8 || type == I8) shift = 0;
            else if (type == I16 || type == U16) shift = 1;
            else if (type == Int || type == I32 || type == U32) shift = 2;
        }
        uint size = 1u << shift;
        bytes = (bytes + size - 1) & ~(size - 1);
        emit(c, 0x390003e0 | (shift << 30) | ((bytes >> shift) << 10) | j); // str[b/h] [sp, #offset]
        bytes += size;
    }
    bytes = (bytes + 15) & ~15u;
    if (!c.error) c.b.code[site] |= bytes << 10;
    return bytes;
}

// The internal calling convention reserves x0..x7 for results and x8 for
// the optional error. Propagation unwinds directly from the current frame.
GPU_NOINLINE uint finish_call(LOCAL Builder &c, uint fn, LOCAL Operator *ops, LOCAL uint &depth,
                     bool statement, bool through_pointer = false) {
    if (c.b.functions[fn].attributes & Disabled) return c.error;
    if ((c.b.functions[fn].attributes & RequiresUnsafe) && !c.unsafe_depth) return 21;
    uint count = c.b.functions[fn].argc;
    if (through_pointer) {
        if (count > 16) {
            emit(c, 0xf94003f0 | (count << 11)); // ldr x16, [sp, #count*16]
            emit(c, 0xd63f0200); // blr x16
            count++; // also discard the callback before checking x8
        } else call_pointer(c);
    } else if (c.b.functions[fn].kind == InterfaceMethod) {
        // Replace the interface argument by the concrete receiver, preserving
        // every other argument and the normal result and error convention.
        Function sig = c.b.functions[fn];
        uint offset = (uint(sig.argc)-1) << 11;
        if (sig.argc > 16) emit(c, 0xf94003e0 | offset); // ldr x0, [sp, #offset]
        emit(c, 0xb5000040); // cbnz x0, dispatch
        emit(c, 0xd4200020); // uninitialized interface field
        emit(c, 0xf9400010 | (sig.body << 10)); // ldr x16, [x0, #method]
        emit(c, 0xf9400000); // ldr x0, [x0]
        if (sig.argc > 16) emit(c, 0xf90003e0 | offset);
        emit(c, 0xd63f0200); // blr x16
    } else if (c.b.functions[fn].kind == RwlockPreference) {
        // Darwin uses its default scheduling policy, as in the native V backend.
        emit(c, 0x52800000); // mov w0, #0
    } else if (c.b.functions[fn].kind == AtomicBinding) {
        ArrayCode a = array_code(c);
        emit_atomic(a, c.b.functions[fn].body);
        finish_array(c, a);
    } else if (c.b.functions[fn].kind == CachePublish) {
        // Darwin link(2) publishes atomically without replacing an existing
        // destination. The driver expects zero on success and errno on failure.
        emit_call(c, fn);
        emit(c, 0x34000060); // cbz w0, done
        library_call(c, CallErrno);
        emit(c, 0xb9400000); // ldr w0, [x0]
    } else if (c.b.functions[fn].kind == PollRevents) {
        // pollfd { int fd; short events; short revents; }, one entry, no wait.
        emit(c, 0xf81f0fff); // str xzr, [sp, #-16]!
        emit(c, 0xb90003e0); // str w0, [sp]
        emit(c, 0x79000be1); // strh w1, [sp, #4]
        emit(c, 0x910003e0); // mov x0, sp
        emit(c, 0x52800021); // mov w1, #1
        emit(c, 0x52800002); // mov w2, #0
        emit_call(c, fn);
        emit(c, 0x79c00fe0); // ldrsh w0, [sp, #6]
        emit(c, 0x910043ff); // add sp, sp, #16
    } else emit_call(c, fn);
    // Release stacked V arguments before branching to a guard or fallback.
    if (count > 16) emit(c, 0x910003ff | (count << 14));
    if (c.b.functions[fn].external) {
        // Darwin C int results occupy w0, including legacy declarations using int.
        uint result = c.b.functions[fn].result;
        narrow_integer(c, result == Int ? I32 : result);
    }
    uint kind = error_kind(c.b.functions[fn]);
    if (!kind) return c.error;
    if (c.guard && !depth && c.b.tokens[c.i+1].kind == '{') {
        if (!c.b.functions[fn].result || c.b.functions[fn].second) return 19;
        c.guard = kind; // the success flag is in x8, independent of the value in x0
        return c.error;
    }
    if (word(c.b, c.i+1, "or") && c.b.tokens[c.i+2].kind == '{') {
        if (statement && !depth && c.b.tokens[c.i+3].kind == '}') {
            c.i += 3; // Discard both success and failure for a statement with or {}.
            return c.error;
        }
        if (depth == 64 || !c.b.functions[fn].result || c.b.functions[fn].second) return 19;
        uint op = kind == '!' ? ErrorFallback : Fallback;
        ops[depth++] = Operator{op, c.b.functions[fn].result, c.pc};
        emit(c, 0xb4000008); // cbz x8, success
        if (op == ErrorFallback) {
            // Save err across any calls in the fallback expression.
            if (c.locals == 64) return 11;
            emit(c, Store | (c.locals << 10) | 8);
            c.names[c.locals] = c.i+1; // the or keyword cannot name a local
            c.types[c.locals] = ErrorValue;
            c.writable[c.locals++] = false;
        }
        c.i += 3;
        return c.error;
    }
    if (c.fallible != kind || c.b.tokens[c.i+1].kind != kind) return 19;
    c.i++;
    emit(c, 0xb40000a8); // cbz x8, success
    emit(c, 0x52800020); // exit status 1 for a failing main
    epilogue(c);
    return c.error;
}

GPU uint concrete_function(LOCAL Builder &c, uint fn, uint name) {
    if (c.b.functions[fn].specialization != TypeParam) return fn;
    if (!generic_call(c.b, name)) return c.b.state->capacity;
    uint arg = type_argument(c.b, name+2, c.b.functions[c.function_id]);
    c.i += 3;
    return instance_id(c.b, fn, arg);
}

// Transfer arguments to heap slots before starting a pthread. The inline
// entry stub restores the V startup frame and calls the target with the
// same register or stack convention as an ordinary direct call.
GPU_NOINLINE uint spawn_call(LOCAL Builder &c, uint id, bool detached) {
    Function f = c.b.functions[id];
    uint type = handle_type(ThreadBase, f.result);
    if (!type || f.kind != Plain || f.external || f.mut_args || f.second ||
        error_kind(f) || f.attributes) return 18;
    uint n = f.argc;
    emit(c, 0xd2800000 | ((n+1) << 8)); // mov x0, #8*(n+1)
    library_call(c, CallMalloc);
    emit(c, 0xf900001c); // str x28, [x0]
    for (uint j = n; j; j--) {
        emit(c, Pop | 1);
        emit(c, 0xf9000001 | (j << 10));
    }
    emit(c, 0xaa0003e3); // mov x3, x0
    emit(c, 0xd10043ff); // reserve pthread_t
    emit(c, 0x910003e0); // mov x0, sp
    emit(c, 0xd2800001); // default attributes
    emit(c, 0x10000042); // adr x2, entry
    uint skip = c.pc;
    emit(c, Branch);
    emit(c, 0xa9bf7bfc); // entry: stp x28, x30, [sp, #-16]!
    emit(c, 0xaa0003f0); // mov x16, x0
    emit(c, 0xf940021c); // ldr x28, [x16]
    for (uint j = 0; j < n; j++) {
        emit(c, 0xf9400200 | ((j+1) << 10) | (n <= 16 ? j : 0));
        if (n > 16) emit(c, Push);
    }
    emit_call(c, id);
    if (n > 16) emit(c, 0x910003ff | (n << 14));
    if (!f.result) emit(c, 0xd2800000);
    emit(c, 0xa8c17bfc); // ldp x28, x30, [sp], #16
    emit(c, 0xd65f03c0);
    if (!c.error) c.b.code[skip] |= c.pc - skip;
    library_call(c, CallCreate);
    emit(c, 0x34000040); // cbz w0, created
    emit(c, 0xd4200020);
    emit(c, Pop);
    if (detached) library_call(c, CallDetach);
    c.type = type;
    return c.error;
}

GPU void join_one(LOCAL Builder &c) {
    emit(c, 0xd10043ff);
    emit(c, 0x910003e1); // mov x1, sp
    library_call(c, CallJoin);
    emit(c, 0x34000040); // cbz w0, joined
    emit(c, 0xd4200020);
    emit(c, Pop);
}

// Keep the input, output and cursor on the stack across pthread_join.
// Store results in launch order even when the workers finish out of order.
GPU_NOINLINE void join_array(LOCAL Builder &c) {
    emit(c, 0xf9400001); // ldr x1, [x0]
    emit(c, 0xa9bf07e0); // stp x0, x1, [sp, #-16]!
    emit(c, 0x91000420); // add x0, x1, #1
    emit(c, 0xd37df000); // lsl x0, x0, #3
    library_call(c, CallMalloc);
    emit(c, 0xf94007e1);
    emit(c, 0xf9000001);
    emit(c, 0xa9bf7fe0); // stp x0, xzr, [sp, #-16]!
    uint loop = c.pc;
    emit(c, 0xf94007e1); // cursor
    emit(c, 0xf9400fe2); // count
    emit(c, 0xeb02003f);
    uint done = c.pc;
    emit(c, 0x54000002); // b.hs done
    emit(c, 0xf9400be0);
    emit(c, 0x8b010c00);
    emit(c, 0xf9400400); // ldr x0, [x0, #8]
    join_one(c);
    emit(c, 0xa9400be1); // ldp x1, x2, [sp]
    emit(c, 0x91000442);
    emit(c, 0xf8227820); // str x0, [x1, x2, lsl #3]
    emit(c, 0xf90007e2);
    emit(c, Branch | ((loop - c.pc) & 0x3ffffff));
    if (!c.error) c.b.code[done] |= (c.pc - done) << 5;
    emit(c, Pop);
    emit(c, 0x910043ff);
}

// A channel holds capacity, four libdispatch semaphores, read/write cursors
// and a ring of pointer-sized payloads. Zero capacity uses one handoff slot.
enum ChannelSlot { Space = 1, Ready, Lock, Ack, ReadCursor, WriteCursor };

GPU_NOINLINE void make_channel(LOCAL Builder &c) {
    emit(c, 0xd35ffc01); // lsr x1, x0, #31
    emit(c, 0xb4000041); // require a nonnegative 31-bit capacity
    emit(c, 0xd4200020);
    emit(c, Push);
    emit(c, 0x91002000); // add x0, x0, #8
    emit(c, 0xd37df000); // lsl x0, x0, #3
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    emit(c, 0xf9000001);
    emit(c, 0xa902fc1f); // stp xzr, xzr, [x0, #40]
    emit(c, Push);
    emit(c, 0xf100003f); // cmp x1, #0
    emit(c, 0x9a9f1420); // csinc x0, x1, xzr, ne
    for (uint slot = Space; slot <= Ack; slot++) {
        if (slot != Space) emit(c, slot == Lock ? 0xd2800020 : 0xd2800000);
        library_call(c, CallSemaphore);
        emit(c, 0xf94003e1);
        emit(c, 0xf9000020 | (slot << 10));
    }
    emit(c, Pop);
}

GPU void semaphore(LOCAL Builder &c, uint slot, bool wait) {
    emit(c, 0xf94003e0); // channel at [sp]
    emit(c, 0xf9400000 | (slot << 10));
    if (wait) emit(c, 0x92800001); // DISPATCH_TIME_FOREVER
    library_call(c, wait ? CallWait : CallSignal);
}

// [sp] is the channel and [sp,#8] is the message. The queue lock protects
// both cursors. Never hold it while waiting for space, data or a receiver.
GPU_NOINLINE void channel_io(LOCAL Builder &c, bool send) {
    semaphore(c, send ? Space : Ready, true);
    semaphore(c, Lock, true);
    uint cursor = (send ? WriteCursor : ReadCursor) << 10;
    emit(c, 0xf94003e0);
    emit(c, 0xf9400001); // capacity
    emit(c, 0xf9400002 | cursor);
    emit(c, 0x8b020c04); // add x4, x0, x2, lsl #3
    emit(c, send ? 0xf94007e3 : 0xf9401c83);
    emit(c, send ? 0xf9001c83 : 0xf90007e3);
    emit(c, 0x91000442); // add x2, x2, #1
    emit(c, 0xeb01005f); // cmp x2, x1
    emit(c, 0x9a9f3042); // csel x2, x2, xzr, lo
    emit(c, 0xf9000002 | cursor);
    semaphore(c, Lock, false);
    if (send) semaphore(c, Ready, false);
    emit(c, 0xf94003e0);
    emit(c, 0xf9400000);
    uint buffered = c.pc;
    emit(c, 0xb5000000); // cbnz x0, buffered
    // A rendezvous must complete before another sender can use the slot.
    semaphore(c, Ack, send);
    // A buffered receiver releases space. For a rendezvous only the
    // sender can release it, after receiving the acknowledgement.
    if (!send) emit(c, Branch | 4);
    uint release = c.pc;
    semaphore(c, Space, false);
    if (!c.error) c.b.code[buffered] |= ((send ? c.pc : release) - buffered) << 5;
    if (!send) emit(c, 0xf94007e0);
    emit(c, 0x910043ff);
}

GPU uint sum_tag(Input b, uint type, uint variant) {
    Function f = b.functions[sum_id(type)];
    for (uint j = 0; j < f.argc; j++)
        if (b.code[f.base+j] == variant) return j;
    return 32;
}

// Both values and immutable borrows use one pointer to a tag and payload.
// Reassignment replaces the box so copies keep their previous variant.
GPU_NOINLINE uint box_sum(LOCAL Builder &c, uint dest, bool stacked) {
    if (c.type == dest) return 0;
    uint tag = sum_tag(c.b, dest, c.type);
    if (tag == 32) return 18;
    if (!stacked) emit(c, Push);
    emit(c, 0x52800200); // mov w0, #16
    library_call(c, CallMalloc);
    emit(c, Pop | 2);
    emit(c, 0x52800001 | (tag << 5));
    emit(c, 0xa9000801); // stp x1, x2, [x0]
    if (stacked) emit(c, Push);
    c.type = dest;
    return c.error;
}

// A concrete struct implements an interface structurally. Resolve method
// addresses at conversion, in interface declaration order. Calls only need
// the receiver and a fixed slot, even across module boundaries.
GPU_NOINLINE uint box_interface(LOCAL Builder &c, uint dest, bool stacked) {
    if (c.type == dest) return 0;
    if (c.type < Record || c.type >= ArrayUnit) return 18;
    Function decl = c.b.functions[dest - InterfaceBase];
    uint owner = record_id(c.type);
    if (!stacked) emit(c, Push);
    emit(c, 0x52800000 | ((uint(decl.argc)+1) << 8)); // bytes = 8 * (1 + methods)
    library_call(c, CallMalloc);
    emit(c, Pop | 2);
    emit(c, 0xf9000002); // str x2, [x0]
    emit(c, 0xaa0003e1); // mov x1, x0
    for (uint j = 0; j < decl.argc; j++) {
        Function sig = c.b.functions[decl.body+j];
        uint slot = function_slot(c.b, sig.name, ArrayUnit + owner, false);
        if (slot == table_size(c.b) || !c.b.object[slot]) return 18;
        uint id = c.b.object[slot]-1;
        Function method = c.b.functions[id];
        if (method.kind != Method || method.argc != sig.argc || method.result != sig.result ||
            error_kind(method) != error_kind(sig) || method.second || method.mut_args ||
            method.specialization || method.attributes) return 18;
        for (uint k = 1; k < sig.argc; k++)
            if (param_type(c.b, sig, k) != param_type(c.b, method, k)) return 18;
        function_address(c, id);
        emit(c, 0xf9000020 | (sig.body << 10)); // str x0, [x1, #method]
    }
    emit(c, 0xaa0103e0); // mov x0, x1
    if (stacked) emit(c, Push);
    c.type = dest;
    return c.error;
}

GPU uint box_value(LOCAL Builder &c, uint dest, bool stacked) {
    // Strings are already non-null pointers. Box integers and enums so zero
    // remains distinguishable from the null pointer representing none.
    if (boxed_optional(dest) && (c.type == optional_payload(dest) ||
        (dest == OptionalWide && c.type == Int))) {
        if (!stacked) emit(c, Push);
        emit(c, 0x52800100); // mov w0, #8
        library_call(c, CallMalloc);
        emit(c, Pop | 1);
        emit(c, 0xf9000001); // str x1, [x0]
        if (stacked) emit(c, Push);
        c.type = dest;
        return c.error;
    }
    if ((dest == OptionalString && c.type == Str) ||
        ((boxed_optional(dest) || dest == OptionalString) && c.type == NoneValue)) c.type = dest;
    if (optional_sum(dest) && c.type != dest) {
        if (c.type != NoneValue && box_sum(c, optional_sum_payload(dest), stacked)) return 18;
        c.type = dest;
        return c.error;
    }
    if (interface_type(dest)) return box_interface(c, dest, stacked);
    if (sum_value(dest)) return box_sum(c, dest, stacked);
    return 0;
}

// Keep the original presence pointer in x1 for both guards and fallbacks.
GPU void unwrap_optional(LOCAL Builder &c) {
    emit(c, 0xaa0003e1); // mov x1, x0
    emit(c, 0xb4000041); // cbz x1, none
    emit(c, 0xf9400020); // ldr x0, [x1]
}

GPU_NOINLINE uint default_sum(LOCAL Builder &c, uint type) {
    c.type = c.b.code[c.b.functions[sum_id(type)].base];
    if (c.type == Str) {
        emit(c, Literal);
        emit(c, Branch | 2);
        emit(c, 0);
    } else if (fixed_length(c.type)) fixed_storage(c, c.type, false);
    else if (array_type(c.type)) make_array(c, 0);
    else if (c.type >= Record) emit_call(c, c.type - Record);
    else emit(c, 0x52800000);
    return box_sum(c, type, false);
}

// Shadow the subject only along the control-flow edge that proved its tag.
// x0 holds the box. Keep condition flags live for the following cset.
GPU uint narrow_sum(LOCAL Builder &c, uint name, uint variant) {
    if (c.locals == 64) return 11;
    emit(c, 0xf9400402); // ldr x2, [x0, #8]
    emit(c, Store | (c.locals << 10) | 2);
    c.names[c.locals] = name;
    c.types[c.locals] = variant;
    c.writable[c.locals++] = false;
    return c.error;
}

// V passes a private copy by value in one register. C callees borrow the
// backing storage directly. Reserve all of struct tm, including tm_zone.
GPU_NOINLINE void native_storage(LOCAL Builder &c, uint type, bool copy) {
    uint bytes = type == CTm ? 56 : type == CTimebase ? 8 : 16;
    if (copy) emit(c, Push);
    emit(c, 0x52800000 | (bytes << 5));
    library_call(c, CallMalloc);
    if (copy) emit(c, Pop | 1);
    for (uint j = 0; j < bytes/8; j++) {
        if (copy) emit(c, 0xf9400022 | (j << 10)); // ldr x2, [x1, #offset]
        emit(c, (copy ? 0xf9000002 : 0xf900001f) | (j << 10)); // str x2 or xzr
    }
}

GPU void native_store(LOCAL Builder &c, uint field, uint offset) {
    bool wide = is_wide(field);
    emit(c, (wide ? 0xf9000001 : 0xb9000001) | ((offset / (wide ? 8 : 4)) << 10));
}

GPU uint begin_instance(LOCAL Builder &c, LOCAL Operator *ops, LOCAL uint &depth, LOCAL bool &operand) {
    GLOBAL Token *t = c.b.tokens;
    emit(c, Push);
    c.i += 2;
    if (!native_record(c.type)) {
        Function decl = c.b.functions[record_id(c.type)];
        if (decl.mut_args || decl.offset) {
            if (t[c.i].kind == '}') return 18;
            if (depth >= 63) return 11;
            ops[depth++] = Operator{RequiredFields, decl.mut_args, decl.offset};
        }
    }
    if (t[c.i].kind == '}') {
        c.i++;
        operand = false;
    } else {
        if (t[c.i].kind != Name || t[c.i+1].kind != ':') return 18;
        ops[depth++] = Operator{Instance, c.type, c.i};
        c.i += 2;
    }
    return c.error;
}

// Infer a literal width only where the enclosing operation consumes that type.
// Comparisons use int so that an upper bound such as 256 stays representable.
GPU uint literal_context(LOCAL Builder &c, Operator op) {
    if (op.kind == Invoke || op.kind == SpawnInvoke || op.kind == InvokePointer)
        return param_type(c.b, c.b.functions[op.target], op.commas);
    if (op.kind == Instance) {
        uint offset = 0;
        return field_type(c.b, op.target, op.commas, offset);
    }
    if (op.kind == Fill) return element_type(op.target);
    if (op.kind == Fallback || op.kind == ErrorFallback || op.kind == ArrayLiteral ||
        precedence(op.kind) > 3) return op.target;
    return Void;
}

// Iterative operator precedence parser. GPU kernels cannot recurse, but
// generated functions can, including mutually recursive forward references.
GPU_NOINLINE uint expression(LOCAL Builder &c, bool condition, bool call_statement = false,
                             uint result_count = 1, uint expected = Void, bool borrow_arm = false) {
    GLOBAL Token *t = c.b.tokens;
    uint first = c.i, locals = c.locals, start_pc = c.pc, start_relocs = c.reloc_count;
    Operator ops[64];
    uint depth = 0;
    bool operand = true;
    uint tuple = 0;
    while (!c.error) {
        uint k = t[c.i].kind;
        if (operand) {
            if (depth == 64) return 11;
            // In .c.v bindings, permit a pointer cast around a borrowed atomic
            // operand. It is consumed immediately by the inline instruction.
            uint arg = depth;
            if (arg && ops[arg-1].kind == CastValue) arg--;
            bool atomic_arg = arg && ops[arg-1].kind == Invoke &&
                c.b.functions[ops[arg-1].target].kind == AtomicBinding && (file_tag(c.b, c.file) >> 31);
            // C literals are legal only in an explicit &char argument position.
            if (depth && (ops[depth-1].kind == Invoke || ops[depth-1].kind == SpawnInvoke ||
                          ops[depth-1].kind == InvokePointer)) {
                Operator call = ops[depth-1];
                Function target = c.b.functions[call.target];
                bool packed = target.attributes & PackedArgs;
                if (packed && call.commas+1 == target.argc && k == '.' &&
                    t[c.i+1].kind == '.' && t[c.i+2].kind == '.') {
                    ops[depth-1].kind = Spread;
                    c.i += 3;
                    continue;
                }
                if (packed ? call.commas >= 4095 : (call.commas >= (target.external ? 16 : 32) ||
                    (call.commas >= target.argc && target.kind != Variadic))) return 10;
                if (call.commas < 32 && (target.mut_args & (1u << call.commas))) {
                    if (!word(c.b, c.i, "mut") || t[c.i+1].kind != Name ||
                        (t[c.i+2].kind != ',' && t[c.i+2].kind != ')')) return 10;
                    int slot = lookup(c, c.i+1);
                    if (slot < 0 || !c.writable[slot]) return 13;
                    if (c.types[slot] != param_type(c.b, target, call.commas)) return 10;
                    c.type = c.types[slot];
                    local_address(c, uint(slot));
                    c.i += 2;
                    emit(c, Push);
                    operand = false;
                    continue;
                }
                // A pthread field stores a pointer, so borrow its contents,
                // never the address of the enclosing record slot.
                if (target.external && k == '&' && t[c.i+1].kind == Name && t[c.i+2].kind == '.' &&
                    t[c.i+3].kind == Name && (t[c.i+4].kind == ',' || t[c.i+4].kind == ')')) {
                    int slot = lookup(c, c.i+1);
                    uint offset = 0;
                    uint field = slot < 0 ? Void : field_type(c.b, c.types[slot], c.i+3, offset, false, true);
                    if (atomic_arg && !call.commas && (field == U32 || field == U64) &&
                        offset < EmbeddedOffset && !(target.body & atom_pointer) &&
                        target.body >> 30 == (field == U32 ? 2u : 3u)) {
                        if (!record_ref(c.types[slot]) && !c.writable[slot]) return 13;
                        load_local(c, uint(slot), 0);
                        ArrayCode a = array_code(c);
                        link_field_address(a, offset, false);
                        finish_array(c, a);
                        emit(c, Push);
                        c.type = Opaque;
                        c.i += 4;
                        operand = false;
                        continue;
                    }
                    if (pthread_bytes(field)) {
                        uint param = param_type(c.b, target, call.commas);
                        uint kind = pthread_parameter(c.b.src, t[target.name], call.commas);
                        if (kind != field || (param != Opaque && (param < NamedPointer ||
                            pthread_field(c.b.src, t[param-NamedPointer]) != field))) return 10;
                        load_local(c, uint(slot), 0);
                        emit(c, 0xf9400000 | (offset << 10));
                        emit(c, Push);
                        c.type = param;
                        c.i += 4;
                        operand = false;
                        continue;
                    }
                }
                // The time module spells the borrowed input as voidptr(&seconds).
                if (target.external && !call.commas && word(c.b, c.i, "voidptr") &&
                    t[c.i+1].kind == '(' && t[c.i+2].kind == '&' && t[c.i+3].kind == Name &&
                    (word(c.b, target.name, "gmtime_r") || word(c.b, target.name, "localtime_r"))) {
                    int slot = lookup(c, c.i+3);
                    uint param = param_type(c.b, target, 0);
                    if (slot < 0 || param < NamedPointer || !word(c.b, param-NamedPointer, "time_t")) return 10;
                    c.i += 4;
                    if (c.types[slot] == Timespec && t[c.i].kind == '.' && word(c.b, c.i+1, "tv_sec"))
                        c.i += 2;
                    else if (c.types[slot] != Wide) return 10;
                    if (t[c.i].kind != ')' || t[c.i+1].kind != ',') return 10;
                    local_address(c, uint(slot));
                    c.type = param;
                    c.i++;
                    emit(c, Push);
                    operand = false;
                    continue;
                }
                // Darwin time(0) passes a null output pointer. Only the bare
                // zero argument can stand in for a named C pointer.
                if (target.external && k == Number && word(c.b, c.i, "0") &&
                    (t[c.i+1].kind == ',' || t[c.i+1].kind == ')') &&
                    param_type(c.b, target, call.commas) >= TimespecPointer) {
                    emit(c, 0xd2800000);
                    emit(c, Push);
                    c.type = Nil;
                    c.i++;
                    operand = false;
                    continue;
                }
                if (word(c.b, c.i, "c") && t[c.i+1].kind == StringLit) {
                    if (param_type(c.b, target, call.commas) != CStr ||
                        (t[c.i+2].kind != ',' && t[c.i+2].kind != ')')) return 10;
                    uint err = string_literal(c, t[c.i+1], false);
                    if (err) return err;
                    c.i += 2;
                    c.type = CStr;
                    emit(c, Push);
                    operand = false;
                    continue;
                }
            }
            if (k == '.' && t[c.i+1].kind == '.' && depth && ops[depth-1].kind == Index &&
                !ops[depth-1].commas) {
                c.type = Int;
                emit(c, 0x52800000);
                emit(c, Push);
                operand = false;
                continue;
            }
            if (k == Name && word(c.b, c.i, "err")) {
                // Fallible guards and or blocks keep the error in a hidden slot.
                uint j = c.locals;
                while (j && !word(c.b, c.names[j-1], "or") &&
                       (t[c.names[j-1]].kind != Declare || c.types[j-1] != ErrorValue) &&
                       !same(c.b, c.names[j-1], c.i)) j--;
                if (j && c.types[j-1] == ErrorValue) {
                    load_local(c, j-1, 0);
                    emit(c, Push);
                    c.type = ErrorValue;
                    c.i++;
                    operand = false;
                    continue;
                }
            }
            if (t[c.i+1].kind == '(' && (word(c.b, c.i, "error") ||
                word(c.b, c.i, "error_with_code"))) {
                ops[depth++] = Operator{MakeError, word(c.b, c.i, "error") ? 1u : 2u, 0};
                c.i += 2;
                continue;
            }
            if (word(c.b, c.i, "unsafe") && t[c.i+1].kind == '{' && !nil_literal(c.b, c.i)) {
                ops[depth++] = Operator{UnsafeExpr, 0, 0};
                c.unsafe_depth++;
                c.i += 2;
                continue;
            }
            if (k == '$' && word(c.b, c.i+1, "embed_file")) {
                EmbedPath path = embed_path(c.b.src, t, c.i);
                if (!path.len) return invalid_embed;
                uint offset = embed_offset(c.b.files, c.b.state->file_count, path.start);
                if (offset == ~0u) return embed_request;
                ArrayCode a = array_code(c);
                embed_address(a, offset);
                finish_array(c, a);
                c.type = Str;
                c.i += 9;
                operand = false;
                continue;
            }
            if (k == '$' && word(c.b, c.i+1, "d")) {
                uint fallback = integer_default(c.b.src, t, c.i);
                if (!fallback) return 18;
                ops[depth++] = Operator{Group, 0, 0};
                c.i = fallback;
                continue;
            }
            if (k == '$') {
                uint close = 0, resume = 0;
                uint err = select_branch(c.b, c.i, close, resume, c.function_id);
                if (err) return err;
                if (!close || close == c.i) return 8;
                ops[depth++] = Operator{Selected, close, resume};
                continue;
            }
            if (k == Arrow) {
                ops[depth++] = Operator{Receive, 0, 0};
                c.i++;
                continue;
            }
            if (word(c.b, c.i, "chan")) {
                c.type = read_type(c.b, c.i, false, c.file);
                if (!channel_type(c.type) || t[c.i].kind != '{') return 18;
                if (word(c.b, c.i+1, "cap") && t[c.i+2].kind == ':') {
                    ops[depth++] = Operator{Capacity, c.type, 0};
                    c.i += 3;
                    continue;
                }
                if (t[c.i+1].kind != '}') return 18;
                c.i += 2;
                emit(c, 0xd2800000);
                make_channel(c);
                emit(c, Push);
                operand = false;
                continue;
            }
            if (word(c.b, c.i, "spawn")) {
                uint mod = file_module(c.b, c.file);
                c.i++;
                bool qualified = qualified_name(c.b, c.i);
                if (qualified) {
                    mod = qualifier_module(c.b, c.file, c.i);
                    if (!mod) return 9;
                    c.i += 2;
                }
                if (t[c.i].kind != Name || t[c.i+1].kind != '(') return 8;
                uint slot = lookup_slot(c.b, c.i, c.file, mod, qualified);
                if (slot == table_size(c.b) || !c.b.object[slot]) return 9;
                uint id = c.b.object[slot]-1;
                Function fn = c.b.functions[id];
                if (qualified && !is_exported(fn)) return 9;
                if (fn.kind != Plain || fn.specialization || fn.attributes || fn.mut_args) return 18;
                c.i += 2;
                if (t[c.i].kind != ')') {
                    ops[depth++] = Operator{SpawnInvoke, id, 0};
                    continue;
                }
                if (fn.argc) return 10;
                bool detached = call_statement && !depth && t[c.i+1].kind != '.';
                uint err = spawn_call(c, id, detached);
                if (err) return err;
                c.i++;
                if (detached) return c.error;
                emit(c, Push);
                operand = false;
                continue;
            }
            if (k == '[') {
                if (t[c.i+1].kind == ']' || ((t[c.i+1].kind == Number || t[c.i+1].kind == Name) &&
                    t[c.i+2].kind == ']' && ((t[c.i+3].kind == Name &&
                    t[name_end(t, c.i+3)].kind == '{' &&
                    fixed_element(c.b, c.i+3, c.file)) ||
                    (t[c.i+3].kind == '[' && t[c.i+5].kind == ']' && t[c.i+7].kind == '{')))) {
                    c.type = read_type(c.b, c.i, false, c.file);
                    if (!array_type(c.type) || t[c.i].kind != '{') return 18;
                    uint item = element_type(c.type);
                    if (fixed_length(item)) item = element_type(item);
                    if (item == Opaque && !c.unsafe_depth && (fixed_length(c.type) ||
                        fixed_length(element_type(c.type)))) return 21;
                    if (fixed_length(c.type) && word(c.b, c.i+1, "init") && t[c.i+2].kind == ':') {
                        if (c.locals == 64) return 11;
                        ArrayCode a = array_code(c);
                        uint loop = begin_fill(a, fixed_length(c.type));
                        finish_array(c, a);
                        emit(c, 0xf94007e3); // index for this initializer
                        emit(c, Store | (c.locals << 10) | 3);
                        c.names[c.locals] = c.i+2; // ':' marks the implicit index
                        c.writable[c.locals] = false;
                        c.types[c.locals++] = Int;
                        ops[depth++] = Operator{Fill, c.type, loop};
                        c.i += 3;
                        continue;
                    }
                    if (!fixed_length(c.type) && fixed_length(element_type(c.type)) &&
                        word(c.b, c.i+1, "len") && t[c.i+2].kind == ':') {
                        ops[depth++] = Operator{RowCount, c.type, 0};
                        c.i += 3;
                        continue;
                    }
                    if (!fixed_length(c.type) && word(c.b, c.i+1, "cap") && t[c.i+2].kind == ':') {
                        ops[depth++] = Operator{Capacity, c.type, 0};
                        c.i += 3;
                        continue;
                    }
                    if (t[c.i+1].kind != '}') return 18;
                    if (sum_array(c.type) && !c.unsafe_depth) return 21;
                    c.i += 2;
                    if (fixed_length(c.type)) fixed_storage(c, c.type, false);
                    else make_array(c, 0);
                    emit(c, Push);
                    operand = false;
                } else {
                    uint hint = depth && (ops[depth-1].kind == Contains || ops[depth-1].kind == NotContains)
                        && enum_type(ops[depth-1].target) ? ops[depth-1].target : Void;
                    uint context = depth ? literal_context(c, ops[depth-1]) : expected;
                    if (array_type(context) && interface_type(element_type(context)))
                        hint = element_type(context);
                    ops[depth++] = Operator{ArrayLiteral, hint, 0};
                    c.i++;
                }
                continue;
            }
            if (k == '-' || k == '(' || k == '!' || k == '~' || k == '*') {
                ops[depth++] = Operator{uint(k == '-' ? Negate : k == '!' ? Not : k == '~' ? Complement : k == '*' ? Dereference : Group), 0, 0};
                c.i++;
                continue;
            }
            if (t[c.i+1].kind == '(' && word(c.b, c.i, "sizeof") &&
                t[c.i+2].kind == Name && t[c.i+3].kind == ')') {
                uint arg = type_argument(c.b, c.i+2, c.b.functions[c.function_id]);
                uint bytes = scalar_layout(c.b.src, t[arg]) & 15;
                if (!bytes) {
                    uint slot = lookup_slot(c.b, arg, c.file, file_module(c.b, c.file), false);
                    if (slot == table_size(c.b) || !c.b.object[slot]) return 18;
                    Function f = c.b.functions[c.b.object[slot]-1];
                    if (f.kind == IntegerAlias) bytes = scalar_layout(c.b.src, t[f.name+2]) & 15;
                    else if (f.kind == StructDecl && (f.attributes & UnionStorage)) bytes = f.second;
                    if (!bytes) return 18;
                }
                emit(c, 0x52800000 | (bytes << 5));
                c.type = Int;
                c.i += 4;
                emit(c, Push);
                operand = false;
                continue;
            }
            uint type = t[c.i+1].kind == '(' ? numeric_type(c.b, c.i) : Void;
            uint binding = c.b.functions[c.function_id].specialization;
            if (binding == OpaqueSlot) binding = Opaque;
            if (binding && binding != Str && binding != Bool &&
                same(c.b, c.i, c.b.functions[c.function_id].name+2)) {
                if (t[c.i+1].kind == '(') type = binding;
                if (t[c.i+1].kind == '{' && t[c.i+2].kind == '}') {
                    emit(c, 0x52800000);
                    c.type = binding;
                    c.i += 3;
                    emit(c, Push);
                    operand = false;
                    continue;
                }
            }
            if (type) {
                ops[depth++] = Operator{CastValue, type, 0};
                c.i += 2;
                continue;
            }
            if (k == '&' && t[c.i+1].kind == Name && t[c.i+2].kind == '.' &&
                t[c.i+3].kind == Name && t[c.i+4].kind == '[') {
                int slot = lookup(c, c.i+1);
                uint offset = 0;
                if (slot < 0 || !record_array(field_type(c.b, c.types[slot], c.i+3, offset))) return 18;
                if (!c.unsafe_depth && (!depth || ops[depth-1].kind != Invoke)) return 21;
                ops[depth++] = Operator{TakeAddress, 0, 0};
                c.i++;
                continue;
            }
            if (k == '&' && t[c.i+1].kind == Name && t[c.i+2].kind == '[' && !word(c.b, c.i+1, "map")) {
                int slot = lookup(c, c.i+1);
                if (slot >= 0 && (fixed_i32(c.types[slot]) || record_array(c.types[slot]))) {
                    if (!c.writable[slot]) return 13;
                    if (!c.unsafe_depth && (!depth || ops[depth-1].kind != Invoke ||
                        (fixed_i32(c.types[slot]) && !c.b.functions[ops[depth-1].target].external))) return 21;
                } else if (!c.unsafe_depth) return 21;
                ops[depth++] = Operator{TakeAddress, 0, 0};
                c.i++;
                continue;
            }
            if (k == '&' && (word(c.b, c.i+1, "voidptr") || word(c.b, c.i+1, "string")) && t[c.i+2].kind == '(') {
                bool text_slot = word(c.b, c.i+1, "string");
                if (!c.unsafe_depth && (!atomic_arg || text_slot)) return 21;
                // The pointer atomics use an erased address as their first argument.
                if (!atomic_arg || text_slot) {
                    ops[depth++] = Operator{CastValue, uint(text_slot ? StringPointer : OpaquePointer), 0};
                    c.i += 3;
                    continue;
                }
                c.i++;
            }
            if (word(c.b, c.i, "voidptr") && t[c.i+1].kind == '(') {
                // A generic voidptr argument may already have the requested type.
                ops[depth++] = Operator{CastValue, Opaque, uint(!c.unsafe_depth && !atomic_arg)};
                c.i += 2;
                continue;
            }
            if (k == '&' && word(c.b, c.i+1, "char") && t[c.i+2].kind == '(') {
                if (!c.unsafe_depth && !nil_literal(c.b, c.i+3)) return 21;
                ops[depth++] = Operator{CastValue, CStr, 0};
                c.i += 3;
                continue;
            }
            if (word(c.b, c.i, "cstring_to_vstring") && t[c.i+1].kind == '(') {
                if (!c.unsafe_depth) return 21;
                ops[depth++] = Operator{CastValue, Str, 0};
                c.i += 2;
                continue;
            }
            if (k == And) {
                uint next = c.i;
                uint dest = read_type(c.b, next, false, c.file);
                if (!record_link(dest) || t[next].kind != '(') return 18;
                if (!c.unsafe_depth) return 21;
                ops[depth++] = Operator{CastValue, dest, 0};
                c.i = next+1;
                continue;
            }
            if (word(c.b, c.i, "isnil") && t[c.i+1].kind == '(') {
                ops[depth++] = Operator{IsNil, 0, 0};
                c.i += 2;
                continue;
            }
            bool reference = k == '&';
            if (reference) {
                LinkAddress address = link_address(t, c.i);
                int base = address.base ? lookup(c, address.base) : -1;
                if (base >= 0) {
                    if (!c.unsafe_depth && !atomic_arg) return 21;
                    uint owner = c.types[base], offset = 0;
                    if (address.through_link) {
                        if (!record_link(owner)) return 18;
                        owner = link_target(owner);
                    } else if (!record_ref(owner) && !c.writable[base]) return 13;
                    uint field = field_type(c.b, owner, address.field, offset, true, true);
                    bool scalar = field == AtomicUintptr || field == U8 || field == U16 || field == U32 || field == U64;
                    if ((!record_ref(field) && !scalar) || offset >= EmbeddedOffset) return 18;
                    if (scalar && (!depth || ops[depth-1].kind != CastValue || ops[depth-1].target != Opaque))
                        return 18;
                    load_local(c, uint(base), 0);
                    ArrayCode a = array_code(c);
                    link_field_address(a, offset, address.through_link);
                    finish_array(c, a);
                    emit(c, Push);
                    c.type = scalar ? Opaque : record_link_base + record_id(field);
                    c.i = address.field+1;
                    operand = false;
                    continue;
                }
                uint next = c.i;
                int slot = lookup(c, c.i+1);
                if (slot >= 0) {
                    // Borrow the local for a call or a conditional output pointer.
                    uint local_type = c.types[slot];
                    if ((local_type == Opaque || local_type == Str) && c.unsafe_depth && c.writable[slot] &&
                        (!depth || ops[depth-1].kind != CastValue)) {
                        local_address(c, uint(slot));
                        c.type = local_type == Str ? StringPointer : OpaquePointer;
                        c.i += 2;
                        emit(c, Push);
                        operand = false;
                        continue;
                    }
                    if ((c.unsafe_depth || atomic_arg) && depth && ops[depth-1].kind == CastValue &&
                        ops[depth-1].target == Opaque && (local_type == Opaque || local_type == U8 ||
                        local_type == U16 || local_type == U32 || local_type == U64)) {
                        if (!c.writable[slot]) return 13;
                        local_address(c, uint(slot));
                        c.type = Opaque;
                        c.i += 2;
                        emit(c, Push);
                        operand = false;
                        continue;
                    }
                    if (native_record(local_type) && depth &&
                        (ops[depth-1].kind == Invoke || ops[depth-1].kind == InvokePointer)) {
                        load_local(c, uint(slot), 0);
                        c.type = TimespecPointer + (local_type - CTimespec);
                        c.i += 2;
                        emit(c, Push);
                        operand = false;
                        continue;
                    }
                    if (local_type >= Record && local_type < Reference && depth &&
                        ops[depth-1].kind == Invoke && !c.writable[slot]) {
                        load_local(c, uint(slot), 0);
                        c.type = Reference + record_id(local_type);
                        c.i += 2;
                        emit(c, Push);
                        operand = false;
                        continue;
                    }
                    if ((sum_value(local_type) && !c.writable[slot]) || map_type(local_type)) {
                        load_local(c, uint(slot), 0);
                        c.type = map_type(local_type) ? map_ref_base + local_type : SumRef + sum_id(local_type);
                        c.i += 2;
                        emit(c, Push);
                        operand = false;
                        continue;
                    }
                    bool native_arg = depth && ops[depth-1].kind == Invoke &&
                                      c.b.functions[ops[depth-1].target].external;
                    if (depth && ops[depth-1].kind == Invoke && c.writable[slot] &&
                        (local_type == U32 || local_type == U64 || local_type == Wide)) {
                        Operator call = ops[depth-1];
                        Function callee = c.b.functions[call.target];
                        uint ptr = local_type == U32 ? U32Pointer : local_type == U64 ? U64Pointer : I64Pointer;
                        bool expected = callee.kind == AtomicBinding && (callee.body & 255) == atom_cas &&
                                        call.commas == 1 && param_type(c.b, callee, 2) == local_type;
                        if (expected || (!native_arg && param_type(c.b, callee, call.commas) == ptr)) {
                            local_address(c, uint(slot));
                            c.type = expected ? Opaque : ptr;
                            c.i += 2;
                            emit(c, Push);
                            operand = false;
                            continue;
                        }
                    }
                    bool mask = local_type == U32 && native_arg;
                    bool clock = local_type == Timespec && native_arg;
                    if (mask && !c.writable[slot]) {
                        // os.signal_ignore_internal initializes a local mask through libc.
                        uint name = c.b.functions[ops[depth-1].target].name;
                        if (!word(c.b, name, "sigemptyset") && !word(c.b, name, "sigaddset") &&
                            !word(c.b, name, "sigprocmask")) return 10;
                    }
                    if (!mask && !clock && (!c.writable[slot] || (local_type != Int && local_type != I32))) return 10;
                    bool argument = depth && (ops[depth-1].kind == Invoke ||
                                               ops[depth-1].kind == InvokePointer);
                    if (!argument && !(borrow_arm && !depth && t[c.i+2].kind == '}')) return 18;
                    local_address(c, uint(slot));
                    c.type = clock ? TimespecPointer : mask ? U32Pointer :
                             local_type == Int ? IntPointer : I32Pointer;
                    c.i += 2;
                    emit(c, Push);
                    operand = false;
                    continue;
                }
                if (t[c.i+1].kind == Name && t[c.i+2].kind != '.' && t[c.i+2].kind != '{') {
                    uint entry = function_slot(c.b, c.i+1, file_module(c.b, c.file), false);
                    if (entry < table_size(c.b) && c.b.object[entry]) {
                        uint id = c.b.object[entry]-1;
                        Function global_value = c.b.functions[id];
                        uint ref = global_value.kind == StartupDecl ? constant_reference(global_value.result,
                            Record, typed_storage(global_value) || t[global_value.body+1].kind == '{') : Void;
                        if (ref) {
                            emit_call(c, id);
                            c.type = ref;
                            c.i += 2;
                            emit(c, Push);
                            operand = false;
                            continue;
                        }
                        if (depth && ops[depth-1].kind == Invoke && c.b.functions[ops[depth-1].target].external &&
                            global_value.kind == StartupDecl && (global_value.result == CMutex ||
                            (c.unsafe_depth && native_record(global_value.result)))) {
                            if (global_value.result == CMutex) {
                                Operator call = ops[depth-1];
                                c.type = param_type(c.b, c.b.functions[call.target], call.commas);
                                if (c.type != Opaque && !(c.type >= NamedPointer &&
                                    word(c.b, c.type-NamedPointer, "pthread_mutex_t"))) return 10;
                            } else c.type = TimespecPointer + (global_value.result - CTimespec);
                            emit_call(c, id);
                            c.i += 2;
                            emit(c, Push);
                            operand = false;
                            continue;
                        }
                    }
                }
                uint dest = read_type(c.b, next, false, c.file);
                if ((dest == I32Pointer || dest == IntPointer || dest >= TimespecPointer) &&
                    t[next].kind == '(') {
                    if (dest >= TimespecPointer && !c.unsafe_depth) return 21;
                    ops[depth++] = Operator{CastValue, dest, 0};
                    c.i = next+1;
                    continue;
                }
                if (map_reference(dest) && t[next].kind == '{' && t[next+1].kind == '}') {
                    empty_map(c);
                    emit(c, Push);
                    c.type = dest;
                    c.i = next + 2;
                    operand = false;
                    continue;
                }
                if (!record_ref(dest) || t[next].kind != '{') return 18;
                k = t[++c.i].kind;
            }
            bool qualified = k == Name && qualified_name(c.b, c.i) &&
                             lookup(c, c.i) < 0 && !word(c.b, c.i+2, "len");
            bool external = qualified && word(c.b, c.i, "C");
            uint mod = file_module(c.b, c.file);
            if (qualified) {
                if (!external) {
                    uint imported = qualifier_module(c.b, c.file, c.i);
                    if (imported) mod = imported;
                    else qualified = false; // May be a local enum.
                }
                if (qualified) c.i += 2;
                if (external && t[c.i+1].kind != '(') {
                    // A constant at the end of an if condition also precedes a brace.
                    uint record = t[c.i+1].kind == '{' ? native_record_type(c.b, c.i) : Void;
                    if (record) {
                        c.type = record;
                        native_storage(c, c.type, false);
                        uint err = begin_instance(c, ops, depth, operand);
                        if (err) return err;
                        continue;
                    }
                    if (word(c.b, c.i, "errno")) {
                        library_call(c, CallErrno);
                        emit(c, 0xb9800000); // ldrsw x0, [x0]
                        c.type = Int;
                    } else if (word(c.b, c.i, "SIG_ERR")) {
                        emit(c, 0x92800000); // mov x0, #-1
                        c.type = SignalError;
                    } else if (word(c.b, c.i, "MAP_FAILED")) {
                        emit(c, 0x92800000); // mov x0, #-1
                        c.type = Opaque;
                    } else {
                        uint code = darwin_constant(c.b, c.i);
                        if (code == ~0u) return 9;
                        emit(c, 0x52800000 | ((code & 0xffff) << 5));
                        if (code >> 16) emit(c, 0x72a00000 | ((code >> 16) << 5));
                        c.type = Int;
                    }
                    emit(c, Push);
                    c.i++;
                    operand = false;
                    continue;
                }
            }
            if (k == '?') {
                uint dest = read_type(c.b, c.i, false, c.file);
                if (!optional_payload(dest) || t[c.i].kind != '(') return 18;
                ops[depth++] = Operator{CastValue, dest, 0};
                c.i++;
                continue;
            }
            if (word(c.b, c.i, "none")) {
                emit(c, 0xd2800000);
                c.type = NoneValue;
            } else if ((c.unsafe_depth || atomic_arg) && word(c.b, c.i, "nil")) {
                emit(c, 0xd2800000);
                c.type = Nil;
            } else if (nil_literal(c.b, c.i)) {
                emit(c, 0xd2800000);
                c.type = Nil;
                c.i += 3;
            } else if (k == RuneLit) {
                uint ch = rune_value(c.b.src, t[c.i]);
                if (ch > 0x10ffff) return 15;
                c.type = (depth ? literal_context(c, ops[depth-1]) : expected) == U8 ? U8 : Int;
                if (c.type == U8 && ch > 255) return 15;
                load_u32(c, ch);
            } else if (word(c.b, c.i, "map")) {
                c.type = read_type(c.b, c.i, false, c.file);
                if (!map_type(c.type) || t[c.i].kind != '{' || t[c.i+1].kind != '}') return 18;
                c.i++;
                empty_map(c);
            } else if (k == StringLit || k == '@') {
                Token literal = t[c.i];
                if (k == '@') {
                    uint last = root_path_end(c.b, c.i);
                    if (!last) return 8;
                    literal = path_literal(c.b, c.i, last);
                    c.i = last;
                }
                uint err = string_literal(c, literal);
                if (err) return err;
                c.type = Str;
            } else if (word(c.b, c.i, "true") || word(c.b, c.i, "false")) {
                emit(c, word(c.b, c.i, "true") ? 0x52800020 : 0x52800000);
                c.type = Bool;
            } else if (word(c.b, c.i, "max_i64") || word(c.b, c.i, "min_i64")) {
                emit(c, word(c.b, c.i, "max_i64") ? 0x92f00000 : 0xd2f00000);
                c.type = Wide;
            } else if (k == Number && depth && (ops[depth-1].target == CStr ||
                       (c.unsafe_depth && record_ref(ops[depth-1].target))) &&
                       (ops[depth-1].kind == Eq || ops[depth-1].kind == Ne) && word(c.b, c.i, "0")) {
                emit(c, 0xd2800000);
                c.type = Nil;
            } else if (k == FloatLit) {
                uint level = depth;
                if (level && ops[level-1].kind == Negate) level--;
                uint hint = level ? literal_context(c, ops[level-1]) : expected;
                if (level && (ops[level-1].kind == CastValue || precedence(ops[level-1].kind) == 3))
                    hint = ops[level-1].target;
                uint err = numeric_literal(c, hint == F32 ? F32 : F64, false);
                if (err) return err;
            } else if (k == Number) {
                bool negative = depth && ops[depth-1].kind == Negate;
                if (negative) depth--;
                uint hint = underlying_integer(expected);
                uint type = !depth && (hint == I8 || hint == I32 || hint == Wide ||
                            (unsigned_type(hint) && !negative)) ? expected : Int;
                if (depth) {
                    Operator op = ops[depth-1];
                    if (op.kind == CastValue && !float_type(op.target) && op.target != Opaque && !sum_value(op.target) &&
                        !interface_type(op.target) && !optional_payload(op.target) && !named_bytes(op.target) &&
                        (!negative || signed_type(op.target) || op.target == U8))
                        type = op.target;
                    uint context = literal_context(c, op);
                    hint = underlying_integer(context);
                    if (hint == I8 || hint == I32 || hint == Wide || (hint == U8 && !negative) ||
                        (hint == U64 && !negative && (op.kind == Instance || op.kind == Invoke)) ||
                        (hint == U32 && !negative && (op.kind == Invoke ||
                         (op.kind == Instance && native_record(op.target))))) type = context;
                    if (op.kind == Index && map_type(op.target)) {
                        uint key = map_key(c.b, op.target);
                        if (signed_type(key) || (!negative && unsigned_type(key))) type = key;
                    }
                    uint left = underlying_integer(op.target);
                    if (precedence(op.kind) && (left == U32 || left == U64) && !negative) type = op.target;
                }
                uint err = numeric_literal(c, type, negative);
                if (err) return err;
            } else if (k == '.' && !depth && enum_type(expected) && t[c.i+1].kind == Name) {
                c.i++;
                uint err = enum_member(c, expected);
                if (err) return err;
            } else if (k == '.' && depth && t[c.i+1].kind == Name) {
                Operator op = ops[depth-1];
                uint type = op.target;
                if (op.kind == Invoke || op.kind == SpawnInvoke || op.kind == InvokePointer) type = param_type(c.b, c.b.functions[op.target], op.commas);
                else if (op.kind == Instance) {
                    uint offset = 0;
                    type = field_type(c.b, op.target, op.commas, offset);
                } else if (op.kind != Eq && op.kind != Ne && op.kind != ArrayLiteral &&
                           op.kind != Fallback && op.kind != CastValue) return 18;
                if (optional_enum(type)) type = optional_payload(type);
                c.i++;
                uint err = enum_member(c, type);
                if (err) return err;
            } else if (k == Name && (qualified || lookup(c, c.i) < 0)) {
                uint slot = external ? function_slot(c.b, c.i, mod, true) : lookup_slot(c.b, c.i, c.file, mod, qualified);
                if (slot == table_size(c.b) || !c.b.object[slot]) return 9;
                uint fn = concrete_function(c, c.b.object[slot]-1, c.i);
                if (fn == c.b.state->capacity) return 10;
                if (!external && file_module(c.b, c.b.functions[fn].file) != mod &&
                    file_module(c.b, c.b.functions[fn].file) != builtin_scope) qualified = true;
                if (qualified && !external && !is_exported(c.b.functions[fn])) return 9;
                if (c.b.functions[fn].kind == StructDecl && t[c.i+1].kind == '.' &&
                    t[c.i+2].kind == Name && t[c.i+3].kind == '(') {
                    c.i += 2;
                    uint method = function_slot(c.b, c.i, StaticScope + fn, false);
                    if (method == table_size(c.b) || !c.b.object[method]) return 9;
                    fn = c.b.object[method]-1;
                    if (qualified && !is_exported(c.b.functions[fn])) return 9;
                }
                if (c.b.functions[fn].kind == Signature) {
                    if (t[c.i+1].kind != '(') return 18;
                    ops[depth++] = Operator{CastValue, CallbackBase + fn, 0};
                    c.i += 2;
                    continue;
                }
                if (c.b.functions[fn].kind == ModuleInit) return 18;
                c.type = c.b.functions[fn].result;
                if (c.b.functions[fn].kind == StructDecl) {
                    if (qualified && (c.b.functions[fn].attributes & NoInit)) return 18;
                    if (reference) c.type = Reference + fn;
                    if (t[c.i+1].kind != '{') return 18;
                    emit_call(c, fn);
                    uint err = begin_instance(c, ops, depth, operand);
                    if (err) return err;
                    continue;
                }
                if (c.b.functions[fn].kind == EnumDecl) {
                    if (t[c.i+1].kind != '.' || t[c.i+2].kind != Name) return 18;
                    c.i += 2;
                    uint err = enum_member(c, c.type);
                    if (err) return err;
                    c.i++;
                    emit(c, Push);
                    operand = false;
                    continue;
                }
                if (c.b.functions[fn].kind == SumDecl || c.b.functions[fn].kind == InterfaceDecl ||
                    c.b.functions[fn].kind == IntegerAlias ||
                    c.b.functions[fn].kind == ByteArrayAlias) {
                    if (t[c.i+1].kind != '(') return 18;
                    ops[depth++] = Operator{CastValue, c.type, 0};
                    c.i += 2;
                    continue;
                }
                if (c.b.functions[fn].kind == ConstantDecl || c.b.functions[fn].kind == StartupDecl) {
                    if (t[c.i+1].kind == '(') return 9;
                    if (c.type == CMutex || (c.type >= Record && c.type < Reference &&
                        (c.b.functions[c.type-Record].attributes & HasPinnedField))) return 18;
                    emit_call(c, fn);
                    // A later in-place global write must not change an earlier value read.
                    if (record_value(c.type) && typed_storage(c.b.functions[fn]) && t[c.i+1].kind != '.')
                        copy_owned_fields(c, c.type, true);
                    if (native_record(c.type) && t[c.i+1].kind != '.') native_storage(c, c.type, true);
                    emit(c, Push);
                    c.i++;
                    operand = false;
                    continue;
                }
                if (t[c.i+1].kind != '(') {
                    Function target = c.b.functions[fn];
                    if (target.external || target.second || target.mut_args ||
                        target.attributes || target.kind != Plain) return 18;
                    function_address(c, fn);
                    c.type = CallbackBase + fn;
                    emit(c, Push);
                    c.i++;
                    operand = false;
                    continue;
                }
                if (!c.type && !(call_statement && !depth)) return 9;
                c.i += 2;
                if (t[c.i].kind != ')') {
                    ops[depth++] = Operator{Invoke, fn, 0};
                    continue;
                }
                if (c.b.functions[fn].attributes & PackedArgs) {
                    if (c.b.functions[fn].argc != 1) return 10;
                    make_array(c, 0);
                } else if (c.b.functions[fn].argc) return 10;
                if (c.b.functions[fn].second) tuple = fn+1;
                uint before = depth;
                uint err = finish_call(c, fn, ops, depth, call_statement);
                if (err) return err;
                if (before != depth) continue;
                if (call_statement && !depth) { c.i++; return c.error; }
            } else if (k == Name) {
                int slot = lookup(c, c.i);
                if (slot < 0) return 9;
                c.type = c.types[slot];
                if (c.type == Timespec) {
                    // Keep literal timespec locals on the stack until a value escapes.
                    local_address(c, uint(slot));
                    c.type = CTimespec;
                } else load_local(c, uint(slot), 0);
                // A value passed into a call or literal can outlive a write
                // through an alias. Plain local bindings copy at the store.
                if ((depth || expected) && t[c.i+1].kind != '.' &&
                    c.type >= Record && c.type < Reference &&
                    (c.b.functions[c.type-Record].attributes & (HasReference | HasPinnedField)))
                    copy_owned_fields(c, c.type);
                if (native_record(c.type) && t[c.i+1].kind != '.') native_storage(c, c.type, true);
            } else return 8;
            c.i++;
            emit(c, Push);
            operand = false;
            continue;
        }
        if (tuple) {
            if (depth || result_count == 1 || precedence(k) || k == '.' || k == '[') return 18;
            Function f = c.b.functions[tuple-1];
            uint i = f.name + f.second;
            pop_value(c, 0);
            for (uint j = 1; j < result_count; j++) {
                uint type = read_type(c.b, i, false, f.file);
                if (!type || t[i].kind != (j+1 == result_count ? ')' : ',')) return 18;
                i++;
                c.types[c.locals+j] = type;
                emit(c, Store | ((c.locals+j) << 10) | j);
            }
            return c.error;
        }
        if (k == '.' && word(c.b, c.i+1, "wait") && (thread_type(c.type) ||
            (array_type(c.type) && thread_type(element_type(c.type))))) {
            if (t[c.i+2].kind != '(' || t[c.i+3].kind != ')') return 10;
            bool many = array_type(c.type);
            uint result = handle_payload(many ? element_type(c.type) : c.type);
            pop_value(c, 0);
            if (many) join_array(c);
            else join_one(c);
            c.i += 4;
            if (call_statement && !depth) return c.error;
            if (!result) return 18;
            c.type = result + (many ? ArrayUnit : 0);
            emit(c, Push);
            continue;
        }
        if (optional_payload(c.type) && word(c.b, c.i, "or") && t[c.i+1].kind == '{') {
            if (depth == 64) return 11;
            pop_value(c, 0);
            if (boxed_optional(c.type)) unwrap_optional(c);
            uint success = c.pc;
            emit(c, boxed_optional(c.type) ? 0xb5000001 : 0xb5000000); // cbnz presence, success
            if (c.fallible == '?' && returns_none(c.b.src, t, c.i+2)) {
                return_none(c);
                if (!c.error) c.b.code[success] |= (c.pc - success) << 5;
                c.type = optional_payload(c.type);
                c.i += 5;
                emit(c, Push);
                continue;
            }
            ops[depth++] = Operator{Fallback, optional_payload(c.type), success};
            c.i += 2;
            operand = true;
            continue;
        }
        if (k == '.' && c.type == ErrorValue && t[c.i+2].kind == '(' && t[c.i+3].kind == ')') {
            bool message = word(c.b, c.i+1, "msg");
            if (!message && !word(c.b, c.i+1, "code")) return 9;
            pop_value(c, 0);
            // An IError field initialized with none has no method table.
            emit(c, 0xb5000000 | ((message ? 5u : 3u) << 5)); // cbnz x0, present
            default_error_property(c, message);
            emit(c, Branch | 5);
            emit(c, message ? 0xf9400801 : 0xf9400c01); // method or null
            emit(c, message ? 0xf9400000 : 0xf9400400); // receiver or value
            emit(c, 0xb4000041); // cbz x1, done
            emit(c, 0xd63f0020); // blr x1
            emit(c, Push);
            c.type = message ? Str : Int;
            c.i += 4;
            continue;
        }
        if (k == '(' && callback_type(c.type)) {
            uint fn = c.type - CallbackBase;
            Function sig = c.b.functions[fn];
            if (!sig.result && !(call_statement && !depth)) return 9;
            c.i++;
            if (t[c.i].kind != ')') {
                if (depth == 64) return 11;
                ops[depth++] = Operator{InvokePointer, fn, 0};
                operand = true;
                continue;
            }
            if (sig.argc) return 10;
            uint before = depth;
            uint err = finish_call(c, fn, ops, depth, call_statement, true);
            if (err) return err;
            if (before != depth) { operand = true; continue; }
            c.i++;
            if (call_statement && !depth) return c.error;
            c.type = sig.result;
            emit(c, Push);
            continue;
        }
        if (k == '.' && (native_record(c.type) || native_pointer(c.type))) {
            uint offset = 0;
            uint record = native_pointer(c.type) ? CTimespec + (c.type - TimespecPointer) : c.type;
            c.type = native_field(c.b, record, c.i+1, offset);
            if (!c.type) return 9;
            pop_value(c, 0);
            // ldrsw sign-extends signed fields. ldr w0 zero-extends the timebase.
            uint load = c.type == I32 ? 0xb9800000 : c.type == U32 ? 0xb9400000 : 0xf9400000;
            emit(c, load | ((offset / (is_wide(c.type) ? 8 : 4)) << 10));
            emit(c, Push);
            c.i += 2;
            continue;
        }
        if (k == '.' && t[c.i+1].kind == Name && ((c.type >= Record && c.type < ArrayUnit) ||
            sum_type(c.type) || enum_type(c.type) || integer_alias(c.type) || interface_type(c.type) ||
            (named_bytes(c.type) && t[c.i+2].kind == '(' && !word(c.b, c.i+1, "clone")))) {
            uint fn = c.b.state->capacity;
            if (interface_type(c.type)) {
                Function decl = c.b.functions[c.type - InterfaceBase];
                for (uint j = 0; j < decl.argc; j++) {
                    if (same(c.b, c.i+1, c.b.functions[decl.body+j].name)) {
                        fn = decl.body+j;
                        break;
                    }
                }
                if (fn == c.b.state->capacity) return 9;
            } else if (t[c.i+2].kind == '(' || generic_call(c.b, c.i+1)) {
                uint owner = enum_type(c.type) ? c.type - EnumBase : sum_type(c.type) ? sum_id(c.type) :
                             integer_alias(c.type) ? c.type & 65535 :
                             named_bytes(c.type) ? c.type - ByteArrayBase : record_id(c.type);
                uint slot = function_slot(c.b, c.i+1, ArrayUnit + owner, false);
                if (slot != table_size(c.b) && c.b.object[slot]) fn = c.b.object[slot]-1;
            }
            if (fn != c.b.state->capacity) {
                Function f = c.b.functions[fn];
                if (!is_exported(f) && file_module(c.b, f.file) != file_module(c.b, c.file)) return 9;
                if (!f.result && !(call_statement && !depth)) return 9;
                if (f.mut_args & 1) {
                    int receiver = lookup(c, c.i-1);
                    // A record containing pinned storage is updated in place.
                    // Its mutable reference already holds the receiver pointer.
                    if ((record_ref(c.type) && !(c.b.functions[record_id(c.type)].attributes & HasPinnedField)) ||
                        receiver < 0 || !c.writable[receiver] || c.types[receiver] != c.type ||
                        (c.i >= 2 && t[c.i-2].kind == '.')) return 13;
                    pop_value(c, 0);
                    local_address(c, uint(receiver));
                    emit(c, Push);
                }
                fn = concrete_function(c, fn, c.i+1);
                if (fn == c.b.state->capacity || t[c.i+2].kind != '(') return 10;
                f = c.b.functions[fn];
                c.i += 3;
                if (t[c.i].kind != ')') {
                    if (depth == 64) return 11;
                    ops[depth++] = Operator{Invoke, fn, 1};
                    operand = true;
                    continue;
                }
                if (f.attributes & PackedArgs) {
                    if (f.argc != 2) return 10;
                    make_array(c, 0);
                    emit(c, 0xaa0003e1); // mov x1, x0
                } else if (f.argc != 1) return 10;
                pop_value(c, 0);
                uint before = depth;
                uint err = finish_call(c, fn, ops, depth, call_statement);
                if (err) return err;
                if (before != depth) { operand = true; continue; }
                c.i++;
                if (call_statement && !depth) return c.error;
                c.type = f.result;
                if (f.second) tuple = fn+1;
                emit(c, Push);
                continue;
            }
            if (integer_alias(c.type) || named_bytes(c.type) || sum_type(c.type) || enum_type(c.type)) return 9;
            if ((c.b.functions[record_id(c.type)].attributes & EmbedsError) &&
                t[c.i+2].kind == '(' && t[c.i+3].kind == ')' &&
                (word(c.b, c.i+1, "msg") || word(c.b, c.i+1, "code"))) {
                bool message = word(c.b, c.i+1, "msg");
                pop_value(c, 0);
                default_error_property(c, message);
                emit(c, Push);
                c.type = message ? Str : Int;
                c.i += 4;
                continue;
            }
            uint offset = 0;
            c.type = field_type(c.b, c.type, c.i+1, offset);
            if (!c.type) return 9;
            pop_value(c, 0);
            if (offset >= union_member) {
                ArrayCode a = array_code(c);
                union_load(a, offset);
                finish_array(c, a);
            } else {
                if (offset >= EmbeddedOffset) {
                    emit(c, 0xf9400000); // ldr x0, [x0]
                    offset -= EmbeddedOffset;
                }
                emit(c, 0xf9400000 | (offset << 10)); // ldr x0, [x0, #field]
            }
            if (native_record(c.type) && t[c.i+2].kind != '.') native_storage(c, c.type, true);
            emit(c, Push);
            c.i += 2;
            continue;
        }
        // Array storage is immutable. Appends always construct a new value.
        if (k == '.' && word(c.b, c.i+1, "clone") && t[c.i+2].kind == '(' &&
            t[c.i+3].kind == ')' && array_type(c.type)) {
            c.i += 4;
            continue;
        }
        if (c.type == Str && byte_replace(c.b, c.i)) {
            uint from = single_byte(c.b, t[c.i+3]), to = single_byte(c.b, t[c.i+5]);
            if (!from || !to) return 18;
            copy_string(c, from, to);
            emit(c, Push);
            c.i += 7;
            continue;
        }
        if (k == '.' && word(c.b, c.i+1, "starts_with") && t[c.i+2].kind == '(') {
            if (depth == 64) return 11;
            if (c.type != Str) return 18;
            ops[depth++] = Operator{Prefix, 0, 0};
            operand = true;
            c.i += 3;
            continue;
        }
        if (k == '.' && c.type == Str && word(c.b, c.i+1, "str")) {
            if (!c.unsafe_depth) return 21;
            c.type = U8Pointer;
            c.i += 2;
            continue;
        }
        if (k == '.' && c.type == ArrayUnit + CStr && word(c.b, c.i+1, "data")) {
            // The pointer slots already have the native argv layout.
            pop_value(c, 0);
            emit(c, 0x91002000); // add x0, x0, #8
            emit(c, Push);
            c.type = CStrPointer;
            c.i += 2;
            continue;
        }
        if (k == '.' && c.type == RawArray) {
            pop_value(c, 0);
            c.type = Int;
            if (word(c.b, c.i+1, "len")) emit(c, 0xf9400000);
            else if (word(c.b, c.i+1, "element_size")) emit(c, 0xf9400400);
            else if (word(c.b, c.i+1, "data")) {
                if (!c.unsafe_depth) return 21;
                emit(c, 0x91004000); // add x0, x0, #16
                c.type = Opaque;
            } else return 9;
            emit(c, Push);
            c.i += 2;
            continue;
        }
        if (k == '.' && word(c.b, c.i+1, "len")) {
            pop_value(c, 0);
            if (c.type == Str) library_call(c, CallStrlen);
            else if (array_type(c.type)) emit(c, 0xf9400000);
            else if (map_type(map_read_type(c.type))) emit(c, 0xf9400400);
            else return 18;
            c.type = Int;
            emit(c, Push);
            c.i += 2;
            continue;
        }
        if (k == '[') {
            c.type = map_read_type(c.type);
            if (slot_value(c.type)) {
                if (!c.unsafe_depth) return 21;
            } else if (c.type != Str && !array_type(c.type) && !map_type(c.type)) return 18;
            if (depth == 64) return 11;
            ops[depth++] = Operator{Index, c.type, 0};
            c.i++;
            operand = true;
            continue;
        }
        if (c.type == ErrorValue && word(c.b, c.i + uint(k == '!'), "is") &&
            word(c.b, c.i + uint(k == '!') + 1, "none")) {
            pop_value(c, 0);
            emit(c, 0xf100001f); // cmp x0, #0
            emit(c, k == '!' ? 0x1a9f07e0 : 0x1a9f17e0);
            emit(c, Push);
            c.type = Bool;
            c.i += k == '!' ? 3 : 2;
            continue;
        }
        if (sum_type(c.type) && (word(c.b, c.i, "is") || word(c.b, c.i, "as") ||
            (k == '!' && word(c.b, c.i+1, "is")))) {
            // In *ref is T, dereference the sum before testing its tag.
            if (depth && ops[depth-1].kind == Dereference) {
                uint err = reduce_op(c, ops[--depth]);
                if (err) return err;
            }
            bool cast = word(c.b, c.i, "as");
            bool simple = !depth && c.i == first+1;
            c.i += k == '!' ? 2 : 1;
            uint variant = read_type(c.b, c.i, false, c.file);
            uint tag = sum_tag(c.b, c.type, variant);
            if (tag == 32) return 18;
            pop_value(c, 0);
            emit(c, 0xf9400001); // ldr x1, [x0]
            emit(c, 0x7100003f | (tag << 10)); // cmp w1, #tag
            if (cast) {
                emit(c, 0x54000040); // b.eq valid
                emit(c, 0xd4200020); // trap on a failed checked cast
                emit(c, 0xf9400400); // ldr x0, [x0, #8]
                c.type = variant;
            } else {
                if (simple && k != '!' && (t[c.i].kind == And || (condition && t[c.i].kind == '{'))) {
                    int slot = lookup(c, first);
                    if (slot >= 0 && !c.writable[slot]) {
                        uint err = narrow_sum(c, first, variant);
                        if (err) return err;
                    }
                }
                emit(c, k == '!' ? 0x1a9f07e0 : 0x1a9f17e0);
                c.type = Bool;
            }
            emit(c, Push);
            continue;
        }
        if (word(c.b, c.i, "in")) k = Contains;
        else if (k == '!' && word(c.b, c.i+1, "in")) { k = NotContains; c.i++; }
        // An indirect store can immediately follow an expression on the previous line.
        if (indirect_store(t, c.i)) k = 0;
        uint prec = precedence(k);
        while (depth) {
            uint op = ops[depth-1].kind;
            if (op == TakeAddress) return 18;
            if (op == Capacity || op == Fill || op == RowCount) break;
            if (op == Receive) {
                if (!channel_type(c.type)) return 18;
                depth--;
                channel_io(c, false);
                emit(c, Push);
                c.type = handle_payload(c.type);
                continue;
            }
            if (op == Group || op == IsNil || op == Selected || op == UnsafeExpr || op == Invoke || op == SpawnInvoke ||
                op == InvokePointer || op == Spread || op == Index || op == Prefix ||
                op == ArrayLiteral || op == Fallback || op == ErrorFallback ||
                op == MakeError || op == Instance || op == CastValue) break;
            if (op != Negate && op != Not && op != Complement && op != Dereference && precedence(op) < prec) break;
            uint err = reduce_op(c, ops[--depth]);
            if (err) return err;
        }
        if (k == Append) {
            // The immediate count may also name a decimal constant.
            uint bits = is_wide(c.type) ? 64 : 32;
            uint type = underlying_integer(c.type);
            if (type != U32 && type != U64 && type != Int && type != I32 && type != Wide) return 18;
            ulong amount = 0;
            if (t[c.i+1].kind == Name) {
                Token literal = decimal_token(c.b, c.i+1, c.file);
                amount = shift_count(c.b.src, literal);
            } else if (t[c.i+1].kind != Number || parse_integer(c.b, c.i+1, Int, false, amount)) return 18;
            if (amount >= bits) return 18;
            pop_value(c, 0);
            uint n = uint(amount);
            emit(c, (bits == 64 ? 0xd3400000 : 0x53000000) |
                    (((bits-n) % bits) << 16) | ((bits-1-n) << 10)); // lsl
            if (type == I32) narrow_integer(c, I32);
            emit(c, Push);
            c.i += 2;
            continue;
        }
        if (prec) {
            if (depth == 64) return 11;
            uint patch = 0;
            if (k == Or && !depth) c.locals = locals;
            if (k == And || k == Or) {
                if (c.type != Bool) return 18;
                pop_value(c, 0);
                patch = c.pc;
                emit(c, k == And ? 0x34000000 : 0x35000000);
            }
            ops[depth++] = Operator{k, c.type, patch};
            operand = true;
        } else if (k == '}' && depth && ops[depth-1].kind == Fill) {
            Operator fill = ops[--depth];
            uint item = element_type(fill.target);
            if (sum_value(item) && box_value(c, item, true)) return 18;
            if (!assignable(c.b, item, c.type)) return 18;
            pop_value(c, 0);
            if (fixed_length(item)) fixed_storage(c, item, true);
            c.locals--;
            c.type = fill.target;
            ArrayCode a = array_code(c);
            end_fill(a, fill.commas, c.type);
            finish_array(c, a);
            if (record_array(c.type)) fixed_storage(c, c.type, true);
            emit(c, Push);
        } else if (k == '}' && depth && ops[depth-1].kind == RowCount) {
            if (!index_type(c.type)) return 18;
            pop_value(c, 0);
            c.type = ops[--depth].target;
            fixed_storage(c, c.type, false);
            emit(c, Push);
        } else if (k == '}' && depth && ops[depth-1].kind == Capacity) {
            if (!index_type(c.type)) return 18;
            pop_value(c, 0);
            c.type = ops[--depth].target;
            if (channel_type(c.type)) make_channel(c);
            else make_array(c, 0); // append copies, so cap is only a hint
            emit(c, Push);
        } else if (k == '}' && depth && ops[depth-1].kind == UnsafeExpr) {
            depth--;
            c.unsafe_depth--;
        } else if (k == '}' && depth && ops[depth-1].kind == Selected) {
            Operator selected = ops[--depth];
            if (c.i != selected.target) return 8;
            c.i = selected.commas;
            continue;
        } else if (depth && ops[depth-1].kind == Instance) {
            LOCAL Operator &instance = ops[depth-1];
            uint offset = 0;
            uint expected = field_type(c.b, instance.target, instance.commas, offset);
            bool required = depth >= 2 && ops[depth-2].kind == RequiredFields;
            if (required && offset < 64) {
                if (offset < 32) ops[depth-2].target &= ~(1u << offset);
                else ops[depth-2].commas &= ~(1u << (offset-32));
            }
            if (box_value(c, expected, true)) return 18;
            if (!assignable(c.b, expected, c.type)) return 18;
            if (fixed_length(expected)) {
                pop_value(c, 0);
                fixed_storage(c, expected, true);
                emit(c, 0xaa0003e1);
            } else pop_value(c, 1);
            emit(c, 0xf94003e0); // ldr x0, [sp]
            if (native_record(instance.target)) {
                native_store(c, expected, offset);
                offset = ~0u;
            } else if (offset >= union_member) {
                if (t[c.i + uint(k == ',')].kind != '}') return 18;
                ArrayCode a = array_code(c);
                union_store(a, offset);
                finish_array(c, a);
                offset = ~0u;
            } else if (offset >= EmbeddedOffset) {
                emit(c, 0xf9400000); // use the fresh embedded record
                offset -= EmbeddedOffset;
            } else if (!offset && (c.b.functions[record_id(instance.target)].attributes & EmbedsRecord)) {
                // Keep the fresh allocation independent of any supplied value.
                emit(c, 0xf9400000);
                uint count = record_fields(c.b.functions[expected-Record]);
                for (uint j = 0; j < count; j++) {
                    emit(c, 0xf9400022 | (j << 10)); // ldr x2, [x1, #field]
                    emit(c, 0xf9000002 | (j << 10)); // str x2, [x0, #field]
                }
                offset = ~0u;
            }
            if (offset != ~0u) emit(c, 0xf9000001 | (offset << 10));
            if (k == ',') c.i++;
            if (t[c.i].kind == '}') {
                c.type = instance.target;
                depth--;
                if (required) {
                    Operator missing = ops[--depth];
                    if (missing.target || missing.commas) return 18;
                }
            } else {
                if (t[c.i].kind != Name || t[c.i+1].kind != ':') return 18;
                instance.commas = c.i;
                operand = true;
                c.i++;
            }
        } else if ((k == ',' || k == ')') && depth && ops[depth-1].kind == MakeError) {
            LOCAL Operator &op = ops[depth-1];
            if (c.type != (op.commas ? Int : Str)) return 18;
            if (k == ',') {
                if (++op.commas >= op.target) return 10;
                operand = true;
            } else {
                if (op.commas+1 != op.target) return 10;
                // Built-in errors have constant properties and no method addresses.
                emit(c, 0x52800400); // mov w0, #32
                library_call(c, CallMalloc);
                emit(c, op.commas ? (Pop | 2) : 0x52800002);
                emit(c, Pop | 1);
                emit(c, 0xa9000801); // stp x1, x2, [x0]
                emit(c, 0xa9017c1f); // stp xzr, xzr, [x0, #16]
                emit(c, Push);
                c.type = ErrorValue;
                depth--;
            }
        } else if (k == '}' && depth && (ops[depth-1].kind == Fallback ||
                   ops[depth-1].kind == ErrorFallback)) {
            Operator fallback = ops[--depth];
            if (fallback.kind == ErrorFallback) c.locals--;
            if (box_value(c, fallback.target, true)) return 18;
            if (c.type != fallback.target) return 18;
            pop_value(c, 0);
            if (c.error || c.pc - fallback.commas >= (1u << 18)) return 11;
            c.b.code[fallback.commas] |= (c.pc - fallback.commas) << 5;
            emit(c, Push);
        } else if ((k == ',' || k == ']') && depth && ops[depth-1].kind == ArrayLiteral) {
            LOCAL Operator &array = ops[depth-1];
            if (c.type == Opaque) c.type = OpaqueSlot;
            if (c.type >= 32 * ArrayUnit || !c.type || optional_sum(c.type)) return 18;
            if (interface_type(array.target) && box_interface(c, array.target, true)) return 18;
            if (array.target && array.target != c.type) return 18;
            array.target = c.type;
            if (fixed_length(c.type)) {
                pop_value(c, 0);
                fixed_storage(c, c.type, true);
                emit(c, Push);
            }
            if (++array.commas > 4095) return 11;
            if (k == ',' && t[c.i+1].kind != ']') operand = true;
            else {
                if (k == ',') c.i++;
                make_array(c, array.commas, underlying_integer(array.target) == I32 && t[c.i+1].kind == '!');
                c.type = array.target + ArrayUnit;
                if (t[c.i+1].kind == '!') {
                    if (fixed_length(array.target)) {
                        c.type = matrix_of(array.commas, array.target);
                        if (!c.type) return 18;
                    } else if (array.target >= Record && array.target < Reference) {
                        c.type = array_of_records(array.commas, array.target - Record);
                        if (!c.type) return 18;
                        fixed_storage(c, c.type, true);
                    } else if (sum_value(array.target)) {
                        c.type = array_of_sums(array.commas, sum_id(array.target));
                        if (!c.type) return 18;
                    } else if (integer_alias(array.target)) {
                        c.type = array_of_alias(array.commas, array.target - AliasBase);
                        if (!c.type) return 18;
                    } else {
                        uint tag = fixed_tag(array.target);
                        if (array.target != Int && !tag) return 18;
                        c.type = FixedBase + tag + array.commas - 1;
                    }
                    c.i++;
                }
                emit(c, Push);
                depth--;
            }
        } else if (k == '.' && t[c.i+1].kind == '.' && depth && ops[depth-1].kind == Index) {
            if (!index_type(c.type) || ops[depth-1].commas ||
                map_type(ops[depth-1].target) || slot_value(ops[depth-1].target)) return 18;
            if (t[c.i+2].kind != ']') {
                ops[depth-1].commas = 1;
                operand = true;
                c.i += 2;
                continue;
            }
            c.type = ops[--depth].target;
            slice_sequence(c, c.type == Str, false);
            emit(c, Push);
            c.i += 2;
        } else if (k == ']' && depth && ops[depth-1].kind == Index) {
            if (map_type(ops[depth-1].target)) {
                pop_value(c, 0);
                if (!prepare_key(c, map_key(c.b, ops[depth-1].target), c.type)) return 18;
                pop_value(c, 1);
                find_key(c, c.type);
                c.type = map_value(c.b, ops[depth-1].target);
                if (word(c.b, c.i+1, "or") && t[c.i+2].kind == '{') {
                    ops[depth-1] = Operator{Fallback, c.type, c.pc};
                    emit(c, 0xb5000001); // cbnz x1, success (even if the value is zero)
                    c.i += 3;
                    operand = true;
                    continue;
                }
                // A miss already yields zero for scalar values. Build other defaults
                // lazily, without inserting the missing key into the outer map.
                if (depth == 1 && c.guard == 1 && t[c.i+1].kind == '{') {
                    c.guard = '['; // find_key leaves a nonzero slot in x1 on success
                } else if (sum_type(c.type) || record_ref(c.type) || channel_type(c.type)) return 18;
                else if (c.type == Str || map_type(c.type) || c.type >= Record) {
                    uint found = c.pc;
                    emit(c, 0xb5000001); // cbnz x1, found
                    if (array_type(c.type)) make_array(c, 0);
                    else if (map_type(c.type)) empty_map(c);
                    else if (c.type >= Record) emit_call(c, c.type - Record);
                    else {
                        emit(c, Literal);
                        emit(c, Branch | 2);
                        emit(c, 0);
                    }
                    if (!c.error) c.b.code[found] |= (c.pc - found) << 5;
                }
                emit(c, Push);
                c.i++;
                depth--;
                continue;
            }
            if (!index_type(c.type)) return 18;
            depth--;
            if (ops[depth].commas) {
                c.type = ops[depth].target;
                slice_sequence(c, c.type == Str, true);
                emit(c, Push);
                c.i++;
                continue;
            }
            if (slot_value(ops[depth].target)) {
                pop_value(c, 0);
                ArrayCode a = array_code(c);
                pointer_slot(a, slot_layout(c.b, ops[depth].target), true);
                finish_array(c, a);
                c.type = slot_value(ops[depth].target);
                c.i++;
                continue;
            }
            bool words = fixed_i32(ops[depth].target);
            bool bytes = ops[depth].target == Str;
            sequence_bounds(c, bytes, false);
            emit(c, 0xeb02003f); // cmp x1, x2
            bool fallback = word(c.b, c.i+1, "or") && t[c.i+2].kind == '{';
            if (!fallback) {
                emit(c, 0x54000043); // b.lo in_bounds
                emit(c, 0xd4200020); // brk #1
            } else emit(c, bytes ? 0x54000062 : 0x54000082); // b.hs fallback
            if (depth && ops[depth-1].kind == TakeAddress) {
                if (!fallback && record_array(ops[depth].target)) {
                    uint type = element_type(ops[depth].target), offset = 0;
                    if (t[c.i+1].kind != '.' || t[c.i+2].kind != Name ||
                        field_type(c.b, type, c.i+2, offset) != U64) return 18;
                    ArrayCode a = array_code(c);
                    record_field_address(a, offset);
                    finish_array(c, a);
                    c.i += 2;
                    c.type = U64Pointer;
                    depth--;
                } else {
                    if (fallback || !fixed_length(ops[depth].target) ||
                        (!words && element_type(ops[depth].target) != U64)) return 18;
                    depth--;
                    emit(c, words ? 0x8b010800 : 0x8b010c00);
                    emit(c, 0x91002000); // skip length
                    c.type = words ? I32Pointer : U64Pointer;
                }
            } else if (bytes) {
                emit(c, 0x38616800); // ldrb w0, [x0, x1]
                c.type = U8;
            } else {
                emit(c, words ? 0x8b010800 : 0x8b010c00);
                emit(c, words ? 0xb9800800 : 0xf9400400); // ldrsw or ldr at offset 8
                c.type = element_type(ops[depth].target);
                if (record_array(ops[depth].target) && t[c.i+1].kind != '.') {
                    if (fallback) return 18;
                    copy_array_item(c, ops[depth].target);
                }
            }
            if (fallback) {
                ops[depth++] = Operator{Fallback, c.type, c.pc};
                emit(c, 0x54000003); // b.lo success (loads preserve flags)
                c.i += 2;
                operand = true;
            } else emit(c, Push);
        } else if ((k == ',' || k == ')') && depth && (ops[depth-1].kind == Invoke ||
                   ops[depth-1].kind == SpawnInvoke || ops[depth-1].kind == InvokePointer || ops[depth-1].kind == Spread)) {
            Operator call = ops[depth-1];
            Function f = c.b.functions[call.target];
            uint param = param_type(c.b, f, call.commas);
            if (call.kind == Spread) {
                if (k != ')') return 10;
                param += ArrayUnit;
            }
            if (param == RawArray && c.type != RawArray) {
                uint err = pack_array(c);
                if (err) return err;
            }
            if (box_value(c, param, true)) return 18;
            bool native_arg = f.external && ((f.kind == AtomicBinding &&
                ((param == Wide && c.type == Int) || (param == U64 && c.type == Wide))) ||
                (param == I32 && c.type == Int) ||
                (param == Opaque && (c.type == IntPointer || c.type == I32Pointer || c.type == U8Pointer)));
            bool borrow = map_reference(param) && map_read_type(param) == c.type;
            if (!native_arg && !borrow && !assignable(c.b, param, c.type))
                return c.type == Bool && f.argc ? 14 : 10;
            if (k == ',') {
                ops[depth-1].commas++;
                operand = true;
            } else {
                depth--;
                uint n = call.commas + 1;
                // V variadics occupy a single array register. A spread argument
                // already has the required representation.
                if ((f.attributes & PackedArgs) && call.kind != Spread) {
                    if (n+1 < f.argc) return 10;
                    make_array(c, n+1-f.argc);
                    emit(c, Push);
                    n = f.argc;
                }
                if (n < f.argc || (n != f.argc && f.kind != Variadic)) return 10;
                if (f.attributes & Disabled) {
                    if (!call_statement || depth || call.kind != Invoke) return 18;
                    // Check argument types, then discard even their side effects.
                    c.pc = start_pc;
                    c.reloc_count = start_relocs;
                    c.locals = locals;
                    c.i++;
                    return c.error;
                }
                if (call.kind == SpawnInvoke) {
                    bool detached = call_statement && !depth && t[c.i+1].kind != '.';
                    uint err = spawn_call(c, call.target, detached);
                    if (err) return err;
                    c.i++;
                    if (detached) return c.error;
                    emit(c, Push);
                    continue;
                }
                // For long V calls leave the arguments in their expression stack
                // slots. The last argument is at sp. Short calls use x0..x15.
                if (n <= 16)
                    for (uint j = n; j; j--) pop_value(c, j-1);
                uint bytes = f.external && (n > 8 || n > f.argc) ? stack_arguments(c, f, n) : 0;
                if (f.second) tuple = call.target+1;
                uint before = depth;
                uint call_err = finish_call(c, call.target, ops, depth, call_statement,
                                            call.kind == InvokePointer);
                if (call_err) return call_err;
                if (bytes) emit(c, 0x910003ff | (bytes << 10));
                if (before != depth) { operand = true; continue; }
                c.type = f.result;
                if (call_statement && !depth) { c.i++; return c.error; }
                emit(c, Push);
            }
        } else if (k == ')' && depth && ops[depth-1].kind == CastValue) {
            uint dest = ops[--depth].target;
            if (sum_value(dest) || interface_type(dest)) {
                uint err = box_value(c, dest, true);
                if (err) return err;
                c.i++;
                continue;
            }
            if (callback_type(dest)) {
                if (c.type != HandlerBase + (dest - CallbackBase)) return 18;
                c.type = dest;
                c.i++;
                continue;
            }
            if ((dest == U64 || dest == Int) && c.type == Opaque) {
                c.type = dest;
                c.i++;
                continue;
            }
            if (dest >= Opaque) {
                if (dest == Opaque) {
                    if (ops[depth].commas && c.type != Opaque) return 21;
                    if (c.type != Nil && !pointer_type(c.type)) return 18;
                } else if (c.type != Nil && !((dest >= TimespecPointer || slot_value(dest)) && c.type == Opaque)) return 18;
                c.type = dest;
                c.i++;
                continue;
            }
            if (dest == CStr || dest == Str) {
                if (dest == Str) {
                    if (c.type != CStr) return 18;
                    // Copy borrowed libc storage before another call can change it.
                    emit(c, 0x52800000);
                    emit(c, Push);
                    slice_sequence(c, true, false);
                    emit(c, Push);
                } else if (c.type != U8Pointer && c.type != Nil) return 18;
                c.type = dest;
                c.i++;
                continue;
            }
            if ((boxed_optional(dest) || optional_sum(dest)) && box_value(c, dest, true)) return 18;
            if (named_bytes(dest) || optional_payload(dest)) {
                if (optional_payload(dest) ? !assignable(c.b, dest, c.type) :
                    c.type != ArrayUnit + U8 && c.type != dest) return 18;
                c.type = dest;
                c.i++;
                continue;
            }
            if (dest == c.type) {
                c.i++;
                continue;
            }
            if (!enum_type(c.type) && !signed_type(c.type) && !unsigned_type(c.type) &&
                !float_type(c.type)) return 18;
            pop_value(c, 0);
            if (float_type(dest)) {
                float_operand(c, c.type, dest, 0);
                float_result(c, dest);
            } else if (float_type(c.type)) {
                float_operand(c, c.type, c.type, 0);
                emit(c, 0x9e380000 | (c.type == F64 ? 1u << 22 : 0) |
                        (unsigned_type(dest) ? 1u << 16 : 0)); // fcvtzs or fcvtzu
            } else if (enum_type(c.type) && is_wide(dest)) narrow_integer(c, I32);
            if (narrow_type(dest) || underlying_integer(dest) == I32) narrow_integer(c, dest);
            else if (underlying_integer(dest) == U32) emit(c, 0x2a0003e0); // mov w0, w0
            emit(c, Push);
            c.type = dest;
        } else if (k == ')' && depth && ops[depth-1].kind == Prefix) {
            if (c.type != Str) return 18;
            depth--;
            pop_value(c, 1);
            pop_value(c, 0);
            emit(c, 0x38401422); // ldrb w2, [x1], #1
            emit(c, 0x34000082); // cbz w2, success
            emit(c, 0x38401403); // ldrb w3, [x0], #1
            emit(c, 0x6b03005f); // cmp w2, w3
            emit(c, 0x54ffff80); // b.eq loop
            emit(c, 0x7100005f); // cmp w2, #0
            emit(c, 0x1a9f17e0); // cset w0, eq
            c.type = Bool;
            emit(c, Push);
        } else if (k == ')' && depth && ops[depth-1].kind == IsNil) {
            if (!pointer_type(c.type)) return 18;
            depth--;
            ArrayCode a = array_code(c);
            pointer_is_nil(a);
            finish_array(c, a);
            c.type = Bool;
        } else if (k == ')' && depth && ops[depth-1].kind == Group) {
            depth--;
        } else {
            if (depth) return 8;
            if (result_count != 1) return 18;
            if (condition && c.type != Bool) return 14;
            if (!condition) c.locals = locals;
            pop_value(c, 0);
            if (c.type != ArrayUnit + expected && c.type != ErrorValue)
                return box_value(c, expected, false);
            break;
        }
        c.i++;
    }
    return c.error;
}

struct MatchState {
    uint base, name, seen[8], covered, miss, done;
    bool wildcard, all_returned, arm_returned;
};

GPU_NOINLINE uint match_arm(LOCAL Builder &c, LOCAL MatchState &m) {
    GLOBAL Token *t = c.b.tokens;
    if (m.wildcard) return 7;
    m.arm_returned = false;
    m.miss = 0;
    if (word(c.b, c.i, "else")) {
        m.wildcard = true;
        c.i++;
    } else if (enum_type(c.types[m.base])) {
        Function decl = c.b.functions[c.types[m.base] - EnumBase];
        if (decl.end - decl.body > 256) return 11;
        load_local(c, m.base, 1);
        bool first = true;
        for (;;) {
            if (t[c.i].kind != '.' || t[c.i+1].kind != Name) return 7;
            c.i++;
            uint j = enum_index(c, decl);
            if (j == decl.end - decl.body) return 9;
            uint bit = 1u << (j % 32);
            if (m.seen[j/32] & bit) return 4;
            m.seen[j/32] |= bit;
            m.covered++;
            // Compare actual enum values, including explicit assignments.
            load_u32(c, c.b.code[decl.base + 2*j + 1]);
            emit(c, first ? 0x6b00003f : 0x7a401024); // cmp / ccmp w1, w0, #4, ne
            first = false;
            c.i++;
            if (t[c.i].kind != ',') break;
            c.i++;
        }
        m.miss = c.pc;
        emit(c, 0x54000001); // b.ne next
    } else {
        uint bits = 0, variant = 0, tag = 0;
        for (;;) {
            variant = read_type(c.b, c.i, false, c.file);
            tag = sum_tag(c.b, c.types[m.base], variant);
            if (tag == 32) return 18;
            uint bit = 1u << tag;
            if (m.seen[0] & bit) return 4;
            m.seen[0] |= bit;
            m.covered++;
            bits |= bit;
            if (t[c.i].kind != ',') break;
            c.i++;
        }
        load_local(c, m.base, 0);
        emit(c, 0xf9400001); // ldr x1, [x0]
        if (bits == (1u << tag)) {
            emit(c, 0x7100003f | (tag << 10)); // cmp w1, #tag
            m.miss = c.pc;
            emit(c, 0x54000001); // b.ne next
            if (m.name) {
                uint err = narrow_sum(c, m.name, variant);
                if (err) return err;
            }
        } else {
            emit(c, 0x52800022); // mov w2, #1
            emit(c, 0x1ac12042); // lsl w2, w2, w1
            emit(c, 0x52800003 | ((bits & 65535) << 5));
            if (bits >> 16) emit(c, 0x72a00003 | ((bits >> 16) << 5));
            emit(c, 0x6a03005f); // tst w2, w3
            m.miss = c.pc;
            emit(c, 0x54000000); // b.eq next
        }
    }
    if (t[c.i].kind != '{') return 7;
    c.i++;
    return c.error;
}

GPU_NOINLINE uint begin_match(LOCAL Builder &c, LOCAL MatchState &m) {
    uint start = ++c.i;
    uint err = expression(c, false);
    if (err) return err;
    if (!sum_type(c.type) && !enum_type(c.type)) return 18;
    if (c.b.tokens[c.i].kind != '{') return 7;
    if (c.locals == 64) return 11;
    m = MatchState{};
    m.all_returned = true;
    m.base = c.locals;
    int slot = lookup(c, start);
    if (c.i == start+1 && slot >= 0 && !c.writable[slot]) m.name = start;
    // Evaluate even a call or an indexed subject exactly once.
    store_local(c, c.locals);
    c.types[c.locals] = c.type;
    c.names[c.locals] = start-1;
    c.writable[c.locals++] = false;
    c.i++;
    return match_arm(c, m);
}

// Chain the successful arms' branches in the instruction buffer until
// their common destination is known. Only misses reach the next test.
GPU_NOINLINE uint finish_arm(LOCAL Builder &c, LOCAL MatchState &m, LOCAL bool &finished) {
    if (c.b.tokens[c.i].kind != '}') return 7;
    c.i++;
    c.locals = m.base+1;
    m.all_returned = m.all_returned && m.arm_returned;
    finished = c.b.tokens[c.i].kind == '}';
    if (!finished) {
        uint site = c.pc;
        emit(c, m.done);
        m.done = site;
    }
    if (c.error) return c.error;
    if (m.miss) {
        if (c.pc - m.miss >= (1u << 18)) return 11;
        c.b.code[m.miss] |= (c.pc - m.miss) << 5;
    }
    if (!finished) return match_arm(c, m);
    uint type = c.types[m.base];
    Function decl = c.b.functions[enum_type(type) ? type - EnumBase : sum_id(type)];
    uint count = enum_type(type) ? decl.end - decl.body : decl.argc;
    if (!m.wildcard && m.covered != count) return 18;
    while (m.done) {
        uint site = m.done;
        m.done = c.b.code[site];
        c.b.code[site] = Branch | (c.pc - site);
    }
    c.locals = m.base;
    c.i++;
    return 0;
}

GPU_NOINLINE uint match_value(LOCAL Builder &c, uint expected) {
    MatchState m;
    uint err = begin_match(c, m);
    uint type = Void;
    bool finished = false;
    while (!err && !finished) {
        err = expression(c, false, false, 1, expected);
        if (err) return err;
        if (type && c.type != type) return 18;
        type = c.type;
        err = finish_arm(c, m, finished);
    }
    return err;
}

GPU uint println_call(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    if (t[++c.i].kind != '(') return 7;
    c.i++;
    uint err = word(c.b, c.i, "match") ? match_value(c, Void) : expression(c, false);
    if (err) return err;
    if (c.type == Str || c.type == Bool) {
        if (c.type == Bool) {
            emit(c, 0x340000c0); // cbz w0, false
            emit(c, Literal);
            emit(c, Branch | 3);
            emit(c, 0x65757274); // true
            emit(c, 0);
            emit(c, Branch | 5);
            emit(c, Literal);
            emit(c, Branch | 3);
            emit(c, 0x736c6166); // false
            emit(c, 0x65);
        }
        emit(c, CallPuts);
    } else if (float_type(c.type) || signed_type(c.type) || unsigned_type(c.type)) {
        // Darwin varargs are passed on the stack, with f32 promoted to double.
        if (float_type(c.type)) {
            float_operand(c, c.type, F64, 0);
            if (c.type == F32) emit(c, 0x9e660000); // fmov x0, d0
            emit(c, Push);
            // Use a trailing .0 for whole numbers in V's fixed-point range.
            emit(c, 0x9240f801); // and x1, x0, #0x7fffffffffffffff
            emit(c, 0xd2e825c2); // 1e6 as IEEE bits
            emit(c, 0xf2d09002);
            emit(c, 0xeb02003f); // cmp x1, x2
            emit(c, 0x54000182); // b.hs large
            emit(c, 0x1e65c001); // frintz d1, d0
            emit(c, 0x1e612000); // fcmp d0, d1
            emit(c, 0x540000a1); // b.ne fractional
            emit(c, Literal);
            emit(c, Branch | 10);
            emit(c, 0x66312e25); // "%.1f\n"
            emit(c, 10);
            emit(c, Literal);
            emit(c, Branch | 6);
            emit(c, c.type == F32 ? 0x67372e25 : 0x36312e25); // "%.7g\n" or "%.16g\n"
            emit(c, c.type == F32 ? 10 : 0x0a67);
            emit(c, Literal);
            emit(c, Branch | 2);
            emit(c, 0x000a6725); // large: "%g\n"
        } else if (is_wide(c.type)) {
            emit(c, Push);
            emit(c, Literal);
            emit(c, Branch | 3);
            emit(c, underlying_integer(c.type) == U64 ? 0x756c6c25 : 0x646c6c25); // "%lld\n"
            emit(c, 10);
        } else {
            emit(c, Push);
            emit(c, Literal);
            emit(c, Branch | 2);
            emit(c, underlying_integer(c.type) == U32 ? 0x000a7525 : 0x000a6425); // "%d\n"
        }
        emit(c, CallPrintf);
        emit(c, Pop);
    } else return 18;
    c.reloc_count++;
    if (t[c.i].kind != ')') return 7;
    c.i++;
    return c.error;
}

// Both arms leave a value of the same type in x0 at the join.
GPU_NOINLINE uint value_expression(LOCAL Builder &c, uint expected = Void) {
    if (word(c.b, c.i, "match")) return match_value(c, expected);
    if (!word(c.b, c.i, "if")) return expression(c, false, false, 1, expected);
    GLOBAL Token *t = c.b.tokens;
    uint locals = c.locals;
    c.i++;
    uint err = expression(c, true);
    if (err) return err;
    if (t[c.i].kind != '{') return 7;
    c.i++;
    uint cond = c.pc;
    emit(c, 0x34000000);
    err = expression(c, false, false, 1, expected, expected == Void);
    if (err) return err;
    if (t[c.i].kind != '}' || !word(c.b, c.i+1, "else") || t[c.i+2].kind != '{') return 7;
    c.i += 3;
    uint type = c.type;
    uint done = c.pc;
    emit(c, Branch);
    if (c.error || c.pc - cond >= (1u << 18)) return 11;
    c.b.code[cond] |= (c.pc - cond) << 5;
    c.locals = locals;
    err = expression(c, false, false, 1, expected, expected == Void);
    if (err) return err;
    if (c.type != type) return 18;
    if (t[c.i].kind != '}') return 7;
    c.i++;
    c.b.code[done] |= c.pc - done;
    return c.error;
}

// The destination array is in x0. Preserve the checked element address
// while computing the value, including calls on the right hand side.
GPU_NOINLINE uint storage_assignment(LOCAL Builder &c, uint dest, bool indexed, uint startup) {
    uint type = dest;
    bool words = false, whole_record = false;
    GLOBAL Token *t = c.b.tokens;
    if (indexed && slot_value(type)) {
        if (!c.unsafe_depth) return 21;
        emit(c, Push);
        c.i++;
        uint err = expression(c, false);
        if (err) return err;
        if (!index_type(c.type) || t[c.i].kind != ']' || t[c.i+1].kind != '=') return 13;
        c.i += 2;
        ArrayCode addr = array_code(c);
        uint layout = slot_layout(c.b, type);
        pointer_slot(addr, layout, false);
        finish_array(c, addr);
        type = slot_value(type);
        err = value_expression(c, type);
        if (err) return err;
        if (!assignable(c.b, type, c.type)) return 18;
        addr = array_code(c);
        put(addr, Pop | 1);
        store_slot(addr, layout);
        finish_array(c, addr);
        return c.error;
    }
    while (t[c.i].kind == '[') {
        if (!array_type(type)) return 13;
        emit(c, Push);
        c.i++;
        uint err = expression(c, false);
        if (err) return err;
        if (!index_type(c.type) || t[c.i].kind != ']') return 13;
        c.i++;
        words = fixed_i32(type);
        ArrayCode a = array_code(c);
        indexed_address(a, words, t[c.i].kind == '[');
        finish_array(c, a);
        whole_record = record_array(type);
        type = element_type(type);
        if (whole_record && t[c.i].kind == '.') {
            uint offset = 0;
            type = field_type(c.b, type, c.i+1, offset, true);
            if (!type) return 13;
            c.i += 2;
            a = array_code(c);
            indexed_field(a, offset);
            finish_array(c, a);
            whole_record = false;
        }
    }
    uint op = t[c.i++].kind;
    if (op != '=' && (!indexed || (op != AddAssign && op != SubAssign && op != OrAssign))) return 13;
    uint err = value_expression(c, type);
    if (err) return err;
    if (!assignable(c.b, type, c.type)) return 18;
    if (indexed) {
        if (fixed_length(type)) fixed_storage(c, type, true);
        emit(c, Pop | 1);
        if (whole_record) {
            if (op != '=') return 13;
            ArrayCode a = array_code(c);
            store_record(a, record_fields(c.b.functions[type-Record]));
            finish_array(c, a);
            return c.error;
        }
        if (op != '=') {
            if (!signed_type(type) && !unsigned_type(type)) return 18;
            emit(c, words ? 0xb9800822 : 0xf9400422);
            uint inst = op == OrAssign ? 0x2a000040 : op == AddAssign ? 0x0b000040 : 0x4b000040;
            emit(c, (is_wide(type) ? 0x80000000 : 0) | inst);
            narrow_integer(c, type);
        }
        emit(c, words ? 0xb9000820 : 0xf9000420);
    } else emit(c, 0xf9000380 | (startup << 11)); // str x0, [x28, #slot]
    return c.error;
}

GPU_NOINLINE uint global_assignment(LOCAL Builder &c, uint name) {
    uint slot = function_slot(c.b, name, file_module(c.b, c.file), false);
    if (slot == table_size(c.b) || !c.b.object[slot]) return 13;
    uint id = c.b.object[slot]-1;
    Function f = c.b.functions[id];
    if (!typed_storage(f)) return 13;
    // Retain the initializer dependency even for a write in another initializer.
    emit_call(c, id);
    if (record_value(f.result)) {
        uint type = f.result, offset = 0;
        bool field = c.b.tokens[c.i].kind == '.';
        if (field) {
            type = field_type(c.b, f.result, c.i+1, offset, true);
            if (!type || offset >= EmbeddedOffset) return 13;
            c.i += 2;
        }
        if (c.b.tokens[c.i].kind != '=') return 13;
        c.i++;
        emit(c, Push);
        uint err = value_expression(c, type);
        if (err) return err;
        if (!assignable(c.b, type, c.type)) return 18;
        if (fixed_length(type)) fixed_storage(c, type, true);
        copy_owned_fields(c, type);
        ArrayCode a = array_code(c);
        update_global_record(a, record_fields(c.b.functions[f.result-Record]), field, offset);
        finish_array(c, a);
        return c.error;
    }
    bool indexed = c.b.tokens[c.i].kind == '[';
    if (c.b.tokens[c.i].kind == '.' || (!slot_value(f.result) && indexed != bool(fixed_length(f.result)))) return 13;
    return storage_assignment(c, f.result, indexed, f.second);
}

GPU_NOINLINE uint map_assignment(LOCAL Builder &c, uint slot, uint type, uint field) {
    GLOBAL Token *t = c.b.tokens;
    c.i++;
    uint key = map_key(c.b, type);
    uint err = expression(c, false, false, 1, key);
    if (err) return err;
    if (!prepare_key(c, key, c.type) || t[c.i].kind != ']' || t[c.i+1].kind != '=') return 13;
    c.i += 2;
    emit(c, Push);
    load_local(c, slot, 1);
    if (field < EmbeddedOffset) emit(c, 0xf9400021 | (field << 10));
    emit(c, 0xf90007e1); // str x1, [sp, #8]
    err = value_expression(c, map_value(c.b, type));
    if (err) return err;
    if (!assignable(c.b, map_value(c.b, type), c.type)) return 18;
    set_key(c, key);
    return c.error;
}

GPU_NOINLINE uint field_assignment(LOCAL Builder &c, uint slot) {
    uint record = c.types[slot], offset = 0;
    bool stack = record == Timespec;
    if (stack) record = CTimespec;
    uint type = field_type(c.b, record, c.i+2, offset, true);
    if (!type) return 13;
    if (record_ref(record)) {
        if (!c.unsafe_depth) return 21;
        if ((!record_ref(type) && !map_reference(type) && type != Opaque) || offset >= EmbeddedOffset ||
            c.b.tokens[c.i+3].kind != '=') return 13;
    } else if (!c.writable[slot]) return 13;
    c.i += 3;
    uint op = c.b.tokens[c.i].kind;
    if (op == '[' && (fixed_length(type) || slot_value(type))) {
        load_local(c, slot, 0);
        emit(c, 0xf9400000 | (offset << 10));
        return storage_assignment(c, type, true, 0);
    }
    if (op == '[') return map_type(type) ? map_assignment(c, slot, type, offset) : 13;
    if (op != '=' && record != CTimespec) return 13;
    c.i++;
    if (op == Inc || op == Dec) emit(c, 0x52800020);
    else {
        uint err = value_expression(c, type);
        if (err) return err;
        if (!assignable(c.b, type, c.type)) return 18;
    }
    if (record_ref(record)) {
        load_local(c, slot, 1);
        ArrayCode a = array_code(c);
        store_reference(a, offset);
        finish_array(c, a);
        return c.error;
    }
    // Native values were copied when read. Write their private storage directly.
    if (native_record(record)) {
        emit(c, 0xaa0003e1); // mov x1, x0
        if (stack) local_address(c, slot);
        else load_local(c, slot, 0);
        if (op != '=') {
            emit(c, 0xf9400002 | ((offset/8) << 10)); // ldr x2, [x0, #offset]
            emit(c, op == Inc || op == AddAssign ? 0x8b010041 : 0xcb010041);
        }
        native_store(c, type, offset);
        return c.error;
    }
    // Ordinary records share storage until a field is written.
    if (fixed_length(type)) fixed_storage(c, type, true);
    Function f = c.b.functions[record - Record];
    emit(c, Push);
    load_local(c, slot, 0);
    ArrayCode a = array_code(c);
    // Reference-bearing records are copied at binding time so field addresses stay stable.
    if (!(f.attributes & (HasReference | HasPinnedField))) copy_record(a, record_fields(f), f.second);
    finish_array(c, a);
    emit(c, Pop | 1);
    if (offset >= union_member) {
        a = array_code(c);
        union_store(a, offset);
        finish_array(c, a);
    } else emit(c, 0xf9000001 | (offset << 10));
    store_local(c, slot);
    return c.error;
}

struct Block {
    uint start, patch, locals;
    bool loop, alternative;
    uint breaks, label;
};

// Save the bound or sequence once. Both the back edge and continue target
// the increment, while the first iteration jumps straight to the test.
GPU_NOINLINE uint iteration(LOCAL Builder &c, LOCAL Block &block) {
    GLOBAL Token *t = c.b.tokens;
    uint first = c.i++, second = 0;
    if (t[c.i].kind == ',') { second = ++c.i; c.i++; }
    if (!word(c.b, c.i, "in")) return 7;
    uint hidden = c.i++;
    uint err = expression(c, false);
    if (err) return err;
    uint type = map_read_type(c.type), base = c.locals;
    bool range = index_type(type);
    if (base + (range ? 2 : 3) > 64) return 11;
    if (lookup(c, first) >= 0 || (second && (lookup(c, second) >= 0 || same(c.b, first, second))))
        return 13;
    if (map_type(type)) {
        if (!second || t[second].kind != Name || t[c.i].kind != '{') return 7;
        c.i++;
        c.names[base] = first;
        c.types[base] = map_key(c.b, type);
        c.names[base+1] = second;
        c.types[base+1] = map_value(c.b, type);
        c.names[base+2] = hidden;
        c.types[base+2] = Opaque;
        c.writable[base] = c.writable[base+1] = c.writable[base+2] = false;
        c.locals += 3;
        emit(c, 0xf9400000); // head
        emit(c, Branch | 2);
        block.start = c.pc;
        load_local(c, base+2, 0);
        block.patch = c.pc;
        emit(c, 0xb4000000); // cbz x0, end
        // Save the successor before executing the body, including continue.
        for (uint j = 0; j < 3; j++) {
            emit(c, 0xf9400001 | (j << 10));
            emit(c, Store | ((base+j) << 10) | 1);
        }
        return c.error;
    }
    if (range) {
        if (second || t[c.i].kind != '.' || t[c.i+1].kind != '.') return 7;
        store_local(c, base);
        c.i += 2;
        err = expression(c, false);
        if (err) return err;
        if (!index_type(c.type)) return 18;
    } else if (type != Str && !array_type(type)) return 18;
    if (t[c.i].kind != '{') return 7;
    c.i++;
    store_local(c, base+1);
    if (!range) {
        emit(c, 0x52800000);
        store_local(c, base);
    }
    c.names[base] = range || second ? first : hidden;
    c.types[base] = Int;
    c.names[base+1] = hidden;
    c.types[base+1] = range ? Int : type;
    c.writable[base] = c.writable[base+1] = false;
    c.locals += 2;
    emit(c, Branch | 4);
    block.start = c.pc;
    load_local(c, base, 0);
    emit(c, 0x91000400);
    store_local(c, base);
    load_local(c, base, 1);
    load_local(c, base+1, 0);
    if (type == Str) {
        emit(c, 0x38616800); // ldrb w0, [x0, x1]
        block.patch = c.pc;
        emit(c, 0x34000000); // cbz w0, end
    } else {
        if (!range) emit(c, 0xf9400002); // length
        emit(c, range ? 0xeb00003f : 0xeb02003f); // cmp x1, bound
        block.patch = c.pc;
        emit(c, 0x5400000a); // b.ge end
        if (!range) {
            emit(c, fixed_i32(type) ? 0x8b010800 : 0x8b010c00);
            emit(c, fixed_i32(type) ? 0xb9800800 : 0xf9400400);
            if (record_array(type)) copy_array_item(c, type);
        }
    }
    if (!range) {
        c.names[c.locals] = second ? second : first;
        c.types[c.locals] = type == Str ? U8 : element_type(type);
        c.writable[c.locals++] = false;
        store_local(c, base+2);
    }
    return c.error;
}

// Optional errors use a null pointer for none. Fallible calls instead return
// a separate status in x8, so a successful zero value still enters the arm.
GPU_NOINLINE uint branch_condition(LOCAL Builder &c, LOCAL Block &block) {
    GLOBAL Token *t = c.b.tokens;
    uint name = c.i;
    bool bind = !block.loop && t[name].kind == Name && t[name+1].kind == Declare;
    if (bind) {
        if (c.locals == 64) return 11;
        if (lookup(c, name) >= 0) return 13;
        c.guard = 1;
        c.i += 2;
    }
    uint err = expression(c, !bind);
    if (err) return err;
    if (t[c.i].kind != '{') return 7;
    if (bind) {
        if (c.guard == 1 && !optional_payload(c.type)) return 18;
        c.types[c.locals] = c.guard == 1 ? optional_payload(c.type) : c.type;
        if (c.guard == 1 && boxed_optional(c.type)) {
            unwrap_optional(c);
            c.guard = '['; // like a map lookup, presence is in x1
        }
        c.names[c.locals] = name;
        c.writable[c.locals] = false;
        store_local(c, c.locals);
        c.locals++;
        // A non-loop block has no back edge. Save the := token for an else error slot.
        if (c.guard == '!') block.start = name+1;
    }
    block.patch = c.pc;
    emit(c, !bind ? 0x34000000 : c.guard == 1 ? 0xb4000000 :
            c.guard == '[' ? 0xb4000001 : 0xb5000008);
    c.guard = 0;
    return c.error;
}

// Place a Darwin timespec directly in two adjacent eight-byte frame slots.
// This also gives nanosleep independent request and remainder buffers.
GPU_NOINLINE uint timespec_local(LOCAL Builder &c, uint name, bool writable, int slot) {
    GLOBAL Token *t = c.b.tokens;
    bool declare = t[c.i].kind == Declare;
    if (declare) {
        if (slot >= 0) return 13;
        if (c.locals > 62) return 11;
        slot = int(c.locals);
    } else if (slot < 0 || writable || !c.writable[slot] || c.types[slot] != Timespec) return 13;
    c.i++;
    int src = lookup(c, c.i);
    if (src >= 0 && c.types[src] == Timespec) {
        for (uint j = 0; j < 2; j++) {
            load_local(c, uint(src)+j, 0);
            store_local(c, uint(slot)+j);
        }
        c.i++;
    } else if (word(c.b, c.i, "C") && t[c.i+1].kind == '.' && word(c.b, c.i+2, "timespec") &&
               t[c.i+3].kind == '{' && !(t[c.i+4].kind == Name && t[c.i+5].kind == ':')) {
        c.i += 4;
        if (t[c.i].kind == '}') {
            emit(c, Store | (uint(slot) << 10) | 31); // str xzr
            emit(c, Store | ((uint(slot)+1) << 10) | 31);
        } else {
            uint err = expression(c, false);
            if (err) return err;
            if (c.type != Int || t[c.i].kind != ',') return 18;
            emit(c, Push);
            c.i++;
            err = expression(c, false);
            if (err) return err;
            if (c.type != Int || t[c.i].kind != '}') return 18;
            store_local(c, uint(slot)+1);
            emit(c, Pop);
            store_local(c, uint(slot));
        }
        c.i++;
    } else {
        uint err = value_expression(c, CTimespec);
        if (err) return err;
        if (c.type != CTimespec) return 18;
        emit(c, 0xa9400801); // ldp x1, x2, [x0]
        emit(c, Store | (uint(slot) << 10) | 1);
        emit(c, Store | ((uint(slot)+1) << 10) | 2);
    }
    if (declare) {
        c.names[slot] = name;
        c.names[slot+1] = name+1; // hide the second word behind the declaration token
        c.types[slot] = Timespec;
        c.types[slot+1] = Int;
        c.writable[slot] = writable;
        c.locals += 2;
    }
    return c.error;
}

// Dynamic arrays allocate exactly len slots. A spare-capacity guard on the
// same local is always false, including the short-circuited slice check.
// The ordinary append path handles growth without exposing native V storage.
GPU_NOINLINE bool fold_capacity_guard(LOCAL Builder &c, uint end) {
    GLOBAL Token *t = c.b.tokens;
    uint i = c.i;
    bool hinted = word(c.b, i, "_likely_") || word(c.b, i, "_unlikely_");
    if (hinted && t[i+1].kind == '(') i += 2;
    if (i+7 >= end || t[i].kind != Name || t[i+1].kind != '.' || !word(c.b, i+2, "len") ||
        t[i+3].kind != '<' || !same(c.b, i, i+4) || t[i+5].kind != '.' || !word(c.b, i+6, "cap"))
        return false;
    int slot = lookup(c, i);
    if (slot < 0 || !array_type(c.types[slot]) || fixed_length(c.types[slot])) return false;
    uint name = i;
    i += 7;
    if (t[i].kind == And) {
        if (i+11 >= end || t[i+1].kind != '!' || !same(c.b, name, i+2) ||
            t[i+3].kind != '.' || !word(c.b, i+4, "flags") || t[i+5].kind != '.' ||
            !word(c.b, i+6, "has") || t[i+7].kind != '(' || t[i+8].kind != '.' ||
            !word(c.b, i+9, "is_slice") || t[i+10].kind != ')') return false;
        i += 11;
    }
    if (hinted && t[i++].kind != ')') return false;
    if (t[i++].kind != '{') return false;
    uint depth = 1;
    while (i < end && depth) {
        if (t[i].kind == '{') depth++;
        if (t[i].kind == '}') depth--;
        i++;
    }
    if (depth || word(c.b, i, "else")) return false;
    c.i = i;
    return true;
}

GPU uint statements(LOCAL Builder &c, uint end, uint result, uint second, bool noreturn) {
    GLOBAL Token *t = c.b.tokens;
    Block blocks[32];
    MatchState matches[32];
    const uint match_block = ~0u, infinite_loop = ~1u;
    uint depth = 0, selected = 0;
    bool returned = false;
    while (c.i < end && !c.error) {
        if (t[c.i].kind == ';') { c.i++; continue; }
        if (word(c.b, c.i, "C") && t[c.i+1].kind == '.' && word(c.b, c.i+2, "errno") &&
            t[c.i+3].kind == '=') {
            c.i += 4;
            uint err = value_expression(c, I32);
            if (err) return err;
            if (!index_type(c.type)) return 18;
            emit(c, Push);
            library_call(c, CallErrno);
            emit(c, Pop | 1);
            emit(c, 0xb9000001); // str w1, [x0]
            continue;
        }
        // An excluded race hook can leave a defer with no work to run.
        if (word(c.b, c.i, "defer") && t[c.i+1].kind == '{') {
            c.i += 2;
            while (t[c.i].kind == '$') {
                uint close = 0, resume = 0;
                uint err = select_branch(c.b, c.i, close, resume, c.function_id);
                if (err || close) return err ? err : 7;
            }
            if (t[c.i].kind != '}') return 7;
            c.i++;
            continue;
        }
        if (indirect_store(t, c.i)) {
            if (!c.unsafe_depth) return 21;
            int slot = lookup(c, c.i+1);
            if (slot < 0) return 9;
            uint ptr = c.types[slot];
            if (ptr != IntPointer && ptr != I32Pointer && !slot_value(ptr) && !record_link(ptr)) return 18;
            uint dest = record_link(ptr) ? link_target(ptr) : slot_value(ptr) ? slot_value(ptr) :
                        ptr == IntPointer ? Int : I32;
            c.i += 3;
            uint err = value_expression(c, dest);
            if (err) return err;
            if (!assignable(c.b, dest, c.type)) return 18;
            load_local(c, uint(slot), 1);
            if (dest == I32) emit(c, 0xb9000020); // str w0, [x1]
            else {
                ArrayCode a = array_code(c);
                store_slot(a, slot_layout(c.b, ptr));
                finish_array(c, a);
            }
            continue;
        }
        if (word(c.b, c.i, "unsafe") && t[c.i+1].kind == '{') {
            if (depth == 32) return 11;
            // An unconditional scope has no branch to patch or tokens to skip.
            blocks[depth++] = Block{0, 0, c.locals, false, false, 0};
            c.unsafe_depth++;
            selected++;
            c.i += 2;
            continue;
        }
        if (t[c.i].kind == '$') {
            uint close = 0, resume = 0;
            uint err = select_branch(c.b, c.i, close, resume, c.function_id);
            if (err) return err;
            if (!close) continue;
            if (depth == 32) return 11;
            // No runtime branch to patch. Resume after the entire $if chain.
            blocks[depth++] = Block{resume, 0, c.locals, false, false, 0};
            selected++;
            continue;
        }
        if (t[c.i].kind == '}') {
            if (!depth) return 6;
            Block block = blocks[--depth];
            if (block.patch == match_block) {
                bool finished = false;
                uint err = finish_arm(c, matches[depth], finished);
                if (err) return err;
                if (!finished) depth++;
                else if (matches[depth].all_returned) {
                    if (depth == selected) returned = true;
                    else if (depth && blocks[depth-1].patch == match_block)
                        matches[depth-1].arm_returned = true;
                }
                continue;
            }
            if (!block.patch) {
                selected--;
                if (block.start) c.i = block.start;
                else {
                    c.locals = block.locals;
                    c.unsafe_depth--;
                    c.i++;
                }
                continue;
            }
            c.locals = block.locals;
            c.i++;
            if (block.loop) emit(c, Branch | ((block.start - c.pc) & 0x3ffffff));
            bool alt = !block.loop && !block.alternative && word(c.b, c.i, "else");
            if (alt) {
                c.i++;
                // All successful arms jump to the same join. Link their branch
                // sites until the final arm closes, as for loop breaks.
                uint site = c.pc;
                emit(c, block.breaks);
                if (c.error || c.pc - block.patch >= (1u << 18)) return 11;
                c.b.code[block.patch] |= (c.pc - block.patch) << 5;
                if (word(c.b, c.i, "if")) {
                    c.i++;
                    Block next = {0, 0, c.locals, false, false, site};
                    uint err = branch_condition(c, next);
                    if (err) return err;
                    blocks[depth++] = next;
                } else {
                    c.b.code[site] = Branch;
                    blocks[depth++] = Block{0, site, c.locals, false, true, block.breaks};
                    if (block.start) {
                        emit(c, Store | (c.locals << 10) | 8);
                        c.names[c.locals] = block.start;
                        c.types[c.locals] = ErrorValue;
                        c.writable[c.locals++] = false;
                    }
                }
                if (t[c.i].kind != '{') return 7;
                c.i++;
                continue;
            }
            if (c.error) return c.error;
            while (block.breaks) {
                uint site = block.breaks;
                block.breaks = c.b.code[site];
                c.b.code[site] = Branch | (c.pc - site);
            }
            if (block.patch == infinite_loop) continue;
            uint delta = c.pc - block.patch;
            if (delta >= (1u << 18)) return 11;
            c.b.code[block.patch] |= block.alternative ? delta : delta << 5;
            continue;
        }
        if (word(c.b, c.i, "continue") || word(c.b, c.i, "break")) {
            uint d = depth;
            uint label = jump_label(c.b.src, t, c.i);
            while (d && (!blocks[d-1].loop || (label &&
                   (!blocks[d-1].label || !same(c.b, blocks[d-1].label, label))))) d--;
            if (!d) return 7;
            LOCAL Block &loop = blocks[d-1];
            bool again = word(c.b, c.i, "continue");
            c.i += label ? 2 : 1;
            if (again) emit(c, Branch | ((loop.start - c.pc) & 0x3ffffff));
            else {
                uint previous = loop.breaks;
                loop.breaks = c.pc;
                emit(c, previous);
            }
            continue;
        }
        if (word(c.b, c.i, "match")) {
            if (depth == 32) return 11;
            uint err = begin_match(c, matches[depth]);
            if (err) return err;
            blocks[depth++] = Block{0, match_block, 0, false, false, 0};
            continue;
        }
        uint label = 0;
        if (t[c.i].kind == Name && t[c.i+1].kind == ':' && word(c.b, c.i+2, "for")) {
            label = c.i;
            for (uint d = 0; d < depth; d++)
                if (blocks[d].label && same(c.b, label, blocks[d].label)) return 7;
            c.i += 2;
        }
        if (word(c.b, c.i, "if") || word(c.b, c.i, "for")) {
            if (depth == 32) return 11;
            bool loop = word(c.b, c.i, "for");
            uint start = c.pc;
            c.i++;
            if (!loop && fold_capacity_guard(c, end)) continue;
            if (loop && t[c.i].kind == Name && (word(c.b, c.i+1, "in") || t[c.i+1].kind == ',')) {
                Block block = {0, 0, c.locals, true, false, 0, label};
                uint err = iteration(c, block);
                if (err) return err;
                blocks[depth++] = block;
                continue;
            }
            Block block = {loop ? start : 0, 0, c.locals, loop, false, 0, label};
            if (loop && t[c.i].kind == '{') block.patch = infinite_loop;
            else {
                uint err = branch_condition(c, block);
                if (err) return err;
            }
            c.i++;
            blocks[depth++] = block;
            continue;
        }
        if (word(c.b, c.i, "return")) {
            if (noreturn) return 18;
            if (depth && blocks[depth-1].patch == match_block)
                matches[depth-1].arm_returned = true;
            c.i++;
            if (c.fallible == '?' && word(c.b, c.i, "none")) {
                c.i++;
                return_none(c);
                if (depth == selected) returned = true;
                continue;
            }
            bool bare = c.i == end || t[c.i].kind == '}' || t[c.i].kind == ';';
            if (result || (c.fallible == '!' && !bare)) {
                uint err = value_expression(c, result);
                if (err) return err;
                if (!assignable(c.b, result, c.type)) {
                    if (result != ErrorValue && c.fallible != '!') return 18;
                    if (c.type != ErrorValue) {
                        err = box_error(c);
                        if (err) return err;
                    }
                    if (result != ErrorValue) {
                        emit(c, 0xaa0003e8); // mov x8, x0
                        emit(c, 0x52800020);
                        epilogue(c);
                        if (depth == selected) returned = true;
                        continue;
                    }
                }
                if (second) {
                    uint i = second, n = 0;
                    for (;;) {
                        if (t[c.i].kind != ',') return 18;
                        c.i++;
                        emit(c, Push);
                        n++;
                        uint expected = read_type(c.b, i, false, c.file);
                        err = value_expression(c, expected);
                        if (err) return err;
                        if (!assignable(c.b, expected, c.type)) return 18;
                        if (t[i].kind == ')') break;
                        i++;
                    }
                    emit(c, 0xaa0003e0 | n); // mov xN, x0
                    while (n) emit(c, Pop | --n);
                }
            } else {
                if (!bare) return 7;
                emit(c, 0x52800000);
            }
            if (c.fallible) emit(c, 0xd2800008); // mov x8, #0
            epilogue(c);
            if (depth == selected) returned = true;
            continue;
        }
        if (word(c.b, c.i, "println")) {
            uint err = println_call(c);
            if (err) return err;
            continue;
        }
        if (t[c.i].kind == Name && t[c.i+1].kind == '.' && t[c.i+2].kind == Name &&
            (t[c.i+3].kind == '=' || t[c.i+3].kind == Inc || t[c.i+3].kind == Dec ||
             t[c.i+3].kind == AddAssign || t[c.i+3].kind == SubAssign ||
             (t[c.i+3].kind == '[' && !generic_call(c.b, c.i+2)))) {
            int slot = lookup(c, c.i);
            uint err;
            if (slot < 0) {
                uint name = c.i++;
                err = global_assignment(c, name);
            } else err = field_assignment(c, slot);
            if (err) return err;
            continue;
        }
        uint argument = map_delete_start(c.b.src, t, c.i);
        if (argument) {
            int slot = lookup(c, c.i);
            uint field = EmbeddedOffset;
            uint type = slot < 0 ? Void : c.types[slot];
            if (slot >= 0 && argument == c.i+6)
                type = field_type(c.b, type, c.i+2, field, true);
            if (map_type(type)) {
                if (!c.writable[slot]) return 13;
                c.i = argument;
                uint key = map_key(c.b, type);
                uint err = expression(c, false, false, 1, key);
                if (err) return err;
                if (!prepare_key(c, key, c.type) || t[c.i].kind != ')') return 18;
                c.i++;
                delete_key(c, slot, field, key);
                continue;
            }
        }
        if (t[c.i].kind == Name && (t[c.i+1].kind == Arrow ||
            (qualified_name(c.b, c.i) && t[c.i+3].kind == Arrow))) {
            uint err = expression(c, false);
            if (err) return err;
            if (!channel_type(c.type) || t[c.i].kind != Arrow) return 18;
            uint payload = handle_payload(c.type);
            emit(c, Push);
            c.i++;
            err = value_expression(c, payload);
            if (err) return err;
            if (!assignable(c.b, payload, c.type)) return 18;
            emit(c, 0xf90007e0);
            channel_io(c, true);
            continue;
        }
        if (t[c.i].kind == Name && (word(c.b, c.i, "spawn") ||
            t[c.i+1].kind == '(' || qualified_name(c.b, c.i) ||
            generic_call(c.b, c.i))) {
            uint err = expression(c, false, true);
            if (err) return err;
            continue;
        }
        bool writable = word(c.b, c.i, "mut");
        if (writable) c.i++;
        if (t[c.i].kind != Name) return 7;
        uint name = c.i++;
        uint op = t[c.i].kind;
        int slot = lookup(c, name);
        if ((op == Declare || op == '=') && t[c.i+1].kind == Name &&
            ((op == Declare && word(c.b, c.i+1, "C") && t[c.i+2].kind == '.' && word(c.b, c.i+3, "timespec")) ||
             (slot >= 0 && c.types[slot] == Timespec))) {
            uint err = timespec_local(c, name, writable, slot);
            if (err) return err;
            continue;
        }
        if (!writable && op == '[') {
            uint end = c.i+1;
            while (t[end].kind && t[end].kind != ']' && t[end].kind != '}') end++;
            if (t[end].kind == ']' && t[end+1].kind == '.' && t[end+2].kind == Name &&
                t[end+3].kind == '(') {
                c.i = name;
                uint err = expression(c, false, true);
                if (err) return err;
                continue;
            }
        }
        if (slot < 0 && !writable && (op == '=' || op == '[')) {
            uint err = global_assignment(c, name);
            if (err) return err;
            continue;
        }
        if (op == '[' && slot >= 0 && (slot_value(c.types[slot]) || fixed_length(c.types[slot]) ||
            (array_type(c.types[slot]) && fixed_length(element_type(c.types[slot]))))) {
            if (writable || !c.writable[slot]) return 13;
            load_local(c, uint(slot), 0);
            uint err = storage_assignment(c, c.types[slot], true, 0);
            if (err) return err;
            continue;
        }
        if (op == '[' && slot >= 0 && map_type(c.types[slot])) {
            if (writable || !c.writable[slot]) return 13;
            uint err = map_assignment(c, slot, c.types[slot], EmbeddedOffset);
            if (err) return err;
            continue;
        }
        if (op == ',') {
            if (writable || slot >= 0) return 13;
            uint count = 1;
            while (t[c.i].kind == ',') {
                if (++count > 8 || c.locals + count > 64) return 11;
                c.i++;
                if (t[c.i].kind != Name || lookup(c, c.i) >= 0) return 13;
                for (uint j = 0; j < count-1; j++)
                    if (same(c.b, name + 2*j, c.i)) return 13;
                c.i++;
            }
            if (t[c.i].kind != Declare) return 13;
            c.i++;
            uint err = expression(c, false, false, count);
            if (err) return err;
            slot = int(c.locals);
            c.types[slot] = c.type;
            for (uint j = 0; j < count; j++) {
                c.names[c.locals] = name + 2*j;
                c.writable[c.locals++] = false;
            }
        } else if (op == Declare) {
            if (slot >= 0) return 13;
            if (c.locals == 64) return 11;
            c.i++;
            uint err = value_expression(c);
            if (err) return err;
            if (c.type == NoneValue) return 18;
            if (writable && c.type == Nil) c.type = Opaque;
            slot = int(c.locals++);
            c.names[slot] = name;
            c.writable[slot] = writable;
            c.types[slot] = c.type;
        } else {
            if (slot < 0 || writable || !c.writable[slot]) return 13;
            c.i++;
            if (op == Append) {
                uint dest = c.types[slot];
                if (!array_type(dest) || fixed_length(dest)) return 18;
                uint err = expression(c, false, false, 1, element_type(dest));
                if (err) return err;
                if (c.type == Nil && element_type(dest) == Opaque) c.type = Opaque;
                if (c.type != dest && c.type != element_type(dest)) return 18;
                if (fixed_length(c.type)) fixed_storage(c, c.type, true);
                append_strings(c, uint(slot));
            } else if (op == Inc || op == Dec) {
                c.type = c.types[slot];
                emit(c, 0x52800020);
            } else if (op == '=' || op == AddAssign || op == SubAssign || op == OrAssign) {
                uint err = value_expression(c, c.types[slot]);
                if (err) return err;
            } else return 7;
            if (!assignable(c.b, c.types[slot], c.type)) return 18;
            if (op == '=' && map_type(c.type)) {
                load_local(c, uint(slot), 1);
                ArrayCode a = array_code(c);
                replace_map(a);
                finish_array(c, a);
                continue;
            }
            if (op != '=' && op != Append) {
                c.type = c.types[slot];
                if (!signed_type(c.type) && !unsigned_type(c.type)) return 18;
                load_local(c, uint(slot), 1);
                uint inst = op == OrAssign ? 0x2a000020 :
                            op == Inc || op == AddAssign ? 0x0b000020 : 0x4b000020;
                emit(c, (is_wide(c.type) ? 0x80000000 : 0) | inst);
                narrow_integer(c, c.type);
            }
        }
        // Array constructors already own their storage. A binding copied
        // from another value must not share its mutable rows.
        if (fixed_length(c.type) && t[name+2].kind != '[') fixed_storage(c, c.type, true);
        if (c.type >= Record && c.type < Reference &&
            !(t[name+2].kind == Name && t[name+3].kind == '{'))
            copy_owned_fields(c, c.type);
        store_local(c, uint(slot));
    }
    if (c.error) return c.error;
    if (depth) return 6;
    if (result && !returned) return 12;
    if (noreturn) emit(c, 0xd4200020); // trap if a noreturn function falls through
    else if (!returned) {
        emit(c, 0x52800000);
        if (c.fallible) emit(c, 0xd2800008);
        epilogue(c);
    }
    return c.error;
}

// A struct declaration emits a constructor. Immutable fields occupy
// register-sized slots in declaration order and start with V defaults.
GPU_NOINLINE uint constructor(LOCAL Builder &c, Function f) {
    ArrayCode a = array_code(c);
    if (f.attributes & UnionStorage) {
        union_storage(a);
        finish_array(c, a);
        epilogue(c);
        return c.error;
    }
    record_alloc(a, record_fields(f), f.second);
    finish_array(c, a);
    emit(c, Push);
    for (uint j = 0; j < record_fields(f); j++) {
        field_section(c.b, c.i, false);
        if (j || !(f.attributes & EmbedsRecord)) c.i++;
        uint type = read_field(c.b, c.i, f.file);
        uint next = field_default(c.b, c.i, type);
        if (next != c.i && (float_type(type) || (callback_type(type) && !nil_literal(c.b, c.i+1)) ||
            factory_end(c.b, c.i+1) || c.b.tokens[c.i+1].kind == '&' ||
            (type == Int && c.b.tokens[c.i+1].kind != Name &&
             (next > c.i+3 || c.b.tokens[c.i+1].kind == RuneLit)))) {
            c.i++;
            uint err = expression(c, false, false, 1, type);
            if (err) return err;
            if (c.i != next || !assignable(c.b, type, c.type)) return 18;
        } else if (next != c.i && enum_type(type)) {
            c.i += 2;
            uint err = enum_member(c, type);
            if (err) return err;
        } else if (next != c.i && type == Bool) {
            emit(c, word(c.b, c.i+1, "true") ? 0x52800020 : 0x52800000);
        } else if (next != c.i && (signed_type(type) || unsigned_type(type) || record_ref(type) || sum_type(type)) &&
                   c.b.tokens[c.i+1].kind == Name && !word(c.b, c.i+1, "nil") &&
                   !nil_literal(c.b, c.i+1)) {
            bool qualified = next == c.i+4;
            uint mod = qualified ? qualifier_module(c.b, f.file, c.i+1) : file_module(c.b, f.file);
            if (qualified && !mod) return 9;
            uint slot = function_slot(c.b, next-1, mod, false);
            if (slot == table_size(c.b) || !c.b.object[slot]) return 9;
            uint id = c.b.object[slot]-1;
            Function value = c.b.functions[id];
            if (qualified && !is_exported(value)) return 9;
            if (value.result != type || (record_ref(type) || sum_type(type) ?
                value.kind != StartupDecl || typed_storage(value) : value.kind != ConstantDecl)) return 18;
            emit_call(c, id);
        } else if (next != c.i && (signed_type(type) || unsigned_type(type))) {
            c.i++;
            bool negative = c.b.tokens[c.i].kind == '-';
            if (negative) c.i++;
            uint err = numeric_literal(c, type, negative);
            if (err) return err;
        } else if (next != c.i && type == Str) {
            uint err = string_literal(c, c.b.tokens[c.i+1]);
            if (err) return err;
        } else if (type == Str) {
            emit(c, Literal);
            emit(c, Branch | 2);
            emit(c, 0);
        } else if (sum_value(type)) {
            uint err = default_sum(c, type);
            if (err) return err;
        } else if (map_type(type)) empty_map(c);
        else if (pointer_type(type)) emit(c, 0xd2800000);
        else if (pthread_bytes(type)) {
            ArrayCode storage = array_code(c);
            emit_pthread_storage(storage, type);
            finish_array(c, storage);
        } else if (native_record(type)) native_storage(c, type, false);
        else if (fixed_length(type)) fixed_storage(c, type, false);
        else if (type >= ArrayUnit) make_array(c, 0);
        else if (type >= Record) emit_call(c, type - Record);
        else emit(c, 0x52800000);
        c.i = after_field(c.b, next);
        emit(c, 0xf94003e1); // ldr x1, [sp]
        emit(c, 0xf9000020 | (j << 10)); // str x0, [x1, #field]
    }
    emit(c, Pop);
    epilogue(c);
    return c.error;
}

// The indexer checked the key and value token types. Build the map once
// in the startup frame using the same insertion path as map assignments.
GPU_NOINLINE uint constant_map(LOCAL Builder &c, Function f) {
    GLOBAL Token *t = c.b.tokens;
    empty_map(c);
    emit(c, Push);
    c.i++;
    while (c.i < f.end-1 && !c.error) {
        uint err = string_literal(c, t[c.i]);
        if (err) return err;
        emit(c, 0xf94003e1); // ldr x1, [sp]
        emit(c, Push);
        emit(c, 0xf90007e1); // str x1, [sp, #8]
        c.i += 2;
        err = expression(c, false, false, 1, map_value(c.b, f.result));
        if (err) return err;
        if (c.type != map_value(c.b, f.result)) return 18;
        set_key(c, Str);
        if (t[c.i].kind == ',') c.i++;
    }
    emit(c, Pop);
    c.i++;
    c.type = f.result;
    return c.error;
}

GPU void save_argument(LOCAL Builder &c, uint count, uint index) {
    uint reg = index;
    if (count > 16) {
        // The frame has 64 local slots followed by the saved x29 and x30.
        uint slot = 66 + 2 * (count - 1 - index);
        emit(c, Load | (slot << 10) | 16);
        reg = 16;
    }
    emit(c, Store | (index << 10) | reg);
}

GPU void compile_body(Input b, uint id) {
    GLOBAL Function &f = b.functions[id];
    if (f.specialization == TypeParam || f.kind == LinkInput || f.kind == IntegerAlias || f.kind == ByteArrayAlias ||
        f.kind == EnumDecl || f.kind == SumDecl || f.kind == InterfaceDecl ||
        f.kind == InterfaceMethod || f.kind == Signature)
        return;
    if (f.result == RefParam) { f.error = 18; f.pos = b.tokens[f.name].start; return; }
    Builder c = {b, f.body, f.base, f.limit, 0, 0, 0, f.file, {}, {}, {}, Void, f.mut_args, error_kind(f), 0, 0, id};
    emit(c, 0xa9bf7bfd); // stp x29, x30, [sp, #-16]!
    emit(c, 0xd10803ff); // sub sp, sp, #512
    emit(c, 0x910003fd); // mov x29, sp
    if (f.kind == StructDecl) {
        c.mut_args = 0;
        f.error = constructor(c, f);
        f.words = c.pc - f.base;
        f.reloc_count = c.reloc_count;
        f.pos = b.tokens[f.name].start;
        return;
    }
    uint name = f.name + (f.specialization ? 5 : 2);
    if (f.kind == Method) {
        uint receiver = f.name - 2;
        c.types[0] = read_type(b, receiver, false, f.file);
        if (sum_value(c.types[0]) && b.tokens[f.name-3].kind == '&')
            c.types[0] = SumRef + sum_id(c.types[0]);
        c.writable[0] = indirect(c, 0);
        c.names[c.locals++] = b.tokens[f.name-3].kind == '&' ? f.name-4 : f.name-3;
        save_argument(c, f.argc, 0);
    }
    for (uint j = c.locals; j < f.argc; j++) {
        if (indirect(c, j)) { name++; c.writable[j] = true; }
        if (lookup(c, name) >= 0) { f.error = 3; f.pos = b.tokens[name].start; return; }
        bool packed = (f.attributes & PackedArgs) && j+1 == f.argc;
        uint next = name + (packed ? 4 : 1);
        uint type = signature_type(b, next, f);
        if (type == RefParam) { f.error = 18; f.pos = b.tokens[name].start; return; }
        if (packed) type += ArrayUnit;
        c.types[c.locals] = type;
        c.names[c.locals++] = name;
        name = next + 1;
        save_argument(c, f.argc, j);
    }
    if (f.kind == ConstantDecl || f.kind == StartupDecl) {
        uint ready = 0;
        if (f.kind == StartupDecl) {
            ArrayCode a = array_code(c);
            ready = begin_startup(a, f.second);
            finish_array(c, a);
        }
        if (typed_storage(f)) {
            if (f.result == CMutex) {
                // Darwin arm64 pthread_mutex_t occupies 64 bytes. Let libSystem
                // initialize the opaque state once, before any worker can use it.
                emit(c, 0x52800800); // mov w0, #64
                library_call(c, CallMalloc);
                emit(c, 0xb5000040); // cbnz x0, allocated
                emit(c, 0xd4200020);
                emit(c, Push);
                emit(c, 0xd2800001); // default attributes
                library_call(c, CallMutexInit);
                emit(c, 0x34000040); // cbz w0, initialized
                emit(c, 0xd4200020);
                emit(c, Pop);
            } else if (fixed_length(f.result)) fixed_storage(c, f.result, false);
            else if (record_value(f.result)) emit_call(c, f.result-Record);
            else if (array_type(f.result)) make_array(c, 0);
            else emit(c, 0xd2800000); // zero or nil
            c.i = f.end;
            c.type = f.result;
        } else if (f.kind == ConstantDecl && b.tokens[c.i].kind == StringLit) {
            f.error = string_literal(c, b.tokens[c.i], true, next_literal(b.tokens, c.i));
            c.i = f.end;
            c.type = Str;
        } else f.error = b.tokens[c.i].kind == '{' ? constant_map(c, f) : expression(c, false);
        if (!f.error && (c.i != f.end || c.type != f.result)) f.error = 18;
        if (f.kind == StartupDecl) {
            ArrayCode a = array_code(c);
            end_startup(a, f.second, ready);
            finish_array(c, a);
        }
        epilogue(c);
    } else {
        uint tuple = f.kind != ModuleInit && f.second ? f.name + f.second : 0;
        f.error = statements(c, f.end, f.result, tuple, (f.attributes & NoReturn) != 0);
    }
    // The layout worker serializes file requests after body workers finish.
    f.pos = f.error == embed_request ? c.i : b.tokens[c.i].start;
    f.words = c.pc - f.base;
    f.reloc_count = c.reloc_count;
}
