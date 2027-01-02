// Each function has a private instruction range and a separate error slot.
// x29 points at 64 eight-byte locals, or 192 in a long function. Expression temporaries use 16-byte
// pushes so calls always observe Apple's required stack alignment.
enum Insn : uint {
    Push = 0xf81f0fe0, Pop = 0xf84107e0, Load = 0xf94003a0, Store = 0xf90003a0,
    Call = 0x94000000, Branch = 0x14000000, Literal = 0x10000040, Text = 0x10000060,
    AddressLow = 0xfe000000, AddressHigh = 0xfe010000,
    CallWritev = 0xff000001, CallSnprintf, CallMalloc, CallMemcmp, CallStrlen, CallErrno,
    CallCreate, CallJoin, CallDetach, CallSemaphore, CallWait, CallSignal, CallMutexInit,
    CallDprintf, CallExit
};

// A mutable iteration variable holds the address of the map value or array element.
// Keep this in the local slot so leaving the loop also ends the borrow.
// A slot with the address of a value in a map or an array, or of a cell that lives as long as
// its references.
enum { MapValueSlot = 2, CellSlot };
enum { MaxSlots = 252 };
struct Builder {
    Input b;
    uint i, pc, limit, error, locals, reloc_count, file;
    uint slots; // the number of locals that the frame has room for
    uint names[MaxSlots];
    uchar writable[MaxSlots];
    uint types[MaxSlots];
    uint type, mut_args;
    uint fallible, unsafe_depth, guard, function_id;
    // Open loops and the unresolved exits from 'or' blocks in this statement.
    // Each exit site holds the previous one until attach_exits() runs.
    uint loops, breaks, continues;
    // The newest pending defer is in slot defer_top-1. The local count where the
    // innermost loop began selects the ones that a break or continue must run.
    uint defer_top, defer_saves, loop_base;
    bool in_defer;
    // Set by a call that does not return until the statement or the arm it ends sees it.
    bool diverged;
    // Lets expression() hand an 'or' block to statements(). One allows it. A larger
    // value holds the branch to patch, shifted left by one, and whether err has a slot.
    uint or_site;
    // Set while a return statement compiles its value. A call that forwards all its
    // results, or an error without a value, replaces it.
    uint tail;
    // Values of finished blocks in this statement are between limit and frame, see finished_value().
    // want is the type that the context gives the next one.
    uint frame, want;
    // The local count after the slot with the stack pointer of the innermost value block, and its
    // value where the innermost loop began. Zero stands for x29.
    uint hold, loop_hold;
    bool exits; // the main function of a program with atexit() ends the process
    bool again; // a statement starts over with the value of one more block
    // The token after an operand made only of untyped number literals, which takes the type
    // of the other operand if its value fits.
    uint literal;
    long literal_value;
    uint result; // the type of a call's value after finish_call()
    // The '.' before a method whose receiver is already on the stack as an address.
    uint receiver;
    // Parameters of a closure followed by its captured values, which live in the heap
    // block of the closure. A captured mut argument stays a reference to its storage.
    uint captured;
    uint numbers; // the kinds of numbers in the arms of a sum value: 1 for integers, 2 for others
    uint slices; // the 'mut a[i..j]' arguments of this statement, see lend_slice()
    uint routines; // a bit for each of CopyBox and AssignBox that this body calls
    bool takes_parts; // a call in the body changes a part of a variable, which can be immutable
};
enum { TailValue = 1, TailVoid, TailResults };
enum { Accepted = ~0u };

// Inlining the capacity check at every instruction site makes the Metal
// compiler optimize thousands of extra branches in the body kernel.
GPU_NOINLINE void emit(LOCAL Builder &c, uint insn) {
    if (c.pc == c.limit) c.error = 11;
    else c.b.code[c.pc++] = insn;
}

// A value just materialized in w0 can be consumed without a stack round trip.
// Use this only for expression operands, never across control flow or varargs.
GPU_NOINLINE void pop_value(LOCAL Builder &c, uint reg) {
    if (!c.error && c.b.code[c.pc-1] == Push) {
        c.pc--;
        if (reg) emit(c, 0xaa0003e0 | reg); // mov xN, x0
    } else emit(c, Pop | reg);
}

GPU void library_call(LOCAL Builder &c, uint call);

GPU void epilogue(LOCAL Builder &c) {
    if (c.exits) {
        // The handlers of atexit() can read the startup constants in the frame of the caller.
        emit(c, 0x52800000);
        library_call(c, CallExit);
        return;
    }
    emit(c, 0x910003bf | (c.slots << 13)); // add sp, x29, #locals (also discard pending operands)
    emit(c, 0xa8c17bfd); // ldp x29, x30, [sp], #16
    emit(c, 0xd65f03c0); // ret
}

// A defer body is a subroutine in the frame of its function. Its hidden slot keeps
// the code position in types, the previous defer_top in writable and, while the body
// runs, the return address. Call those declared since the local count was base, newest
// first. ADR and a branch replace BL, whose target would be read as a function id.
GPU_NOINLINE void run_defers(LOCAL Builder &c, uint base) {
    for (uint top = c.defer_top; top > base; top = c.writable[top-1]) {
        emit(c, 0x1000005e); // adr x30, .+8
        emit(c, Branch | ((c.types[top-1] - c.pc) & 0x3ffffff));
    }
}

// Run and forget the defers of a scope that ends here.
GPU void close_scope(LOCAL Builder &c, uint base) {
    if (c.defer_top <= base) return;
    run_defers(c, base);
    while (c.defer_top > base) c.defer_top = c.writable[c.defer_top-1];
}

// Return from the function with the results in x0..x7 and the error in x8. The oldest
// pending defer reserved slots for them, as the bodies can use every register.
GPU_NOINLINE void leave(LOCAL Builder &c) {
    if (c.in_defer) c.error = 18;
    if (c.defer_top && !c.error) {
        uint oldest = c.defer_top;
        while (c.writable[oldest-1]) oldest = c.writable[oldest-1];
        emit(c, 0x910003bf); // mov sp, x29 (discard pending operands)
        for (uint pass = 0; pass < 2; pass++) {
            for (uint j = 0; j < c.defer_saves; j++) {
                uint reg = c.fallible && j+1 == c.defer_saves ? 8 : j;
                emit(c, (pass ? Load : Store) | ((oldest-2-j) << 10) | reg);
            }
            if (!pass) run_defers(c, 0);
        }
    }
    epilogue(c);
}

// A method dot cannot name a user local. It binds 'it' for the
// duration of an array predicate, including nested expressions.
// The colon after 'init' does the same for 'index' in an array initializer.
GPU bool local_name(Input b, Token name, uint id) {
    uint kind = b.tokens[id].kind;
    return kind == '.' ? token_word(b, name, "it") : kind == ':' ? token_word(b, name, "index") :
           same_name(b, name, id);
}

// A smart cast takes a local slot without a value. names[] has the first token of the path to the
// sum and types[] the variant, or a mask of variants for ViewSet. writable[] has the count of
// operators below the operand that holds if the path has this variant. ViewNot is for an operand
// that holds if it does not, and ViewElse for a condition that is false where it holds.
// After an assignment to the path in a block, names[] also has the count of blocks there.
enum { View = 1u << 31, ViewSet = 1u << 30, ViewEnd = 1u << 25, NoView = ~0u, ViewAfter = 61, ViewKept = 62, ViewDepth = 63,
       ViewNot = 64, ViewElse = 128 };

GPU int lookup(LOCAL Builder &c, uint name) {
    for (uint j = c.locals; j; j--)
        if (!(c.names[j-1] & View) && local_name(c.b, c.b.tokens[name], c.names[j-1])) return int(j-1);
    return -1;
}

GPU bool indirect(LOCAL Builder &c, uint slot) {
    return (slot < 32 && (c.mut_args & (1u << slot))) ||
           (slot < c.locals && (c.writable[slot] == MapValueSlot || c.writable[slot] == CellSlot));
}

GPU uint alias_pointee(Input b, uint ptr);

GPU uint scalar_pointee(uint type) {
    switch (type) {
        case IntPointer: return Int;
        case I32Pointer: return I32;
        case U32Pointer: return U32;
        case U8Pointer: return U8;
        case U16Pointer: return U16;
        case U64Pointer: return U64;
        case I64Pointer: return Wide;
        case StringPointer: return Str;
        case BoolPointer: return Bool;
        case F32Pointer: return F32;
        case F64Pointer: return F64;
        case I8Pointer: return I8;
        case I16Pointer: return I16;
        case RunePointer: return Rune;
        case VoidptrPointer: return Opaque;
        case CStrPointer: return CStr;
        case U16PointerPointer: return U16Pointer;
        default: return Void;
    }
}

// The type that a pointer with an index or an offset counts, or zero. An array of structs holds
// pointers, so there is no next struct after the one that a reference points at.
GPU uint embedded_type(Input b, uint type);
GPU uint pointer_element(Input b, uint type, LOCAL uint &shift) {
    uint scalar = type == CStr ? uint(U8) : record_link(type) ? uint(Opaque) :
                  underlying_integer(alias_pointer(type) ? alias_pointee(b, type) : scalar_pointee(type));
    shift = scalar == U8 || scalar == I8 || scalar == Bool ? 0 : scalar == U16 || scalar == I16 ? 1 :
            is_wide(scalar) || scalar == Str || scalar == Opaque || scalar == CStr || scalar == U16Pointer ? 3 : 2;
    return record_link(type) ? Reference + (type - RecordLink) : alias_pointer(type) ? alias_pointee(b, type) :
           type == CStr ? uint(U8) : scalar;
}

// Union members and raw pointees use native widths. The load opcode's
// high two bits encode the scale for the unsigned immediate offset.
GPU uint scalar_load(uint type) {
    return type == Bool || type == U8 ? 0x39400000 : type == I8 ? 0x39800000 :
           type == U16 ? 0x79400000 : type == I16 ? 0x79800000 :
           type == I32 || type == Rune ? 0xb9800000 :
           type == U32 || type == F32 ? 0xb9400000 : 0xf9400000;
}

GPU void scalar_store(LOCAL Builder &c, uint type, uint base) {
    uint op = type == Bool || type == U8 || type == I8 ? 0x39000000 : // strb
              type == U16 || type == I16 ? 0x79000000 : // strh
              is_wide(type) || type == Str || pointer_type(type) ? 0xf9000000 : 0xb9000000;
    emit(c, op | (base << 5) | (1 - base)); // store x1 at [x0] or x0 at [x1]
}

GPU_NOINLINE void emit_block(LOCAL Builder &c, LITERAL const uint *code, uint count);

// Numbers, runes and booleans take their own size in an array, as in V and C, and other
// elements take eight bytes. Return the binary logarithm of the size.
GPU_NOINLINE uint element_shift(uint type) {
    return scalar_load(underlying_integer(element_type(type))) >> 30;
}

// Adapt an instruction for elements of eight bytes to other sizes: an access with an offset
// of 8 or -8, which is the next or previous element, and an address with a scaled index.
GPU uint element_code(uint inst, uint shift) {
    uint offset = inst >> 12 & 511;
    if ((inst & 0xffa00000) == 0xf8000000 && (offset == 8 || offset == 504)) {
        offset = offset == 8 ? 1u << shift : 512 - (1u << shift);
        return (inst & 0x3fe00fff) | (shift << 30) | (offset << 12);
    }
    return (inst & 0xffe0fc00) == 0x8b000c00 ? (inst & ~0xfc00u) | (shift << 10) : inst;
}

// Replace the number of elements in x0 with the size of an array: the length and the elements.
GPU void array_size(LOCAL Builder &c, uint shift) {
    if (shift) emit(c, 0xd3400000 | ((64 - shift) << 16) | ((63 - shift) << 10)); // lsl x0, x0, #shift
    emit(c, 0x91002000); // add x0, x0, #8
}

// Emit a routine whose element accesses have offsets of eight bytes.
GPU_NOINLINE void emit_elements(LOCAL Builder &c, LITERAL const uint *code, uint count, uint shift) {
    uint start = c.pc;
    emit_block(c, code, count);
    for (uint i = start; i < c.pc && !c.error; i++) {
        uint inst = c.b.code[i];
        if (inst == 0xd37df000) // lsl x0, x0, #3 (the size without the length)
            inst = shift ? 0xd3400000 | ((64 - shift) << 16) | ((63 - shift) << 10) : 0xaa0003e0;
        c.b.code[i] = element_code(inst, shift);
    }
}

GPU bool signed_elements(uint type) {
    return (scalar_load(underlying_integer(element_type(type))) & 0xc00000) == 0x800000;
}

// Load the element at [x0, #offset] into x0.
GPU_NOINLINE void load_element(LOCAL Builder &c, uint type, uint offset) {
    emit(c, scalar_load(underlying_integer(element_type(type))) | ((offset >> element_shift(type)) << 10));
}

// Load or store an element at [base, index * size].
GPU uint indexed_load(uint type, uint reg, uint base, uint index) {
    uint shift = element_shift(type);
    return (signed_elements(type) ? 0x38a06800 : 0x38606800) | (shift << 30) | (shift ? 0x1000 : 0) | (index << 16) | (base << 5) | reg;
}
GPU uint indexed_store(uint shift, uint reg, uint base, uint index) {
    return 0x38206800 | (shift << 30) | (shift ? 0x1000 : 0) | (index << 16) | (base << 5) | reg;
}

// A mut record argument normally points at a slot holding a copy-on-write
// value. For a reference receiver the low bit marks the aligned record
// itself. Forwarding mut arguments preserves this bit via local_address.
GPU bool mutable_record(LOCAL Builder &c, uint slot) {
    return slot < 32 && (c.mut_args & (1u << slot)) &&
           c.types[slot] >= Record && c.types[slot] < Reference;
}

GPU uint record_words(LOCAL Builder &c, uint type) {
    Function f = c.b.functions[record_origin(c.b, type - Record)];
    return f.kind == UnionDecl ? 1u : uint(f.argc);
}

GPU_NOINLINE void load_local(LOCAL Builder &c, uint slot, uint reg) {
    // A native output or an alias pointer may overwrite just part of the slot.
    uint type = c.types[slot];
    uint op = scalar_load(underlying_integer(type));
    if (indirect(c, slot)) {
        emit(c, Load | (slot << 10) | reg);
        if (mutable_record(c, slot)) {
            emit(c, 0x37000060 | reg); // tbnz wN, #0, direct
            emit(c, op | (reg << 5) | reg);
            emit(c, Branch | 2);
            emit(c, 0xd1000400 | (reg << 5) | reg); // direct: sub xN, xN, #1
        } else emit(c, op | (reg << 5) | reg);
    } else emit(c, op | (29 << 5) | (slot << (13 - (op >> 30))) | reg);
}

GPU uint box_words(LOCAL Builder &c, uint type);
GPU_NOINLINE void assign_box(LOCAL Builder &c, uint slot);

GPU_NOINLINE void store_slot(LOCAL Builder &c, uint slot) {
    if (indirect(c, slot)) {
        emit(c, Load | (slot << 10) | 9);
        if (mutable_record(c, slot)) {
            // Replacing the entire receiver must also update other references.
            uint count = record_words(c, c.types[slot]);
            if (!count) return;
            emit(c, 0x36000109); // tbz w9, #0, slot
            emit(c, 0xd1000529); // sub x9, x9, #1
            emit(c, 0x5280000a | (count << 5));
            emit(c, 0x7100054a); // copy: subs w10, w10, #1
            emit(c, 0xf86a780b); // ldr x11, [x0, x10, lsl #3]
            emit(c, 0xf82a792b); // str x11, [x9, x10, lsl #3]
            emit(c, 0x54ffffa1); // b.ne copy
            emit(c, Branch | 2);
        }
        uint shift = scalar_load(underlying_integer(c.types[slot])) >> 30;
        emit(c, 0x39000120 | (shift << 30)); // slot: str x0, [x9]
    } else emit(c, Store | (slot << 10));
}

GPU void store_local(LOCAL Builder &c, uint slot, bool assign = false) {
    if (assign && box_words(c, c.types[slot])) assign_box(c, slot);
    else store_slot(c, slot);
}

enum { Negate = 512, Not, Complement, Deref, MutArgument, Receive, Capacity, FillArray, Group, IfTest, IfThen, IfElse, IfChain, Selected, UnsafeExpr, FieldAddress, Invoke, SpawnTarget, SpawnInvoke, SpawnPointer, Spread, InvokePointer, Index, TargetIndex, StringArgument, Address, MethodArgument, SortBody, EnumHas, EnumAll, MapKey, MapValue, MapSpread, ArrayAny, ArrayAll, ArrayMap, ArrayCount, ArrayFilter, ArrayLen, SpreadRecord, SpreadArray, SpreadFixed, ArrayLiteral, Fallback, ErrorFallback, FallbackPrint, FallbackDiagnostic, FallbackExit, FallbackReturn, MakeError, RequiredFields, NamedFields, PayloadFields, Instance, CastValue, Interpolation, Contains, NotContains, InRange, NotInRange, IsNil };
GPU bool flag_enum(Input b, uint type) {
    return enum_type(type) && type != ChanState && b.functions[type - EnumBase].attributes;
}

GPU uint precedence(uint op) {
    switch (op) {
        case Or: return 1;
        case And: return 2;
        case Contains: case NotContains: case InRange: case NotInRange: case Eq: case Ne: case '<': case '>': case Le: case Ge: return 3;
        case '+': case '-': case '|': case '^': return 4;
        case '*': case '/': case '%': case '&': case Append: case ShiftRight: case UShiftRight: return 5;
        default: return 0;
    }
}

struct Operator {
    uint kind, target, commas;
};
// Bits in commas of a pending arithmetic operator. A literal on the left has its value above them.
enum { LeftNegative = 1, LeftLiteral = 2, LeftWide = 4, LeftValueShift = 8 };

GPU void library_call(LOCAL Builder &c, uint call) {
    c.reloc_count++;
    emit(c, call);
}

// A string is the address of its first byte. The 32-bit length is in front of it
// and a NUL, which the length does not count, behind it. Text loads x0 with such
// an address and is followed by a branch over the length and the padded bytes.
GPU void string_size(LOCAL Builder &c, uint text, uint reg) {
    emit(c, 0xb85fc000 | (text << 5) | reg); // ldur wN, [xM, #-4]
}

// Load a constant text of up to eight bytes.
GPU_NOINLINE void short_text(LOCAL Builder &c, uint size, uint first = 0, uint second = 0) {
    emit(c, Text);
    emit(c, Branch | (3 + size/4));
    emit(c, size);
    emit(c, first);
    if (size > 3) emit(c, second);
    if (size > 7) emit(c, 0);
}

GPU_NOINLINE void compare_strings(LOCAL Builder &c);
GPU_NOINLINE uint literal_context(LOCAL Builder &c, Operator op);

GPU_NOINLINE void load_u32(LOCAL Builder &c, uint value, uint reg = 0);
GPU void allocate_fixed(LOCAL Builder &c, uint type);
GPU void end_fill(LOCAL Builder &c, uint type, uint loop);

// Put the address at a byte offset from register base in x0.
GPU_NOINLINE void offset_address(LOCAL Builder &c, uint base, uint bytes) {
    if (bytes >> 12) {
        emit(c, 0x91400000 | ((bytes >> 12) << 10) | (base << 5)); // add x0, xN, #high, lsl #12
        base = 0;
    }
    if ((bytes & 4095) || base) emit(c, 0x91000000 | ((bytes & 4095) << 10) | (base << 5));
}

GPU uint fixed_slots(uint type) { return ((fixed_length(type) << element_shift(type)) + 7) >> 3; }

// A fixed array is a value with storage of its own. Replace the address in x0 by that of
// a copy, including the rows of a matrix.
GPU_NOINLINE void copy_fixed(LOCAL Builder &c, uint type) {
    uint loop = 0, outer = type;
    for (;;) {
        emit(c, Push);
        allocate_fixed(c, type);
        load_u32(c, fixed_slots(type), 2);
        emit(c, Pop | 1);
        emit(c, 0xf8627823); // loop: ldr x3, [x1, x2, lsl #3]
        emit(c, 0xf8227803); // str x3, [x0, x2, lsl #3]
        emit(c, 0xf1000442); // subs x2, x2, #1
        emit(c, 0x54ffffa1); // b.ne loop (the length is already there)
        if (!matrix_type(type)) break;
        emit(c, 0xa9bf7fe0); // stp x0, xzr, [sp, #-16]!
        loop = c.pc;
        emit(c, 0xa9400be1); // ldp x1, x2, [sp]
        emit(c, 0x91002021); // add x1, x1, #8
        emit(c, 0xf8627820); // ldr x0, [x1, x2, lsl #3]
        type = element_type(type);
    }
    if (loop) end_fill(c, outer, loop);
}

// Give a fixed array that was read from storage, and does not stay in an operand, its own copy.
GPU_NOINLINE void detach_fixed(LOCAL Builder &c, uint next, uint type) {
    next = c.b.tokens[next].kind;
    if (fixed_length(type) && next != '.' && next != '[') copy_fixed(c, type);
}

// A struct value is a pointer to its slots. Values share these until one is written, which
// copies them first. A word after the slots is 1 once something can point at the storage
// itself: an address, a reference argument or a mutable argument. Such storage belongs to a
// single variable, field or element. Writes then change it in place and reads copy it.
//
// The old box stays in x2. Copy the box in x0 with x1 words and keep the result in the slot at x4, unless x4 is null.
// A slot needs storage of its own, marked with the low bit of x5. The other bits hold one less
// than an alignment that malloc does not provide. A value must not point at marked storage.
LITERAL uint CopyBox[] = {
    0xaa0003e2, // mov x2, x0
    0xb4000360, // cbz x0, done
    0xf8617803, // ldr x3, [x0, x1, lsl #3]
    0xf100009f, // cmp x4, #0
    0x9a9f07e6, // cset x6, ne
    0xeb06007f, // cmp x3, x6
    0x540002c0, // b.eq done
    0xa9bd07e0, // stp x0, x1, [sp, #-48]!
    0xa90117e4, // stp x4, x5, [sp, #16]
    0xf90013fe, // str x30, [sp, #32]
    0x91000420, // add x0, x1, #1
    0xd37df000, // lsl x0, x0, #3
    0x8b450400, // add x0, x0, x5, lsr #1
    CallMalloc,
    0xf94013fe, // ldr x30, [sp, #32]
    0xa94117e4, // ldp x4, x5, [sp, #16]
    0xa8c307e2, // ldp x2, x1, [sp], #48
    0xd341fca7, // lsr x7, x5, #1
    0x8b070000, // add x0, x0, x7
    0x8a270000, // bic x0, x0, x7
    0x924000a5, // and x5, x5, #1
    0xf8217805, // str x5, [x0, x1, lsl #3]
    0xf1000421, // word: subs x1, x1, #1
    0xf8617843, // ldr x3, [x2, x1, lsl #3]
    0xf8217803, // str x3, [x0, x1, lsl #3]
    0x54ffffa1, // b.ne word
    0xb4000044, // cbz x4, done
    0xf9000080, // str x0, [x4]
    0xd65f03c0, // done: ret
};

// Store the box in x0 with x1 words in the slot at x4, or its words in the slot's own storage.
LITERAL uint AssignBox[] = {
    0xf9400082, // ldr x2, [x4]
    0xb4000122, // cbz x2, replace
    0xf8617843, // ldr x3, [x2, x1, lsl #3]
    0xb40000e3, // cbz x3, replace
    0xf1000421, // word: subs x1, x1, #1
    0xf8617803, // ldr x3, [x0, x1, lsl #3]
    0xf8217843, // str x3, [x2, x1, lsl #3]
    0x54ffffa1, // b.ne word
    0xaa0203e0, // mov x0, x2
    0xd65f03c0, // ret
    0xf9000080, // replace: str x0, [x4]
    0xd65f03c0, // ret
};

// Call a routine that end_routines appends to the body. ADR and a branch replace BL, whose
// target would be read as a function id. The branch is a marker until the routine has an
// address, because a statement can be compiled again from its start.
enum { RoutineCall = 1 };

GPU_NOINLINE void box_call(LOCAL Builder &c, uint words, bool assign) {
    emit(c, 0xd2800001 | (words << 5)); // mov x1, #words
    emit(c, 0x1000005e); // adr x30, .+8
    emit(c, RoutineCall + uint(assign));
    c.routines |= 1u << uint(assign);
}

GPU_NOINLINE void end_routines(LOCAL Builder &c, uint start) {
    uint end = c.pc;
    for (uint n = 0; n < 2; n++) {
        if (!(c.routines & (1u << n))) continue;
        uint entry = c.pc, count = n ? sizeof(AssignBox) / sizeof(uint) : sizeof(CopyBox) / sizeof(uint);
        for (uint j = 0; j < count; j++) emit(c, n ? AssignBox[j] : CopyBox[j]);
        if (!n) c.reloc_count++;
        if (c.error) return;
        for (uint j = start; j < end; j++) {
            uint insn = c.b.code[j];
            if ((insn == Literal || insn == Text) && j+1 < end) j += c.b.code[j+1] & 0x3ffffff; // data
            else if (insn == RoutineCall + n) c.b.code[j] = Branch | (entry - j);
        }
    }
}

// The storage of a value that is a pointer to slots, or zero.
GPU uint box_words(LOCAL Builder &c, uint type) {
    return type >= Record && type < Reference ? record_words(c, type) : 0;
}

// Darwin malloc provides 16-byte alignment. Return the rounding slack for larger boundaries.
GPU uint box_slack(LOCAL Builder &c, uint type) {
    uint shift = c.b.functions[record_origin(c.b, type - Record)].second;
    return shift > 4 ? (1u << shift) - 1 : 0;
}

// Structs inside the copy in x0 can have storage of their own, which the copy must not share.
// A condition compares it with x2, the original that equals x0 if there was nothing to copy, or
// the storage that equals it after an assignment in place. Structs two
// levels down keep their storage. Fixed arrays never share theirs.
// A copy for a write can go on sharing the structs, which a write to them copies in turn.
enum { AlwaysNested, IfCopied, FixedIfCopied, FixedIfSame };
GPU_NOINLINE void nested_values(LOCAL Builder &c, uint type, uint when) {
    Function f = c.b.functions[record_origin(c.b, type - Record)];
    if (f.kind == UnionDecl) return;
    uint i = f.body, skip = 0;
    for (uint j = 0; j < f.argc; j++) {
        field_section(c.b, i, false);
        if (j || !(f.attributes & EmbedsRecord)) i++;
        uint field = record_field_type(c.b, f, i);
        i = after_field(c.b, field_default(c.b, i, field));
        uint words = box_words(c, field);
        if (when >= FixedIfCopied ? !fixed_length(field) : !words && !fixed_length(field)) continue;
        if (when && !skip) {
            emit(c, 0xeb02001f); // cmp x0, x2
            skip = c.pc;
            emit(c, when == FixedIfSame ? 0x54000001 : 0x54000000); // b.eq or b.ne
        }
        emit(c, Push);
        emit(c, 0xf9400000 | (j << 10)); // ldr x0, [x0, #field]
        if (words) {
            emit(c, 0xd2800004); // mov x4, #0
            emit(c, 0xd2800005 | (box_slack(c, field) << 6)); // mov x5, #slack
            box_call(c, words, false);
        } else copy_fixed(c, field);
        emit(c, 0xaa0003e1); // mov x1, x0
        emit(c, Pop);
        emit(c, 0xf9000001 | (j << 10)); // str x1, [x0, #field]
    }
    if (skip && !c.error) c.b.code[skip] |= (c.pc - skip) << 5;
}

// Turn the contents of a variable, field or element in x0 into a value.
GPU_NOINLINE void read_box(LOCAL Builder &c, uint type) {
    uint words = box_words(c, type);
    if (!words) return;
    emit(c, 0xd2800004); // mov x4, #0
    emit(c, 0xd2800005 | (box_slack(c, type) << 6)); // mov x5, #slack
    box_call(c, words, false);
    nested_values(c, type, IfCopied);
}

// Give the slot at x4 storage of its own and load it into x0. An address needs the mark.
GPU_NOINLINE void own_box(LOCAL Builder &c, uint type, bool mark) {
    uint words = box_words(c, type);
    emit(c, 0xf9400080); // ldr x0, [x4]
    if (!words) return;
    emit(c, 0xd2800005 | (box_slack(c, type) << 6) | (uint(mark) << 5)); // mov x5, #slack + mark
    box_call(c, words, false);
    nested_values(c, type, FixedIfCopied);
}

// Store the struct in x0 in the slot at x4.
GPU_NOINLINE void store_box(LOCAL Builder &c, uint type) {
    box_call(c, box_words(c, type), true);
    nested_values(c, type, FixedIfSame);
}

// Replace the value of a struct local.
GPU_NOINLINE void assign_box(LOCAL Builder &c, uint slot) {
    if (mutable_record(c, slot)) {
        emit(c, Load | (slot << 10) | 4);
        uint direct = c.pc;
        emit(c, 0x37000004); // tbnz w4, #0, direct
        store_box(c, c.types[slot]);
        uint done = c.pc;
        emit(c, Branch);
        if (!c.error) c.b.code[direct] |= (c.pc - direct) << 5;
        store_slot(c, slot);
        if (!c.error) c.b.code[done] |= c.pc - done;
        return;
    }
    if (indirect(c, slot)) emit(c, Load | (slot << 10) | 4);
    else emit(c, 0x910003a4 | (slot << 13)); // add x4, x29, #slot
    store_box(c, c.types[slot]);
}

// Load the storage of a mutable struct local into x0, as own_box() does for a slot.
GPU_NOINLINE void own_local(LOCAL Builder &c, uint slot, bool mark) {
    uint direct = 0;
    if (!indirect(c, slot)) emit(c, 0x910003a4 | (slot << 13)); // add x4, x29, #slot
    else emit(c, Load | (slot << 10) | 4);
    if (mutable_record(c, slot)) {
        emit(c, 0x36000064); // tbz w4, #0, value
        emit(c, 0xd1000480); // sub x0, x4, #1
        direct = c.pc;
        emit(c, Branch);
    }
    own_box(c, c.types[slot], mark);
    if (direct && !c.error) c.b.code[direct] |= c.pc - direct;
}

// Make the struct elements of the new array in x0 values, from the index in x9 on.
LITERAL uint ValueElements[] = {
    0xa9bf27e0, // stp x0, x9, [sp, #-16]!
    0xf9400009, // ldr x9, [x0]
    0xd10043ff, // sub sp, sp, #16
    0xf90003e9, // next: str x9, [sp]
    0xa94127ea, // ldp x10, x9, [sp, #16]
    0xf94003eb, // ldr x11, [sp]
    0xeb09017f, // cmp x11, x9
};
GPU_NOINLINE void value_elements(LOCAL Builder &c, uint type) {
    if (!box_words(c, type)) return;
    for (uint j = 0; j < sizeof(ValueElements) / sizeof(uint); j++) emit(c, ValueElements[j]);
    uint next = c.pc - 4, done = c.pc;
    emit(c, 0x54000009); // b.ls done
    emit(c, 0xf86b7940); // ldr x0, [x10, x11, lsl #3]
    read_box(c, type);
    emit(c, 0xf94003e9); // ldr x9, [sp]
    emit(c, 0xf9400bea); // ldr x10, [sp, #16]
    emit(c, 0xf8297940); // str x0, [x10, x9, lsl #3]
    emit(c, 0xd1000529); // sub x9, x9, #1
    emit(c, Branch | ((next - c.pc) & 0x3ffffff));
    if (!c.error) c.b.code[done] |= (c.pc - done) << 5;
    emit(c, 0xf9400be0); // done: ldr x0, [sp, #16]
    emit(c, 0x910083ff); // add sp, sp, #32
}

// Make a value snapshot before a reference can mutate the original.
GPU_NOINLINE void copy_record(LOCAL Builder &c, uint type) {
    uint count = record_words(c, type);
    if (!count) return;
    emit(c, Push);
    emit(c, 0x52800000 | ((count+1) << 8)); // mov w0, #bytes
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    emit(c, 0xf900001f | (count << 10)); // str xzr, [x0, #mark]
    emit(c, 0x52800002 | (count << 5));
    emit(c, 0x71000442); // subs w2, w2, #1
    emit(c, 0xf8627823); // ldr x3, [x1, x2, lsl #3]
    emit(c, 0xf8227803); // str x3, [x0, x2, lsl #3]
    emit(c, 0x54ffffa1); // b.ne copy
    nested_values(c, type, AlwaysNested);
}

// V dereferences a reference to fill a variable, field or element of its struct type.
GPU_NOINLINE void fill_record(LOCAL Builder &c, uint dest, bool stacked) {
    if (dest < Record || dest >= Reference || c.type != dest + (Reference - Record)) return;
    if (stacked) pop_value(c, 0);
    c.type = dest;
    copy_record(c, dest);
    if (stacked) emit(c, Push);
}

// Search from the front so index returns the first matching position.
// Keep the needle, array and next slot across the comparisons.
GPU_NOINLINE void search_strings(LOCAL Builder &c, bool position) {
    emit(c, 0xa9be07e0); // stp x0, x1, [sp, #-32]!
    emit(c, 0xf9000bff); // str xzr, [sp, #16]
    emit(c, 0xf9400be2); // loop: ldr x2, [sp, #16]
    emit(c, 0xa94007e0); // ldp x0, x1, [sp]
    emit(c, 0xf9400023); // ldr x3, [x1]
    emit(c, 0xeb03005f); // cmp x2, x3
    emit(c, position ? 0x54000242 : 0x54000222); // b.hs missing
    emit(c, 0x91000442); // add x2, x2, #1
    emit(c, 0xf9000be2); // str x2, [sp, #16]
    emit(c, 0xf8627821); // ldr x1, [x1, x2, lsl #3]
    compare_strings(c);
    emit(c, 0x35fffdc0); // cbnz w0, loop
    if (position) {
        emit(c, 0xf9400be0); // ldr x0, [sp, #16]
        emit(c, 0xd1000400); // sub x0, x0, #1
    } else emit(c, 0x52800020); // mov w0, #1
    emit(c, Branch | 2);
    emit(c, position ? 0x92800000 : 0x52800000); // missing: -1 or false
    emit(c, 0x910083ff); // done: add sp, sp, #32
}

// Each map has a head pointer and count. Nodes hold a key, value and next pointer.
GPU void empty_map(LOCAL Builder &c) {
    emit(c, 0x52800200); // mov w0, #16
    library_call(c, CallMalloc);
    emit(c, 0xf900001f);
    emit(c, 0xf900041f);
}

// The map is on the expression stack. Copy the keys, or the values at offset 8, in insertion order to
// an independent dynamic array, including a length slot for an empty map.
GPU_NOINLINE void map_keys(LOCAL Builder &c, uint type, uint offset = 0) {
    uint shift = element_shift(type);
    emit(c, 0xf94003e0); // ldr x0, [sp]
    emit(c, 0xf9400400); // count
    array_size(c, shift);
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    emit(c, 0xa9400821); // ldp x1, x2, [x1] (head, count)
    emit(c, 0xf9000002); // str x2, [x0]
    emit(c, 0x91002002); // add x2, x0, #8
    emit(c, 0xb40000a1); // cbz x1, done
    emit(c, 0xf9400023 | (offset << 7)); // loop: ldr x3, [x1, #offset]
    emit(c, element_code(0xf8008443, shift)); // str x3, [x2], #size
    emit(c, 0xf9400821); // ldr x1, [x1, #16]
    emit(c, 0xb5ffffa1); // cbnz x1, loop
    emit(c, Push);
}

// Clone the header and all live nodes in one allocation. Preserve the
// insertion order and copy each value slot just once, without key lookups.
GPU_NOINLINE void clone_map(LOCAL Builder &c) {
    emit(c, 0xf94003e0); // ldr x0, [sp]
    emit(c, 0xf9400400); // count
    emit(c, 0x8b000400); // add x0, x0, x0, lsl #1
    emit(c, 0xd37df000); // 24 bytes per node
    emit(c, 0x91004000); // plus 16-byte header
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    emit(c, 0xa9400821); // ldp x1, x2, [x1] (head, count)
    emit(c, 0xf9000402); // str x2, [x0, #8]
    emit(c, 0xaa0003e2); // x2 is the incoming link
    emit(c, 0x91004003); // x3 is the next free node
    emit(c, 0xb4000101); // cbz x1, done
    emit(c, 0xf9000043); // loop: str x3, [x2]
    emit(c, 0xa9401424); // ldp x4, x5, [x1]
    emit(c, 0xa9001464); // stp x4, x5, [x3]
    emit(c, 0x91004062); // add x2, x3, #16
    emit(c, 0x91006063); // add x3, x3, #24
    emit(c, 0xf9400821); // ldr x1, [x1, #16]
    emit(c, 0xb5ffff41); // cbnz x1, loop
    emit(c, 0xf900005f); // done: str xzr, [x2]
    emit(c, Push);
}

// Search for key x0 in map x1. Return the value in x0, the node (or null)
// in x1 and the address of its incoming link in x2 for deletion.
GPU_NOINLINE void find_key(LOCAL Builder &c, uint key) {
    emit(c, Push);
    emit(c, 0xf90007e1); // loop: str x1, [sp, #8]
    emit(c, 0xf9400021); // ldr x1, [x1]
    emit(c, key == Str ? 0xb4000241 : 0xb4000121); // cbz x1, missing
    emit(c, 0xf94003e0);
    emit(c, 0xf9400021);
    if (key == Str) compare_strings(c);
    else emit(c, 0xca010000); // eor x0, x0, x1
    emit(c, 0xf94007e2); // ldr x2, [sp, #8]
    emit(c, 0xf9400041); // ldr x1, [x2]
    emit(c, key == Str ? 0x340000a0 : 0xb40000a0); // cbz w0 or x0, found
    emit(c, 0x91004021); // add x1, x1, #16
    emit(c, key == Str ? 0x17ffffed : 0x17fffff6); // b loop
    emit(c, 0x52800000);
    emit(c, Branch | 2);
    emit(c, 0xf9400420); // found: ldr x0, [x1, #8]
    emit(c, 0xf94007e2); // incoming link, including the tail link on a miss
    emit(c, 0x910043ff);
}

GPU void delete_key(LOCAL Builder &c, uint key) {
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

// Insert at the tail link in x2. The value and key/map pair are saved
// on the stack. Return the new node in x1, just like a successful find.
GPU void insert_key(LOCAL Builder &c) {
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
}

GPU_NOINLINE void set_key(LOCAL Builder &c, uint key) {
    // [sp] holds the key. Save the value while looking it up.
    emit(c, Push);
    emit(c, 0xf9400be0);
    emit(c, 0xf9400fe1); // map saved alongside the key
    find_key(c, key);
    uint found = c.pc;
    emit(c, 0xb5000001); // cbnz x1, update
    insert_key(c);
    if (!c.error) c.b.code[found] |= (c.pc - found) << 5;
    emit(c, Pop); // update: value
    emit(c, 0xf9000420);
    emit(c, 0x910043ff);
}

// A chained write materializes a missing inner map before evaluating
// its key. Reuse the outer key/map pair for the inner assignment.
GPU void nested_map_slot(LOCAL Builder &c, uint key) {
    find_key(c, key);
    uint found = c.pc;
    emit(c, 0xb5000001); // cbnz x1, found
    emit(c, Push | 2);
    empty_map(c);
    emit(c, Pop | 2);
    emit(c, Push);
    insert_key(c);
    emit(c, Pop);
    emit(c, 0xf9000420); // node.value = inner map
    if (!c.error) c.b.code[found] |= (c.pc - found) << 5;
    emit(c, 0xf90007e0); // str x0, [sp, #8]
}

// Sequence indices are compared against the length in a full x register.
GPU bool sequence_index(uint type) {
    return signed_type(type) || unsigned_type(type);
}

// An enum value can be an index of an array or a string, but not a bound of a slice.
GPU bool element_index(uint type) { return sequence_index(type) || enum_type(type); }

GPU bool index_type(uint type) {
    type = underlying_integer(type);
    return type == Int || type == I32 || type == Rune;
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
    if (type == I32 || type == Rune) emit(c, 0x93407c00); // sxtw x0, w0
    if (type == U16) emit(c, 0x53003c00); // uxth w0, w0
}

// Truncate the integer in x0 to the canonical slot value of any integer type.
GPU void store_width(LOCAL Builder &c, uint type) {
    if (underlying_integer(type) == U32) emit(c, 0x2a0003e0); // mov w0, w0
    else narrow_integer(c, type);
}

// The size of the type in sizeof(T), or zero. The cursor moves behind it. A field of a record
// takes eight bytes, so its size can differ from the standard compiler. Only records of
// scalars and pointers have one: the other fields are addresses, which memory functions
// would share or clear.
GPU_NOINLINE uint size_of(LOCAL Builder &c) {
    uint next = c.i+3, type = scalar_type(c.b, c.i+2, c.b.functions[c.function_id]), bytes = 0;
    int slot = lookup(c, c.i+2);
    if (slot >= 0) {
        type = c.types[slot];
        if (fixed_length(type) && c.b.tokens[next].kind == ')' && sequence_index(element_type(type))) {
            c.i = next+1;
            return fixed_length(type) << element_shift(type);
        }
    } else if (!type) {
        next = c.i+2;
        type = read_type(c.b, next, false, c.file);
    }
    if (c.b.tokens[next].kind != ')') return 0;
    c.i = next+1;
    if (type >= Record && type < Reference) {
        Function f = c.b.functions[record_origin(c.b, type - Record)];
        if (f.kind == UnionDecl || (f.attributes & (EmbedsRecord | EmbedsError))) return 0;
        uint i = f.body;
        for (uint j = 0; j < f.argc; j++) {
            field_section(c.b, i, false);
            i++;
            type = record_field_type(c.b, f, i);
            if (!signed_type(type) && !unsigned_type(type) && !float_type(type) && !pointer_type(type) &&
                !enum_type(type) && type != Bool) return 0;
            bytes += 8;
            i = after_field(c.b, field_default(c.b, i, type));
        }
        return bytes;
    }
    if (integer_alias(type)) type = underlying_integer(type);
    if (pointer_type(type)) return 8;
    if (native_record(type)) return native_size(type);
    if (!signed_type(type) && !unsigned_type(type) && !float_type(type) && type != Bool && type != Rune) return 0;
    return type == U8 || type == I8 || type == Bool ? 1 : narrow_type(type) ? 2 : is_wide(type) ? 8 : 4;
}

GPU_NOINLINE uint text_value(LOCAL Builder &c, uint type, uint format = 0, uint precision = 0);
GPU_NOINLINE void emit_block(LOCAL Builder &c, LITERAL const uint *code, uint count);

GPU void emit_call(LOCAL Builder &c, uint fn) {
    if (c.b.functions[fn].external) c.reloc_count++;
    emit(c, Call | record_origin(c.b, fn));
}

GPU_NOINLINE uint equal_parts(LOCAL Builder &c, uint type);

// Compare x0 and x1 and set Z if they are equal. Return 0 for a type without equality and 2,
// without any code, for one that equal_values() has to compare.
GPU_NOINLINE uint equal_leaf(LOCAL Builder &c, uint type) {
    bool record = type >= Record && type < Reference;
    if (map_type(type) || optional_payload(c.b.functions, type)) return !equal_parts(c, type);
    if (type == Str || string_alias(type)) {
        compare_strings(c);
        emit(c, 0x7100001f); // cmp w0, #0
    } else if (float_type(type)) {
        bool wide = type == F64;
        emit(c, wide ? 0x9e670000 : 0x1e270000); // fmov d0, x0 or s0, w0
        emit(c, wide ? 0x9e670021 : 0x1e270021);
        emit(c, wide ? 0x1e612000 : 0x1e212000); // fcmp d0, d1 or s0, s1
    } else if (signed_type(type) || unsigned_type(type) || type == Bool || type == Rune || enum_type(type) ||
               pointer_type(type)) emit(c, 0xeb01001f); // cmp x0, x1
    else if (record || sum_value(type)) {
        uint slot = function_slot(c.b, Token{}, MethodScope + (record ? record_id(type) : sum_id(type)), false, "==");
        if (slot == table_size(c.b) || !c.b.object[slot]) {
            Function f = c.b.functions[record ? record_origin(c.b, type - Record) : sum_id(type)];
            return !record || (f.kind == StructDecl && !(f.attributes & EmbedsError)) ? 2 : 0;
        }
        emit_call(c, c.b.object[slot]-1);
        emit(c, 0x7100041f); // cmp w0, #1
    } else return array_type(type) && element_type(type) ? 2 : 0;
    return 1;
}

// One nesting level of a comparison. j counts the compared fields, elements or variants, and i is the
// token of the next field or the branch to patch after an element or variant.
struct EqualFrame { uint type, i, misses, link, j; };

// [sp, #16] and [sp] are two structs, sums or arrays. Pop them and set Z if they are equal. The code
// for a level ends with its flags and branches to the end of the level above on a difference.
// Values below the last level and sum types in other values are left to parts_equal().
GPU_NOINLINE uint equal_values(LOCAL Builder &c, uint type) {
    EqualFrame frames[4];
    uint depth = 0;
    frames[0] = EqualFrame{type, 0, 0, 0, 0};
    while (!c.error) {
        LOCAL EqualFrame &f = frames[depth];
        uint next = Void;
        bool array = array_type(f.type);
        if (array && !f.j) {
            emit(c, Push | 31); // the index
            f.link = c.pc;
            emit(c, 0xf94003e2); // loop: ldr x2, [sp]
            emit(c, 0xf94013e0); // ldr x0, [sp, #32]
            emit(c, 0xf9400be1); // ldr x1, [sp, #16]
            emit(c, 0xf9400003); // ldr x3, [x0]
            emit(c, 0xf9400024); // ldr x4, [x1]
            emit(c, 0xeb04007f); // cmp x3, x4
            emit(c, 0);
            f.misses = c.pc-1;
            emit(c, 0xeb03005f); // cmp x2, x3
            f.i = c.pc;
            emit(c, 0x54000002); // b.hs done
            emit(c, 0x91002000); // add x0, x0, #8
            emit(c, 0x91002021); // add x1, x1, #8
            emit(c, indexed_load(f.type, 0, 0, 2));
            emit(c, indexed_load(f.type, 1, 1, 2));
            emit(c, 0x91000442); // add x2, x2, #1
            emit(c, 0xf90003e2); // str x2, [sp]
            next = element_type(f.type);
        } else if (array) {
            emit(c, Branch | ((f.link - c.pc) & 0x3ffffff));
            if (c.error) return c.error;
            c.b.code[f.i] |= (c.pc - f.i) << 5;
            emit(c, 0xeb1f03ff); // done: cmp xzr, xzr
        } else if (sum_value(f.type)) {
            Function sum = c.b.functions[sum_id(f.type)];
            emit(c, f.j ? f.link : 0xf9400be0); // ldr x0, [sp, #16]
            if (f.j) {
                f.link = c.pc-1;
                if (c.error) return c.error;
                c.b.code[f.i] |= (c.pc - f.i) << 5;
                emit(c, 0xf9400be0);
            }
            emit(c, 0xf94003e1); // ldr x1, [sp]
            emit(c, 0xf9400002); // ldr x2, [x0]
            if (!f.j) {
                emit(c, 0xf9400023); // ldr x3, [x1]
                emit(c, 0xeb03005f); // cmp x2, x3
                emit(c, 0);
                f.misses = c.pc-1;
            }
            if (f.j < sum.argc) {
                emit(c, 0x7100005f | (f.j << 10)); // cmp w2, #tag
                f.i = c.pc;
                emit(c, 0x54000001); // b.ne next
                emit(c, 0xf9400400); // ldr x0, [x0, #8]
                emit(c, 0xf9400421);
                next = c.b.code[sum.base + f.j];
            } else {
                emit(c, 0xeb1f03ff);
                while (f.link && !c.error) {
                    uint site = f.link;
                    f.link = c.b.code[site];
                    c.b.code[site] = Branch | (c.pc - site);
                }
            }
        } else {
            Function decl = c.b.functions[record_origin(c.b, f.type - Record)];
            if (!f.j) f.i = decl.body;
            if (f.j < decl.argc) {
                field_section(c.b, f.i, false);
                if (f.j || !(decl.attributes & EmbedsRecord)) f.i++;
                next = record_field_type(c.b, decl, f.i);
                f.i = after_field(c.b, field_default(c.b, f.i, next));
                emit(c, 0xf9400be0); // ldr x0, [sp, #16]
                emit(c, 0xf94003e1); // ldr x1, [sp]
                emit(c, 0xf9400000 | (f.j << 10));
                emit(c, 0xf9400021 | (f.j << 10));
            } else if (!f.j) emit(c, 0xeb1f03ff);
        }
        f.j++;
        if (next) {
            uint kind = equal_leaf(c, next);
            if (!kind) return 18;
            if (kind == 2 && (depth == 3 || sum_value(next))) {
                uint err = equal_parts(c, next);
                if (err) return err;
            } else if (kind == 2) {
                depth++;
                emit(c, Push);
                emit(c, Push | 1);
                frames[depth] = EqualFrame{next, 0, 0, 0, 0};
                continue;
            }
        } else {
            while (f.misses && !c.error) {
                uint site = f.misses;
                f.misses = c.b.code[site];
                if (c.pc - site >= (1u << 18)) return 11;
                c.b.code[site] = 0x54000001 | ((c.pc - site) << 5); // b.ne
            }
            emit(c, array ? 0x9100c3ff : 0x910083ff); // add sp, sp, #48 or #32
            if (!depth) return c.error;
            depth--;
        }
        emit(c, frames[depth].misses);
        frames[depth].misses = c.pc-1;
    }
    return c.error;
}

// x0 is a value and x1 an array. Set w0 if the array has an equal element.
GPU_NOINLINE uint find_value(LOCAL Builder &c, uint type) {
    emit(c, Push);
    emit(c, Push | 1);
    emit(c, Push | 31); // the index
    uint loop = c.pc;
    emit(c, 0xf94003e2); // loop: ldr x2, [sp]
    emit(c, 0xf9400be1); // ldr x1, [sp, #16]
    emit(c, 0xf9400023); // ldr x3, [x1]
    emit(c, 0xeb03005f); // cmp x2, x3
    uint missing = c.pc;
    emit(c, 0x54000002); // b.hs missing
    emit(c, 0x91000442); // add x2, x2, #1
    emit(c, 0xf90003e2); // str x2, [sp]
    emit(c, 0xf94013e0); // ldr x0, [sp, #32]
    emit(c, 0xf8627821); // ldr x1, [x1, x2, lsl #3]
    uint kind = equal_leaf(c, type);
    if (!kind) return 18;
    if (kind == 2) {
        emit(c, Push);
        emit(c, Push | 1);
        uint err = equal_values(c, type);
        if (err) return err;
    }
    if (c.pc - loop >= (1u << 18)) return 11;
    emit(c, 0x54000001 | (((loop - c.pc) & 0x7ffff) << 5)); // b.ne loop
    emit(c, 0x52800020); // mov w0, #1
    emit(c, Branch | 2);
    if (!c.error) c.b.code[missing] |= (c.pc - missing) << 5;
    emit(c, 0x52800000); // missing: mov w0, #0
    emit(c, 0x9100c3ff); // add sp, sp, #48
    return c.error;
}

// V calls and stack slots carry the IEEE bits in general-purpose registers.
// Arithmetic and native C calls move them to scalar floating-point registers.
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
    // An untyped literal such as 0.5 takes the precision of the other operand.
    uint type = (left == F64 && !(right == F32 && (pending.commas & LeftLiteral))) ||
                (right == F64 && !(left == F32 && c.literal == c.i)) ? F64 : F32;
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

GPU_NOINLINE void join_strings(LOCAL Builder &c, uint count);

// Concatenate the two strings on the stack.
GPU void copy_string(LOCAL Builder &c) {
    join_strings(c, 2);
}

GPU uint alias_pointee(Input b, uint ptr) {
    return b.functions[ptr - AliasPointer].result;
}

GPU uint integer_shift(uint type) {
    return is_wide(type) ? 3 : type == I32 || type == U32 || type == Rune ? 2 :
           type == I16 || type == U16 ? 1 : 0;
}

// Append replaces the array allocation. A reference points to the slot
// holding that allocation so that reads always observe the current header.
GPU void read_array_slot(LOCAL Builder &c) {
    pop_value(c, 0);
    emit(c, 0xf9400000); // ldr x0, [x0]
    emit(c, Push);
    c.type = array_pointee(c.type);
}

// Whether the operand before the cursor is a negative literal. V rejects one as an unsigned
// argument or next to an unsigned value in a comparison.
GPU bool negative_literal(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    if (t[c.i-1].kind != Number || t[c.i-2].kind != '-') return false;
    uint before = t[c.i-3].kind;
    return before != Name && before != Number && before != ')' && before != ']';
}

// The value of a constant with several tokens, which only matters next to a narrow operand.
enum { UnknownValue = 0x40000000 };
GPU bool literal_fits(long value, uint type) {
    switch (underlying_integer(type)) {
        case U8: return value >= 0 && value < 256;
        case I8: return value >= -128 && value < 128;
        case U16: return value >= 0 && value < 65536;
        case I16: return value >= -32768 && value < 32768;
        default: return true;
    }
}

// An operand that is a module constant without a cast is still an untyped literal.
GPU_NOINLINE void literal_constant(LOCAL Builder &c, Function f) {
    GLOBAL Token *t = c.b.tokens;
    bool negative = t[f.body].kind == '-';
    uint i = f.body + uint(negative);
    if (f.kind != ConstantDecl || (f.result != Int && f.result != F64)) return;
    ulong value = UnknownValue;
    if (i+1 == f.end) {
        if (t[i].kind == Number ? parse_integer(c.b, i, Int, negative, value) != 0 : t[i].kind == Name && f.result != Int) return;
    } else for (i = f.body; i < f.end; i++)
        if (t[i].kind == Append || t[i].kind == RuneLit || (t[i].kind == Name && t[i+1].kind == '(')) return;
    c.literal = c.i+1;
    c.literal_value = long(value);
}

// The type of an arithmetic operation on two integers. Equal widths keep the left type, and a
// signed left operand keeps its sign. An untyped literal has the type of the other side.
GPU_NOINLINE uint mixed_integer(uint left, uint right) {
    uint a = underlying_integer(left), b = underlying_integer(right);
    if (left == right) return left;
    if (a == b) return integer_alias(left) ? right : left;
    if (integer_alias(left) || integer_alias(right)) {
        // Next to an alias the wider type wins, and int is narrower than any 32-bit type.
        if (a == Rune || b == Rune) return Rune;
        uint x = a == Int ? 3 : integer_shift(a) * 2, y = b == Int ? 3 : integer_shift(b) * 2;
        return y > x ? b : a;
    }
    if (left == USize) return right == Rune || right == ISize ? right : left;
    if (right == Wide || a == Wide) return right == Wide ? right : left;
    if (left == Rune || right == Rune) return Rune;
    if (left == ISize || right == ISize) return ISize;
    uint l = a == Int ? 2 : integer_shift(a), r = b == Int ? 2 : integer_shift(b);
    if (signed_type(a)) return signed_type(b) && (r > l || (r == l && b == Int)) ? right : left;
    return r > l ? right : left;
}

// Compare a 64-bit unsigned value with a signed one by value. A negative value leaves the flags
// of a smaller or a larger operand for the unsigned conditions.
GPU void compare_signs(LOCAL Builder &c, bool signed_left) {
    emit(c, signed_left ? 0xf100001f : 0xf100003f); // cmp x0 or x1, #0
    emit(c, signed_left ? 0xfa41a000 : 0xfa41a002); // ccmp x0, x1, #flags, ge
}

// Describe the operand before the cursor for the operator that follows it.
GPU_NOINLINE uint literal_operand(LOCAL Builder &c) {
    uint bits = negative_literal(c) ? LeftNegative : 0;
    if (c.literal != c.i) return bits;
    bool small = c.literal_value >= -(1 << 22) && c.literal_value < (1 << 22);
    return bits | LeftLiteral | (small ? uint(int(c.literal_value)) << LeftValueShift : uint(LeftWide));
}

// V panics on a division by zero. A literal divisor needs no check at run time.
GPU_NOINLINE void check_divisor(LOCAL Builder &c, uint wide) {
    GLOBAL Token *t = c.b.tokens;
    uint k = t[c.i-2].kind;
    if (t[c.i-1].kind == Number && c.b.src[t[c.i-1].start] != '0' &&
        (k == '/' || k == '%' || k == DivAssign || k == ModAssign)) return;
    emit(c, wide | 0x35000041); // cbnz x1, divide
    emit(c, 0xd4200020);
}

// The value of an operation on two untyped literals.
GPU_NOINLINE long literal_result(uint op, long a, long b) {
    if (a == UnknownValue || b == UnknownValue) return UnknownValue;
    switch (op) {
        case '+': return a + b;
        case '-': return a - b;
        case '*': return a * b;
        case '&': return a & b;
        case '|': return a | b;
        case '^': return a ^ b;
        case '/': return b ? a / b : 0;
        case '%': return b ? a % b : 0;
        case Append: return b < 0 || b > 63 ? 0 : long(ulong(a) << b);
        default: return b < 0 || b > 63 ? 0 : a >> b;
    }
}

GPU_NOINLINE uint integer_binary(LOCAL Builder &c, Operator pending) {
    uint op = pending.kind, left = pending.target, right = c.type;
    bool compare = precedence(op) == 3, literal = c.literal == c.i, first = pending.commas & LeftLiteral;
    long value = long(int(pending.commas) >> LeftValueShift);
    if (pending.commas & LeftWide) value = UnknownValue;
    if (left == Bool ? right != Bool : right == Bool) return 14;
    bool scalar = left == right && (enum_type(left) || left == Bool || (compare && left == Str));
    uint l = underlying_integer(left), r = underlying_integer(right);
    if (!scalar) {
        if (!sequence_index(l) || !sequence_index(r)) return 18;
        if (compare && (pending.commas & LeftNegative) && unsigned_type(r)) return 18;
        bool uns = unsigned_type(l);
        if ((op == Eq || op == Ne) && uns != unsigned_type(r) && !literal && !first &&
            (uns ? r : l) != Rune && integer_shift(uns ? r : l) < integer_shift(uns ? l : r)) return 18;
        if (first != literal && (first ? value : c.literal_value) == UnknownValue && narrow_type(first ? r : l)) return 18;
        bool fits = first != literal && (left == Int || right == Int) && literal_fits(first ? value : c.literal_value, first ? right : left);
        c.type = fits ? (first ? right : left) : mixed_integer(left, right);
        if (integer_alias(c.type)) c.type = underlying_integer(c.type);
    } else if (left != Str && op != Eq && op != Ne) {
        if (op != '|' || left == Bool || left == ChanState) return 18;
        if (!c.b.functions[left-EnumBase].attributes) return 18; // @[flag]
    }
    if ((op == '/' || op == '%') && left != right) {
        // Both operands take the type of the result first.
        pop_value(c, 0);
        store_width(c, c.type);
        emit(c, 0xaa0003e1); // mov x1, x0
        pop_value(c, 0);
        store_width(c, c.type);
    } else {
        pop_value(c, 1);
        pop_value(c, 0);
    }
    if (left == Str) {
        compare_strings(c);
        emit(c, 0x52800001); // compare the signed result against zero
    }
    if (compare) {
        // Every slot is extended to 64 bits, so only a u64 needs an unsigned comparison.
        bool uns = !scalar && (l == U64 || r == U64), mixed = uns && signed_type(l) != signed_type(r);
        if (mixed) compare_signs(c, signed_type(l));
        else emit(c, left == Str ? 0x6b01001f : 0xeb01001f); // cmp w0, w1 or x0, x1
        // CSET uses the inverse condition in the CSINC encoding.
        uint cond = op == Eq ? 1 : op == Ne ? 0 : op == '<' ? 10 :
                    op == '>' ? 13 : op == Le ? 12 : 11;
        if (uns && op != Eq && op != Ne) cond = op == '<' ? 2 : op == '>' ? 9 : op == Le ? 8 : 3;
        emit(c, 0x1a9f07e0 | (cond << 12));
        c.type = Bool;
        emit(c, Push);
        return c.error;
    }
    uint sf = is_wide(c.type) ? 0x80000000 : 0;
    bool uns = unsigned_type(c.type);
    if (op == '/' || op == '%') check_divisor(c, sf);
    switch (op) {
        case '+': emit(c, sf | 0x0b010000); break;
        case '-': emit(c, sf | 0x4b010000); break;
        case '*': emit(c, sf | 0x1b017c00); break;
        case '&': emit(c, sf | 0x0a010000); break;
        case '|': emit(c, sf | 0x2a010000); break;
        case '^': emit(c, sf | 0x4a010000); break;
        case '/': emit(c, sf | (uns ? 0x1ac10800 : 0x1ac10c00)); break;
        default:
            emit(c, sf | (uns ? 0x1ac10802 : 0x1ac10c02));
            emit(c, sf | 0x1b018040); // msub w0, w2, w1, w0
    }
    if (!scalar) store_width(c, c.type);
    if (literal && first) {
        c.literal_value = literal_result(op, value, c.literal_value);
    } else c.literal = 0;
    emit(c, Push);
    return c.error;
}

// The pointer type for the address of a slot, or zero.
GPU uint slot_pointer(uint type) {
    switch (type) {
        case Int: return IntPointer;
        case I32: return I32Pointer;
        case U32: return U32Pointer;
        case U8: return U8Pointer;
        case U16: return U16Pointer;
        case U64: return U64Pointer;
        case Wide: return I64Pointer;
        case Str: return StringPointer;
        case Bool: return BoolPointer;
        case F32: return F32Pointer;
        case F64: return F64Pointer;
        case I8: return I8Pointer;
        case I16: return I16Pointer;
        case Rune: return RunePointer;
        case Opaque: return VoidptrPointer;
        case CStr: return CStrPointer;
        default: break;
    }
    if (integer_alias(type)) return AliasPointer + (type & 65535);
    if (record_ref(type)) return RecordLink + record_id(type);
    return array_type(type) ? array_address_type(type) : Void;
}

// Replace the value on the expression stack by the address of a new slot that holds it.
GPU_NOINLINE void new_slot(LOCAL Builder &c, uint type) {
    pop_value(c, 0);
    emit(c, Push);
    emit(c, 0x52800100); // mov w0, #8
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    emit(c, 0xf9000001); // str x1, [x0]
    emit(c, Push);
    c.type = type;
}

// Whether V passes the address of an integer, a string or an array for a reference parameter.
GPU_NOINLINE bool value_argument(LOCAL Builder &c, Function f, uint param, uint position) {
    return !f.external && !(position < 32 && (f.mut_args & (1u << position))) && c.literal != c.i &&
           c.b.tokens[c.i-1].kind != StringLit && (c.type == Str || c.type == Int) && param == slot_pointer(c.type);
}

// Pass `mut *p` as the address p, and `mut &x` as the address of a new slot that holds &x.
GPU_NOINLINE uint mutable_pointer(LOCAL Builder &c, uint param, bool through) {
    pop_value(c, 0);
    if (through && param >= Record && param < Reference) {
        if (c.type != Reference + record_id(param)) return 10;
        emit(c, 0xb2400000); // orr x0, x0, #1, as in mutable_receiver()
    } else if (through) {
        if (!c.type || c.type != slot_pointer(param)) return 10;
    } else {
        if (c.type != param || !pointer_type(param)) return 10;
        emit(c, Push);
        new_slot(c, param);
        return 0;
    }
    c.type = param;
    emit(c, Push);
    return 0;
}

// Whether V compares the address of the operand that ends at a token: a parameter with a
// reference, or '&' before a variable, field or element.
GPU_NOINLINE bool address_operand(LOCAL Builder &c, uint end) {
    GLOBAL Token *t = c.b.tokens;
    if (t[end].kind == Name && t[end-1].kind != '.' && t[end-1].kind != '&') {
        int slot = lookup(c, end);
        return slot >= 0 && uint(slot) < c.b.functions[c.function_id].argc && !c.writable[slot] && record_ref(c.types[slot]);
    }
    for (;;) {
        if (t[end].kind == ']') {
            for (uint level = 0;; end--) {
                level += uint(t[end].kind == ']') - uint(t[end].kind == '[');
                if (!level) break;
            }
            end--;
        } else if (t[end].kind != Name) return false;
        else if (t[end-1].kind == '.') end -= 2;
        else return t[end-1].kind == '&';
    }
}

// Whether the '==' or '!=' before the cursor has an operand that address_operand() accepts. With
// nils, one operand is a struct. Only a mut parameter has an address then.
GPU_NOINLINE bool compares_addresses(LOCAL Builder &c, uint nils) {
    GLOBAL Token *t = c.b.tokens;
    uint at = c.i-1;
    for (uint level = 0; level || (t[at].kind != Eq && t[at].kind != Ne); at--) {
        uint k = t[at].kind;
        level += uint(k == ')' || k == ']' || k == '}') - uint(k == '(' || k == '[' || k == '{');
    }
    if (nils == 3) return address_operand(c, at-1) || address_operand(c, c.i-1);
    uint value = nils == 2 ? at-1 : c.i-1;
    if (t[value].kind != Name || t[value-1].kind == '.' || !address_operand(c, nils == 2 ? c.i-1 : at-1)) return false;
    int slot = lookup(c, value);
    return slot >= 0 && uint(slot) < c.b.functions[c.function_id].argc && c.writable[slot];
}

// Compare the structs at x0 and x1 and set Z if they are equal. V compares the structs behind two
// references, except for the addresses above. nils tells which of them can be nil.
GPU_NOINLINE uint equal_records(LOCAL Builder &c, uint type, uint nils) {
    uint branch = c.pc;
    if (nils == 3) emit(c, 0xeb01001f); // cmp x0, x1
    else emit(c, 0xf100041f | ((nils-1) << 5)); // cmp x0 or x1, #1 (nil differs)
    if (nils == 3) emit(c, 0x54000000); // b.eq done
    if (nils & 1) emit(c, 0xb4000000); // cbz x0, done
    if (nils & 2) emit(c, 0xb4000001); // cbz x1, done
    uint body = c.pc, kind = equal_leaf(c, type);
    if (!kind) return 18;
    if (kind == 2) {
        emit(c, Push);
        emit(c, Push | 1);
        uint err = equal_values(c, type);
        if (err) return err;
    }
    if (c.error) return c.error;
    while (++branch < body) c.b.code[branch] |= (c.pc - branch) << 5;
    return 0;
}

// Replace two addresses on the stack with the number of elements between them.
GPU_NOINLINE bool element_distance(LOCAL Builder &c) {
    uint shift = 0;
    if (!pointer_element(c.b, c.type, shift)) return false;
    pop_value(c, 1);
    pop_value(c, 0);
    emit(c, 0xcb010000); // sub x0, x0, x1
    if (shift) emit(c, 0x9340fc00 | (shift << 16)); // asr x0, x0, #shift
    c.type = Int;
    return true;
}

GPU_NOINLINE uint reduce_op(LOCAL Builder &c, Operator pending) {
    uint op = pending.kind;
    if (op == Negate && c.literal == c.i) c.literal_value = -c.literal_value;
    uint nils = 0;
    if (op == Eq || op == Ne) {
        // A reference next to a struct compares as the struct.
        if (record_ref(c.type) && pending.target == c.type - (Reference - Record)) { c.type = pending.target; nils = 2; }
        else if (record_ref(pending.target) && c.type == pending.target - (Reference - Record)) { pending.target = c.type; nils = 1; }
    } else if ((op == Contains || op == NotContains) && record_ref(pending.target) &&
               c.type == ArrayUnit + pending.target - (Reference - Record)) pending.target -= Reference - Record;
    if ((op == Contains || op == NotContains) && map_pointer(c.type)) c.type = map_pointee(c.type);
    if (op == Deref) {
        if (record_link(c.type) || alias_pointer(c.type)) {
            pop_value(c, 0);
            if (alias_pointer(c.type)) {
                c.type = alias_pointee(c.b, c.type);
                emit(c, scalar_load(underlying_integer(c.type)));
            } else {
                emit(c, 0xf9400000); // ldr x0, [x0]
                c.type = Reference + (c.type - RecordLink);
            }
            emit(c, Push);
        } else if (array_pointer(c.type)) read_array_slot(c);
        else if (map_pointer(c.type)) c.type = map_pointee(c.type);
        else if (record_ref(c.type)) {
            c.type = Record + record_id(c.type);
            pop_value(c, 0);
            copy_record(c, c.type);
            emit(c, Push);
        } else if (sum_ref(c.type)) c.type = SumBase + sum_id(c.type);
        else {
            uint type = scalar_pointee(c.type);
            if (!type) return 18;
            pop_value(c, 0);
            emit(c, scalar_load(type));
            emit(c, Push);
            c.type = type;
        }
        return 0;
    }
    if (op == MutArgument) return mutable_pointer(c, pending.target, pending.commas);
    // V compares the values behind two references to a sum.
    if (precedence(op) == 3 && sum_ref(c.type) && pending.target == c.type) pending.target = c.type = SumBase + sum_id(c.type);
    if ((op == '+' || precedence(op) == 3) &&
        (pending.target == Str || string_alias(pending.target)) && (c.type == Str || string_alias(c.type))) {
        if (pending.target != Str && c.type != Str && pending.target != c.type) return 18;
        pending.target = c.type = Str;
    }
    if (op == Append || op == ShiftRight || op == UShiftRight) {
        if ((!signed_type(c.type) && !unsigned_type(c.type)) || float_type(pending.target)) return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        c.type = pending.target;
        bool wide = is_wide(c.type);
        // LSLV, ASRV and LSRV mask the count. V returns zero for negative
        // counts and counts at least as large as the left operand's width.
        uint inst = op == Append ? 0x1ac12000 : op == ShiftRight && signed_type(c.type) ? 0x1ac12800 : 0x1ac12400;
        uint type = underlying_integer(c.type);
        if (op == UShiftRight && (type == I8 || type == I16))
            emit(c, type == I8 ? 0x53001c00 : 0x53003c00); // uxtb or uxth w0, w0
        emit(c, (wide ? 0x80000000u : 0) | inst);
        emit(c, 0xf100003f | ((type == U8 || type == I8 ? 8u : narrow_type(type) ? 16u : wide ? 64u : 32u) << 10)); // cmp x1, #width
        emit(c, 0x9a9f3000); // csel x0, x0, xzr, lo
        if (integer_alias(c.type)) c.type = underlying_integer(c.type);
        store_width(c, c.type);
        // Two literals give a literal.
        if (c.literal == c.i && (pending.commas & LeftLiteral) && op != UShiftRight)
            c.literal_value = pending.commas & LeftWide ? long(UnknownValue) :
                              literal_result(op, int(pending.commas) >> LeftValueShift, c.literal_value);
        else c.literal = 0;
    } else if (op == Negate && float_type(c.type)) {
        pop_value(c, 0);
        emit(c, c.type == F64 ? 0xd2410000 : 0x52010000); // flip the IEEE sign bit
    } else if (op == Complement) {
        if (!unsigned_type(c.type) && !signed_type(c.type) && !flag_enum(c.b, c.type)) return 18;
        pop_value(c, 0);
        emit(c, is_wide(c.type) ? 0xaa2003e0 : 0x2a2003e0); // mvn x0 or w0
        narrow_integer(c, c.type);
    } else if (op == Negate || op == Not) {
        if (op == Not ? c.type != Bool : !sequence_index(c.type)) return 18;
        pop_value(c, 0);
        emit(c, op == Not ? 0x52000000 : is_wide(c.type) ? 0xcb0003e0 : 0x4b0003e0);
        if (op == Negate) store_width(c, underlying_integer(c.type)); // an alias keeps its type
    } else if (optional_payload(c.b.functions, pending.target) || optional_payload(c.b.functions, c.type)) {
        if ((op != Eq && op != Ne) || (pending.target != NoneValue && c.type != NoneValue))
            return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        emit(c, 0xeb01001f); // cmp x0, x1
        emit(c, op == Eq ? 0x1a9f17e0 : 0x1a9f07e0);
        c.type = Bool;
    } else if (pending.target == c.type && ((c.type >= Record && c.type < Reference) ||
               ((sum_value(c.type) || array_type(c.type) || map_type(c.type)) && (op == Eq || op == Ne)))) {
        if (op == Eq || op == Ne) {
            pop_value(c, 1);
            pop_value(c, 0);
            uint kind = nils ? 1 : equal_leaf(c, c.type);
            if (!kind || (nils && compares_addresses(c, nils))) return 18;
            if (nils) {
                uint err = equal_records(c, c.type, nils);
                if (err) return err;
            } else if (kind == 2) {
                emit(c, Push);
                emit(c, Push | 1);
                uint err = equal_values(c, c.type);
                if (err) return err;
            }
            emit(c, op == Eq ? 0x1a9f17e0 : 0x1a9f07e0);
            emit(c, Push);
            c.type = Bool;
            return c.error;
        }
        LITERAL const char *method = arithmetic_method(op);
        if (precedence(op) == 3) method = "<";
        if (!method) return 18;
        uint slot = function_slot(c.b, Token{}, MethodScope + record_id(c.type), false, method);
        if (slot == table_size(c.b) || !c.b.object[slot]) return 18;
        uint fn = c.b.object[slot]-1;
        // a > b and a <= b use b < a. Evaluate both operands before swapping.
        bool swap = op == '>' || op == Le;
        pop_value(c, swap ? 0 : 1);
        pop_value(c, swap ? 1 : 0);
        emit_call(c, fn);
        if (op == Le || op == Ge) emit(c, 0x52000000); // eor w0, w0, #1
        c.type = c.b.functions[fn].result;
    } else if ((op == '+' || op == '-') && sequence_index(c.type) && pointer_type(pending.target)) {
        // voidptr counts bytes.
        uint shift = 0;
        if (pending.target != Opaque && !pointer_element(c.b, pending.target, shift)) return 18;
        if (!c.unsafe_depth) return 21;
        pop_value(c, 1);
        pop_value(c, 0);
        emit(c, (op == '+' ? 0x8b010000 : 0xcb010000) | (shift << 10)); // add or sub x0, x0, x1, lsl #shift
        c.type = pending.target;
    } else if (op == '-' && pending.target != Opaque && pending.target == c.type &&
               element_distance(c)) {
        if (!c.unsafe_depth) return 21;
    } else if (op != Contains && op != NotContains && (pointer_type(pending.target) || pointer_type(c.type) ||
               (channel_type(c.type) && c.type == pending.target))) {
        uint sign = c.b.tokens[c.i-2].kind;
        if (c.type == Int && (sign == Eq || sign == Ne) && word(c.b, c.i-1, "0")) c.type = Nil;
        bool sentinel = (handler_type(pending.target) && c.type == SignalError) ||
                        (pending.target == SignalError && handler_type(c.type));
        if ((op != Eq && op != Ne) || (!sentinel && !assignable(c.b, pending.target, c.type) &&
            !(pending.target == Nil && pointer_type(c.type)) &&
            !((pending.target == Opaque && pointer_type(c.type)) ||
              (c.type == Opaque && pointer_type(pending.target))))) return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        if (record_ref(c.type) && pending.target == c.type) {
            uint type = c.type - (Reference - Record), slot = function_slot(c.b, Token{}, MethodScope + record_id(type), false, "==");
            bool method = slot != table_size(c.b) && c.b.object[slot];
            if (!method && compares_addresses(c, 3)) emit(c, 0xeb01001f); // cmp x0, x1
            else {
                uint err = equal_records(c, type, 3);
                if (err) return err;
            }
        } else emit(c, 0xeb01001f); // cmp x0, x1
        emit(c, op == Eq ? 0x1a9f17e0 : 0x1a9f07e0);
        c.type = Bool;
    } else if (op == InRange || op == NotInRange) {
        // The value, the start and the end are on the stack.
        if (!sequence_index(c.type) && c.type != Rune) return 18;
        pop_value(c, 2);
        pop_value(c, 1);
        pop_value(c, 0);
        bool uns = underlying_integer(pending.target) == U64, not_in = op == NotInRange;
        emit(c, 0xeb01001f); // cmp x0, x1
        emit(c, uns ? 0xfa422002 : 0xfa42a000); // ccmp x0, x2, #C, hs or x0, x2, #0, ge
        emit(c, (uns ? 0x1a9f27e0 : 0x1a9fa7e0) ^ (uint(not_in) << 12)); // cset w0, lo or lt, or the opposite
        c.type = Bool;
    } else if (op == Contains || op == NotContains) {
        uint needle = pending.target;
        if (!map_type(c.type) && !array_type(c.type)) return 18;
        uint member = map_type(c.type) ? map_key(c.b, c.type) : element_type(c.type);
        bool convert = sequence_index(needle) && sequence_index(member) &&
                       underlying_integer(needle) != underlying_integer(member);
        if (!convert && underlying_integer(needle) != underlying_integer(member) &&
            !(member == Opaque && pointer_type(needle))) return 18;
        pop_value(c, 1);
        pop_value(c, 0);
        if (convert) store_width(c, member);
        if (map_type(c.type)) {
            find_key(c, needle);
            emit(c, 0xf100003f); // cmp x1, #0
            emit(c, 0x1a9f07e0); // cset w0, ne
        } else if (needle == Str) search_strings(c, false);
        else if (signed_type(needle) || unsigned_type(needle) || enum_type(needle) || needle == Bool || needle == Rune) {
            // Scan from the last element.
            emit(c, 0xf9400022); // ldr x2, [x1]
            emit(c, 0x91002021); // add x1, x1, #8
            emit(c, 0xb4000102); // cbz x2, missing
            emit(c, 0xd1000442); // sub x2, x2, #1
            emit(c, indexed_load(c.type, 3, 1, 2));
            emit(c, 0xeb03001f); // cmp x0, x3
            emit(c, 0x54000040); // b.eq found
            emit(c, 0x17fffffb); // b loop
            emit(c, 0x52800020);
            emit(c, Branch | 2);
            emit(c, 0x52800000);
        } else {
            uint err = find_value(c, member == Opaque ? member : needle);
            if (err) return err;
        }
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
        return integer_binary(c, pending);
    }
    emit(c, Push);
    return c.error;
}

// The revision follows the NUL-terminated root outside all lexed spans.
// Use the same raw byte writer as embedded files, including for an empty hash.
GPU uint revision_literal(Input b, LOCAL Token &value) {
    uint p = b.files[b.state->file_count];
    while (b.src[p]) p++;
    uint start = ++p;
    if (b.src[start] == '?') return NeedRevision;
    while (b.src[p]) p++;
    value = Token{start, p+1, EmbedLit};
    return 0;
}

GPU uint compiler_literal(Input b, uint first, uint last, LOCAL Token &value) {
    if (listed_word(b, first+1, "VCURRENTHASH VHASH")) return revision_literal(b, value);
    if (!listed_word(b, first+1, "VEXEROOT VROOT")) return 15; // pseudo_text() writes the others
    // A single '@' denotes the verbatim root. Keep the span of any suffix.
    value = b.tokens[last].kind == StringLit ? b.tokens[last] : b.tokens[first];
    value.kind = '@';
    return 0;
}

// A file has no opening quote. Use its first padding byte as the closing
// delimiter so the literal writer can handle empty and unaligned text.
GPU Token embedded_literal(Input b, uint file) {
    return Token{b.files[file], b.files[file+1]-3, EmbedLit};
}

// Fallible guards and or blocks store the implicit err under a token that
// cannot name a local. Respect intervening declarations of the same name.
GPU_NOINLINE int expression_local(LOCAL Builder &c, Token name) {
    Input b = c.b;
    bool implicit_err = token_word(b, name, "err");
    for (uint j = c.locals; j; j--) {
        uint id = c.names[j-1];
        if (id & View) continue;
        bool hidden = implicit_err && c.types[j-1] == ErrorValue &&
                      (word(b, id, "or") || b.tokens[id].kind == Declare);
        if (hidden || local_name(b, name, id)) return int(j-1);
    }
    return -1;
}

// Name the runtime local or the constant text of a simple interpolation. Return
// an error without emitting code for anything that needs expression().
GPU_NOINLINE uint string_interpolation(LOCAL Builder &c, LOCAL uint &p, LOCAL Token &value,
                                LOCAL uint &next, LOCAL uint &end, LOCAL uint &slot_id) {
    Input b = c.b;
    uint mod = file_module(b, c.file);
    if (b.src[++p] != '{') return 15;
    if (b.src[++p] == '@') {
        uint start = ++p;
        while (letter(b.src[p]) || digit(b.src[p])) p++;
        if (b.src[p] != '}' || !token_word(b, Token{start, p, Name}, "VCURRENTHASH")) return 15;
        return revision_literal(b, value);
    }
    if (!letter(b.src[p])) return 15;
    uint first = p;
    while (letter(b.src[p]) || digit(b.src[p])) p++;
    Token name = {first, p, Name};
    // Resolve locals before constants so a shadowed name uses its runtime value.
    int local_id = expression_local(c, name);
    if (local_id >= 0) {
        slot_id = local_id;
        return b.src[p] == '}' ? 0 : 15;
    }
    bool qualified = b.src[p] == '.';
    if (qualified) {
        Function caller = b.functions[c.function_id];
        if (caller.specialization && same_name(b, name, caller.name+2)) {
            uint property = ++p;
            while (letter(b.src[p]) || digit(b.src[p])) p++;
            if (p-property != 4 || b.src[p] != '}' || b.src[property] != 'n' ||
                b.src[property+1] != 'a' || b.src[property+2] != 'm' || b.src[property+3] != 'e') return 15;
            if (!caller.reloc_start) return 15; // an inferred argument has no spelling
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
    if (value.kind == '$') {
        uint file = embedded_file(b, f.body);
        if (file == b.state->file_count) return 15;
        value = embedded_literal(b, file);
        return 0;
    }
    if (value.kind == '@') return compiler_literal(b, f.body, f.end-1, value);
    next = f.body+2;
    end = f.end;
    // The text of a constant with its own interpolations is not in the source.
    for (uint j = value.start; j < b.tokens[end-1].end; j++) {
        if (b.src[j] == '$' && b.src[j+1] == '{') return 15;
        j += b.src[j] == '\\';
    }
    return 0;
}

// Encode a code point as UTF-8 with the first byte in the low bits. Invalid ones give five bytes.
GPU_NOINLINE uint utf8_bytes(uint code, LOCAL uint &count) {
    if (code < 0x80) { count = 1; return code; }
    if (code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff)) { count = 5; return 0; }
    count = code < 0x800 ? 2 : code < 0x10000 ? 3 : 4;
    uint bytes = 0;
    for (uint j = count-1; j; j--) {
        bytes = (bytes << 8) | 0x80 | (code & 63);
        code >>= 6;
    }
    return (bytes << 8) | (0xf00u >> count & 0xf0) | code;
}

// Decode the escape whose backslash is at p into at most four bytes, the first one in the low bits,
// and leave p on its last byte. An invalid escape counts as five bytes.
GPU_NOINLINE uint string_escape(Input b, LOCAL uint &p, uint end, LOCAL uint &count) {
    count = 5;
    if (++p >= end) return 0;
    uint ch = b.src[p];
    uint digits = ch == 'x' ? 2 : ch == 'u' ? 4 : ch == 'U' ? 8 : 0;
    if (digits) {
        uint code = 0;
        if (p+digits >= end) return 0;
        for (; digits; digits--) {
            uint digit = hex_digit(b.src[++p]);
            if (digit > 15 || code >> 28) return 0;
            code = code * 16 + digit;
        }
        if (ch != 'x') return utf8_bytes(code, count);
        count = 1;
        return code;
    }
    if (ch == '\n' || (ch == '\r' && p+1 < end && b.src[p+1] == '\n')) {
        p += ch == '\r';
        while (p+1 < end && (b.src[p+1] == ' ' || b.src[p+1] == '\t' || (ch == '\n' && b.src[p+1] == '\r'))) p++;
        count = 0;
        return 0;
    }
    count = 1;
    if (p+2 < end && (ch & ~7u) == '0' && (b.src[p+1] & ~7u) == '0' && (b.src[p+2] & ~7u) == '0') {
        uint code = (ch & 7) << 6 | (b.src[p+1] & 7) << 3 | (b.src[p+2] & 7);
        p += 2;
        if (code > 255) count = 5;
        return code;
    }
    switch (ch) {
        case '0': return 0;
        case 'a': return 7;
        case 'b': return 8;
        case 't': return 9;
        case 'n': return 10;
        case 'v': return 11;
        case 'f': return 12;
        case 'r': return 13;
        case '\\': case '\'': case '"': case '$': return ch;
    }
    // These keep their backslash.
    count = digit(ch) || ch == 'e' || ch == '`' || ch == '@' || ch == '?' || ch == '{' || ch == '}' ? 2 : 5;
    return ch << 8 | '\\';
}

// A rune literal holds one Unicode scalar, escaped or not, or the escapes of its UTF-8 bytes.
GPU_NOINLINE uint rune_literal(Input b, Token token) {
    uint p = token.start+1, end = token.end-1, bytes = 0, size = 0, count = 1;
    bool escaped = b.src[p] == '\\';
    for (; p < end; p++) {
        uint ch = b.src[p];
        if (escaped) {
            if (ch != '\\') return ~0u;
            ch = string_escape(b, p, end, count);
            if (count == 2 && (ch & 255) == '\\') {
                ch >>= 8;
                if (digit(ch)) ch -= '0';
                if (ch == 'e') ch = 27;
                count = 1;
            }
        } else if (ch == '\n') return ~0u;
        if (!count || size+count > 4) return ~0u;
        bytes |= ch << (8*size);
        size += count;
    }
    if (size == 1) return escaped || bytes < 128 ? bytes : ~0u;
    if (!size) return ~0u;
    uint value = bytes & (127u >> size);
    for (uint j = 1; j < size; j++) value = (value << 6) | ((bytes >> (8*j)) & 63);
    return utf8_bytes(value, count) == bytes && count == size ? value : ~0u;
}

GPU void literal_byte(LOCAL Builder &c, uint ch, LOCAL uint &data, LOCAL uint &shift) {
    data |= ch << shift;
    shift += 8;
    if (shift == 32) { emit(c, data); data = shift = 0; }
}

// Decode escapes only in the source literal. Paths may contain '$' or backslashes.
GPU uint begin_string(LOCAL Builder &c, Token part, LOCAL bool &raw,
                      LOCAL uint &data, LOCAL uint &shift) {
    if (part.kind == EmbedLit) {
        raw = true;
        return part.start;
    }
    if (part.kind == '@') {
        uint root = c.b.files[c.b.state->file_count];
        while (!c.error && c.b.src[root]) literal_byte(c, c.b.src[root++], data, shift);
        if (part.end == part.start+1) return part.start;
    }
    raw = c.b.src[part.start] == 'r';
    return part.start+1+uint(raw);
}

GPU_NOINLINE void join_strings(LOCAL Builder &c, uint count);

// Close a run of static text and fill in its length. Discard the instructions for an
// empty run between adjacent dynamic parts, but keep a standalone empty string.
GPU bool finish_literal(LOCAL Builder &c, uint branch, uint data, uint shift, bool required) {
    if (c.error) return false;
    if (!required && !shift && c.pc == branch+2) {
        c.pc = branch-1;
        return false;
    }
    uint size = 4*(c.pc - branch - 2) + shift/8;
    emit(c, data);
    if (c.error) return false;
    c.b.code[branch] |= c.pc - branch;
    c.b.code[branch+1] = size;
    return true;
}

GPU uint begin_literal(LOCAL Builder &c) {
    emit(c, Text);
    emit(c, Branch);
    emit(c, 0);
    return c.pc-2;
}

GPU_NOINLINE void error_property(LOCAL Builder &c, bool message);
GPU_NOINLINE bool ascii_case(LOCAL Builder &c, Token name, bool loaded = false);
GPU_NOINLINE void error_text(LOCAL Builder &c);
GPU_NOINLINE void make_array(LOCAL Builder &c, uint count, uint shift = 3);

GPU_NOINLINE bool sequence_length(LOCAL Builder &c, uint type) {
    if (type == Str) string_size(c, 0, 0);
    else if (array_type(type)) emit(c, 0xf9400000);
    else if (map_type(type) || map_pointer(type)) emit(c, 0xf9400400);
    else return false;
    return true;
}

// Whether the elements of an array are adjacent values like those of a C array.
GPU_NOINLINE bool plain_elements(uint type) {
    uint elem = underlying_integer(element_type(type));
    return element_shift(type) < 3 || is_wide(elem) || elem == Opaque || elem == OpaqueSlot;
}

// Replace the array on the expression stack with the address or the size of its elements. An
// array without elements has no address. Structs and strings are behind pointers here, so their
// address only has an identity: it can be compared.
GPU_NOINLINE bool array_header_field(LOCAL Builder &c, bool compared) {
    bool data = word(c.b, c.i+1, "data");
    if ((!data && !word(c.b, c.i+1, "element_size")) || !array_type(c.type) || fixed_length(c.type)) return false;
    uint next = c.b.tokens[c.i+2].kind;
    if (next == '(' || (!plain_elements(c.type) && (!data || (!compared && next != Eq && next != Ne)))) return false;
    pop_value(c, 0);
    if (data) {
        emit(c, 0xf9400001); // ldr x1, [x0]
        emit(c, 0x91002000); // add x0, x0, #8
        emit(c, 0xf100003f); // cmp x1, #0
        emit(c, 0x9a9f1000); // csel x0, x0, xzr, ne
        c.type = Opaque;
    } else {
        emit(c, 0xd2800000 | (32u << element_shift(c.type))); // mov x0, #size
        c.type = Int;
    }
    emit(c, Push);
    c.i += 2;
    return true;
}

// Replace the array on the expression stack with its first or last element.
// The elements follow the length, which takes eight bytes.
GPU_NOINLINE void array_end(LOCAL Builder &c, bool last) {
    uint shift = element_shift(c.type);
    pop_value(c, 0);
    emit(c, 0xf9400001); // ldr x1, [x0]
    emit(c, 0xb5000041); // cbnz x1, not_empty
    emit(c, 0xd4200020); // brk #1
    if (last) emit(c, 0x8b010000 | (shift << 10)); // add x0, x0, x1, lsl #shift
    load_element(c, c.type, last ? 8 - (1u << shift) : 8);
    c.type = element_type(c.type);
    read_box(c, c.type);
    emit(c, Push);
}

GPU_NOINLINE void reverse_array(LOCAL Builder &c);
GPU_NOINLINE void store_edit(LOCAL Builder &c, uint type, bool add, bool remove, bool many, bool sized = false);

// An alias can define its own str() method, and a rune converts to its character.
GPU_NOINLINE bool plain_integer(uint type) {
    return type != Rune && !integer_alias(type) && (signed_type(type) || unsigned_type(type));
}

// Write digits backwards. A 64-bit integer needs at most 20 characters
// including its sign. Unsigned division also handles the magnitude of min_i64.
GPU_NOINLINE void decimal_string(LOCAL Builder &c, bool negative_allowed) {
    emit(c, Push);
    emit(c, 0x52800320); // mov w0, #25
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    if (negative_allowed) {
        emit(c, 0xaa0103e5); // mov x5, x1
        emit(c, 0xf100003f); // cmp x1, #0
        emit(c, 0xda815421); // cneg x1, x1, mi
    }
    emit(c, 0x91006000); // add x0, x0, #24
    emit(c, 0xaa0003e6); // mov x6, x0
    emit(c, 0x3900001f); // strb wzr, [x0]
    emit(c, 0xd2800142); // mov x2, #10
    emit(c, 0x9ac20823); // digit: udiv x3, x1, x2
    emit(c, 0x9b028464); // msub x4, x3, x2, x1
    emit(c, 0x1100c084); // add w4, w4, #48
    emit(c, 0x381ffc04); // strb w4, [x0, #-1]!
    emit(c, 0xaa0303e1); // mov x1, x3
    emit(c, 0xb5ffff61); // cbnz x1, digit
    if (negative_allowed) {
        emit(c, 0xb6f80065); // tbz x5, #63, done
        emit(c, 0x528005a4); // mov w4, #'-'
        emit(c, 0x381ffc04); // strb w4, [x0, #-1]!
    }
    emit(c, 0x4b0000c6); // sub w6, w6, w0
    emit(c, 0xb81fc006); // stur w6, [x0, #-4]
}

GPU_NOINLINE void join_string_array(LOCAL Builder &c);

GPU_NOINLINE void bytes_text(LOCAL Builder &c, bool hex);

GPU_NOINLINE void encode_runes(LOCAL Builder &c);

GPU_NOINLINE void bool_text(LOCAL Builder &c) {
    emit(c, 0x340000e0); // cbz w0, false
    short_text(c, 4, 0x65757274); // true
    emit(c, Branch | 6);
    short_text(c, 5, 0x736c6166, 0x65); // false
}

// Write the text of an '@' name that depends on its place in the source, or load the text of a path
// from the host. Returns Accepted after emitting code for a name that compiler_literal() leaves.
GPU_NOINLINE uint pseudo_text(LOCAL Builder &c) {
    Input b = c.b;
    uint name = c.i+1;
    if (listed_word(b, name, "VCURRENTHASH VHASH VEXEROOT VROOT") || !compiler_string_end(b, c.i)) return 0;
    c.type = Str;
    if (listed_word(b, name, "FILE DIR VMODROOT")) {
        uint file = embedded_file(b, c.i);
        if (file == b.state->file_count) {
            // Only layout may publish a request to the host.
            b.functions[c.function_id].pos = c.i;
            return NeedEmbed;
        }
        emit_call(c, b.code[b.files[file]*8]);
        return Accepted;
    }
    Function f = b.functions[c.function_id];
    bool owned = f.kind == Method || f.kind == StaticMethod;
    bool method = word(b, name, "METHOD"), owner = word(b, name, "STRUCT");
    uint branch = begin_literal(c), data = 0, shift = 0, place = 0;
    LITERAL const char *text = word(b, name, "OS") ? "macos" : word(b, name, "PLATFORM") ? "arm64" :
                               word(b, name, "BACKEND") ? "metal" : word(b, name, "MOD") ? "main" : "";
    if (*text == 'm' && text[2] == 'i' && file_module(b, c.file)) return 15;
    while (*text) literal_byte(c, *text++, data, shift);
    if (method || owner || word(b, name, "FN")) {
        if (f.kind != Plain && !owned) return 15;
        if (owned && f.specialization) return 15;
        Token type = b.tokens[owned ? f.name - 2 : f.name], title = b.tokens[f.name];
        if (owned && (method || owner))
            for (uint p = type.start; p < type.end; p++) literal_byte(c, b.src[p], data, shift);
        if (owned && method) literal_byte(c, '.', data, shift);
        if (!owner) for (uint p = title.start; p < title.end; p++) literal_byte(c, b.src[p], data, shift);
    }
    uint at = b.tokens[c.i].start, p = b.files[c.file];
    if (word(b, name, "LINE")) {
        place = 1;
        for (; p < at; p++) place += b.src[p] == '\n';
    } else if (word(b, name, "COLUMN"))
        for (; at+1 > p && b.src[at] != '\n'; at--) place++;
    uint scale = 1;
    while (place/scale >= 10) scale *= 10;
    for (; place && scale; scale /= 10) literal_byte(c, '0' + place/scale%10, data, shift);
    finish_literal(c, branch, data, shift, true);
    return Accepted;
}

GPU_NOINLINE void cast_name(LOCAL Builder &c, Token name);
LITERAL uint EnumText[] = {
    0x28c11003, // Lnext: ldp w3, w4, [x0], #8
    0x6b01007f, // cmp w3, w1
    0x540000e0, // b.eq Lfound
    0x8b040000, // add x0, x0, x4
    0x91001000, // add x0, x0, #4
    0x927ef400, // and x0, x0, #~3
    0x71000442, // subs w2, w2, #1
    0x54ffff21, // b.ne Lnext
    0x14000003, // b Lunknown
    0xf84107fe, // Lfound: ldr x30, [sp], #16
    0xd65f03c0, // ret
    // Lunknown
};

LITERAL uint FlagText[] = {
    0x910010c7, // add x7, x6, #4
    0xaa0703e8, // mov x8, x7
    0xb8404404, // ldr w4, [x0], #4
    0x38401403, // Lprefix: ldrb w3, [x0], #1
    0x38001503, // strb w3, [x8], #1
    0x71000484, // subs w4, w4, #1
    0x54ffffa1, // b.ne Lprefix
    0x52800009, // mov w9, #0
    0x91001000, // Lnext: add x0, x0, #4
    0x927ef400, // and x0, x0, #~3
    0x34000282, // cbz w2, Lend
    0x51000442, // sub w2, w2, #1
    0x28c11003, // ldp w3, w4, [x0], #8
    0x6a01007f, // tst w3, w1
    0x540001c0, // b.eq Lskip
    0x340000a9, // cbz w9, Lfirst
    0x528f840a, // mov w10, #0x7c20
    0x7800250a, // strh w10, [x8], #2
    0x5280040a, // mov w10, #0x20
    0x3800150a, // strb w10, [x8], #1
    0x52800029, // Lfirst: mov w9, #1
    0x528005ca, // mov w10, #0x2e
    0x3800150a, // strb w10, [x8], #1
    0x3840140a, // Lname: ldrb w10, [x0], #1
    0x3800150a, // strb w10, [x8], #1
    0x71000484, // subs w4, w4, #1
    0x54ffffa1, // b.ne Lname
    0x17ffffed, // b Lnext
    0x8b040000, // Lskip: add x0, x0, x4
    0x17ffffeb, // b Lnext
    0x52800faa, // Lend: mov w10, #0x7d
    0x7800150a, // strh w10, [x8], #1
    0xcb070108, // sub x8, x8, x7
    0xb81fc0e8, // stur w8, [x7, #-4]
    0xaa0703e0, // mov x0, x7
};

GPU_NOINLINE void data_text(LOCAL Builder &c, Token name) {
    uint data = 0, shift = 0;
    emit(c, name.end - name.start);
    for (uint p = name.start; p < name.end; p++) literal_byte(c, c.b.src[p], data, shift);
    emit(c, data); // with at least one zero byte
}

// Return the text of the enum value in x1. The table of the declaration is between the first
// two words and the code. Like V, give the number of a value without a name.
GPU_NOINLINE void enum_text(LOCAL Builder &c, Function f) {
    uint count = f.end - f.body, table = f.base + EnumHeader;
    c.pc = table + 2*count;
    if (c.pc + 64 > c.limit) { c.error = 11; return; }
    c.b.code[f.base] = Literal;
    c.b.code[f.base+1] = Branch | (2*count + 1);
    emit(c, 0xf81f0ffe); // str x30, [sp, #-16]!
    if (f.attributes) {
        uint size = 16;
        for (uint j = 0; j < count; j++) {
            Token name = c.b.tokens[c.b.code[table + 2*j]];
            size += name.end - name.start + 4;
        }
        Token name = c.b.tokens[f.name];
        emit(c, Push | 1);
        load_u32(c, size + name.end - name.start);
        library_call(c, CallMalloc);
        emit(c, Pop | 1);
        emit(c, 0xaa0003e6); // mov x6, x0
    }
    emit(c, Literal);
    uint data = c.pc;
    emit(c, Branch);
    if (f.attributes) {
        Token name = c.b.tokens[f.name];
        uint word = 0, shift = 0;
        emit(c, name.end - name.start + 1);
        for (uint p = name.start; p < name.end; p++) literal_byte(c, c.b.src[p], word, shift);
        literal_byte(c, '{', word, shift);
        emit(c, word);
    }
    for (uint j = 0; j < count; j++) {
        emit(c, c.b.code[table + 2*j + 1]);
        data_text(c, c.b.tokens[c.b.code[table + 2*j]]);
    }
    if (c.error) return;
    c.b.code[data] |= c.pc - data;
    load_u32(c, count, 2);
    if (f.attributes) emit_block(c, FlagText, sizeof(FlagText) / sizeof(uint));
    else {
        emit_block(c, EnumText, sizeof(EnumText) / sizeof(uint));
        emit(c, 0xaa0103e0); // mov x0, x1
        decimal_string(c, true);
    }
    emit(c, 0xf84107fe); // ldr x30, [sp], #16
    emit(c, 0xd65f03c0); // ret
}

// A format of an interpolation, as builtin/format.v expects it.
enum { FormatLeft = 1u << 8, FormatZero = 1u << 9, FormatPlus = 1u << 10, FormatPrecise = 1u << 11,
       FormatUnsigned = 1u << 12, FormatSingle = 1u << 13 };

// Read the format between the ':' at c.i and the '}' at end. The low half holds the letter,
// the flags and the width, and the precision is returned separately.
GPU_NOINLINE uint read_format(LOCAL Builder &c, uint end, LOCAL uint &format, LOCAL uint &precision) {
    uint p = c.b.tokens[c.i].end, stop = c.b.tokens[end].start, width = 0;
    for (; p < stop; p++) {
        uint ch = c.b.src[p], flag = ch == '-' ? FormatLeft : ch == '0' ? FormatZero : ch == '+' ? FormatPlus : 0u;
        if (!flag || (format & flag)) break;
        format |= flag;
    }
    for (; p < stop && digit(c.b.src[p]); p++) {
        width = width*10 + c.b.src[p] - '0';
        if (width > 9999) return 15;
    }
    if (p < stop && c.b.src[p] == '.') {
        uint first = ++p;
        for (; p < stop && digit(c.b.src[p]); p++) {
            precision = precision*10 + c.b.src[p] - '0';
            if (precision > 999) return 15;
        }
        if (p == first) return 15;
        format |= FormatPrecise;
    }
    if (p < stop && letter(c.b.src[p])) format |= c.b.src[p++];
    format |= width << 16;
    return p == stop && stop > c.b.tokens[c.i].end ? c.error : 15;
}

GPU_NOINLINE uint library_function(LOCAL Builder &c, LITERAL const char *prefix, Token name);

// Call a function of builtin/format.v with the value in x0 and the format.
GPU_NOINLINE uint format_value(LOCAL Builder &c, LITERAL const char *name, uint format, uint precision) {
    uint id = library_function(c, name, Token{});
    if (c.error) return c.error;
    if (id == c.b.state->capacity) return 9;
    load_u32(c, format, 1);
    if (precision) emit(c, 0xf2c00001 | (precision << 5)); // movk x1, #precision, lsl #32
    emit_call(c, id);
    return c.error;
}

// The declaration that can have methods for a type.
GPU uint method_owner(uint type) {
    return enum_type(type) ? type - EnumBase : type >= Record && type < Reference ? type - Record :
           integer_alias(type) ? type & 65535 : string_alias(type) ? type - StringAliasBase : ~0u;
}

// The program's str() method for a type, or the function capacity.
GPU_NOINLINE uint text_method(LOCAL Builder &c, uint type) {
    uint owner = type == ChanState ? ~0u : method_owner(type), none = c.b.state->capacity;
    if (owner == ~0u) return none;
    uint slot = function_slot(c.b, Token{}, MethodScope + owner, false, "str");
    if (slot == table_size(c.b) || !c.b.object[slot]) return none;
    uint id = c.b.object[slot]-1;
    Function f = c.b.functions[id];
    return f.argc != 1 || f.result != Str || error_kind(f) || f.specialization || f.second || f.mut_args ? none : id;
}

// Whether smart_cast() may have another type for a value.
GPU bool castable(LOCAL Builder &c) {
    return sum_type(c.type) || c.type == ErrorValue || optional_payload(c.b.functions, c.type);
}

// Replace the value in x0 of a type without parts, or with its own str() method, with its text.
GPU_NOINLINE uint simple_text(LOCAL Builder &c, uint type, uint format, uint precision) {
    uint letter = format & 255, width = format >> 16, method = text_method(c, type);
    bool custom = method < c.b.state->capacity, base = false;
    if (!custom) type = underlying_integer(string_alias(type) ? uint(Str) : type);
    if (custom) {
        emit_call(c, method);
        type = Str;
    } else if (float_type(type)) {
        bool precise = (format & FormatPrecise) != 0, scientific = letter == 'e' || letter == 'E';
        if (letter && !scientific && letter != 'f' && letter != 'g' && letter != 'G') return 18;
        if (letter && !scientific && !precise && (letter == 'f' || format >> 8)) return 18;
        if ((format & FormatPlus) && !width && !precise && !scientific) return 18;
        if (type == F32) {
            // Only the shortest text depends on the size of the type.
            if (precise || scientific) {
                float_operand(c, F32, F64, 0);
                emit(c, 0x9e660000); // fmov x0, d0
            } else format |= FormatSingle;
        }
        return format_value(c, "format_float", format, precision);
    } else if (type != Rune && (signed_type(type) || unsigned_type(type))) {
        bool uns = unsigned_type(type);
        base = letter == 'x' || letter == 'X' || letter == 'o' || letter == 'b';
        if (!letter && (format & FormatPrecise)) format &= FormatPlus; // V ignores it and the width
        if ((format & FormatPrecise) || (letter && !base && letter != 'c' && letter != (uns ? 'u' : 'd'))) return 18;
        if (letter == 'c') {
            if (format & (FormatZero | FormatPlus)) return 18;
            c.type = Rune;
            encode_runes(c);
            type = Str;
            letter = 0;
        } else if (!format) {
            decimal_string(c, signed_type(type));
            return c.error;
        } else if (base && (format & FormatPlus)) return 18;
        else return format_value(c, "format_integer", format | (uns ? uint(FormatUnsigned) : 0u), 0);
    } else if (type == ErrorValue) error_text(c);
    else if (type == Bool) bool_text(c);
    else if (type == Rune) {
        c.type = Rune;
        encode_runes(c);
    } else if (enum_type(type) && type != ChanState) {
        emit(c, 0xaa0003e1); // mov x1, x0
        emit_call(c, type - EnumBase);
    } else if (letter == 'p' && format == 'p' && (pointer_type(type) || record_ref(type))) {
        return format_value(c, "format_integer", 'x' | FormatUnsigned, 0);
    } else if (type == Opaque && !format) {
        return format_value(c, "format_integer", 'x' | FormatUnsigned, 0);
    } else if (type != Str) return 15;
    if ((letter && (letter != 's' || type == Rune)) || (format & (FormatPlus | FormatPrecise))) return 18;
    if ((format & FormatZero) && !(format & FormatLeft)) {
        if (type != Str || custom) return 18;
        width = 0; // as V ignores it
    }
    return width ? format_value(c, "format_text", format & ~(255u | FormatZero), 0) : c.error;
}

// The token of the module name that V puts in front of the types of a file, or zero.
GPU_NOINLINE uint type_module(Input b, uint file) {
    if (!file_module(b, file)) return 0;
    uint i = b.files[file];
    while (b.tokens[i].kind && !word(b, i, "module")) i++;
    return b.tokens[i].kind ? i+1 : 0;
}

GPU void function_address(LOCAL Builder &c, uint fn);

// The description of a type for parts_text() in builtin/parts.v, and the text functions in it.
struct PartWriter { uint branch, data, shift, count, functions[16]; };

GPU void write_part(LOCAL Builder &c, LOCAL PartWriter &w, uint ch) { literal_byte(c, ch, w.data, w.shift); }

GPU_NOINLINE void write_name(LOCAL Builder &c, LOCAL PartWriter &w, uint name, uint mod, uint stop) {
    while (mod || name) {
        Token part = c.b.tokens[mod ? mod : name];
        for (uint p = part.start; p < part.end; p++) write_part(c, w, c.b.src[p]);
        if (!mod) break;
        write_part(c, w, '.');
        mod = 0;
    }
    write_part(c, w, stop);
}

// Whether V generates the text of a type from those of its parts.
GPU_NOINLINE bool composite_type(LOCAL Builder &c, uint type) {
    return (array_type(type) && element_type(type) && !named_bytes(type)) || map_type(type) || sum_value(type) ||
           optional_payload(c.b.functions, type) || record_ref(type) ||
           (type >= Record && type < Reference && text_method(c, type) == c.b.state->capacity);
}

// Write a type without parts in a struct or option, where V leaves the quotes of a rune or named
// string out, or in a sum type, an array or a map. All but the latter show the name of an alias.
enum PartPlace { InField, InSum, InList };
GPU void write_alias(LOCAL Builder &c, LOCAL PartWriter &w, uint id) {
    write_part(c, w, 'N');
    write_name(c, w, c.b.functions[id].name, type_module(c.b, c.b.functions[id].file), '(');
}

GPU_NOINLINE uint write_scalar(LOCAL Builder &c, LOCAL PartWriter &w, uint type, uint place) {
    uint method = text_method(c, type);
    bool custom = method < c.b.state->capacity, text = string_alias(type);
    if (custom || (enum_type(type) && type != ChanState)) {
        if (!custom) method = type - EnumBase;
        uint i = 0;
        while (i < w.count && w.functions[i] != method) i++;
        if (i == 16) return 11;
        if (i == w.count) w.functions[w.count++] = method;
        write_part(c, w, 'C');
        write_part(c, w, '0' + i);
        return c.error;
    }
    if (text ? place == InField : integer_alias(type) && place != InList) write_alias(c, w, type & 65535);
    uint plain = underlying_integer(type);
    uint kind = text && place == InField ? 't' : text || type == Str ? 's' : type == Bool ? 'b' :
                type == Rune ? (place == InField ? 'c' : 'r') : type == F64 ? 'f' : type == F32 ? 'g' :
                signed_type(plain) ? 'd' : unsigned_type(plain) ? 'u' : 0;
    if (!kind) return 18;
    write_part(c, w, kind);
    return c.error;
}

// One nesting level of a type. j counts the finished parts and i is the token of the next field.
// V shows no name of an alias for the value of a map or the target of an element.
struct PartFrame { uint type, i, j; bool element, unnamed; };

// Write the name of the next field of a struct and return its type.
GPU_NOINLINE uint write_field(LOCAL Builder &c, LOCAL PartWriter &w, LOCAL PartFrame &f) {
    Function decl = c.b.functions[record_origin(c.b, f.type - Record)];
    if (!f.j) f.i = decl.body;
    if (f.j == decl.argc) return Void;
    field_section(c.b, f.i, false);
    uint name = f.i;
    bool embedded = !f.j && (decl.attributes & EmbedsRecord);
    if (!embedded) f.i++;
    uint start = f.i, type = record_field_type(c.b, decl, f.i);
    // The name of an alias of an array or a map is a part of its text, but not of its type here.
    if ((array_type(type) || map_type(type)) && c.b.tokens[start].kind == Name && !word(c.b, start, "map")) {
        c.error = 18;
        return Void;
    }
    if (embedded) name = f.i-1;
    f.i = after_field(c.b, field_default(c.b, f.i, type));
    write_name(c, w, name, 0, ':');
    return type;
}

GPU_NOINLINE uint write_type(LOCAL Builder &c, LOCAL PartWriter &w, uint type) {
    PartFrame frames[12];
    uint depth = 0;
    frames[0] = PartFrame{type, 0, 0, false, false};
    while (!c.error) {
        LOCAL PartFrame &f = frames[depth];
        uint next = Void, payload = optional_payload(c.b.functions, f.type);
        bool record = f.type >= Record && f.type < Reference, list = false;
        if (payload || record_ref(f.type)) {
            if (!f.j) {
                next = payload ? payload : Record + record_id(f.type);
                // V leaves out the '&' of an element with its own str() method, and of an alias alone.
                bool alias = !payload && c.b.functions[record_id(f.type)].kind == RecordAlias;
                if (payload || (f.element ? composite_type(c, next) : depth || !alias))
                    write_part(c, w, !payload ? '&' : boxed_optional(f.type) ? 'B' : 'O');
            }
        } else if (record) {
            Function decl = c.b.functions[record_origin(c.b, f.type - Record)];
            if (!f.j) {
                if (decl.kind != StructDecl || decl.reloc_start || (decl.attributes & EmbedsError)) return 18;
                if (c.b.functions[f.type - Record].kind == RecordAlias && !f.unnamed)
                    write_alias(c, w, f.type - Record);
                write_part(c, w, 'R');
                write_name(c, w, decl.name, type_module(c.b, decl.file), '{');
            }
            next = write_field(c, w, f);
            if (!next) write_part(c, w, '}');
        } else if (sum_value(f.type)) {
            Function sum = c.b.functions[sum_id(f.type)];
            if (!f.j) {
                write_part(c, w, 'S');
                write_name(c, w, sum.name, type_module(c.b, sum.file), '(');
            }
            if (f.j < sum.argc) next = c.b.code[sum.base + f.j];
            else write_part(c, w, ')');
        } else if (map_type(f.type)) {
            if (!f.j) write_part(c, w, 'M');
            list = true;
            next = !f.j ? map_key(c.b, f.type) : f.j == 1 ? map_value(c.b, f.type) : uint(Void);
        } else if (!f.j) {
            uint shift = element_shift(f.type);
            list = true;
            next = element_type(f.type);
            write_part(c, w, shift < 3 ? 'P' : 'A');
            if (shift < 3) write_part(c, w, '0' + shift + (signed_type(next) ? 4 : 0));
        }
        if (c.error) return c.error;
        f.j++;
        if (!next) {
            if (!depth) return 0;
            depth--;
        } else if (composite_type(c, next)) {
            bool unnamed = map_type(f.type) || (f.element && record_ref(f.type));
            if (++depth == 12) return 18;
            frames[depth] = PartFrame{next, 0, 0, list, unnamed};
        } else {
            uint err = write_scalar(c, w, next, list ? InList : sum_value(f.type) ? InSum : InField);
            if (err) return err;
        }
    }
    return c.error;
}

struct EqualWriter { PartWriter parts; uint count, types[64]; };

// Write the kind of a type in a definition for parts_equal() in builtin/equal.v. Types with
// parts are added to the list of definitions.
GPU_NOINLINE uint write_operand(LOCAL Builder &c, LOCAL EqualWriter &w, uint type) {
    bool record = type >= Record && type < Reference, parts = map_type(type) || optional_payload(c.b.functions, type);
    if (!parts && (type == Str || string_alias(type))) write_part(c, w.parts, 's');
    else if (!parts && float_type(type)) write_part(c, w.parts, type == F64 ? 'f' : 'g');
    else if (!parts && (signed_type(type) || unsigned_type(type) || type == Bool || type == Rune || enum_type(type) ||
                        pointer_type(type))) write_part(c, w.parts, 'w');
    else {
        uint i = 0, slot = table_size(c.b);
        if (record || sum_value(type))
            slot = function_slot(c.b, Token{}, MethodScope + (record ? record_id(type) : sum_id(type)), false, "==");
        if (slot < table_size(c.b) && c.b.object[slot]) {
            uint method = c.b.object[slot]-1;
            while (i < w.parts.count && w.parts.functions[i] != method) i++;
            if (i == 16) return 11;
            if (i == w.parts.count) w.parts.functions[w.parts.count++] = method;
            write_part(c, w.parts, 'C');
        } else {
            Function f = c.b.functions[record ? record_origin(c.b, type - Record) : 0];
            if (record ? f.kind != StructDecl || (f.attributes & EmbedsError) != 0 :
                !parts && !sum_value(type) && !(array_type(type) && element_type(type))) return 18;
            while (i < w.count && w.types[i] != type) i++;
            if (i == 64) return 11;
            if (i == w.count) w.types[w.count++] = type;
            write_part(c, w.parts, '@');
        }
        write_part(c, w.parts, '0' + i);
    }
    return c.error;
}

GPU_NOINLINE uint write_definition(LOCAL Builder &c, LOCAL EqualWriter &w, uint type) {
    uint payload = optional_payload(c.b.functions, type), err = 0;
    if (payload) {
        write_part(c, w.parts, boxed_optional(type) ? 'B' : 'O');
        err = write_operand(c, w, payload);
    } else if (type >= Record && type < Reference) {
        Function decl = c.b.functions[record_origin(c.b, type - Record)];
        uint i = decl.body;
        write_part(c, w.parts, 'R');
        for (uint j = 0; j < decl.argc && !err; j++) {
            field_section(c.b, i, false);
            if (j || !(decl.attributes & EmbedsRecord)) i++;
            uint field = record_field_type(c.b, decl, i);
            i = after_field(c.b, field_default(c.b, i, field));
            err = write_operand(c, w, field);
        }
    } else if (sum_value(type)) {
        Function sum = c.b.functions[sum_id(type)];
        write_part(c, w.parts, 'S');
        for (uint j = 0; j < sum.argc && !err; j++) err = write_operand(c, w, c.b.code[sum.base + j]);
    } else if (map_type(type)) {
        write_part(c, w.parts, 'M');
        err = write_operand(c, w, map_key(c.b, type));
        if (!err) err = write_operand(c, w, map_value(c.b, type));
    } else {
        uint shift = element_shift(type);
        write_part(c, w.parts, shift < 3 ? '0' + shift : 'A');
        err = write_operand(c, w, element_type(type));
    }
    write_part(c, w.parts, ';');
    return err ? err : c.error;
}

// Compare the values x0 and x1 of a type with parts at run time and set Z if they are equal.
GPU_NOINLINE uint equal_parts(LOCAL Builder &c, uint type) {
    uint id = library_function(c, "parts_equal", Token{});
    if (c.error) return 0;
    if (id == c.b.state->capacity) return 9;
    EqualWriter w;
    w.parts = PartWriter{};
    w.types[0] = type;
    w.count = 1;
    emit(c, Push);
    emit(c, Push | 1);
    w.parts.branch = begin_literal(c);
    for (uint i = 0; i < w.count; i++) {
        uint err = write_definition(c, w, w.types[i]);
        if (err) return err;
    }
    finish_literal(c, w.parts.branch, w.parts.data, w.parts.shift, true);
    emit(c, Push);
    for (uint i = 0; i < w.parts.count; i++) {
        function_address(c, w.parts.functions[i]);
        emit(c, Push);
    }
    make_array(c, w.parts.count);
    emit(c, 0xaa0003e3); // mov x3, x0
    emit(c, 0xf94003e2); // ldr x2, [sp]
    emit(c, 0x910043e1); // add x1, sp, #16
    emit(c, 0x910083e0); // add x0, sp, #32
    emit_call(c, id);
    emit(c, 0x9100c3ff); // add sp, sp, #48
    emit(c, 0x7100041f); // cmp w0, #1
    return 0;
}

// Replace the value in x0 with the text that V generates from its parts.
GPU_NOINLINE uint composite_text(LOCAL Builder &c, uint type) {
    uint id = library_function(c, "parts_text", Token{});
    if (c.error) return c.error;
    if (id == c.b.state->capacity) return 9;
    PartWriter w = {};
    emit(c, Push);
    w.branch = begin_literal(c);
    uint err = write_type(c, w, type);
    if (err) return err;
    finish_literal(c, w.branch, w.data, w.shift, true);
    emit(c, Push);
    for (uint i = 0; i < w.count; i++) {
        function_address(c, w.functions[i]);
        emit(c, Push);
    }
    make_array(c, w.count);
    emit(c, 0xaa0003e2); // mov x2, x0
    emit(c, 0xf94003e1); // ldr x1, [sp]
    emit(c, 0x910043e0); // add x0, sp, #16
    emit_call(c, id);
    emit(c, 0x910083ff); // add sp, sp, #32
    return c.error;
}

// Replace the interpolated value in x0 with its text.
GPU_NOINLINE uint text_value(LOCAL Builder &c, uint type, uint format, uint precision) {
    if (!composite_type(c, type) || (format & 255) == 'p') return simple_text(c, type, format, precision);
    uint letter = format & 255;
    if ((letter && letter != 's') || (format & (FormatPlus | FormatPrecise | FormatZero))) return 18;
    // V leaves out the '&' of a reference with a format.
    if (format && record_ref(type)) type = Record + record_id(type);
    uint err = type >= Record && type < Reference && text_method(c, type) < c.b.state->capacity ?
               simple_text(c, type, 0, 0) : composite_text(c, type);
    return err || !(format >> 16) ? err : format_value(c, "format_text", format & ~255u, 0);
}

// Replace the value in x0 with its text, where the format has the width, and maybe the precision, in
// variables: '-(width)' or '(width).(precision)f'. The ':' is at c.i.
GPU_NOINLINE uint variable_format(LOCAL Builder &c, uint end) {
    GLOBAL Token *t = c.b.tokens;
    uint type = underlying_integer(string_alias(c.type) ? uint(Str) : c.type), i = c.i+1, format = 0;
    bool left = t[i].kind == '-', custom = text_method(c, c.type) != c.b.state->capacity;
    if (left) i++;
    if (t[i+1].kind != Name || t[i+2].kind != ')') return 15;
    int width = lookup(c, i+1), precision = -1;
    i += 3;
    if (width < 0 || c.types[width] != Int) return 18;
    if (t[i].kind == '.') {
        // V ignores the width if there is no letter.
        if (t[i+1].kind != '(' || t[i+2].kind != Name || t[i+3].kind != ')' || !token_word(c.b, t[i+4], "f")) return 15;
        precision = lookup(c, i+2);
        if (type != F64 || precision < 0 || c.types[precision] != Int) return 18;
        format = 'f' | FormatPrecise;
        i += 5;
    }
    if (i != end || type == F32) return 15;
    bool number = !custom && type != Rune && (type == F64 || signed_type(type) || unsigned_type(type));
    if (!number) {
        uint err = text_value(c, c.type);
        if (err) return err;
    } else if (unsigned_type(type)) format = FormatUnsigned;
    uint id = library_function(c, "variable_width", Token{});
    if (c.error) return c.error;
    if (id == c.b.state->capacity) return 9;
    emit(c, Push);
    load_u32(c, format, 0);
    load_local(c, width, 1);
    if (left) emit(c, 0xcb0103e1); // neg x1, x1
    if (precision >= 0) load_local(c, precision, 2);
    else emit(c, 0xd2800002); // mov x2, #0
    emit_call(c, id);
    emit(c, 0xaa0003e1); // mov x1, x0
    emit(c, Pop);
    id = library_function(c, !number ? "format_text" : type == F64 ? "format_float" : "format_integer", Token{});
    if (c.error) return c.error;
    if (id == c.b.state->capacity) return 9;
    emit_call(c, id);
    c.i = end;
    return c.error;
}

// Push the text of the value on the stack. A format may be in front of the '}'.
GPU_NOINLINE uint interpolated_value(LOCAL Builder &c) {
    uint format = 0, precision = 0;
    pop_value(c, 0);
    if (c.b.tokens[c.i].kind == ':') {
        uint end = c.i;
        while (c.b.tokens[end].kind != '}') if (!c.b.tokens[end++].kind) return 15;
        if (c.b.tokens[c.i+1 + uint(c.b.tokens[c.i+1].kind == '-')].kind == '(') {
            uint err = variable_format(c, end);
            emit(c, Push);
            return err;
        }
        uint err = read_format(c, end, format, precision);
        if (err) return err;
        c.i = end;
    }
    uint err = text_value(c, c.type, format, precision);
    emit(c, Push);
    return err;
}

// The str() method of a scalar value whose type does not declare one.
GPU_NOINLINE bool generated_text(LOCAL Builder &c) {
    uint type = c.type;
    if ((type != Bool && !float_type(type) && !integer_alias(type) && !string_alias(type) &&
         (!enum_type(type) || type == ChanState) &&
         (!composite_type(c, type) || optional_payload(c.b.functions, type))) || !word(c.b, c.i+1, "str") ||
        c.b.tokens[c.i+3].kind != ')' || text_method(c, type) != c.b.state->capacity) return false;
    pop_value(c, 0);
    uint err = text_value(c, type);
    if (err) c.error = err;
    emit(c, Push);
    c.type = Str;
    c.i += 4;
    return true;
}

// The object pass recognizes Text and its branch and skips the data when resolving BLs.
// Stop with the tokens of an interpolation that needs expression() in group, and the
// number of strings on the stack in pieces. Continue after its text with resumed set.
GPU_NOINLINE uint string_pieces(LOCAL Builder &c, Token s, bool interpolate, uint end,
                                LOCAL uint &pieces, LOCAL uint &group, uint resumed = 0) {
    uint branch = begin_literal(c);
    uint data = 0, shift = 0, resume = 0;
    uint inner_next = 0, inner_end = 0;
    Token part = s;
    bool raw = false;
    uint p = resumed ? resumed : begin_string(c, part, raw, data, shift);
    while (!c.error) {
        if (p == part.end-1) {
            // Pack each literal into the same payload, including the remaining
            // parts of a constant referenced by a braced interpolation.
            if (!resume) {
                if (c.i+2 >= end) break;
                c.i += 2;
                s = part = c.b.tokens[c.i];
                p = begin_string(c, part, raw, data, shift);
            } else if (inner_next < inner_end) {
                part = c.b.tokens[inner_next];
                inner_next += 2;
                p = begin_string(c, part, raw, data, shift);
            } else {
                p = resume;
                part = s;
                raw = false; // only ordinary strings interpolate
                resume = 0;
            }
            continue;
        }
        uint ch = c.b.src[p], count = 1;
        if (!ch && part.kind != EmbedLit) return 15;
        if (!raw && ch == '\\') {
            ch = string_escape(c.b, p, part.end-1, count);
            if (count > 4) return 15;
        } else if (!raw && ch == '$' && c.b.src[p+1] == '{') {
            if (!interpolate || resume) return 15;
            uint slot = ~0u, brace = p+1;
            uint err = string_interpolation(c, p, part, inner_next, inner_end, slot);
            if (err && c.b.src[brace] != '{') return err;
            if (err || slot != ~0u) {
                if (finish_literal(c, branch, data, shift, false)) {
                    emit(c, Push);
                    pieces++;
                }
                if (err) {
                    group = interpolation_group(c.b, c.file, brace);
                    return group ? c.error : 15;
                }
                load_local(c, slot, 0);
                c.type = c.types[slot];
                if (castable(c)) cast_name(c, Token{brace+1, p, Name});
                err = text_value(c, c.type);
                if (err) return err;
                emit(c, Push);
                pieces++;
                branch = begin_literal(c);
                data = shift = 0;
                p++;
                continue;
            }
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
        for (; count; count--, ch >>= 8) {
            literal_byte(c, ch & 255, data, shift);
        }
        p++;
    }
    if (finish_literal(c, branch, data, shift, !pieces) && pieces) {
        emit(c, Push);
        pieces++;
    }
    if (pieces == 1) pop_value(c, 0);
    else if (pieces) join_strings(c, pieces);
    return c.error;
}

GPU uint string_literal(LOCAL Builder &c, Token s, bool interpolate = true, uint end = 0) {
    uint pieces = 0, group = 0;
    uint err = string_pieces(c, s, interpolate, end, pieces, group);
    return group ? 15 : err;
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
    if (message) short_text(c, 0);
    else emit(c, 0x52800000);
}

GPU_NOINLINE void error_property(LOCAL Builder &c, bool message) {
    // An IError field initialized with none has no method table.
    emit(c, 0xb5000000 | ((message ? 6 : 3) << 5)); // cbnz x0, present
    default_error_property(c, message);
    emit(c, Branch | 5);
    emit(c, message ? 0xf9400801 : 0xf9400c01); // method or null
    emit(c, message ? 0xf9400000 : 0xf9400400); // receiver or value
    emit(c, 0xb4000041); // cbz x1, done
    emit(c, 0xd63f0020); // blr x1
}

// Turn the error in x0 into the text of IError.str(): the message, followed by
// '; code: N' for a positive code. A field initialized with none gives 'none'.
GPU_NOINLINE void error_text(LOCAL Builder &c) {
    emit(c, 0xb50000e0); // cbnz x0, present
    short_text(c, 4, 0x656e6f6e); // none
    uint none = c.pc;
    emit(c, Branch);
    emit(c, Push);
    error_property(c, false);
    emit(c, 0xf100001f); // cmp x0, #0
    uint coded = c.pc;
    emit(c, 0x5400000c); // b.gt coded
    emit(c, Pop);
    error_property(c, true);
    uint plain = c.pc;
    emit(c, Branch);
    if (c.error) return;
    c.b.code[coded] |= (c.pc - coded) << 5;
    decimal_string(c, false);
    emit(c, Pop | 1);
    emit(c, Push); // digits
    emit(c, 0xaa0103e0); // mov x0, x1
    error_property(c, true);
    emit(c, Push);
    short_text(c, 8, 0x6f63203b, 0x203a6564); // "; code: "
    emit(c, Push);
    copy_string(c);
    emit(c, Pop | 1);
    emit(c, Push);
    emit(c, Push | 1);
    copy_string(c);
    if (c.error) return;
    c.b.code[none] |= c.pc - none;
    c.b.code[plain] |= c.pc - plain;
}

// Load the number that an interface value has for a struct type. Zero is the type of error().
GPU void type_id(LOCAL Builder &c, uint type, uint reg) {
    uint id = record_origin(c.b, record_id(type)) + 1;
    emit(c, 0x52800000 | ((id & 65535) << 5) | reg);
    emit(c, 0x72a00000 | ((id >> 16) << 5) | reg);
}

// The struct embeds Error or has both methods of IError.
GPU_NOINLINE bool error_struct(Input b, uint type) {
    if (type < Record || type >= ArrayUnit) return false;
    uint owner = record_id(type);
    if (b.functions[owner].attributes & EmbedsError) return true;
    for (uint j = 0; j < 2; j++) {
        uint slot = function_slot(b, Token{}, MethodScope + owner, false, j ? "code" : "msg");
        if (slot == table_size(b) || !b.object[slot]) return false;
    }
    return true;
}

// An IError holds two values, two optional method addresses, its type and the struct. For an
// overridden property the value is its receiver. Defer the call until read.
GPU_NOINLINE uint box_error(LOCAL Builder &c) {
    if (!error_struct(c.b, c.type)) return 18;
    uint owner = record_id(c.type);
    emit(c, Push); // receiver
    emit(c, 0x52800600); // mov w0, #48
    library_call(c, CallMalloc);
    emit(c, Pop | 2);
    emit(c, 0xaa0003e1); // mov x1, x0
    type_id(c, c.type, 3);
    emit(c, 0xa9020823); // stp x3, x2, [x1, #32]
    for (uint j = 0; j < 2; j++) {
        uint slot = function_slot(c.b, Token{}, MethodScope + owner, false, j ? "code" : "msg");
        if (slot == table_size(c.b)) return 11;
        if (c.b.object[slot]) {
            uint fn = c.b.object[slot]-1;
            Function f = c.b.functions[fn];
            if (f.argc != 1 || f.result != (j ? Int : Str) || error_kind(f) ||
                f.specialization || f.second || f.mut_args || f.attributes) return 18;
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

// Call the function value in x16. The low bit marks the block of a closure, which
// starts with the code address. Its body finds the block in x17.
GPU_NOINLINE void call_value(LOCAL Builder &c) {
    emit(c, 0x36000070); // tbz w16, #0, call
    emit(c, 0xd1000611); // sub x17, x16, #1
    emit(c, 0xf9400230); // ldr x16, [x17]
    emit(c, 0xd63f0200); // call: blr x16
}

GPU void call_pointer(LOCAL Builder &c) {
    pop_value(c, 16); // saved below x0..x15 on the expression stack
    call_value(c);
}

// Push the value of a function literal. The body is compiled after this function, when the
// types of the captured names are known. They wait at the end of its instruction range.
GPU_NOINLINE uint function_literal(LOCAL Builder &c, uint fn) {
    GLOBAL Token *t = c.b.tokens;
    GLOBAL Function &f = c.b.functions[fn];
    function_address(c, fn);
    emit(c, Push);
    uint count = 0;
    if (t[f.name].kind == ']') {
        for (uint i = c.i+2;; i += 2) {
            bool writable = word(c.b, i, "mut");
            if (writable) i++;
            int found = lookup(c, i);
            if (found < 0) return 9;
            uint slot = uint(found), type = c.types[slot];
            if (writable && !c.writable[slot]) return 13;
            if (type == Timespec || native_record(type) || pthread_slot(type) || type == ErrorValue) return 18;
            bool reference = slot < 32 && (c.mut_args & ~c.captured & (1u << slot));
            if (reference) emit(c, Load | (slot << 10));
            else {
                load_local(c, slot, 0);
                if (type >= Record && type < Reference) copy_record(c, type);
            }
            emit(c, Push);
            count += 2;
            c.b.code[f.limit - count] = type;
            c.b.code[f.limit - count+1] = uint(reference) | uint(writable) << 1;
            if (t[i+1].kind == ']') break;
        }
        count /= 2;
        emit(c, 0xd2800000 | ((count+1) << 8)); // mov x0, #8*(count+1)
        library_call(c, CallMalloc);
        for (uint j = count+1; j; j--) {
            emit(c, Pop | 1);
            emit(c, 0xf9000001 | ((j-1) << 10));
        }
        emit(c, 0x91000400); // add x0, x0, #1
        emit(c, Push);
    }
    f.pos = 1;
    c.type = CallbackBase + fn;
    c.i = f.end+1;
    return c.error;
}

// Bind the captured names after the parameters of a closure.
GPU_NOINLINE uint bind_captures(LOCAL Builder &c, Function f) {
    uint name = f.name;
    while (c.b.tokens[name].kind != '[') name--;
    for (uint j = 0; c.b.tokens[name].kind != ']'; j++) {
        name++;
        if (word(c.b, name, "mut")) name++;
        uint slot = c.locals, type = c.b.code[f.limit - 2*j-2], flags = c.b.code[f.limit - 2*j-1];
        if (lookup(c, name) >= 0) return 4;
        bool reference = flags & 1;
        emit(c, (reference ? 0xf9400229 : 0x91000229) | ((j+1) << (reference ? 10 : 13))); // ldr x9, [x17, #slot] / add x9, x17, #slot
        emit(c, Store | (slot << 10) | 9);
        c.types[slot] = type;
        c.writable[slot] = (flags & 2) != 0;
        c.names[c.locals++] = name++;
        c.mut_args |= 1u << slot;
        if (!reference) c.captured |= 1u << slot;
    }
    return 0;
}

GPU void local_address(LOCAL Builder &c, uint slot) {
    if (indirect(c, slot)) emit(c, Load | (slot << 10));
    else emit(c, 0x910003a0 | (slot << 13)); // add x0, x29, #offset
}

// Arrays are a count followed by pointers to strings or other arrays.
// Elements are evaluated left to right and consumed from the stack in reverse.
GPU_NOINLINE void make_array(LOCAL Builder &c, uint count, uint shift) {
    uint first = 8u >> shift; // in elements, after the length
    if (count + first > 4096) { c.error = 11; return; }
    emit(c, 0x52800000 | ((8 + (((count << shift) + 7) & ~7u)) << 5));
    library_call(c, CallMalloc);
    emit(c, 0x52800001 | (count << 5));
    emit(c, 0xf9000001); // str x1, [x0]
    while (count && !c.error) {
        emit(c, Pop | 1);
        count--;
        emit(c, 0x39000001 | (shift << 30) | ((count + first) << 10)); // str x1, [x0, #offset]
    }
}

// Internal array parameters expose a contiguous native buffer. Ordinary
// arrays keep eight-byte slots, so pack the elements only at this boundary.
// The snapshot holds len and element_size followed by the payload.
GPU_NOINLINE uint pack_array(LOCAL Builder &c) {
    if (!array_type(c.type) || fixed_length(c.type)) return 10;
    uint elem = underlying_integer(element_type(c.type));
    if (!signed_type(elem) && !unsigned_type(elem) && elem != Bool) return 10;
    uint shift = integer_shift(elem);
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
    emit(c, indexed_load(c.type, 4, 1, 2));
    emit(c, indexed_store(shift, 4, 3, 2));
    emit(c, 0x17fffffc); // b loop
    emit(c, Push);
    c.type = RawArray;
    return c.error;
}

GPU_NOINLINE void load_u32(LOCAL Builder &c, uint value, uint reg) {
    emit(c, 0x52800000 | ((value & 65535) << 5) | reg);
    if (value >> 16) emit(c, 0x72a00000 | ((value >> 16) << 5) | reg);
}

// Branches stay within each sequence. Callers account for library relocations.
// Reserve the complete block before copying it from device constant memory.
GPU_NOINLINE void emit_block(LOCAL Builder &c, LITERAL const uint *code, uint count) {
    if (count > c.limit - c.pc) {
        c.error = 11;
        return;
    }
    for (uint i = 0; i < count; i++) c.b.code[c.pc+i] = code[i];
    c.pc += count;
}

// The difference of x0 and x1 in byte order is in w0, as with strcmp.
LITERAL uint CompareStrings[] = {
    0xb85fc002, // ldur w2, [x0, #-4]
    0xb85fc023, // ldur w3, [x1, #-4]
    0xcb030044, // sub x4, x2, x3
    0xf81f0fe4, // str x4, [sp, #-16]!
    0x6b03005f, // cmp w2, w3
    0x1a833042, // csel w2, w2, w3, lo
    CallMemcmp,
    0xf84107e4, // ldr x4, [sp], #16
    0x7100001f, // cmp w0, #0
    0x1a800080, // csel w0, w4, w0, eq
};

GPU_NOINLINE void compare_strings(LOCAL Builder &c) {
    c.reloc_count++; // CallMemcmp in CompareStrings
    emit_block(c, CompareStrings, sizeof(CompareStrings) / sizeof(uint));
}

LITERAL uint PieceSizes[] = {
    0xd28000a0, // mov x0, #5
    0x8b2163e1, // add x1, sp, x1
    0xf85f0c22, // Lsize: ldr x2, [x1, #-16]!
    0xb85fc043, // ldur w3, [x2, #-4]
    0x8b030000, // add x0, x0, x3
    0xeb2163ff, // cmp sp, x1
    0x54ffff81, // b.ne Lsize
};

LITERAL uint CopyPieces[] = {
    0x91001000, // add x0, x0, #4
    0xaa0003e3, // mov x3, x0
    0x8b2163e1, // add x1, sp, x1
    0xaa0103e5, // mov x5, x1
    0xf85f0c22, // Lpiece: ldr x2, [x1, #-16]!
    0xb85fc047, // ldur w7, [x2, #-4]
    0x340000a7, // cbz w7, Lnext
    0x38401444, // Lbyte: ldrb w4, [x2], #1
    0x38001464, // strb w4, [x3], #1
    0x710004e7, // subs w7, w7, #1
    0x54ffffa1, // b.ne Lbyte
    0xeb2163ff, // Lnext: cmp sp, x1
    0x54ffff01, // b.ne Lpiece
    0x3900007f, // strb wzr, [x3]
    0x4b000063, // sub w3, w3, w0
    0xb81fc003, // stur w3, [x0, #-4]
    0x910000bf, // mov sp, x5
};

// Walk the saved pointers in source order, first to size one allocation
// and then to copy the bytes. The instruction count is independent of the
// number of fragments. Restore sp without disturbing outer expressions.
GPU_NOINLINE void join_strings(LOCAL Builder &c, uint count) {
    load_u32(c, count * 16, 1);
    emit_block(c, PieceSizes, sizeof(PieceSizes) / sizeof(uint));
    library_call(c, CallMalloc);
    load_u32(c, count * 16, 1);
    emit_block(c, CopyPieces, sizeof(CopyPieces) / sizeof(uint));
}

// The separator and []string receiver stay on the stack across malloc.
LITERAL uint JoinArrayText[] = {
    0xf9400be1, // ldr x1, [sp, #16]
    0xf8408422, // ldr x2, [x1], #8
    0xd28000a0, // mov x0, #5
    0xb4000142, // cbz x2, Lalloc
    0xf94003e3, // ldr x3, [sp]
    0xb85fc064, // ldur w4, [x3, #-4]
    0xd1000445, // sub x5, x2, #1
    0x9b050080, // madd x0, x4, x5, x0
    0xf8408423, // Lsize: ldr x3, [x1], #8
    0xb85fc064, // ldur w4, [x3, #-4]
    0x8b040000, // add x0, x0, x4
    0xf1000442, // subs x2, x2, #1
    0x54ffff81, // b.ne Lsize
    // Lalloc
    CallMalloc,
    0xf84107e4, // ldr x4, [sp], #16
    0xf84107e1, // ldr x1, [sp], #16
    0xf8408422, // ldr x2, [x1], #8
    0x91001000, // add x0, x0, #4
    0xaa0003e3, // mov x3, x0
    0xb4000242, // cbz x2, Ldone
    0xf8408425, // Litem: ldr x5, [x1], #8
    0xb85fc0a7, // ldur w7, [x5, #-4]
    0x340000a7, // cbz w7, Lnext
    0x384014a6, // Lcopy: ldrb w6, [x5], #1
    0x38001466, // strb w6, [x3], #1
    0x710004e7, // subs w7, w7, #1
    0x54ffffa1, // b.ne Lcopy
    0xf1000442, // Lnext: subs x2, x2, #1
    0x54000120, // b.eq Ldone
    0xaa0403e5, // mov x5, x4
    0xb85fc087, // ldur w7, [x4, #-4]
    0x34fffea7, // cbz w7, Litem
    0x384014a6, // Lsep: ldrb w6, [x5], #1
    0x38001466, // strb w6, [x3], #1
    0x710004e7, // subs w7, w7, #1
    0x54ffffa1, // b.ne Lsep
    0x17fffff0, // b Litem
    0x3900007f, // Ldone: strb wzr, [x3]
    0x4b000063, // sub w3, w3, w0
    0xb81fc003, // stur w3, [x0, #-4]
};

GPU_NOINLINE void join_string_array(LOCAL Builder &c) {
    c.reloc_count++; // CallMalloc in JoinArrayText
    emit_block(c, JoinArrayText, sizeof(JoinArrayText) / sizeof(uint));
}

// Both passes scan the same input and separator on the operand stack.
// First count the table bytes (x4, including length) and the bytes of the parts
// (x5). After one allocation, x0 holds the table and x5 its trailing storage.
// The unused half of the input slot holds the largest part count (x11), where
// values below one mean no limit. x4 / 8 is the number of the current part.
LITERAL uint SplitString[] = {
    0xd2800000, // mov x0, #0
    0xd2800085, // mov x5, #4
    0xa9412fe1, // Lscan: ldp x1, x11, [sp, #16]
    0xb85fc02d, // ldur w13, [x1, #-4]
    0x8b0d002d, // add x13, x1, x13
    0xf94003e2, // ldr x2, [sp]
    0xb85fc04e, // ldur w14, [x2, #-4]
    0xd2800104, // mov x4, #8
    0x340002ee, // cbz w14, Lrune
    0xaa0103e6, // Lfield: mov x6, x1
    0xd343fc8c, // lsr x12, x4, #3
    0xeb0b019f, // cmp x12, x11
    0x54000200, // b.eq Lrest
    0xcb0101a7, // Lnext: sub x7, x13, x1
    0xeb0e00ff, // cmp x7, x14
    0x540001a3, // b.lo Lrest
    0xd2800008, // mov x8, #0
    0x38686847, // Lmatch: ldrb w7, [x2, x8]
    0x38686829, // ldrb w9, [x1, x8]
    0x6b0900ff, // cmp w7, w9
    0x540000c1, // b.ne Ladvance
    0x91000508, // add x8, x8, #1
    0xeb0e011f, // cmp x8, x14
    0x54ffff41, // b.ne Lmatch
    0x8b0e0029, // add x9, x1, x14
    0x14000031, // b Lpart
    0x91000421, // Ladvance: add x1, x1, #1
    0x17fffff2, // b Lnext

    // The last part takes the remaining input.
    0xaa0d03e1, // Lrest: mov x1, x13
    0xd2800009, // mov x9, #0
    0x1400002c, // b Lpart

    // Empty delimiter: consume one UTF-8 scalar, or one byte on malformed input.
    0xaa0103e6, // Lrune: mov x6, x1
    0xeb0d003f, // cmp x1, x13
    0x54000780, // b.eq Ldone
    0xd343fc8c, // lsr x12, x4, #3
    0xeb0b019f, // cmp x12, x11
    0x54ffff00, // b.eq Lrest
    0x38401427, // ldrb w7, [x1], #1
    0x510308e8, // sub w8, w7, #0xc2
    0x7100cd1f, // cmp w8, #0x33
    0x54000422, // b.hs Lsingle
    0x39400028, // ldrb w8, [x1]
    0x710380ff, // cmp w7, #0xe0
    0x540002a3, // b.lo Ltwo
    0x54000061, // b.ne LnotE0
    0x7102811f, // cmp w8, #0xa0
    0x54000363, // b.lo Lsingle
    0x7103b4ff, // LnotE0: cmp w7, #0xed
    0x54000061, // b.ne LnotED
    0x7102811f, // cmp w8, #0xa0
    0x540002e2, // b.hs Lsingle
    0x7103c0ff, // LnotED: cmp w7, #0xf0
    0x54000143, // b.lo Lthree
    0x54000061, // b.ne LnotF0
    0x7102411f, // cmp w8, #0x90
    0x54000243, // b.lo Lsingle
    0x7103d0ff, // LnotF0: cmp w7, #0xf4
    0x54000061, // b.ne Lfour
    0x7102411f, // cmp w8, #0x90
    0x540001c2, // b.hs Lsingle
    0x5280006a, // Lfour: mov w10, #3
    0x14000004, // b Ltrail
    0x5280004a, // Lthree: mov w10, #2
    0x14000002, // b Ltrail
    0x5280002a, // Ltwo: mov w10, #1
    0xaa0103e9, // Ltrail: mov x9, x1
    0x38401528, // Lcheck: ldrb w8, [x9], #1
    0x51020108, // sub w8, w8, #128
    0x7101011f, // cmp w8, #64
    0x54000082, // b.hs Lsingle
    0x7100054a, // subs w10, w10, #1
    0x54ffff61, // b.ne Lcheck
    0xaa0903e1, // mov x1, x9
    0xaa0103e9, // Lsingle: mov x9, x1

    // [x6, x1) is a field. x9 points past the delimiter, or is zero at the end.
    0xcb06002a, // Lpart: sub x10, x1, x6
    0xb4000160, // cbz x0, Lcount
    0xf8246805, // str x5, [x0, x4]
    0xb81fc0aa, // stur w10, [x5, #-4]
    0xb40000ea, // cbz x10, Lterm
    0xd2800008, // mov x8, #0
    0x386868c7, // Lcopy: ldrb w7, [x6, x8]
    0x382868a7, // strb w7, [x5, x8]
    0x91000508, // add x8, x8, #1
    0xeb0a011f, // cmp x8, x10
    0x54ffff83, // b.lo Lcopy
    0x382a68bf, // Lterm: strb wzr, [x5, x10]
    0x91002084, // Lcount: add x4, x4, #8
    0x8b0a00a5, // add x5, x5, x10
    0x910014a5, // add x5, x5, #5
    0xaa0903e1, // mov x1, x9
    0xb4000061, // cbz x1, Ldone
    0x35fff5ce, // cbnz w14, Lfield
    0x17ffffc3, // b Lrune

    // Preserve the pointer table size in the unused half of the separator slot.
    0xb5000140, // Ldone: cbnz x0, Lreturn
    0xf90007e4, // str x4, [sp, #8]
    0x8b050080, // add x0, x4, x5
    CallMalloc,
    0xb5000040, // cbnz x0, Lallocated
    0xd4200020, // brk #1
    0xf94007e4, // Lallocated: ldr x4, [sp, #8]
    0x8b040005, // add x5, x0, x4
    0x910010a5, // add x5, x5, #4
    0x17ffff9c, // b Lscan
    0xd1002084, // Lreturn: sub x4, x4, #8
    0xd343fc84, // lsr x4, x4, #3
    0xf9000004, // str x4, [x0]
    0x910083ff, // add sp, sp, #32
};

// Count lines in x2 (table bytes including length), then copy them into
// trailing storage in one allocation.
LITERAL uint SplitLines[] = {
    0xf94003e1, // ldr x1, [sp]
    0xb85fc025, // ldur w5, [x1, #-4]
    0x8b050025, // add x5, x1, x5
    0xd2800102, // mov x2, #8
    0xeb05003f, // Lline: cmp x1, x5
    0x540001a2, // b.hs Lalloc
    0x91002042, // add x2, x2, #8
    0xeb05003f, // Lscan: cmp x1, x5
    0x54000142, // b.hs Lalloc
    0x38401423, // ldrb w3, [x1], #1
    0x7100287f, // cmp w3, #10
    0x54ffff20, // b.eq Lline
    0x7100347f, // cmp w3, #13
    0x54ffff41, // b.ne Lscan
    0x39400023, // ldrb w3, [x1]
    0x7100287f, // cmp w3, #10
    0x9a811421, // cinc x1, x1, eq
    0x17fffff3, // b Lline
    0xf94003e0, // Lalloc: ldr x0, [sp]
    0xb85fc000, // ldur w0, [x0, #-4]
    0xd343fc43, // lsr x3, x2, #3
    0x8b030863, // add x3, x3, x3, lsl #2
    0x8b020000, // add x0, x0, x2
    0x8b030000, // add x0, x0, x3
    0xf90007e2, // str x2, [sp, #8]
    CallMalloc,
    0xb5000040, // cbnz x0, Lready
    0xd4200020, // brk #1
    0xa8c10be1, // Lready: ldp x1, x2, [sp], #16
    0xb85fc026, // ldur w6, [x1, #-4]
    0x8b060026, // add x6, x1, x6
    0x8b020003, // add x3, x0, x2
    0x91001063, // add x3, x3, #4
    0xd343fc44, // lsr x4, x2, #3
    0xd1000484, // sub x4, x4, #1
    0xf9000004, // str x4, [x0]
    0xaa0003e2, // mov x2, x0
    0xeb06003f, // Lstart: cmp x1, x6
    0x54000262, // b.hs Ldone
    0xf8008c43, // str x3, [x2, #8]!
    0xaa0303e5, // mov x5, x3
    0xeb06003f, // Lcopy: cmp x1, x6
    0x54000162, // b.hs Lend
    0x38401424, // ldrb w4, [x1], #1
    0x7100289f, // cmp w4, #10
    0x54000100, // b.eq Lend
    0x7100349f, // cmp w4, #13
    0x54000060, // b.eq Lcr
    0x38001464, // strb w4, [x3], #1
    0x17fffff8, // b Lcopy
    0x39400024, // Lcr: ldrb w4, [x1]
    0x7100289f, // cmp w4, #10
    0x9a811421, // cinc x1, x1, eq
    0x4b050064, // Lend: sub w4, w3, w5
    0xb81fc0a4, // stur w4, [x5, #-4]
    0x3800547f, // strb wzr, [x3], #5
    0x17ffffed, // b Lstart
    // Ldone
};

// Search x0 for x1. Keep the start in x2 (zero on a miss), the suffix in x3 (the
// original string on a miss) and the size of x1 in w5. For last matches, w8 keeps
// the scan going one byte past the start, including overlapping occurrences.
LITERAL uint FindSubstring[] = {
    0xd2800002, // mov x2, #0
    0xaa0003e3, // mov x3, x0
    0xb85fc025, // ldur w5, [x1, #-4]
    0x340002a5, // cbz w5, Ldone
    0xb85fc009, // ldur w9, [x0, #-4]
    0xeb050129, // subs x9, x9, x5
    0x54000243, // b.lo Ldone
    0x8b090009, // add x9, x0, x9
    0xaa0003e4, // mov x4, x0
    0xeb09009f, // Lnext: cmp x4, x9
    0x540001c8, // b.hi Ldone
    0xd2800007, // mov x7, #0
    0x38676826, // Ltail: ldrb w6, [x1, x7]
    0x3867688a, // ldrb w10, [x4, x7]
    0x910004e7, // add x7, x7, #1
    0x6b0a00df, // cmp w6, w10
    0x540000c1, // b.ne Lmiss
    0xeb0500ff, // cmp x7, x5
    0x54ffff41, // b.ne Ltail
    0xaa0403e2, // mov x2, x4
    0x8b050083, // add x3, x4, x5
    0x34000068, // cbz w8, Ldone
    0x91000484, // Lmiss: add x4, x4, #1
    0x17fffff2, // b Lnext
    // Ldone
};

// Replace each non-overlapping match, scanning left to right. The stack holds
// the replacement, the needle and the input. The first pass (x0 = 0) measures
// the result, the second one writes it. An empty needle matches nothing.
LITERAL uint ReplaceString[] = {
    0xd2800000, // mov x0, #0
    0xf94013e1, // Lpass: ldr x1, [sp, #32]
    0xb85fc029, // ldur w9, [x1, #-4]
    0x8b090029, // add x9, x1, x9
    0xf9400be2, // ldr x2, [sp, #16]
    0xb85fc04a, // ldur w10, [x2, #-4]
    0xf94003e3, // ldr x3, [sp]
    0xb85fc06b, // ldur w11, [x3, #-4]
    0xd2800005, // mov x5, #0
    0xeb09003f, // Lnext: cmp x1, x9
    0x540003c2, // b.hs Ldone
    0x3400030a, // cbz w10, Lbyte
    0xcb01012c, // sub x12, x9, x1
    0xeb0a019f, // cmp x12, x10
    0x540002a3, // b.lo Lbyte
    0xd2800007, // mov x7, #0
    0x38676846, // Lmatch: ldrb w6, [x2, x7]
    0x38676828, // ldrb w8, [x1, x7]
    0x6b0800df, // cmp w6, w8
    0x54000201, // b.ne Lbyte
    0x910004e7, // add x7, x7, #1
    0xeb0a00ff, // cmp x7, x10
    0x54ffff41, // b.ne Lmatch
    0x8b0a0021, // add x1, x1, x10
    0xd2800007, // mov x7, #0
    0xb4000100, // cbz x0, Lwritten
    0xeb0b00ff, // Lwith: cmp x7, x11
    0x540000c2, // b.hs Lwritten
    0x38676868, // ldrb w8, [x3, x7]
    0x8b0700ac, // add x12, x5, x7
    0x382c6808, // strb w8, [x0, x12]
    0x910004e7, // add x7, x7, #1
    0x17fffffa, // b Lwith
    0x8b0b00a5, // Lwritten: add x5, x5, x11
    0x17ffffe7, // b Lnext
    0x38401428, // Lbyte: ldrb w8, [x1], #1
    0xb4000040, // cbz x0, Lcounted
    0x38256808, // strb w8, [x0, x5]
    0x910004a5, // Lcounted: add x5, x5, #1
    0x17ffffe2, // b Lnext
    0xb50000e0, // Ldone: cbnz x0, Lreturn
    0x910014a0, // add x0, x5, #5
    CallMalloc,
    0xb5000040, // cbnz x0, Lallocated
    0xd4200020, // brk #1
    0x91001000, // Lallocated: add x0, x0, #4
    0x17ffffd3, // b Lpass
    0x3825681f, // Lreturn: strb wzr, [x0, x5]
    0xb81fc005, // stur w5, [x0, #-4]
    0x9100c3ff, // add sp, sp, #48
};

// Parse the string in x0 with V's integer conversion rules. x1 holds the
// largest unsigned value of the target width and w2 is set for signed types.
// An optional 0b, 0o or 0x prefix selects the base (x5). Parsing stops at the
// first invalid digit, a misplaced underscore yields zero (w9 is set until the
// first digit) and values outside the target range saturate.
LITERAL uint ParseInteger[] = {
    0xaa0003e3, // mov x3, x0
    0x52800004, // mov w4, #0
    0xd2800145, // mov x5, #10
    0xd2800000, // mov x0, #0
    0x52800029, // mov w9, #1
    0x340000e2, // cbz w2, Lprefix
    0x39400066, // ldrb w6, [x3]
    0x5100acc6, // sub w6, w6, #43
    0x710008df, // cmp w6, #2
    0x1a9f17e4, // cset w4, eq
    0x7a4018c4, // ccmp w6, #0, #4, ne
    0x9a831463, // cinc x3, x3, eq
    0x39400066, // Lprefix: ldrb w6, [x3]
    0x7100c0df, // cmp w6, #48
    0x54000261, // b.ne Lloop
    0x39400466, // ldrb w6, [x3, #1]
    0x34000226, // cbz w6, Lloop
    0x39400867, // ldrb w7, [x3, #2]
    0x340001e7, // cbz w7, Lloop
    0x321b00c6, // orr w6, w6, #32
    0x52800048, // mov w8, #2
    0x710188df, // cmp w6, #98
    0x540000e0, // b.eq Lbase
    0x52800108, // mov w8, #8
    0x7101bcdf, // cmp w6, #111
    0x54000080, // b.eq Lbase
    0x52800208, // mov w8, #16
    0x7101e0df, // cmp w6, #120
    0x540000a1, // b.ne Lloop
    0xaa0803e5, // Lbase: mov x5, x8
    0x91000863, // add x3, x3, #2
    0x71017cff, // cmp w7, #95
    0x9a831463, // cinc x3, x3, eq
    0x38401466, // Lloop: ldrb w6, [x3], #1
    0x340003e6, // cbz w6, Ldone
    0x71017cdf, // cmp w6, #95
    0x54000101, // b.ne Ldigit
    0x350000a9, // cbnz w9, Lzero
    0x39400067, // ldrb w7, [x3]
    0x34000067, // cbz w7, Lzero
    0x71017cff, // cmp w7, #95
    0x54ffff01, // b.ne Lloop
    0xd2800000, // Lzero: mov x0, #0
    0x14000016, // b Ldone
    0x52800009, // Ldigit: mov w9, #0
    0x5100c0c7, // sub w7, w6, #48
    0x710028ff, // cmp w7, #10
    0x540000c3, // b.lo Lhave
    0x321b00c7, // orr w7, w6, #32
    0x510184e7, // sub w7, w7, #97
    0x710018ff, // cmp w7, #6
    0x540001c2, // b.hs Ldone
    0x110028e7, // add w7, w7, #10
    0x6b0500ff, // Lhave: cmp w7, w5
    0x54000162, // b.hs Ldone
    0x9bc57c08, // umulh x8, x0, x5
    0xb5000108, // cbnz x8, Lmax
    0x9b057c08, // mul x8, x0, x5
    0xab070108, // adds x8, x8, x7
    0x540000a2, // b.hs Lmax
    0xeb01011f, // cmp x8, x1
    0x54000068, // b.hi Lmax
    0xaa0803e0, // mov x0, x8
    0x17ffffe2, // b Lloop
    0xaa0103e0, // Lmax: mov x0, x1
    0x340000e2, // Ldone: cbz w2, Lend
    0xd341fc21, // lsr x1, x1, #1
    0x8b040021, // add x1, x1, x4
    0xeb01001f, // cmp x0, x1
    0x9a819000, // csel x0, x0, x1, ls
    0x7100009f, // cmp w4, #0
    0xda800400, // cneg x0, x0, ne
};

// Strip the characters in x1 from the string in x0. Bit 0 of w8 selects the left
// side and bit 1 the right side. Leave the start in x0 and the end in x2. Compare
// whole UTF-8 sequences, so a cutset can contain characters of several bytes.
LITERAL uint TrimString[] = {
    0xb85fc002, // ldur w2, [x0, #-4]
    0x8b020002, // add x2, x0, x2
    0xb85fc02b, // ldur w11, [x1, #-4]
    0x8b0b002b, // add x11, x1, x11
    0xeb02001f, // Lloop: cmp x0, x2
    0x54000662, // b.hs Ldone
    0xaa0003e6, // mov x6, x0
    0x91000407, // add x7, x0, #1
    0x36000188, // tbz w8, #0, Lright
    0x39400003, // ldrb w3, [x0]
    0x7103007f, // cmp w3, #0xc0
    0x54000223, // b.lo Lmatch
    0xeb0200ff, // Lnext: cmp x7, x2
    0x540001e2, // b.hs Lmatch
    0x394000e3, // ldrb w3, [x7]
    0x121a0463, // and w3, w3, #0xc0
    0x7102007f, // cmp w3, #0x80
    0x54000161, // b.ne Lmatch
    0x910004e7, // add x7, x7, #1
    0x17fffff9, // b Lnext
    0xaa0203e7, // Lright: mov x7, x2
    0xaa0203e6, // mov x6, x2
    0x385ffcc3, // Lback: ldrb w3, [x6, #-1]!
    0x121a0463, // and w3, w3, #0xc0
    0x7102007f, // cmp w3, #0x80
    0x54000061, // b.ne Lmatch
    0xeb0000df, // cmp x6, x0
    0x54ffff68, // b.hi Lback
    0xaa0103e5, // Lmatch: mov x5, x1
    0xeb0b00bf, // Lset: cmp x5, x11
    0x540002e2, // b.hs Lmiss
    0x394000a3, // ldrb w3, [x5]
    0x121a0463, // and w3, w3, #0xc0
    0x7102007f, // cmp w3, #0x80
    0x54000220, // b.eq Lskip
    0xaa0503e9, // mov x9, x5
    0xaa0603ea, // mov x10, x6
    0x38401523, // Lbyte: ldrb w3, [x9], #1
    0x38401544, // ldrb w4, [x10], #1
    0x6b04007f, // cmp w3, w4
    0x54000161, // b.ne Lskip
    0xeb07015f, // cmp x10, x7
    0x54ffff63, // b.lo Lbyte
    0x39400123, // ldrb w3, [x9]
    0x121a0463, // and w3, w3, #0xc0
    0x7102007f, // cmp w3, #0x80
    0x540000a0, // b.eq Lskip
    0x7200011f, // tst w8, #1
    0x9a8010e0, // csel x0, x7, x0, ne
    0x9a861042, // csel x2, x2, x6, ne
    0x17ffffd2, // b Lloop
    0x910004a5, // Lskip: add x5, x5, #1
    0x17ffffe9, // b Lset
    0x36000068, // Lmiss: tbz w8, #0, Ldone
    0x121f0108, // and w8, w8, #2
    0x35fff9a8, // cbnz w8, Lloop
    // Ldone
};

// Leave the start without the prefix x1 in x0 and the end in x2.
LITERAL uint TrimPrefix[] = {
    0xb85fc002, // ldur w2, [x0, #-4]
    0x8b020002, // add x2, x0, x2
    0xb85fc023, // ldur w3, [x1, #-4]
    0x340001a3, // cbz w3, Ldone
    0x8b030004, // add x4, x0, x3
    0xeb02009f, // cmp x4, x2
    0x54000148, // b.hi Ldone
    0xd2800005, // mov x5, #0
    0x38656806, // Lloop: ldrb w6, [x0, x5]
    0x38656827, // ldrb w7, [x1, x5]
    0x6b0700df, // cmp w6, w7
    0x540000a1, // b.ne Ldone
    0x910004a5, // add x5, x5, #1
    0xeb0300bf, // cmp x5, x3
    0x54ffff41, // b.ne Lloop
    0xaa0403e0, // mov x0, x4
    // Ldone
};

// Set x2 to the end of the string in x0 without the suffix x1.
LITERAL uint TrimSuffix[] = {
    0xb85fc002, // ldur w2, [x0, #-4]
    0x8b020002, // add x2, x0, x2
    0xb85fc023, // ldur w3, [x1, #-4]
    0x340001a3, // cbz w3, Ldone
    0xcb030044, // sub x4, x2, x3
    0xeb00009f, // cmp x4, x0
    0x54000143, // b.lo Ldone
    0xd2800005, // mov x5, #0
    0x38656886, // Lloop: ldrb w6, [x4, x5]
    0x38656827, // ldrb w7, [x1, x5]
    0x6b0700df, // cmp w6, w7
    0x540000a1, // b.ne Ldone
    0x910004a5, // add x5, x5, #1
    0xeb0300bf, // cmp x5, x3
    0x54ffff41, // b.ne Lloop
    0xaa0403e2, // mov x2, x4
    // Ldone
};

GPU_NOINLINE void copy_slice(LOCAL Builder &c, bool bytes, uint shift);

// Copy the string on the expression stack into x0 as a fresh string.
GPU_NOINLINE void clone_string(LOCAL Builder &c) {
    emit(c, 0xf94003e0); // ldr x0, [sp]
    string_size(c, 0, 2);
    emit(c, 0xd2800001); // mov x1, #0
    emit(c, Pop);
    copy_slice(c, true, 0);
}

// Copy the text of the C string on the expression stack into x0.
GPU_NOINLINE void copy_c_string(LOCAL Builder &c) {
    emit(c, 0xf94003e0); // ldr x0, [sp]
    library_call(c, CallStrlen);
    emit(c, 0xaa0003e2); // mov x2, x0
    emit(c, 0xd2800001); // mov x1, #0
    emit(c, Pop);
    copy_slice(c, true, 0);
}

// Handle to_lower_ascii() and to_upper_ascii(). Clone the string on the expression
// stack, or in x0 when loaded, into x0. Then switch the case of its ASCII letters in
// place. Other bytes are kept.
GPU_NOINLINE bool ascii_case(LOCAL Builder &c, Token name, bool loaded) {
    bool lower = token_word(c.b, name, "to_lower_ascii");
    if (!lower && !token_word(c.b, name, "to_upper_ascii")) return false;
    if (loaded) emit(c, Push);
    clone_string(c);
    emit(c, 0xaa0003e1); // mov x1, x0
    string_size(c, 0, 5);
    emit(c, 0x34000125); // loop: cbz w5, done
    emit(c, 0x39400022); // ldrb w2, [x1]
    emit(c, lower ? 0x51010443 : 0x51018443); // sub w3, w2, #'A' or #'a'
    emit(c, 0x521b0044); // eor w4, w2, #32
    emit(c, 0x7100687f); // cmp w3, #26
    emit(c, 0x1a823082); // csel w2, w4, w2, lo
    emit(c, 0x38001422); // strb w2, [x1], #1
    emit(c, 0x510004a5); // sub w5, w5, #1
    emit(c, 0x17fffff8); // b loop
    return true;
}

// Replace the byte on the expression stack with the result of a character test.
// Each test is a union of byte ranges. ccmp skips the remaining ranges after a
// match, so cset always tests the lo condition.
GPU_NOINLINE bool byte_test(LOCAL Builder &c) {
    uint name = c.i+1, first = 48, count = 0;
    bool hex = word(c.b, name, "is_hex_digit"), alnum = word(c.b, name, "is_alnum");
    bool letter = word(c.b, name, "is_letter"), space = word(c.b, name, "is_space");
    if (word(c.b, name, "is_digit")) count = 10;
    else if (word(c.b, name, "is_oct_digit")) count = 8;
    else if (word(c.b, name, "is_bin_digit")) count = 2;
    else if (word(c.b, name, "is_capital")) {
        first = 65;
        count = 26;
    } else if (!hex && !alnum && !letter && !space) return false;
    pop_value(c, 0);
    if (count) {
        emit(c, 0x51000001 | (first << 10)); // sub w1, w0, #first
        emit(c, 0x7100003f | (count << 10)); // cmp w1, #count
    } else if (space) {
        emit(c, 0x51002401); // sub w1, w0, #9
        emit(c, 0x7100143f); // cmp w1, #5
        emit(c, 0x12001802); // and w2, w0, #0x7f
        emit(c, 0x51008042); // sub w2, w2, #32 (space or no-break space)
        emit(c, 0x7a412840); // ccmp w2, #1, #0, hs
        emit(c, 0x51021402); // sub w2, w0, #133 (next line)
        emit(c, 0x7a412840); // ccmp w2, #1, #0, hs
    } else {
        emit(c, 0x321b0001); // orr w1, w0, #0x20 (lower case)
        emit(c, 0x51018421); // sub w1, w1, #'a'
        emit(c, hex ? 0x7100183f : 0x7100683f); // cmp w1, #6 or #26
        if (!letter) {
            emit(c, 0x5100c002); // sub w2, w0, #'0'
            emit(c, 0x7a4a2840); // ccmp w2, #10, #0, hs
        }
    }
    emit(c, 0x1a9f27e0); // cset w0, lo
    emit(c, Push);
    c.type = Bool;
    return true;
}

// Save the method on the operator stack while evaluating its string argument.
enum { StartsWith = 1, EndsWith, JoinArray, IndexString, Split, SplitLimit, Replace,
       TrimLeft, TrimRight, TrimBoth, TrimStringLeft, TrimStringRight, StringContains,
       StringBefore, StringAfter, BeforeLast, AfterLast, StringIndex, LastIndex };
GPU_NOINLINE uint trim_method(Input b, uint name) {
    if (word(b, name, "trim")) return TrimBoth;
    if (word(b, name, "trim_left")) return TrimLeft;
    if (word(b, name, "trim_right")) return TrimRight;
    if (word(b, name, "trim_string_left")) return TrimStringLeft;
    return word(b, name, "trim_string_right") ? TrimStringRight : 0;
}

GPU_NOINLINE uint string_method(LOCAL Builder &c) {
    if (c.type == Str) {
        if (word(c.b, c.i+1, "starts_with")) return StartsWith;
        if (word(c.b, c.i+1, "ends_with")) return EndsWith;
        if (word(c.b, c.i+1, "split")) return Split;
        if (word(c.b, c.i+1, "split_nth") || word(c.b, c.i+1, "split_n")) return SplitLimit;
        if (word(c.b, c.i+1, "replace")) return Replace;
        if (word(c.b, c.i+1, "contains")) return StringContains;
        if (word(c.b, c.i+1, "index")) return StringIndex;
        if (word(c.b, c.i+1, "last_index")) return LastIndex;
        if (word(c.b, c.i+1, "all_before")) return StringBefore;
        if (word(c.b, c.i+1, "all_after") || word(c.b, c.i+1, "all_after_first")) return StringAfter;
        if (word(c.b, c.i+1, "all_before_last")) return BeforeLast;
        if (word(c.b, c.i+1, "all_after_last")) return AfterLast;
        return trim_method(c.b, c.i+1);
    }
    if (c.type != ArrayUnit + Str) return 0;
    if (word(c.b, c.i+1, "join")) return JoinArray;
    return word(c.b, c.i+1, "index") ? IndexString : 0;
}

GPU_NOINLINE void finish_trim(LOCAL Builder &c, uint method) {
    pop_value(c, 1);
    pop_value(c, 0);
    if (method == TrimStringLeft) emit_block(c, TrimPrefix, sizeof(TrimPrefix) / sizeof(uint));
    else if (method == TrimStringRight) emit_block(c, TrimSuffix, sizeof(TrimSuffix) / sizeof(uint));
    else {
        emit(c, 0x52800008 | ((method - TrimLeft + 1) << 5)); // mov w8, #sides
        emit_block(c, TrimString, sizeof(TrimString) / sizeof(uint));
    }
    emit(c, 0xaa0003e1); // mov x1, x0
    copy_slice(c, true, 0);
}

// Compare x1 with the start or the end of x0. If x1 is longer, the first comparison
// already leaves the flags for a false result.
LITERAL uint StartOfString[] = {
    0xb85fc022, // ldur w2, [x1, #-4]
    0xb85fc003, // ldur w3, [x0, #-4]
    0x6b02007f, // cmp w3, w2
    0x54000063, // b.lo Ldone
    CallMemcmp,
    0x7100001f, // cmp w0, #0
    0x1a9f17e0, // Ldone: cset w0, eq
};

LITERAL uint EndOfString[] = {
    0xb85fc022, // ldur w2, [x1, #-4]
    0xb85fc003, // ldur w3, [x0, #-4]
    0x6b020063, // subs w3, w3, w2
    0x54000083, // b.lo Ldone
    0x8b030000, // add x0, x0, x3
    CallMemcmp,
    0x7100001f, // cmp w0, #0
    0x1a9f17e0, // Ldone: cset w0, eq
};

GPU_NOINLINE void finish_string_method(LOCAL Builder &c, uint method) {
    if (method >= TrimLeft && method <= TrimStringRight) {
        finish_trim(c, method);
        return;
    }
    if (method >= StringContains) {
        pop_value(c, 1);
        pop_value(c, 0);
        bool last = method == BeforeLast || method == AfterLast || method == LastIndex;
        emit(c, last ? 0x52800028 : 0x52800008); // mov w8, #last
        emit_block(c, FindSubstring, sizeof(FindSubstring) / sizeof(uint));
        if (method == StringContains || method >= StringIndex) {
            // An empty needle matches at byte zero for contains and index, and at
            // the end of the string for last_index.
            if (method == LastIndex) {
                emit(c, 0x35000065); // cbnz w5, done
                string_size(c, 0, 2);
                emit(c, 0x8b020002); // add x2, x0, x2
            } else {
                emit(c, 0x710000bf); // cmp w5, #0
                emit(c, 0x9a820002); // csel x2, x0, x2, eq
            }
            if (method >= StringIndex) {
                emit(c, 0xaa0203e1); // mov x1, x2 (presence)
                emit(c, 0xcb000040); // sub x0, x2, x0
                c.type = Int;
            } else {
                emit(c, 0xf100005f); // cmp x2, #0
                emit(c, 0x1a9f07e0); // cset w0, ne
                c.type = Bool;
            }
        } else if (method == StringAfter || method == AfterLast) {
            string_size(c, 0, 2);
            emit(c, 0x8b020002); // add x2, x0, x2
            emit(c, 0xaa0303e0); // mov x0, x3
            emit(c, 0xaa0303e1); // mov x1, x3
            copy_slice(c, true, 0);
        } else {
            uint miss = c.pc;
            emit(c, 0xb4000002); // cbz x2, keep entire input
            emit(c, 0xaa0003e1); // mov x1, x0
            copy_slice(c, true, 0);
            if (!c.error) c.b.code[miss] |= (c.pc - miss) << 5;
        }
        return;
    }
    if (method == Replace) {
        c.reloc_count++; // CallMalloc in ReplaceString
        emit_block(c, ReplaceString, sizeof(ReplaceString) / sizeof(uint));
        return;
    }
    if (method == Split || method == SplitLimit) {
        if (method == SplitLimit) pop_value(c, 0);
        emit(c, method == SplitLimit ? 0xf9000fe0 : 0xf9000fff); // str x0 or xzr, [sp, #24]
        c.reloc_count++; // CallMalloc in SplitString
        emit_block(c, SplitString, sizeof(SplitString) / sizeof(uint));
        c.type = ArrayUnit + Str;
        return;
    }
    if (method == IndexString) {
        pop_value(c, 0);
        pop_value(c, 1);
        search_strings(c, true);
        c.type = Int;
        return;
    }
    if (method == JoinArray) {
        join_string_array(c);
        c.type = Str;
        return;
    }
    pop_value(c, 1);
    pop_value(c, 0);
    c.reloc_count++; // CallMemcmp
    if (method == EndsWith) emit_block(c, EndOfString, sizeof(EndOfString) / sizeof(uint));
    else emit_block(c, StartOfString, sizeof(StartOfString) / sizeof(uint));
    c.type = Bool;
}

// Merge sort the slots after the array length in x0. x1 is the address of a function
// that returns a positive number if its first argument belongs after its second one.
// It gets the slots, or their addresses if x2 is set. Equal elements keep their order.
LITERAL uint SortSlots[] = {
    0xd10183ff, // sub sp, sp, #96
    0x91002003, // add x3, x0, #8
    0xf9400004, // ldr x4, [x0]
    0xa9007fe3, // stp x3, xzr, [sp]
    0xa90107e4, // stp x4, x1, [sp, #16]
    0xa9050fe2, // stp x2, x3, [sp, #80]
    0xd2800025, // mov x5, #1
    0xf90013e5, // str x5, [sp, #32]
    0xf100089f, // cmp x4, #2
    0x540008a3, // b.lo Ldone
    0xd37df080, // lsl x0, x4, #3
    CallMalloc,
    0xf90007e0, // str x0, [sp, #8]
    0xf9400be4, // Lwidth: ldr x4, [sp, #16]
    0xf94013e5, // ldr x5, [sp, #32]
    0xeb0400bf, // cmp x5, x4
    0x540006c2, // b.hs Lfinish
    0xf90017ff, // str xzr, [sp, #40]
    0xf94017e6, // Lrun: ldr x6, [sp, #40]
    0xf9400be4, // ldr x4, [sp, #16]
    0xeb0400df, // cmp x6, x4
    0x54000562, // b.hs Lswap
    0xf94013e5, // ldr x5, [sp, #32]
    0x8b0500c7, // add x7, x6, x5
    0xeb0400ff, // cmp x7, x4
    0x9a8430e7, // csel x7, x7, x4, lo
    0x8b0500e8, // add x8, x7, x5
    0xeb04011f, // cmp x8, x4
    0x9a843108, // csel x8, x8, x4, lo
    0xa9031fe6, // stp x6, x7, [sp, #48]
    0xa90423e7, // stp x7, x8, [sp, #64]
    0xa9431fe6, // Lmerge: ldp x6, x7, [sp, #48]
    0xa94423e9, // ldp x9, x8, [sp, #64]
    0xeb0700df, // cmp x6, x7
    0x54000242, // b.hs Lrest
    0xeb08013f, // cmp x9, x8
    0x54000182, // b.hs Lleft
    0xf94003ea, // ldr x10, [sp]
    0x8b060d40, // add x0, x10, x6, lsl #3
    0x8b090d41, // add x1, x10, x9, lsl #3
    0xf9402be2, // ldr x2, [sp, #80]
    0xb5000062, // cbnz x2, Lcall
    0xf9400000, // ldr x0, [x0]
    0xf9400021, // ldr x1, [x1]
    0xf9400fe2, // Lcall: ldr x2, [sp, #24]
    0xd63f0040, // blr x2
    0xf100001f, // cmp x0, #0
    0x540000ec, // b.gt Lright
    0xf9401be6, // Lleft: ldr x6, [sp, #48]
    0x910004c7, // add x7, x6, #1
    0xf9001be7, // str x7, [sp, #48]
    0x14000006, // b Lcopy
    0xeb08013f, // Lrest: cmp x9, x8
    0x54fffba2, // b.hs Lrun
    0xf94023e6, // Lright: ldr x6, [sp, #64]
    0x910004c7, // add x7, x6, #1
    0xf90023e7, // str x7, [sp, #64]
    0xa9402fea, // Lcopy: ldp x10, x11, [sp]
    0xf94017ec, // ldr x12, [sp, #40]
    0xf866794d, // ldr x13, [x10, x6, lsl #3]
    0xf82c796d, // str x13, [x11, x12, lsl #3]
    0x9100058c, // add x12, x12, #1
    0xf90017ec, // str x12, [sp, #40]
    0x17ffffe0, // b Lmerge
    0xa9402fea, // Lswap: ldp x10, x11, [sp]
    0xa9002beb, // stp x11, x10, [sp]
    0xf94013e5, // ldr x5, [sp, #32]
    0xd37ff8a5, // lsl x5, x5, #1
    0xf90013e5, // str x5, [sp, #32]
    0x17ffffc8, // b Lwidth
    0xf94003ea, // Lfinish: ldr x10, [sp]
    0xf9402feb, // ldr x11, [sp, #88]
    0xeb0b015f, // cmp x10, x11
    0x540000a0, // b.eq Ldone
    0xf840854c, // Lback: ldr x12, [x10], #8
    0xf800856c, // str x12, [x11], #8
    0xf1000484, // subs x4, x4, #1
    0x54ffffa1, // b.ne Lback
    0x910183ff, // Ldone: add sp, sp, #96
};

LITERAL uint ReverseSlots[] = {
    0xf9400001, // ldr x1, [x0]
    0x91002000, // add x0, x0, #8
    0x8b010c01, // add x1, x0, x1, lsl #3
    0xeb01001f, // Lnext: cmp x0, x1
    0x540000c2, // b.hs Ldone
    0xf85f8023, // ldur x3, [x1, #-8]
    0xf8408402, // ldr x2, [x0], #8
    0xf81f8003, // stur x3, [x0, #-8]
    0xf81f8c22, // str x2, [x1, #-8]!
    0x17fffffa, // b Lnext
    // Ldone
};

// Repeat the array in x0 the number of times in x1.
LITERAL uint RepeatSlots[] = {
    0xb6f80041, // tbz x1, #63, Lvalid
    0xd4200020, // brk #1
    0xf9400002, // Lvalid: ldr x2, [x0]
    0x9b017c42, // mul x2, x2, x1
    0xa9bf0be0, // stp x0, x2, [sp, #-16]!
    0xaa0203e0, // mov x0, x2
    0xd37df000, // lsl x0, x0, #3
    0x91002000, // add x0, x0, #8
    CallMalloc,
    0xa8c10be1, // ldp x1, x2, [sp], #16
    0xf9000002, // str x2, [x0]
    0x91002003, // add x3, x0, #8
    0xb4000122, // Lcopy: cbz x2, Ldone
    0xf9400024, // ldr x4, [x1]
    0x91002025, // add x5, x1, #8
    0xcb040042, // sub x2, x2, x4
    0xf84084a6, // Lslot: ldr x6, [x5], #8
    0xf8008466, // str x6, [x3], #8
    0xf1000484, // subs x4, x4, #1
    0x54ffffa1, // b.ne Lslot
    0x17fffff8, // b Lcopy
    // Ldone
};

LITERAL uint DecodeRunes[] = {
    0xd2800002, // mov x2, #0
    0xb85fc028, // ldur w8, [x1, #-4]
    0x8b080028, // add x8, x1, x8
    0xeb08003f, // Lnext: cmp x1, x8
    0x540005a2, // b.hs Ldone
    0x38401423, // ldrb w3, [x1], #1
    0x7102007f, // cmp w3, #128
    0x540004c3, // b.lo Lstore
    0x7103087f, // cmp w3, #194
    0x54000463, // b.lo Lbad
    0xaa0103e4, // mov x4, x1
    0x7103807f, // cmp w3, #224
    0x540000a2, // b.hs Lthree
    0x12001063, // and w3, w3, #31
    0x52800025, // mov w5, #1
    0x52801006, // mov w6, #128
    0x1400000c, // b Ltrail
    0x7103c07f, // Lthree: cmp w3, #240
    0x540000a2, // b.hs Lfour
    0x12000c63, // and w3, w3, #15
    0x52800045, // mov w5, #2
    0x52810006, // mov w6, #2048
    0x14000006, // b Ltrail
    0x7103d47f, // Lfour: cmp w3, #245
    0x54000282, // b.hs Lbad
    0x12000863, // and w3, w3, #7
    0x52800065, // mov w5, #3
    0x52a00026, // mov w6, #65536
    0x38401487, // Ltrail: ldrb w7, [x4], #1
    0x510200e7, // sub w7, w7, #128
    0x710100ff, // cmp w7, #64
    0x540001a2, // b.hs Lbad
    0x2a0318e3, // orr w3, w7, w3, lsl #6
    0x710004a5, // subs w5, w5, #1
    0x54ffff41, // b.ne Ltrail
    0x6b06007f, // cmp w3, w6
    0x54000103, // b.lo Lbad
    0x530b7c67, // lsr w7, w3, #11
    0x71006cff, // cmp w7, #27
    0x540000a0, // b.eq Lbad
    0x7144407f, // cmp w3, #0x110000
    0x54000062, // b.hs Lbad
    0xaa0403e1, // mov x1, x4
    0x14000002, // b Lstore
    0x529fffa3, // Lbad: mov w3, #0xfffd
    0x8b020809, // Lstore: add x9, x0, x2, lsl #2
    0xb9000923, // str w3, [x9, #8]
    0x91000442, // add x2, x2, #1
    0x17ffffd3, // b Lnext
    0xf9000002, // Ldone: str x2, [x0]
};

LITERAL uint DecodeBytes[] = {
    0xb85fc022, // ldur w2, [x1, #-4]
    0xf9000002, // str x2, [x0]
    0x91002003, // add x3, x0, #8
    0xb40000a2, // Lnext: cbz x2, Ldone
    0x38401424, // ldrb w4, [x1], #1
    0x38001464, // strb w4, [x3], #1
    0xd1000442, // sub x2, x2, #1
    0x17fffffc, // b Lnext
    // Ldone
};

// Allocate one element per input byte plus the length. Byte arrays copy each
// byte verbatim. Rune arrays decode UTF-8 and replace malformed leads.
GPU_NOINLINE void string_array(LOCAL Builder &c, bool bytes) {
    emit(c, Push);
    string_size(c, 0, 0);
    array_size(c, bytes ? 0 : 2);
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    if (bytes) emit_block(c, DecodeBytes, sizeof(DecodeBytes) / sizeof(uint));
    else emit_block(c, DecodeRunes, sizeof(DecodeRunes) / sizeof(uint));
    c.type = ArrayUnit + (bytes ? U8 : Rune);
}

LITERAL uint HexBytes[] = {
    0xf9400000, // ldr x0, [x0]
    0xd37ff800, // lsl x0, x0, #1
    0x91001400, // add x0, x0, #5
    CallMalloc,
    0xf84107e1, // ldr x1, [sp], #16
    0xf8408422, // ldr x2, [x1], #8
    0x91001000, // add x0, x0, #4
    0xaa0003e3, // mov x3, x0
    0xb4000202, // cbz x2, Ldone
    0x38401425, // Lbyte: ldrb w5, [x1], #1
    0x53047ca6, // lsr w6, w5, #4
    0x12000ca5, // and w5, w5, #15
    0x1100c0c7, // add w7, w6, #48
    0x11015cc8, // add w8, w6, #87
    0x710028df, // cmp w6, #10
    0x1a8830e6, // csel w6, w7, w8, lo
    0x38001466, // strb w6, [x3], #1
    0x1100c0a7, // add w7, w5, #48
    0x11015ca8, // add w8, w5, #87
    0x710028bf, // cmp w5, #10
    0x1a8830e5, // csel w5, w7, w8, lo
    0x38001465, // strb w5, [x3], #1
    0xf1000442, // subs x2, x2, #1
    0x54fffe41, // b.ne Lbyte
    0x3900007f, // Ldone: strb wzr, [x3]
    0x4b000063, // sub w3, w3, w0
    0xb81fc003, // stur w3, [x0, #-4]
};

LITERAL uint JoinBytes[] = {
    0xf9400000, // ldr x0, [x0]
    0x91001400, // add x0, x0, #5
    CallMalloc,
    0xf84107e1, // ldr x1, [sp], #16
    0xf8408422, // ldr x2, [x1], #8
    0x91001000, // add x0, x0, #4
    0xb81fc002, // stur w2, [x0, #-4]
    0x3822681f, // strb wzr, [x0, x2]
    0xd2800003, // mov x3, #0
    0xeb02007f, // Lbyte: cmp x3, x2
    0x540000a2, // b.hs Ldone
    0x38636824, // ldrb w4, [x1, x3]
    0x38236804, // strb w4, [x0, x3]
    0x91000463, // add x3, x3, #1
    0x17fffffb, // b Lbyte
    // Ldone
};

GPU_NOINLINE void bytes_text(LOCAL Builder &c, bool hex) {
    emit(c, Push);
    c.reloc_count++; // CallMalloc
    if (hex) emit_block(c, HexBytes, sizeof(HexBytes) / sizeof(uint));
    else emit_block(c, JoinBytes, sizeof(JoinBytes) / sizeof(uint));
    c.type = Str;
}

LITERAL uint EncodeRunes[] = {
    0x91001000, // add x0, x0, #4
    0xaa0003e3, // mov x3, x0
    0xb4000442, // cbz x2, Ldone
    0xb8404424, // Lnext: ldr w4, [x1], #4
    0x7102009f, // cmp w4, #128
    0x54000383, // b.lo Llast
    0x7120009f, // cmp w4, #2048
    0x540002a3, // b.lo Ltwo
    0x530b7c85, // lsr w5, w4, #11
    0x71006cbf, // cmp w5, #27
    0x54000160, // b.eq Lbad
    0x7144409f, // cmp w4, #0x110000
    0x54000122, // b.hs Lbad
    0x7140409f, // cmp w4, #0x10000
    0x54000103, // b.lo Lthree
    0x53127c85, // lsr w5, w4, #18
    0x321c0ca5, // orr w5, w5, #240
    0x38001465, // strb w5, [x3], #1
    0x530c4485, // ubfx w5, w4, #12, #6
    0x321900a5, // orr w5, w5, #128
    0x14000004, // b Lmiddle
    0x529fffa4, // Lbad: mov w4, #0xfffd
    0x530c7c85, // Lthree: lsr w5, w4, #12
    0x321b08a5, // orr w5, w5, #224
    0x38001465, // Lmiddle: strb w5, [x3], #1
    0x53062c85, // ubfx w5, w4, #6, #6
    0x321900a5, // orr w5, w5, #128
    0x14000003, // b Ltail
    0x53067c85, // Ltwo: lsr w5, w4, #6
    0x321a04a5, // orr w5, w5, #192
    0x38001465, // Ltail: strb w5, [x3], #1
    0x12001484, // and w4, w4, #63
    0x32190084, // orr w4, w4, #128
    0x38001464, // Llast: strb w4, [x3], #1
    0xf1000442, // subs x2, x2, #1
    0x54fffc01, // b.ne Lnext
    0x3900007f, // Ldone: strb wzr, [x3]
    0x4b000063, // sub w3, w3, w0
    0xb81fc003, // stur w3, [x0, #-4]
};

// Encode a single stack slot or the payload of a rune array. Reserve four
// bytes per rune plus the length and a terminator.
GPU_NOINLINE void encode_runes(LOCAL Builder &c) {
    bool single = c.type == Rune;
    emit(c, Push);
    if (single) emit(c, 0x52800120); // mov w0, #9
    else {
        emit(c, 0xf9400000); // ldr x0, [x0]
        emit(c, 0xd37ef400); // lsl x0, x0, #2
        emit(c, 0x91001400); // add x0, x0, #5
    }
    library_call(c, CallMalloc);
    if (single) {
        emit(c, 0x910003e1); // mov x1, sp
        emit(c, 0xd2800022); // mov x2, #1
    } else {
        emit(c, Pop | 1);
        emit(c, 0xf8408422); // ldr x2, [x1], #8
    }
    emit_block(c, EncodeRunes, sizeof(EncodeRunes) / sizeof(uint));
    if (single) emit(c, 0x910043ff); // add sp, sp, #16
    c.type = Str;
}

GPU void allocate_fixed(LOCAL Builder &c, uint type) {
    uint count = fixed_length(type);
    load_u32(c, 8 + (((count << element_shift(type)) + 7) & ~7u));
    library_call(c, CallMalloc);
    load_u32(c, count, 1);
    emit(c, 0xf9000001);
}

// A union stores up to eight contiguous bytes. A V array has a length
// followed by its bytes. Read a value copy into x0.
GPU_NOINLINE void union_load(LOCAL Builder &c, uint type) {
    if (!fixed_length(type)) {
        emit(c, scalar_load(type));
        return;
    }
    emit(c, Push);
    allocate_fixed(c, type);
    emit(c, Pop | 1);
    for (uint j = 0; j < fixed_length(type); j++) {
        emit(c, 0x39400022 | (j << 10)); // ldrb w2, [x1, #j]
        emit(c, 0x39000002 | ((j+8) << 10)); // strb w2, [x0, #8 + j]
    }
}

// Store x1 into the union in x0 without changing bytes outside this member.
GPU_NOINLINE void union_store(LOCAL Builder &c, uint type) {
    if (!fixed_length(type)) {
        scalar_store(c, type, 0);
        return;
    }
    for (uint j = 0; j < fixed_length(type); j++) {
        emit(c, 0x39400022 | ((j+8) << 10)); // ldrb w2, [x1, #8 + j]
        emit(c, 0x39000002 | (j << 10)); // strb w2, [x0, #j]
    }
}

// Preserve the array and cursor across calls in the initializer. Execute
// the expression once per slot so each nested constructor owns its row.
GPU uint begin_fill(LOCAL Builder &c, uint type) {
    allocate_fixed(c, type);
    emit(c, 0xa9bf7fe0); // stp x0, xzr, [sp, #-16]!
    return c.pc;
}

GPU void end_fill(LOCAL Builder &c, uint type, uint loop) {
    emit(c, 0xa9400be1); // ldp x1, x2, [sp]
    emit(c, 0x91002023); // add x3, x1, #8
    emit(c, indexed_store(element_shift(type), 0, 3, 2));
    emit(c, 0x91000442); // add x2, x2, #1
    emit(c, 0xf90007e2); // str x2, [sp, #8]
    emit(c, 0xf9400023); // ldr x3, [x1]
    emit(c, 0xeb03005f); // cmp x2, x3
    if (c.pc - loop > (1u << 18)) c.error = 11;
    emit(c, 0x54000003 | (((loop - c.pc) & 0x7ffff) << 5)); // b.lo loop
    emit(c, Pop);
}

GPU_NOINLINE void zero_array(LOCAL Builder &c, uint type) {
    if (fixed_records(type) || fixed_rows(type)) {
        uint loop = begin_fill(c, type);
        if (fixed_rows(type)) make_array(c, 0);
        else emit_call(c, record_id(element_type(type)));
        end_fill(c, type, loop);
        return;
    }
    uint loop = 0, outer = type;
    if (matrix_type(type)) {
        loop = begin_fill(c, type);
        type = element_type(type);
    }
    allocate_fixed(c, type);
    bool sums = fixed_sums(type), lists = array_type(element_type(type));
    bool shared = sums || lists || element_type(type) == Str;
    if (shared) {
        emit(c, 0xaa0003e2); // save array in x2
        if (sums) {
            // Untouched sum slots have no active variant. Share one immutable
            // box with a tag outside 0..31 until an assignment replaces it.
            emit(c, Literal);
            emit(c, Branch | 5);
            emit(c, 32);
            emit(c, 0);
            emit(c, 0);
            emit(c, 0);
        } else if (lists) { // an empty array
            emit(c, Literal);
            emit(c, Branch | 3);
            emit(c, 0);
            emit(c, 0);
        } else short_text(c, 0);
        emit(c, 0xf8217840); // loop: str x0, [x2, x1, lsl #3]
        emit(c, 0x71000421); // subs w1, w1, #1
        emit(c, 0x54ffffc1); // b.ne loop
        emit(c, 0xaa0203e0);
    } else {
        emit(c, 0x91002002); // add x2, x0, #8
        emit(c, 0xd1000421); // loop: sub x1, x1, #1
        emit(c, indexed_store(element_shift(type), 31, 2, 1));
        emit(c, 0xb5ffffc1); // cbnz x1, loop
    }
    if (matrix_type(outer)) end_fill(c, outer, loop);
}

// Replace the length in x0 with an uninitialized array.
GPU_NOINLINE void allocate_array(LOCAL Builder &c, uint shift) {
    emit(c, 0xb6f80040); // tbz x0, #63, valid
    emit(c, 0xd4200020);
    emit(c, Push);
    array_size(c, shift);
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    emit(c, 0xf9000001); // str x1, [x0]
}

// Run the code that follows once per slot of the array in x0, with the slot index in a
// local if there is one. The array and the cursor are on the stack.
GPU_NOINLINE uint begin_slots(LOCAL Builder &c, int slot) {
    emit(c, 0xa9bf7fe0); // stp x0, xzr, [sp, #-16]!
    uint loop = c.pc;
    emit(c, 0xa9400be1); // loop: ldp x1, x2, [sp]
    emit(c, 0xf9400023); // ldr x3, [x1]
    emit(c, 0xeb03005f); // cmp x2, x3
    emit(c, 0x54000002); // b.hs done
    if (slot >= 0) emit(c, Store | (uint(slot) << 10) | 2);
    return loop;
}

GPU_NOINLINE void end_slots(LOCAL Builder &c, uint loop, uint shift) {
    emit(c, 0xa9400be1); // ldp x1, x2, [sp]
    emit(c, 0x91002023); // add x3, x1, #8
    emit(c, indexed_store(shift, 0, 3, 2));
    emit(c, 0x91000442); // add x2, x2, #1
    emit(c, 0xf90007e2); // str x2, [sp, #8]
    emit(c, Branch | ((loop - c.pc) & 0x3ffffff));
    if (c.pc - loop >= (1u << 18)) c.error = 11;
    if (!c.error) c.b.code[loop+3] |= (c.pc - loop - 3) << 5;
    emit(c, Pop);
}

// Copy x4 elements to x3. Both addresses end after the last element.
GPU void copy_elements(LOCAL Builder &c, uint src, uint shift) {
    emit(c, 0xb40000a4); // cbz x4, done
    emit(c, element_code(0xf8408405, shift) | (src << 5)); // loop: ldr x5, [src], #size
    emit(c, element_code(0xf8008465, shift)); // str x5, [x3], #size
    emit(c, 0xf1000484); // subs x4, x4, #1
    emit(c, 0x54ffffa1); // b.ne loop
}

// Load the sequence and its bounds from the expression stack.
GPU void sequence_bounds(LOCAL Builder &c, bool bytes, bool explicit_end) {
    if (explicit_end) pop_value(c, 2);
    pop_value(c, 1);
    pop_value(c, 0);
    if (bytes) string_size(c, 0, explicit_end ? 3 : 2);
    else emit(c, explicit_end ? 0xf9400003 : 0xf9400002);
}

// x0 points at the first byte, or eight bytes before the first element. The length is x2 - x1.
GPU_NOINLINE void copy_slice(LOCAL Builder &c, bool bytes, uint shift) {
    emit(c, Push);
    emit(c, 0xcb010040); // sub x0, x2, x1
    emit(c, Push);
    if (bytes) emit(c, 0x91001400); // add x0, x0, #5
    else array_size(c, shift);
    library_call(c, CallMalloc);
    emit(c, Pop | 4);
    emit(c, Pop | 2);
    if (bytes) {
        emit(c, 0x91001000); // add x0, x0, #4
        emit(c, 0xb81fc004); // stur w4, [x0, #-4]
        emit(c, 0x3824681f); // strb wzr, [x0, x4]
        emit(c, 0xf1000484); // loop: subs x4, x4, #1
        emit(c, 0x54000083); // b.lo done
        emit(c, 0x38646841); // ldrb w1, [x2, x4]
        emit(c, 0x38246801); // strb w1, [x0, x4]
        emit(c, 0x17fffffc); // b loop
        return;
    }
    emit(c, 0xf9000004); // str x4, [x0]
    emit(c, 0x91002003); // add x3, x0, #8
    emit(c, 0x91002042); // add x2, x2, #8
    copy_elements(c, 2, shift);
}

// Bits in commas of a pending index.
enum { SliceStart = 1, ClampedSlice = 2, LentSlice = 4 };

// Move the bounds x1 and x2 of a '#[' slice into the length, which is in x3 or is x2. A
// negative bound counts from the end.
GPU_NOINLINE void clamp_bounds(LOCAL Builder &c, bool explicit_end) {
    if (!explicit_end) emit(c, 0xaa0203e3); // mov x3, x2
    for (uint reg = 1; reg <= 1 + uint(explicit_end); reg++) {
        emit(c, 0xf100001f | (reg << 5)); // cmp bound, #0
        emit(c, 0x8b030004 | (reg << 5)); // add x4, bound, x3
        emit(c, 0x9a80b080 | (reg << 16) | reg); // csel bound, x4, bound, lt
        emit(c, 0xf100001f | (reg << 5)); // cmp bound, #0
        emit(c, 0x9a80b3e0 | (reg << 16) | reg); // csel bound, xzr, bound, lt
    }
    if (explicit_end) {
        emit(c, 0xeb03005f); // cmp x2, x3
        emit(c, 0x9a82c062); // csel x2, x3, x2, gt
    }
    emit(c, 0xeb02003f); // cmp x1, x2
    emit(c, 0x9a81c041); // csel x1, x2, x1, gt
}

// V passes 'mut a[i..j]' as a view of the array. Here the callee gets a copy, whose elements go
// back to the array after the call. Four hidden locals named by the '[' hold the argument, the
// address of the elements in the array, the copy and its length. The type of the first one is
// the operator depth of the call.
GPU_NOINLINE uint lend_slice(LOCAL Builder &c, uint depth, bool explicit_end, bool sliced) {
    uint slot = c.locals;
    if (!sliced) {
        if (c.locals + 4 > c.slots) return 11;
        uint top = uint(explicit_end) << 11;
        emit(c, 0xf94003e1 | top); // ldr x1, [sp, #start]
        emit(c, 0xf94003e0 | (top + 0x800)); // ldr x0, [sp, #array]
        emit(c, 0x91002000); // add x0, x0, #8
        emit(c, 0x8b010000 | (element_shift(c.type) << 10)); // add x0, x0, x1, lsl #shift
        emit(c, Store | ((slot+1) << 10));
        return c.error;
    }
    for (uint j = 0; j < 4; j++) {
        c.names[c.locals] = c.i;
        while (c.b.tokens[c.names[c.locals]].kind != '[') c.names[c.locals]--;
        c.types[c.locals] = j ? uint(Opaque) : depth;
        c.writable[c.locals++] = 0;
    }
    emit(c, 0xf9400001); // ldr x1, [x0]
    emit(c, Store | (slot << 10));
    emit(c, Store | ((slot+2) << 10));
    emit(c, Store | ((slot+3) << 10) | 1);
    local_address(c, slot);
    c.types[slot+1] = element_shift(c.type);
    c.slices++;
    return c.error;
}

// Later arguments can change the array, so fill the copies again just before the call. After it,
// copy the elements back. Keep the arguments and the results of the call.
GPU_NOINLINE void sync_slices(LOCAL Builder &c, uint depth, bool after) {
    for (uint j = c.locals; c.slices && j >= 4; j--) {
        uint slot = j-4;
        if ((c.names[slot] & View) || c.b.tokens[c.names[slot]].kind != '[' || c.types[slot] != depth ||
            c.names[slot] != c.names[j-1]) continue;
        if (after && j != c.locals) { c.error = 11; return; }
        uint shift = c.types[slot+1];
        emit(c, Load | ((slot+1) << 10) | 9);
        emit(c, Load | ((slot+2) << 10) | 10);
        emit(c, Load | ((slot+3) << 10) | 11);
        emit(c, 0x9100214a); // add x10, x10, #8
        emit(c, 0xb40000ab); // cbz x11, done
        // loop: ldr x12, [from], #size; str x12, [to], #size
        emit(c, element_code(after ? 0xf840854c : 0xf840852c, shift));
        emit(c, element_code(after ? 0xf800852c : 0xf800854c, shift));
        emit(c, 0xf100056b); // subs x11, x11, #1
        emit(c, 0x54ffffa1); // b.ne loop
        if (after) {
            c.locals = slot;
            c.slices--;
        }
        j = slot+1;
    }
}

GPU_NOINLINE uint skip_group(Input b, uint i);

// The '[' of the range that ends the chain of a 'mut' argument at i, or zero.
GPU_NOINLINE uint lent_range(Input b, uint i) {
    uint open = 0, end = i+1;
    while ((b.tokens[end].kind == '.' && b.tokens[end+1].kind == Name) || b.tokens[end].kind == '[') {
        open = b.tokens[end].kind == '[' ? end : 0;
        end = open ? skip_group(b, end) : end+2;
        if (open && b.tokens[end].kind != ',' && b.tokens[end].kind != ')') return 0;
    }
    for (uint j = open+1; open && j < end; j++) {
        if (b.tokens[j].kind == '.' && b.tokens[j+1].kind == '.') return open;
        if (b.tokens[j].kind == '(' || b.tokens[j].kind == '[') j = skip_group(b, j)-1;
    }
    return 0;
}

// Unsigned comparisons reject negative bounds. Strings need a fresh terminator
// because the end of the slice can be in the middle of the source.
GPU_NOINLINE void slice_sequence(LOCAL Builder &c, bool bytes, bool explicit_end, bool clamped = false) {
    uint shift = element_shift(c.type);
    if (fixed_length(c.type)) c.type = ArrayUnit + element_type(c.type);
    sequence_bounds(c, bytes, explicit_end);
    if (clamped) clamp_bounds(c, explicit_end);
    else if (explicit_end) {
        emit(c, 0xeb03005f); // cmp x2, x3
        emit(c, 0x54000049); // b.ls valid
        emit(c, 0xd4200020);
    }
    emit(c, 0xeb02003f); // cmp x1, x2
    emit(c, 0x54000049);
    emit(c, 0xd4200020);
    emit(c, 0x8b010000 | (bytes ? 0 : shift << 10)); // add x0, x0, x1, lsl #shift
    copy_slice(c, bytes, shift);
}

// A slice with an 'or' block or '!'. Invalid bounds leave zero in x0.
GPU_NOINLINE void checked_slice(LOCAL Builder &c, bool bytes, bool explicit_end) {
    uint shift = element_shift(c.type);
    if (fixed_length(c.type)) c.type = ArrayUnit + element_type(c.type);
    sequence_bounds(c, bytes, explicit_end);
    if (explicit_end) {
        emit(c, 0xeb03005f); // cmp x2, x3
        emit(c, 0xfa429022); // ccmp x1, x2, #2, ls
    } else emit(c, 0xeb02003f); // cmp x1, x2
    emit(c, 0x54000069); // b.ls valid
    emit(c, 0xd2800000); // mov x0, #0
    uint site = c.pc;
    emit(c, Branch);
    emit(c, 0x8b010000 | (bytes ? 0 : shift << 10)); // valid: add x0, x0, x1, lsl #shift
    copy_slice(c, bytes, shift);
    if (!c.error) c.b.code[site] |= c.pc - site;
}

// Trim the bytes that V counts as space: \t to \r and the space.
GPU_NOINLINE void trim_space(LOCAL Builder &c, uint sides = TrimBoth) {
    short_text(c, 6, 0x0c0b0a09, 0x200d);
    emit(c, Push);
    finish_trim(c, sides);
    emit(c, Push);
}

// Find a declaration of the builtin module by a literal prefix and a token. The
// result is the function capacity if there is none, or if the module is missing
// (NeedLibrary in c.error).
GPU_NOINLINE uint library_function(LOCAL Builder &c, LITERAL const char *prefix, Token name) {
    uint none = c.b.state->capacity, mod = library_module(c.b);
    if (!mod) {
        c.error = NeedLibrary;
        return none;
    }
    uint slot = function_slot(c.b, name, mod, false, prefix);
    return slot == table_size(c.b) || !c.b.object[slot] ? none : c.b.object[slot]-1;
}

GPU_NOINLINE uint change_case(LOCAL Builder &c, bool lower) {
    uint id = library_function(c, c.type == Str ? "vgpu_string_case" : "vgpu_rune_case", Token{});
    if (c.error) return c.error;
    if (id == c.b.state->capacity) return 9;
    Function f = c.b.functions[id];
    if (f.kind != Plain || f.argc != 2 || f.result != c.type || f.external) return 18;
    pop_value(c, 0);
    emit(c, lower ? 0x52800021 : 0x52800001); // mov w1, #lower
    emit_call(c, id);
    emit(c, Push);
    return c.error;
}

// Methods of builtin types without their own code sequence are plain V functions of
// the builtin module. The receiver is the first parameter, and its type the prefix
// of the name. Integers of every width occupy a complete i64 slot.
GPU_NOINLINE uint library_method(LOCAL Builder &c) {
    Token name = c.b.tokens[c.i+1];
    if (c.type == Str) return library_function(c, "string_", name);
    uint type = underlying_integer(c.type);
    if (type == U8) return library_function(c, "u8_", name);
    if (type == I8) return library_function(c, "i8_", name);
    if (type == I16) return library_function(c, "i16_", name);
    if (type == I32) return library_function(c, "i32_", name);
    if (type == Int) return library_function(c, "int_", name);
    if (type == Wide) return library_function(c, "i64_", name);
    if (type == U16) return library_function(c, "u16_", name);
    if (type == U32) return library_function(c, "u32_", name);
    if (type == U64) return library_function(c, "u64_", name);
    if (c.type == F64) return library_function(c, "f64_", name);
    if (c.type == F32) return library_function(c, "f32_", name);
    if (c.type == Rune) return library_function(c, "rune_", name);
    if (c.type == ArrayUnit + U8) return library_function(c, "bytes_", name);
    if (c.type == ArrayUnit + Rune) return library_function(c, "runes_", name);
    if (c.type == ArrayUnit + Str) return library_function(c, "strings_", name);
    if (c.type == U8Pointer) return library_function(c, "bytes_pointer_", name);
    if (c.type == CStr) return library_function(c, "chars_pointer_", name);
    return c.b.state->capacity;
}

// Map pointers use a reserved array rank instead of an inline element tag.
GPU uint collected_array(uint elem) {
    return map_pointer(elem) ? MapPointerList + (elem - MapPointer) : array_of(elem);
}

// Flags beside the element count of an array literal. The next element is a spread, or
// the array on the stack already belongs to the literal and needs no copy.
enum { SpreadNext = 1u << 16, OwnedPrefix = 1u << 17 };

GPU bool array_literal(uint kind) {
    return kind >= SpreadArray && kind <= ArrayLiteral;
}

// Stack from bottom to top: the spread array, then each trailing element.
// Allocate once and copy the prefix before popping the suffix in reverse.
GPU_NOINLINE void spread_array(LOCAL Builder &c, uint count, uint shift) {
    emit(c, 0xd2800001 | (count << 9)); // mov x1, #count * 16
    emit(c, 0xf8616be2); // ldr x2, [sp, x1]
    emit(c, 0xf9400040); // ldr x0, [x2]
    emit(c, 0x91000000 | (count << 10)); // add x0, x0, #count
    array_size(c, shift);
    emit(c, Push | 2);
    library_call(c, CallMalloc);
    emit(c, Pop | 2);
    emit(c, 0xf9400044); // ldr x4, [x2]
    emit(c, 0x91000081 | (count << 10)); // add x1, x4, #count
    emit(c, 0xf9000001); // str x1, [x0]
    emit(c, 0x91002003); // add x3, x0, #8
    emit(c, 0x91002042); // add x2, x2, #8
    copy_elements(c, 2, shift);
    while (count-- && !c.error) {
        emit(c, Pop | 1);
        emit(c, 0x39000061 | (shift << 30) | (count << 10)); // str x1, [x3, #offset]
    }
    emit(c, 0x910043ff); // drop the spread source
}

// x0 holds the right operand and x2 the destination array. An indexed
// destination keeps its slot address below these operands for writeback.
GPU_NOINLINE void append_array(LOCAL Builder &c, uint dest) {
    bool many = c.type == dest;
    uint shift = element_shift(dest);
    if (many && box_words(c, element_type(dest))) {
        emit(c, 0xf9400049); // ldr x9, [x2]
        emit(c, Push | 9);
    }
    emit(c, 0xa9bf0be0); // stp x0, x2, [sp, #-16]!
    emit(c, 0xf9400040); // ldr x0, [x2]
    if (many) {
        emit(c, 0xf94003e1); // ldr x1, [sp]
        emit(c, 0xf9400021);
        emit(c, 0x8b010000);
    }
    if (!many) emit(c, 0x91000400); // add x0, x0, #1
    array_size(c, shift);
    library_call(c, CallMalloc);
    emit(c, 0xa8c10be1); // ldp x1, x2, [sp], #16
    emit(c, 0x91002003); // add x3, x0, #8
    emit(c, 0xf9400044); // ldr x4, [x2]
    if (many) emit(c, 0xf9400025);
    emit(c, many ? 0x8b0400a5 : 0x91000485);
    emit(c, 0xf9000005); // str x5, [x0]
    emit(c, 0x91002042); // add x2, x2, #8
    copy_elements(c, 2, shift);
    if (many) {
        emit(c, 0xf9400024);
        emit(c, 0x91002021); // add x1, x1, #8
        copy_elements(c, 1, shift);
        if (box_words(c, element_type(dest))) {
            emit(c, Pop | 9);
            value_elements(c, element_type(dest));
        }
    } else emit(c, 0x39000061 | (shift << 30)); // str x1, [x3]
    c.type = dest;
}

// Collect the elements so far before the operand of a later spread.
GPU_NOINLINE void spread_prefix(LOCAL Builder &c, LOCAL Operator &array) {
    uint count = array.commas & 4095, shift = element_shift(collected_array(array.target));
    if (array.kind == ArrayLiteral) make_array(c, count, shift);
    if (array.kind != ArrayLiteral && (count || array.kind == SpreadFixed))
        spread_array(c, count, shift);
    else if (array.kind != ArrayLiteral) pop_value(c, 0);
    emit(c, Push);
    array.kind = SpreadArray;
    array.commas = SpreadNext;
}

// An integer literal takes a floating-point type from its context.
GPU bool decimal_literal(Input b, Token t) {
    return t.end == t.start+1 || b.src[t.start] != '0' || digit(b.src[t.start+1]);
}

GPU_NOINLINE uint numeric_literal(LOCAL Builder &c, uint type, bool negative) {
    ulong value = 0;
    uint err = float_type(type) ? float_bits(c.b, c.i, type, value) :
               parse_integer(c.b, c.i, type, negative, value);
    if (err) return err;
    bool wide = is_wide(type);
    if (negative && float_type(type)) {
        value |= wide ? 1ul << 63 : 1ul << 31;
        negative = false;
    }
    emit(c, (wide ? 0xd2800000 : 0x52800000) | ((uint(value) & 65535) << 5));
    for (uint j = 1; j < (wide ? 4u : 2u); j++) {
        uint part = uint(value >> (16*j)) & 65535;
        if (part) emit(c, (wide ? 0xf2800000 : 0x72800000) | (j << 21) | (part << 5));
    }
    if (negative) narrow_integer(c, type);
    c.type = type;
    return c.error;
}

// The builtin enum has no declaration tokens in the input batch. Its
// ordinals follow vlib/builtin/chan_option_result.v.
GPU Function enum_decl(Input b, uint type) {
    if (type != ChanState) return b.functions[type - EnumBase];
    Function f = {};
    f.result = ChanState;
    f.end = 3;
    return f;
}

GPU uint enum_index(LOCAL Builder &c, Function decl) {
    if (decl.result == ChanState) {
        if (word(c.b, c.i, "success")) return 0;
        if (word(c.b, c.i, "not_ready")) return 1;
        if (word(c.b, c.i, "closed")) return 2;
        return decl.end;
    }
    uint j = 0;
    while (j < decl.end - decl.body && !same(c.b, c.i, c.b.code[decl.base + EnumHeader + 2*j])) j++;
    return j;
}

GPU uint enum_value(Input b, Function decl, uint j) {
    return decl.result == ChanState ? j : b.code[decl.base + EnumHeader + 2*j + 1];
}

GPU uint enum_member(LOCAL Builder &c, uint type) {
    if (!enum_type(type)) return 18;
    Function decl = enum_decl(c.b, type);
    uint j = enum_index(c, decl);
    if (j == decl.end - decl.body) return 9;
    load_u32(c, enum_value(c.b, decl, j));
    c.type = type;
    return c.error;
}

// The methods of a @[flag] enum. One that the program declares takes precedence.
GPU_NOINLINE uint flag_test(LOCAL Builder &c) {
    if (!flag_enum(c.b, c.type) || c.b.tokens[c.i+2].kind != '(') return 0;
    return word(c.b, c.i+1, "has") ? EnumHas : word(c.b, c.i+1, "all") ? EnumAll : 0;
}

GPU_NOINLINE bool flags_empty(LOCAL Builder &c) {
    if (!flag_enum(c.b, c.type) || !word(c.b, c.i+1, "is_empty") ||
        c.b.tokens[c.i+2].kind != '(' || c.b.tokens[c.i+3].kind != ')') return false;
    pop_value(c, 0);
    emit(c, 0x7100001f); // cmp w0, #0
    emit(c, 0x1a9f17e0); // cset w0, eq
    emit(c, Push);
    c.type = Bool;
    c.i += 4;
    return true;
}

GPU_NOINLINE uint finish_flag_test(LOCAL Builder &c, Operator op) {
    if (c.type != op.target) return 18;
    pop_value(c, 1);
    pop_value(c, 0);
    emit(c, op.kind == EnumAll ? 0x6a20003f : 0x6a01001f); // bics wzr, w1, w0 or tst w0, w1
    emit(c, op.kind == EnumAll ? 0x1a9f17e0 : 0x1a9f07e0); // cset w0, eq or ne
    emit(c, Push);
    c.type = Bool;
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
            else if (type == Int || type == I32 || type == U32 || type == Rune) shift = 2;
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

// Darwin starts a worker with only x0. Pass the callback, argument and
// shared V startup frame together. On success only the new thread owns them.
GPU_NOINLINE void create_worker(LOCAL Builder &c, uint fn) {
    uint release = c.b.functions[fn].body;
    // A callback supplied through a V parameter can still be nil.
    emit(c, 0xb5000062); // cbnz x2, allocate
    emit(c, 0x528002c0); // mov w0, #EINVAL
    uint invalid = c.pc;
    emit(c, Branch);
    emit(c, 0xa9bf07e0); // stp x0, x1, [sp, #-16]!
    emit(c, 0xa9bf0fe2); // stp x2, x3, [sp, #-16]!
    emit(c, 0xd2800300); // mov x0, #24
    library_call(c, CallMalloc);
    uint nomem = c.pc;
    emit(c, 0xb4000000); // cbz x0, nomem
    emit(c, 0xa8c10fe2); // ldp x2, x3, [sp], #16
    emit(c, 0xa9000c02); // stp x2, x3, [x0]
    emit(c, 0xf900081c); // str x28, [x0, #16]
    emit(c, 0xaa0003e3); // mov x3, x0
    emit(c, 0xa94007e0); // ldp x0, x1, [sp]
    emit(c, 0xf90003e3); // str x3, [sp]
    emit(c, 0x10000042); // adr x2, entry
    emit(c, Branch | 10);
    emit(c, 0xa9bf7bfc); // entry: stp x28, x30, [sp, #-16]!
    emit(c, 0xf940081c); // ldr x28, [x0, #16]
    emit(c, 0xa9400410); // ldp x16, x1, [x0]
    emit(c, 0xa9bf07f0); // stp x16, x1, [sp, #-16]!
    emit_call(c, release);
    emit(c, 0xa8c103f0); // ldp x16, x0, [sp], #16
    emit(c, 0xd63f0200); // blr x16
    emit(c, 0xa8c17bfc); // ldp x28, x30, [sp], #16
    emit(c, 0xd65f03c0); // ret
    emit_call(c, fn);
    emit(c, 0x34000100); // cbz w0, done
    emit(c, 0xb9000be0); // str w0, [sp, #8]
    emit(c, 0xf94003e0); // ldr x0, [sp]
    emit_call(c, release);
    emit(c, 0xb9400be0); // ldr w0, [sp, #8]
    emit(c, Branch | 3);
    if (!c.error) c.b.code[nomem] |= (c.pc - nomem) << 5;
    emit(c, 0x910043ff); // nomem: add sp, sp, #16
    emit(c, 0x52800180); // mov w0, #ENOMEM
    emit(c, 0x910043ff); // done: add sp, sp, #16
    if (!c.error) c.b.code[invalid] |= c.pc - invalid;
}

// A void call is a statement only at the top level of an or block.
// Arguments, operators and groups inside the block still require a value.
GPU bool in_fallback(LOCAL Operator *ops, uint depth) {
    return depth && (ops[depth-1].kind == Fallback || ops[depth-1].kind == ErrorFallback);
}

// A call that is the entire value of a return passes its error on without a marker. It
// can end an 'or' or unsafe block in that value. The cursor is at the closing parenthesis.
GPU_NOINLINE bool tail_call(LOCAL Builder &c, LOCAL Operator *ops, uint depth) {
    GLOBAL Token *t = c.b.tokens;
    uint i = c.i+1;
    while (depth) {
        uint op = ops[--depth].kind;
        if (op == FallbackReturn) return t[i].kind == ';' || t[i].kind == '}';
        if (op != UnsafeExpr && ((op != Fallback && op != ErrorFallback) || c.fallible == '?')) return false;
        i += t[i].kind == ';';
        if (t[i++].kind != '}') return false;
    }
    return c.tail && (t[i].kind == ';' || t[i].kind == '}');
}

// The program can declare the C functions that builtin sources call with other widths.
GPU_NOINLINE bool builtin_argument(LOCAL Builder &c, uint param) {
    if (!library_file(c.b, c.file)) return false;
    bool number = signed_type(param) || unsigned_type(param);
    return number ? signed_type(c.type) || unsigned_type(c.type) : pointer_type(param) && pointer_type(c.type);
}

// Pointers to bytes convert to each other, and pointers to 32-bit integers do. C functions also
// take a zero for a pointer, and convert between &int and pointers to other numbers.
GPU_NOINLINE bool pointer_argument(LOCAL Builder &c, uint param, bool external) {
    if (c.literal == c.i && !c.literal_value && c.type == Int && external) return value_pointer(param);
    uint to = param == CStr ? uint(U8) : scalar_pointee(param), from = c.type == CStr ? uint(U8) : scalar_pointee(c.type);
    if (!sequence_index(from) || !(sequence_index(to) || to == F64)) return false;
    if (external && ((to == Int && from != Int) || (from == Int && param != CStr))) return true;
    if (!external && param == CStr && from == I8) return false;
    uint shift = integer_shift(from);
    return to != F64 && to != Int && from != Int && (!shift || shift == 2) && shift == integer_shift(to);
}

// print, eprint and panic convert their argument to a string.
GPU_NOINLINE uint text_argument(LOCAL Builder &c, Function f) {
    if (f.external || string_alias(c.type) || !library_file(c.b, f.file) ||
        (!word(c.b, f.name, "print") && !word(c.b, f.name, "eprint") && !word(c.b, f.name, "panic"))) return 0;
    pop_value(c, 0);
    uint err = text_value(c, c.type);
    emit(c, Push);
    c.type = Str;
    return err;
}

// Return all results of a call in x0..x7. Their types must be those of this function.
GPU_NOINLINE uint forward_results(LOCAL Builder &c, uint fn) {
    Function from = c.b.functions[fn], to = c.b.functions[c.function_id];
    if (!to.second || c.type != to.result) return 18;
    uint i = from.name + from.second, j = to.name + to.second;
    for (;;) {
        uint type = read_type(c.b, i, false, from.file);
        if (!type || type != read_type(c.b, j, false, c.file) ||
            c.b.tokens[i].kind != c.b.tokens[j].kind) return 18;
        if (c.b.tokens[i].kind == ')') break;
        i++;
        j++;
    }
    pop_value(c, 0);
    c.tail = TailResults;
    return c.error;
}

GPU_NOINLINE uint box_value(LOCAL Builder &c, uint dest, bool stacked);

GPU_NOINLINE uint optional_of(uint type) {
    if (type == Int) return OptionalInt;
    if (type == Wide) return OptionalWide;
    if (type == U64) return OptionalU64;
    if (type == U32) return OptionalU32;
    if (type == Bool) return OptionalBool;
    if (type == Str) return OptionalString;
    if (type == ErrorValue) return OptionalError;
    if (integer_alias(type)) return OptionalAlias + (type & 65535);
    if (sum_value(type)) return OptionalSum + sum_id(type);
    if (enum_type(type)) return type == ChanState ? uint(Void) : OptionalEnum + (type - EnumBase);
    if (type >= Record && type < Reference) return OptionalRecord + (type - Record);
    uint elem = type - ArrayUnit;
    if (!array_type(type) || fixed_length(type) || named_bytes(type)) return Void;
    if (elem && elem < OptionalRecord) return OptionalArray + elem;
    if (elem >= Record && elem < Reference) return OptionalRecordArray + record_id(elem);
    return enum_type(elem) ? OptionalEnumArray + (elem - EnumBase) : uint(Void);
}

// Turn the result of a call to a function that returns ?T into a value of that type, or into a
// bool if the source compares it with none.
GPU_NOINLINE void unwrap_optional(LOCAL Builder &c);

// Whether '?' or '!' after a value can pass a failure on. In main() and the function literals
// there it ends the program.
GPU_NOINLINE bool propagates(LOCAL Builder &c, uint kind) {
    if (c.fallible) return c.fallible == kind;
    if (c.in_defer) return false;
    Function f = c.b.functions[c.function_id], entry = c.b.functions[c.b.state->entry];
    return c.function_id == c.b.state->entry ||
           (literal_function(c.b, f) && f.file == entry.file && f.name > entry.body && f.name < entry.end);
}

// Leave the function with a failure, unless the branch to skip that is taken. The failure is the
// error in x8 of a call, or what vgpu_missing() and vgpu_unset() describe.
enum { MissingKey = 0, MissingItem, MissingValue, FailedCall, MissingSlice };
GPU_NOINLINE uint propagate(LOCAL Builder &c, uint kind, uint branch, uint failure) {
    uint success = c.pc;
    emit(c, branch);
    bool call = failure == FailedCall && kind == '!';
    if (call ? !c.fallible : c.fallible != '?') {
        // End the program, or make an error for the caller.
        uint id = library_function(c, call ? "panic" : c.fallible ? "vgpu_missing" : "vgpu_unset", Token{});
        if (c.error) return c.error;
        if (id == c.b.state->capacity) return 9;
        if (call) {
            emit(c, 0xaa0803e0); // mov x0, x8
            error_property(c, true);
        } else emit(c, 0x52800000 | ((failure == FailedCall ? uint(MissingValue) : failure) << 5)); // mov w0, #failure
        emit_call(c, id);
        if (c.fallible) emit(c, 0xaa0003e8); // mov x8, x0
    } else if (!call) emit(c, 0xd2800028); // mov x8, #1
    if (c.fallible) {
        emit(c, 0x52800020); // mov w0, #1
        leave(c);
    }
    if (c.pc - success >= (1u << 18)) return 11;
    if (!c.error) c.b.code[success] |= (c.pc - success) << 5;
    return c.error;
}

// Pass on that the optional value at the top of the stack is none. The cursor is at the '?'.
GPU_NOINLINE uint propagate_none(LOCAL Builder &c) {
    bool boxed = boxed_optional(c.type);
    pop_value(c, 0);
    if (boxed) unwrap_optional(c);
    uint err = propagate(c, '?', boxed ? 0xb5000001 : 0xb5000000, MissingValue); // cbnz presence, success
    if (err) return err;
    c.type = optional_payload(c.b.functions, c.type);
    emit(c, Push);
    c.i++;
    return c.error;
}

// Whether the '!' at the token passes on that an index before it has no element.
GPU_NOINLINE bool index_marker(LOCAL Builder &c, uint i) {
    return c.b.tokens[i].kind == '!' && !word(c.b, i+1, "in") && !word(c.b, i+1, "is") && propagates(c, '!');
}

GPU_NOINLINE uint optional_result(LOCAL Builder &c) {
    uint op = c.b.tokens[c.i+1].kind;
    if ((op == Eq || op == Ne) && word(c.b, c.i+2, "none")) {
        emit(c, 0xf100011f); // cmp x8, #0
        emit(c, op == Eq ? 0x1a9f07e0 : 0x1a9f17e0);
        c.result = Bool;
        c.i += 2;
        return c.error;
    }
    uint type = optional_of(c.result);
    if (!type) return 19;
    uint success = c.pc;
    emit(c, 0xb4000008); // cbz x8, success
    emit(c, 0xd2800000); // mov x0, #0 (none)
    uint none = c.pc;
    emit(c, Branch);
    if (c.error) return c.error;
    c.b.code[success] |= (c.pc - success) << 5;
    c.type = c.result;
    uint err = box_value(c, type, false);
    if (err || c.error) return err ? err : c.error;
    c.b.code[none] |= c.pc - none;
    c.result = type;
    return 0;
}

// Register the callback in x0 for the end of the process, when x28 does not point to
// the startup constants any more: __cxa_atexit() passes a record with both to the handler.
GPU_NOINLINE void exit_binding(LOCAL Builder &c, uint fn) {
    emit(c, Push);
    emit(c, 0xd2800200); // mov x0, #16
    library_call(c, CallMalloc);
    emit(c, 0xaa0003e1); // mov x1, x0
    emit(c, Pop);
    emit(c, 0xa9007020); // stp x0, x28, [x1]
    emit(c, 0xd2800002); // mov x2, #0
    emit(c, 0x10000040); // adr x0, entry
    emit(c, Branch | 6);
    emit(c, 0xa9bf7bfc); // entry: stp x28, x30, [sp, #-16]!
    emit(c, 0xa9407010); // ldp x16, x28, [x0]
    emit(c, 0xd63f0200); // blr x16
    emit(c, 0xa8c17bfc); // ldp x28, x30, [sp], #16
    emit(c, 0xd65f03c0); // ret
    emit_call(c, fn);
}

// The arguments are in x0, x1 and x2. Every atomic operation is sequentially consistent.
GPU_NOINLINE void intrinsic_call(LOCAL Builder &c, Function f) {
    uint code = intrinsic(c.b, f.name), op = code & 255;
    if (op == NoEffect) return;
    if (op == LockKind) { emit(c, 0x52800000); return; } // Darwin has one kind
    if (op == Yield) { emit(c, 0xd503203f); return; }
    if (op == Fence) { emit(c, 0xd5033bbf); return; } // dmb ish
    if (op >= LeadingZeros) {
        uint wide = (op - LeadingZeros) & 1 ? 0x80000000u : 0;
        if (op >= OneBits) {
            emit(c, wide ? 0x9e670000 : 0x1e270000); // fmov d0, x0
            emit(c, 0x0e205800); // cnt v0.8b, v0.8b
            emit(c, 0x2e303800); // uaddlv h0, v0.8b
            emit(c, 0x1e260000); // fmov w0, s0
            return;
        }
        if (op >= TrailingZeros) emit(c, 0x5ac00000 | wide); // rbit
        emit(c, 0x5ac01000 | wide); // clz
        return;
    }
    uint size = intrinsic_width(c.b, f, code) << 30;
    if (op == AtomicLoad) emit(c, 0x08dffc00 | size); // ldar x0, [x0]
    else if (op == AtomicStore) emit(c, 0x089ffc01 | size); // stlr x1, [x0]
    else if (op == AtomicExchange) emit(c, 0x38e18000 | size); // swpal x1, x0, [x0]
    else if (op == AtomicStrong || op == AtomicWeak) {
        emit(c, 0x39400023 | size); // ldr x3, [x1]
        emit(c, 0xaa0303e4); // mov x4, x3
        emit(c, 0x08e3fc02 | size); // casal x3, x2, [x0]
        emit(c, 0xeb04007f); // cmp x3, x4
        emit(c, 0x54000040); // b.eq done
        emit(c, 0x39000023 | size); // str x3, [x1]
        emit(c, 0x1a9f17e0); // done: cset w0, eq
    } else {
        if (op == AtomicSub || op == FetchSub) emit(c, 0xcb0103e1); // neg x1, x1
        if (op == FetchAnd) emit(c, 0xaa2103e1); // mvn x1, x1
        uint update = op == FetchOr ? 0x3000 : op == FetchAnd ? 0x1000 : 0;
        emit(c, 0x38e10000 | update | size); // ldaddal, ldsetal, ldclral x1, x0, [x0]
    }
}

GPU bool statement_end(Input b, uint i);
GPU_NOINLINE uint finish_call(LOCAL Builder &c, uint fn, LOCAL Operator *ops, LOCAL uint &depth,
                     bool statement, bool through_pointer = false, uint payload = 0) {
    c.result = payload ? payload : uint(c.b.functions[fn].result);
    if (c.b.functions[fn].attributes & Disabled) return c.error;
    if ((c.b.functions[fn].attributes & RequiresUnsafe) && !c.unsafe_depth &&
        !(c.b.functions[c.function_id].attributes & RequiresUnsafe)) return 21;
    uint count = c.b.functions[fn].argc;
    if (c.slices) sync_slices(c, depth, false);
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
        // The receiver slot is at offset zero in the interface box. The address of an
        // object that the interface only refers to is tagged.
        if (sig.mut_args & 1) {
            emit(c, 0xf9400011); // ldr x17, [x0]
            emit(c, 0x36000090); // tbz w16, #0, mutable
            emit(c, 0xd1000610); // sub x16, x16, #1
            emit(c, 0x927ffa20); // and x0, x17, #-2
            emit(c, Branch | 3);
            emit(c, 0xf240023f); // mutable: tst x17, #1
            emit(c, 0x9a801220); // csel x0, x17, x0, ne
        } else {
            emit(c, 0xf9400000); // ldr x0, [x0]
            emit(c, 0x927ff800); // and x0, x0, #-2
        }
        if (sig.argc > 16) emit(c, 0xf90003e0 | offset);
        emit(c, 0xd63f0200); // blr x16
    } else if (c.b.functions[fn].kind == FloatBinding) {
        // Darwin allocates integer and FP argument registers independently.
        // Compact x0..x7 in order so later sources are still intact.
        Function binding = c.b.functions[fn];
        uint fp = 0;
        for (uint j = 0; j < count; j++) {
            uint type = param_type(c.b, binding, j);
            if (float_type(type)) {
                emit(c, (type == F64 ? 0x9e670000 : 0x1e270000) | (j << 5) | fp);
                fp++;
            } else if (fp) emit(c, 0xaa0003e0 | (j << 16) | (j-fp));
        }
        emit_call(c, fn);
    } else if (c.b.functions[fn].kind == ExitBinding) {
        exit_binding(c, fn);
    } else if (c.b.functions[fn].kind == WorkerCreate) {
        create_worker(c, fn);
    } else if (c.b.functions[fn].kind == IntrinsicOp) {
        intrinsic_call(c, c.b.functions[fn]);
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
        if (float_type(result)) float_result(c, result);
        else narrow_integer(c, c_slot_type(result));
    }
    if (c.slices) sync_slices(c, depth, true);
    c.diverged = c.b.functions[fn].attributes & NoReturn;
    uint kind = error_kind(c.b.functions[fn]);
    if (payload && c.b.tokens[c.i+1].kind == '?') kind = '?';
    if (!kind) return c.error;
    if (c.guard && !depth && c.b.tokens[c.i+1].kind == '{') {
        if (!c.result) return 19;
        c.guard = kind; // the success flag is in x8, independent of the value in x0
        return c.error;
    }
    if (word(c.b, c.i+1, "or") && c.b.tokens[c.i+2].kind == '{') {
        bool discard = (statement && !depth) ||
                       (!c.result && in_fallback(ops, depth));
        if (discard && c.b.tokens[c.i+3].kind == '}') {
            c.i += 3; // Discard both success and failure for a statement with or {}.
            return c.error;
        }
        // statements() compiles the block after a call with several results.
        if (depth == 64 || (c.b.functions[fn].second && (depth || c.or_site != 1)) ||
            (!c.result && !discard)) return 19;
        uint op = kind == '!' ? ErrorFallback : Fallback;
        ops[depth++] = Operator{op, c.result, c.pc};
        emit(c, 0xb4000008); // cbz x8, success
        if (op == ErrorFallback) {
            // Save err across any calls in the fallback expression.
            if (c.locals == c.slots) return 11;
            emit(c, Store | (c.locals << 10) | 8);
            c.names[c.locals] = c.i+1; // the or keyword cannot name a local
            c.types[c.locals] = ErrorValue;
            c.writable[c.locals++] = false;
        }
        c.i += 3;
        return c.error;
    }
    if (kind == '?' && c.result && !(statement && !depth) &&
        (!c.b.functions[fn].second || c.b.tokens[c.i+1].kind == Eq || c.b.tokens[c.i+1].kind == Ne) && c.b.tokens[c.i+1].kind != '?' && !(c.fallible == kind && tail_call(c, ops, depth))) return optional_result(c);
    // V ignores the failure of a call that is a statement of its own.
    if (statement && !depth && statement_end(c.b, c.i+1) && !tail_call(c, ops, depth)) return c.error;
    if (!propagates(c, kind)) return 19;
    if (c.b.tokens[c.i+1].kind == kind) c.i++;
    else if (c.fallible != kind || !tail_call(c, ops, depth)) return 19;
    else if (!c.result && !depth) c.tail = TailVoid;
    return propagate(c, kind, 0xb4000008, FailedCall); // cbz x8, success
}

GPU uint concrete_function(LOCAL Builder &c, uint fn, uint name) {
    if (c.b.functions[fn].kind == FunctionTemplate) return c.b.state->capacity;
    if (c.b.functions[fn].kind == RecordTemplate) return concrete_record(c.b, c.b.functions[fn], c.i);
    if (c.b.functions[fn].specialization != TypeParam) return fn;
    // infer_instance() replaces the template when an argument has a type parameter.
    if (c.b.tokens[name+1].kind == '(' && c.b.functions[fn].kind == Plain && c.b.functions[fn].argc) return fn;
    if (!generic_call(c.b, name)) return c.b.state->capacity;
    uint argument = scalar_type(c.b, name+2, c.b.functions[c.function_id]);
    c.i += 3;
    return instance_id(c.b, fn, argument);
}

// Select the instance of a generic call from the type of the argument at the index.
GPU_NOINLINE uint infer_instance(LOCAL Builder &c, uint fn, uint index) {
    uint param = param_type(c.b, c.b.functions[fn], index), type = c.type;
    if (param == ArrayUnit + TypeParam && array_type(type) && !fixed_length(type)) type = element_type(type);
    else if (param >= MapBase && param < NestedMapBase && (param - MapBase) % MapKeyUnit == TypeParam &&
             type >= MapBase && type < NestedMapBase && (type - MapBase) / MapKeyUnit == (param - MapBase) / MapKeyUnit)
        type = (type - MapBase) % MapKeyUnit;
    else if (param != TypeParam) return fn;
    return type < 128 ? instance_id(c.b, fn, type) : c.b.state->capacity;
}

// Transfer arguments to heap slots before starting a pthread. The inline
// entry stub restores the V startup frame and calls the target with the
// same register or stack convention as an ordinary direct call.
// A function value is below its arguments on the expression stack. The cursor is at the
// closing parenthesis. A statement that discards the handle leaves no type.
GPU_NOINLINE uint spawn_call(LOCAL Builder &c, uint id, bool pointer, bool statement) {
    Function f = c.b.functions[id];
    uint type = handle_type(ThreadBase, f.result);
    bool detached = statement && c.b.tokens[c.i+1].kind != '.';
    if (!type || (f.kind != Plain && f.kind != Method && f.kind != Signature) || f.external || f.second ||
        error_kind(f) || (f.attributes & ~PackedArgs)) return 18;
    uint n = f.argc;
    emit(c, 0xd2800000 | ((n+2) << 8)); // mov x0, #8*(n+2)
    library_call(c, CallMalloc);
    emit(c, 0xf900001c); // str x28, [x0]
    for (uint j = n; j; j--) {
        emit(c, Pop | 1);
        emit(c, 0xf9000001 | (j << 10));
    }
    if (pointer) {
        emit(c, Pop | 1);
        emit(c, 0xf9000001 | ((n+1) << 10));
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
    if (pointer) {
        emit(c, 0xf9400210 | ((n+1) << 10)); // ldr x16, [x16, #function]
        call_value(c);
    } else emit_call(c, id);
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
    else emit(c, Push);
    c.type = detached ? uint(Void) : type;
    c.i++;
    return c.error;
}

GPU bool spawned(LOCAL Operator *ops, LOCAL uint &depth) {
    if (!depth || ops[depth-1].kind != SpawnTarget) return false;
    depth--;
    return true;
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
    uint shift = element_shift(array_of(handle_payload(element_type(c.type))));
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
    emit(c, 0x91002023); // add x3, x1, #8
    emit(c, indexed_store(shift, 0, 3, 2));
    emit(c, 0x91000442);
    emit(c, 0xf90007e2);
    emit(c, Branch | ((loop - c.pc) & 0x3ffffff));
    if (!c.error) c.b.code[done] |= (c.pc - done) << 5;
    emit(c, Pop);
    emit(c, 0x910043ff);
}

GPU_NOINLINE uint default_value(LOCAL Builder &c, uint type);
GPU uint value_expression(LOCAL Builder &c, uint expected = Void);

// The operations of channels are functions of builtin/channel.v. The arguments are in registers.
GPU_NOINLINE uint channel_call(LOCAL Builder &c, LITERAL const char *name) {
    uint id = library_function(c, name, Token{});
    if (c.error) return c.error;
    if (id == c.b.state->capacity) return 9;
    emit_call(c, id);
    return c.error;
}

// The capacity is in x0.
GPU_NOINLINE uint make_channel(LOCAL Builder &c) {
    emit(c, 0xd35ffc01); // lsr x1, x0, #31
    emit(c, 0xb4000041); // require a nonnegative 31-bit capacity
    emit(c, 0xd4200020);
    return channel_call(c, "vgpu_channel_new");
}

// The channel is on the stack. A plain receive from a closed channel has the default value of
// the elements. 'or', '?', '!' and a guard use the error of the channel. The cursor is after
// the channel, and depth grows if an 'or' block starts.
GPU_NOINLINE uint receive(LOCAL Builder &c, LOCAL Operator *ops, LOCAL uint &depth) {
    GLOBAL Token *t = c.b.tokens;
    if (!channel_type(c.type)) return 18;
    uint payload = handle_payload(c.type), k = t[c.i].kind;
    pop_value(c, 0);
    if ((word(c.b, c.i, "or") && t[c.i+1].kind == '{') || k == '?' || (k == '!' && t[c.i+1].kind != Name) ||
        (c.guard && !depth && k == '{')) {
        uint id = library_function(c, "vgpu_channel_receive", Token{}), before = depth;
        if (c.error) return c.error;
        if (id == c.b.state->capacity) return 9;
        c.i--;
        uint err = finish_call(c, id, ops, depth, false, false, payload);
        if (err || before != depth) return err;
        c.i++;
    } else {
        uint err = channel_call(c, "vgpu_channel_receive");
        if (err) return err;
        uint open = c.pc;
        emit(c, 0xb4000008); // cbz x8, open
        err = default_value(c, payload);
        if (err) return err;
        if (c.error) return c.error;
        c.b.code[open] |= (c.pc - open) << 5;
    }
    c.type = payload;
    emit(c, Push);
    return c.error;
}

// ch.len, ch.cap, ch.closed and ch.close(). The cursor is at the period.
GPU_NOINLINE uint channel_member(LOCAL Builder &c, LOCAL Operator *ops, LOCAL uint &depth, bool statement) {
    bool call = c.b.tokens[c.i+2].kind == '(';
    uint err = 9;
    if (call) {
        if (!word(c.b, c.i+1, "close")) return 9;
        if (!statement && !in_fallback(ops, depth)) return 9;
        uint id = library_function(c, "vgpu_channel_close", Token{});
        if (c.error) return c.error;
        if (id == c.b.state->capacity) return 9;
        c.i += 3;
        c.type = Void;
        if (c.b.tokens[c.i].kind != ')') {
            if (depth == 64) return 11;
            ops[depth++] = Operator{Invoke, id, 1};
            return 0;
        }
        c.i++;
        make_array(c, 0);
        emit(c, 0xaa0003e1); // mov x1, x0
        pop_value(c, 0);
        emit_call(c, id);
        return c.error;
    }
    pop_value(c, 0);
    c.type = Int;
    if (word(c.b, c.i+1, "len")) err = channel_call(c, "vgpu_channel_len");
    else if (word(c.b, c.i+1, "cap")) err = channel_call(c, "vgpu_channel_cap");
    else if (word(c.b, c.i+1, "closed")) {
        err = channel_call(c, "vgpu_channel_closed");
        c.type = Bool;
    }
    if (err) return err;
    emit(c, Push);
    c.i += 2;
    return c.error;
}

// Both values and immutable borrows use one pointer to a tag and payload.
// Reassignment replaces the box so copies keep their previous variant.
GPU_NOINLINE uint box_sum(LOCAL Builder &c, uint dest, bool stacked) {
    // A reference to the sum has the same box, which does not change.
    if (sum_type(c.type) && sum_id(c.type) == sum_id(dest)) c.type = dest;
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
GPU_NOINLINE bool needs_address(Input b, Function f);
GPU_NOINLINE uint box_interface(LOCAL Builder &c, uint dest, bool stacked) {
    if (c.type == dest) return 0;
    if (c.type < Record || c.type >= ArrayUnit) return 18;
    Function decl = c.b.functions[dest - InterfaceBase];
    uint owner = record_id(c.type);
    // V copies a struct into an interface. Methods with a reference receiver write to the copy.
    bool copied = false;
    for (uint j = 0; c.type < Reference && !copied && j < decl.argc; j++) {
        uint slot = function_slot(c.b, c.b.functions[decl.body+j].name, MethodScope + owner, false);
        if (slot == table_size(c.b) || !c.b.object[slot]) return 18;
        copied = needs_address(c.b, c.b.functions[c.b.object[slot]-1]);
    }
    if (copied) {
        if (stacked) pop_value(c, 0);
        copy_record(c, c.type);
        emit(c, Push);
    } else if (!stacked) emit(c, Push);
    emit(c, 0x52800000 | ((uint(decl.argc)+1) << 8)); // bytes = 8 * (1 + methods)
    library_call(c, CallMalloc);
    emit(c, Pop | 2);
    if (record_ref(c.type)) emit(c, 0xb2400042); // orr x2, x2, #1
    emit(c, 0xf9000002); // str x2, [x0]
    emit(c, 0xaa0003e1); // mov x1, x0
    for (uint j = 0; j < decl.argc; j++) {
        Function sig = c.b.functions[decl.body+j];
        uint slot = function_slot(c.b, sig.name, MethodScope + owner, false);
        if (slot == table_size(c.b) || !c.b.object[slot]) return 18;
        uint id = c.b.object[slot]-1;
        Function method = c.b.functions[id];
        if (method.kind != Method || method.argc != sig.argc || method.result != sig.result ||
            error_kind(method) != error_kind(sig) || method.second ||
            method.specialization || (method.attributes & ~sig.attributes)) return 18;
        // Only the receiver may be read-only where the interface allows mutation.
        if (method.mut_args != sig.mut_args && method.mut_args != (sig.mut_args & ~1u)) return 18;
        for (uint k = 1; k < sig.argc; k++)
            if (param_type(c.b, sig, k) != param_type(c.b, method, k)) return 18;
        function_address(c, id);
        // A read-only method can implement a mutable signature. Tag its aligned
        // code address so dispatch can pass the value instead of its slot.
        if ((sig.mut_args & 1) && !(method.mut_args & 1)) emit(c, 0x91000400); // add x0, x0, #1
        emit(c, 0xf9000020 | (sig.body << 10)); // str x0, [x1, #method]
    }
    emit(c, 0xaa0103e0); // mov x0, x1
    if (stacked) emit(c, Push);
    c.type = dest;
    return c.error;
}

// V converts between all integer types implicitly and truncates like a cast, but it does not
// take a negative literal for an unsigned value. It also converts int to f64, and f32 and f64.
GPU_NOINLINE bool convert_number(LOCAL Builder &c, uint dest, bool stacked, bool argument = false) {
    uint from = underlying_integer(c.type), to = underlying_integer(dest);
    if (from == to) return false;
    bool integers = sequence_index(from) && sequence_index(to);
    if (integers ? unsigned_type(to) && negative_literal(c) :
        !float_type(to) || !(float_type(from) || (argument ? sequence_index(from) : from == Int && to == F64)))
        return false;
    if (stacked) pop_value(c, 0);
    if (integers) store_width(c, to);
    else {
        float_operand(c, from, to, 0);
        float_result(c, to);
    }
    if (stacked) emit(c, Push);
    c.type = dest;
    return true;
}

// Whether the value fits a map key, after a conversion between number types. Any pointer is a voidptr key.
GPU_NOINLINE bool key_operand(LOCAL Builder &c, uint key, bool stacked) {
    if (c.type != Rune) convert_number(c, key, stacked);
    return underlying_integer(c.type) == underlying_integer(key) || (key == Opaque && pointer_type(c.type));
}

// Give the value in x0 and the values of earlier arms, which have a type, the same type. Nil and
// none take the type of another arm.
GPU_NOINLINE bool join_type(LOCAL Builder &c, LOCAL uint &type) {
    if (c.type == type) return true;
    if (type == Nil ? pointer_type(c.type) : type == NoneValue && optional_payload(c.b.functions, c.type)) type = c.type;
    else if (c.type == Nil ? pointer_type(type) : c.type == NoneValue && optional_payload(c.b.functions, type)) c.type = type;
    else if (callback_type(type) && callback_type(c.type) && assignable(c.b, type, c.type)) c.type = type;
    else if (!convert_number(c, type, false)) {
        // An alias in one arm and its parent type in another give the alias.
        uint base = underlying_integer(type);
        if (!sequence_index(base) || base != underlying_integer(c.type)) return false;
        if (!integer_alias(type)) type = c.type;
        c.type = type;
    }
    return c.type == type;
}

// A call is stricter than an assignment. A number converts only to a type that keeps its value,
// or to rune, unless it is an untyped literal.
GPU_NOINLINE uint convert_argument(LOCAL Builder &c, uint param) {
    uint from = underlying_integer(c.type), to = underlying_integer(param);
    bool source = sequence_index(from);
    if (from == to || !(source || float_type(from)) || !(sequence_index(to) || float_type(to))) return 0;
    if (c.literal != c.i && !(c.b.tokens[c.i-1].kind == RuneLit && source && !float_type(to))) {
        uint a = from == Int ? 2 : integer_shift(from), b = to == Int ? 2 : integer_shift(to);
        bool fits = float_type(to) ? (source ? a < 3 && from != Rune : to == F64) : !source ? false :
                    to == Wide ? true : from == Wide ? false : to == Rune ? true : from == Rune ? to == U8 :
                    unsigned_type(from) ? a < b : signed_type(to) && a <= b;
        if (!fits) return 10;
    }
    convert_number(c, param, true, true);
    return c.error;
}

// Copy a fixed array where an array with the same elements is expected.
GPU_NOINLINE bool unfix_array(LOCAL Builder &c, uint dest, bool stacked) {
    if (!array_type(dest) || fixed_length(dest) || !fixed_length(c.type) ||
        dest != ArrayUnit + element_type(c.type)) return false;
    if (!stacked) emit(c, Push);
    emit(c, Push | 31); // from zero
    slice_sequence(c, false, false);
    if (stacked) emit(c, Push);
    return true;
}

GPU_NOINLINE uint box_value(LOCAL Builder &c, uint dest, bool stacked) {
    if (fixed_length(c.type) && unfix_array(c, dest, stacked)) return c.error;
    if (convert_number(c, dest, stacked)) return c.error;
    // Strings are already non-null pointers. Box integers and enums so zero
    // remains distinguishable from the null pointer representing none.
    uint payload = boxed_optional(dest) ? optional_payload(c.b.functions, dest) : Void;
    if (payload) convert_number(c, payload, stacked);
    if (payload && (c.type == payload || c.type == underlying_integer(payload) ||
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
    // A sum already has a non-null box, even for a zero payload.
    if (optional_sum(dest) && c.type != dest && c.type != NoneValue)
        return box_sum(c, optional_payload(c.b.functions, dest), stacked);
    if (interface_type(dest)) return box_interface(c, dest, stacked);
    if (sum_value(dest)) return box_sum(c, dest, stacked);
    if (dest == ErrorValue && c.type >= Record && c.type < Reference) {
        if (stacked) pop_value(c, 0);
        uint err = box_error(c);
        if (err) return err;
        if (stacked) emit(c, Push);
    }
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
    if (c.type == Str || string_alias(c.type)) {
        short_text(c, 0);
    } else if (fixed_length(c.type)) zero_array(c, c.type);
    else if (array_type(c.type)) make_array(c, 0);
    else if (c.type >= Record) emit_call(c, c.type - Record);
    else emit(c, 0x52800000);
    return box_sum(c, type, false);
}

// The first token of the path 'name(.name)*' that ends at a token, or zero for another operand.
GPU uint path_start(Input b, uint end) {
    GLOBAL Token *t = b.tokens;
    if (t[end].kind != Name) return 0;
    while (t[end-1].kind == '.' && t[end-2].kind == Name) end -= 2;
    return t[end-1].kind == '.' && t[end-2].kind != '.' ? 0 : end;
}

// Whether the path at a token is the one from start to end, or begins with it.
GPU_NOINLINE bool same_path(Input b, uint path, uint start, uint end, bool prefix) {
    GLOBAL Token *t = b.tokens;
    for (;; path += 2, start += 2) {
        if (!same(b, path, start)) return false;
        bool more = t[path+1].kind == '.' && t[path+2].kind == Name;
        if (start == end) return prefix || !more;
        if (!more) return false;
    }
}

GPU bool live_view(LOCAL Builder &c, uint slot) {
    uint id = c.names[slot];
    return (id & View) && !(id & (31*ViewEnd));
}

GPU_NOINLINE bool has_method(Input b, uint name, uint owner) {
    uint slot = function_slot(b, name, MethodScope + owner, false);
    return slot != table_size(b) && b.object[slot];
}

// x0 is the error at a path. Use the struct in it after 'err is T' where the source needs one.
GPU_NOINLINE void cast_error(LOCAL Builder &c, uint start, uint end, uint want, bool method) {
    Input b = c.b;
    if (method && (word(b, end+2, "msg") || word(b, end+2, "code") || word(b, end+2, "str"))) return;
    bool member = b.tokens[end+1].kind == '.', named = b.tokens[start-1].kind == Declare;
    // Each 'or' block has its own err.
    int owner = expression_local(c, b.tokens[start]);
    for (uint j = uint(owner+1); j < c.locals; j++) {
        if (!live_view(c, j) || c.writable[j] >= ViewElse || c.types[j] < Record || c.types[j] >= Reference ||
            !same_path(b, c.names[j] & (ViewEnd-1), start, end, false) ||
            !(member || named || want == c.types[j])) continue;
        emit(c, 0xf9401400); // ldr x0, [x0, #40]
        c.type = c.types[j];
        return;
    }
}

// x0 is the option with a payload type. Get the payload if a smart cast after a comparison with
// none has it.
GPU_NOINLINE void cast_option(LOCAL Builder &c, uint start, uint end, uint payload, uint want) {
    GLOBAL Token *t = c.b.tokens;
    uint next = t[end+1].kind;
    if ((next == Eq || next == Ne) && word(c.b, end+2, "none")) return;
    if (want == c.type && (next == ',' || next == ')' || next == ';' || next == '}' || next == ']')) return;
    for (uint j = 0; j < c.locals; j++) {
        if (!live_view(c, j) || (c.names[j] & ViewSet) || c.writable[j] >= ViewElse || c.types[j] != payload ||
            !same_path(c.b, c.names[j] & (ViewEnd-1), start, end, false)) continue;
        if (boxed_optional(c.type)) emit(c, 0xf9400000); // ldr x0, [x0]
        c.type = payload;
        return;
    }
}

// x0 is the value of the path that ends at a token. Replace a sum by the payload if the code
// runs only for one of its variants. want is the type that the context has for a whole value.
GPU_NOINLINE void smart_cast(LOCAL Builder &c, uint end, uint want) {
    uint start = path_start(c.b, end);
    if (!start) return;
    // Another test or cast of the path has to see the sum.
    bool test = word(c.b, end+1, "is") || word(c.b, end+1, "as") ||
                (c.b.tokens[end+1].kind == '!' && word(c.b, end+2, "is"));
    uint next = c.b.tokens[end+1].kind;
    bool subject = word(c.b, start-1, "match") && next == '{';
    if (uint payload = optional_payload(c.b.functions, c.type)) cast_option(c, start, end, payload, want);
    if (optional_payload(c.b.functions, want)) want = optional_payload(c.b.functions, want);
    if (sum_type(want) && sum_id(want) == sum_id(c.type) && (sum_ref(want) || !sum_ref(c.type)) &&
        (next == ',' || next == ')' || next == ';' || next == '}' || next == ']')) return;
    // Use a method of the sum if the variant does not have one.
    bool method = next == '.' && c.b.tokens[end+2].kind == Name && c.b.tokens[end+3].kind == '(';
    if (c.type == ErrorValue) {
        cast_error(c, start, end, want, method);
        return;
    }
    method = method && has_method(c.b, end+2, sum_id(c.type));
    for (uint j = 0; j < c.locals && sum_type(c.type); j++) {
        uint id = c.names[j];
        if (!live_view(c, j) || (id & ViewSet) || c.writable[j] >= ViewElse ||
            sum_tag(c.b, c.type, c.types[j]) == 32 || !same_path(c.b, id & (ViewEnd-1), start, end, false)) continue;
        // A variable declared after an early return and the value of an 'else' after '!is' keep the
        // type of the sum.
        bool whole = next == ';' || next == '}' || starts_line(c.b, end+1);
        if (whole && c.writable[j] == ViewAfter && c.b.tokens[start-1].kind == Declare) continue;
        if (next == '}' && !c.tail && c.b.tokens[start-1].kind == '{' &&
            c.b.tokens[(id & (ViewEnd-1)) + end-start+1].kind == '!') continue;
        if ((test && !sum_type(c.types[j])) || (subject && c.types[j] >= Record) ||
            (method && !sum_type(c.types[j]) && !(c.types[j] >= Record && c.types[j] < ArrayUnit &&
             has_method(c.b, end+2, record_id(c.types[j]))))) continue;
        emit(c, 0xf9400400); // ldr x0, [x0, #8]
        c.type = c.types[j];
    }
}

// x0 is the value of the sum or option with a name that is not a token.
GPU_NOINLINE void cast_name(LOCAL Builder &c, Token name) {
    for (uint j = 0; j < c.locals; j++) {
        uint id = c.names[j] & (ViewEnd-1), payload = optional_payload(c.b.functions, c.type);
        if (!live_view(c, j) || (c.names[j] & ViewSet) || c.writable[j] >= ViewElse ||
            (payload ? c.types[j] != payload : !sum_type(c.type) || sum_tag(c.b, c.type, c.types[j]) == 32) ||
            !local_name(c.b, name, id) ||
            (c.b.tokens[id+1].kind == '.' && c.b.tokens[id+2].kind == Name)) continue;
        if (!payload) emit(c, 0xf9400400); // ldr x0, [x0, #8]
        else if (boxed_optional(c.type)) emit(c, 0xf9400000); // ldr x0, [x0]
        c.type = c.types[j];
    }
}

// Add a smart cast for the path that ends at a token.
GPU_NOINLINE void add_view(LOCAL Builder &c, uint end, uint type, uint flags) {
    uint start = path_start(c.b, end);
    if (!start || start >= ViewEnd || expression_local(c, c.b.tokens[start]) < 0) return;
    if (c.locals == c.slots) { c.error = 11; return; }
    c.names[c.locals] = start | View;
    c.types[c.locals] = type;
    c.writable[c.locals++] = uchar(flags);
}

// Settle the smart casts of the operands above the first depth operators when an operator takes
// them. They still hold for its result if And joins operands that hold, or Or ones that do not.
GPU_NOINLINE void settle_views(LOCAL Builder &c, uint base, uint depth, uint op) {
    for (uint j = base; j < c.locals; j++) {
        if (!(c.names[j] & View) || c.names[j] == NoView) continue;
        uint flags = c.writable[j];
        if (flags >= ViewElse || (flags & ViewDepth) < depth || (flags & ViewDepth) >= ViewAfter) continue;
        if (op == Group || op == (flags & ViewNot ? Or : And)) c.writable[j] = uchar((flags & ViewNot) | depth);
        else c.names[j] = NoView;
    }
    while (c.locals > base && c.names[c.locals-1] == NoView) c.locals--;
}

// A condition is complete. The smart casts of its value apply in the block that follows, and
// those of the opposite value in its 'else'.
GPU_NOINLINE void split_views(LOCAL Builder &c, uint base, uint depth) {
    for (uint j = base; j < c.locals; j++)
        if ((c.names[j] & View) && c.names[j] != NoView && (c.writable[j] & ViewNot) &&
            (c.writable[j] & ViewDepth) >= depth) c.writable[j] = uchar(ViewElse | depth);
}

// Begin the 'else' of a condition in an expression.
GPU_NOINLINE void swap_views(LOCAL Builder &c, uint base, uint depth) {
    settle_views(c, base, depth, Void);
    for (uint j = base; j < c.locals; j++)
        if ((c.names[j] & View) && c.names[j] != NoView && c.writable[j] == (ViewElse | depth))
            c.writable[j] = uchar(depth);
}

// Keep only the smart casts for a false condition out of those since base. Later arms of the
// chain add to them, and the code after it has them if no arm gets there.
GPU_NOINLINE void keep_views(LOCAL Builder &c, uint base, uint end, uint kept) {
    c.locals = base;
    for (uint j = base; j < end; j++) {
        if (!(c.names[j] & View) || c.names[j] == NoView ||
            (c.writable[j] < ViewElse && c.writable[j] != ViewKept)) continue;
        c.names[c.locals] = c.names[j];
        c.types[c.locals] = c.types[j];
        c.writable[c.locals++] = uchar(kept);
    }
}

// An assignment to the path between two tokens ends the smart casts of it and its fields.
GPU_NOINLINE void drop_views(LOCAL Builder &c, uint start, uint end, uint depth) {
    for (uint j = 0; j < c.locals; j++)
        if (live_view(c, j) && c.writable[j] < ViewElse &&
            same_path(c.b, c.names[j] & (ViewEnd-1), start, end, true)) c.names[j] |= min(depth+1, 31u)*ViewEnd;
}

// Another arm begins after one that was at a depth. Bring back the smart casts from before the
// arms, up to a local, that only an assignment in an earlier arm ended.
GPU_NOINLINE void restore_views(LOCAL Builder &c, uint end, uint depth) {
    for (uint j = 0; j < end; j++) {
        uint id = c.names[j];
        if (!(id & View) || id == NoView || ((id >> 25) & 31) != depth+1) continue;
        if (c.locals == c.slots) { c.error = 11; return; }
        c.names[c.locals] = id & (View | ViewSet | (ViewEnd-1));
        c.types[c.locals] = c.types[j];
        c.writable[c.locals++] = c.writable[j];
    }
}

// A block ends at a depth. Its assignments also end the smart casts after it.
GPU_NOINLINE void leave_views(LOCAL Builder &c, uint depth) {
    for (uint j = 0; j < c.locals; j++) {
        uint id = c.names[j];
        if ((id & View) && id != NoView && ((id >> 25) & 31) > depth+1)
            c.names[j] = (id & (View | ViewSet | (ViewEnd-1))) | (depth+1)*ViewEnd;
    }
}

// Drop the smart casts that the assignment at a token ends.
GPU_NOINLINE void end_views(LOCAL Builder &c, uint i, uint depth) {
    GLOBAL Token *t = c.b.tokens;
    uint start = i;
    for (uint pass = 0; pass < 2; pass++) {
        for (i = start;; i++) {
            uint path = i;
            if (t[i].kind != Name) return;
            while (t[i+1].kind == '.' && t[i+2].kind == Name) i += 2;
            if (pass) drop_views(c, path, i, depth);
            if (t[++i].kind != ',') break;
        }
        if (t[i].kind != '=') return;
    }
}

// [sp] is a sum. Read the field that all its possible variants share.
GPU_NOINLINE uint sum_field(LOCAL Builder &c, uint want) {
    Input b = c.b;
    uint start = path_start(b, c.i-1), sum = c.type, count = b.functions[sum_id(sum)].argc;
    uint mask = ~0u, field = Void, first = 0;
    for (uint j = 0; start && j < c.locals; j++)
        if (live_view(c, j) && (c.names[j] & ViewSet) &&
            same_path(b, c.names[j] & (ViewEnd-1), start, c.i-1, false)) mask = c.types[j];
    bool uniform = true;
    for (uint pass = 0; pass < 2; pass++) {
        uint exits = 0;
        for (uint j = 0; j < count; j++) {
            if (!(mask & (1u << j))) continue;
            uint variant = b.code[b.functions[sum_id(sum)].base+j], offset = 0;
            if (variant < Record || variant >= Reference) return 9;
            uint type = field_type(b, variant, c.i+1, offset, false, c.file);
            if (!type || type == AtomicSlot || pthread_slot(type) || native_record(type) || offset == UnionOffset) return 9;
            if (!pass) {
                if (!field) { field = type; first = offset; }
                if (field != type) return 9;
                uniform = uniform && first == offset;
                continue;
            }
            uint words = offset >= EmbeddedOffset ? 2 : 1;
            if (!uniform) {
                emit(c, 0x7100003f | (j << 10)); // cmp w1, #tag
                emit(c, 0x54000001 | ((words+2) << 5)); // b.ne next
            }
            if (words == 2) emit(c, 0xf9400000);
            emit(c, 0xf9400000 | ((offset & (EmbeddedOffset-1)) << 10));
            if (uniform) break;
            uint site = c.pc;
            emit(c, exits);
            exits = site;
        }
        if (!pass) {
            if (!field) return 9;
            pop_value(c, 0);
            if (!uniform) emit(c, 0xf9400001); // ldr x1, [x0]
            emit(c, 0xf9400400); // ldr x0, [x0, #8]
        }
        if (c.error) return c.error;
        while (exits) {
            uint site = exits;
            exits = b.code[site];
            b.code[site] = Branch | (c.pc - site);
        }
    }
    c.type = field;
    smart_cast(c, c.i+1, want);
    emit(c, Push);
    c.i += 2;
    return c.error;
}

// V passes a private copy by value in one register. C callees borrow the
// backing storage directly. Reserve all of struct tm, including tm_zone.
GPU_NOINLINE void native_storage(LOCAL Builder &c, uint type, bool copy) {
    // Darwin arm64 pthread storage is eight-byte aligned. The constructor
    // allocates it once and libSystem initializes it through a borrowed address.
    uint bytes = type == CMutex ? 64 : type == CCond ? 48 : type == CRwLock ? 200 :
                 type == CRwLockAttr ? 24 : native_record(type) ? native_size(type) : 16;
    if (copy) emit(c, Push);
    emit(c, 0x52800000 | (bytes << 5));
    library_call(c, CallMalloc);
    if (copy) emit(c, Pop | 1);
    for (uint j = 0; j < bytes/8; j++) {
        if (copy) emit(c, 0xf9400022 | (j << 10)); // ldr x2, [x1, #offset]
        emit(c, (copy ? 0xf9000002 : 0xf900001f) | (j << 10)); // str x2 or xzr
    }
}

// Load the field with this type code of the C record at x0 into x0.
GPU_NOINLINE void native_load(LOCAL Builder &c, uint code, uint offset) {
    uint width = code == 'a' ? 0 : code == 's' ? 1 : code == 'i' || code == 'u' || code == 'v' ? 2 : 3;
    if (code == 'c') emit(c, 0x91000000 | (offset << 10)); // add x0, x0, #offset
    else if (code == 'i') emit(c, 0xb9800000 | ((offset/4) << 10)); // ldrsw x0, [x0, #offset]
    else emit(c, 0x39400000 | (width << 30) | ((offset >> width) << 10)); // zero-extending ldr
}

// Store x1 in the field of the C record at x0.
GPU_NOINLINE void native_store(LOCAL Builder &c, uint code, uint offset) {
    uint width = code == 'a' ? 0 : code == 's' ? 1 : code == 'i' || code == 'u' || code == 'v' ? 2 : 3;
    if (code == 'c' || code == 'x') c.error = 18;
    emit(c, 0x39000001 | (width << 30) | ((offset >> width) << 10));
}

// The value in x0 that V gives a field or an array element without an initializer.
GPU_NOINLINE uint default_value(LOCAL Builder &c, uint type) {
    if (type == Str || string_alias(type)) short_text(c, 0);
    else if (sum_value(type)) return default_sum(c, type);
    else if (map_type(type)) empty_map(c);
    else if (pointer_type(type)) emit(c, 0xd2800000);
    else if (native_record(type) || pthread_slot(type)) native_storage(c, type, false);
    else if (fixed_length(type)) zero_array(c, type);
    else if (type >= ArrayUnit) make_array(c, 0);
    else if (type >= Record) emit_call(c, type - Record);
    else emit(c, 0x52800000);
    return c.error;
}

// An array literal with fields evaluates 'len' onto the stack and runs 'init' once per
// slot. The bit in commas tells that the length is there.
GPU_NOINLINE uint begin_array_field(LOCAL Builder &c, LOCAL Operator &op) {
    bool fixed = fixed_length(op.target);
    if (c.b.tokens[c.i+1].kind != ':') return 18;
    if (!fixed && word(c.b, c.i, "cap")) op.kind = Capacity;
    else if (!fixed && !op.commas && word(c.b, c.i, "len")) op.kind = ArrayLen;
    else if (word(c.b, c.i, "init") && (fixed || op.commas)) {
        if (c.locals == c.slots) return 11;
        if (matrix_type(op.target) && c.b.tokens[c.i+2].kind != '[') return 18;
        if (fixed) allocate_fixed(c, op.target);
        else {
            pop_value(c, 0);
            allocate_array(c, element_shift(op.target));
        }
        op.kind = FillArray;
        op.commas = begin_slots(c, int(c.locals));
        c.names[c.locals] = c.i+1; // the colon stands for 'index'
        c.types[c.locals] = Int;
        c.writable[c.locals++] = false;
    } else return 18;
    c.i += 2;
    return c.error;
}

// Replace the length in x0 with an array of that many default values.
GPU_NOINLINE uint default_array(LOCAL Builder &c, uint type) {
    uint elem = element_type(type);
    if ((pointer_type(elem) || interface_type(elem) || sum_value(elem)) && !c.unsafe_depth) return 21;
    uint shift = element_shift(type);
    allocate_array(c, shift);
    if (elem >= Record || elem == Str || string_alias(elem) || sum_value(elem) || map_type(elem)) {
        uint loop = begin_slots(c, -1);
        uint err = default_value(c, elem);
        if (err) return err;
        end_slots(c, loop, shift);
        c.type = type;
    } else {
        emit(c, 0x91002002); // add x2, x0, #8
        emit(c, 0xb4000081); // loop: cbz x1, done
        emit(c, 0xd1000421); // sub x1, x1, #1
        emit(c, indexed_store(shift, 31, 2, 1));
        emit(c, Branch | 0x3fffffd);
    }
    return c.error;
}

GPU_NOINLINE uint end_array_field(LOCAL Builder &c, LOCAL Operator &op) {
    GLOBAL Token *t = c.b.tokens;
    uint elem = element_type(op.target);
    bool filled = op.kind == FillArray;
    if (filled) {
        if (box_value(c, elem, true)) return 18;
        if (!assignable(c.b, elem, c.type)) return 18;
        pop_value(c, 0);
        end_slots(c, op.commas, element_shift(op.target));
        while ((c.names[--c.locals] & View) || t[c.names[c.locals]].kind != ':') {}
    } else {
        if (!sequence_index(c.type)) return 18;
        if (op.kind == ArrayLen) op.commas = 1;
        else {
            // Every append copies, so the capacity of an array is only a hint.
            pop_value(c, 0);
            if (!channel_type(op.target)) {
                emit(c, 0xb6f80040); // tbz x0, #63, valid
                emit(c, 0xd4200020);
            }
        }
    }
    if (t[c.i].kind == ',') c.i++;
    if (t[c.i].kind != '}') return filled || channel_type(op.target) ? 18 : begin_array_field(c, op);
    c.i++;
    c.type = op.target;
    op.kind = 0;
    if (channel_type(c.type)) {
        uint err = make_channel(c);
        if (err) return err;
    } else if (!filled && op.commas) {
        pop_value(c, 0);
        uint err = default_array(c, op.target);
        if (err) return err;
    } else if (!filled) make_array(c, 0);
    emit(c, Push);
    return c.error;
}

// An Address operator stays on top of the operator stack while expression() follows a chain
// of fields and elements from a local, and turns its last link into a reference. Its target
// holds one of these modes and a state, and commas the end of the code that left the state.
// Another value on the chain, such as the result of a call, makes the state stale.
enum {
    Borrow,       // a struct argument for a reference parameter
    BorrowTarget, // the same after a '*'
    TakeReference, TakeMutable,
    OwnStorage = 4, // the struct is the storage of a variable, not a shared value
    SlotAddress = 8, // x0 is the address of a slot of type c.type
    BorrowReceiver = 32, // with Borrow: the operator ends at the method call after the chain
    MutPointee = 64, // with TakeMutable: for `mut *p`
    ConstantBox = 16 // x0 is the box of a sum that never changes
};

GPU bool chain_end(Input b, uint i) {
    uint k = b.tokens[i].kind;
    return k != '.' && k != '(' && (k != '[' || starts_line(b, i));
}

GPU bool addressing(LOCAL Operator *ops, uint depth) { return depth && ops[depth-1].kind == Address; }

GPU void link_address(LOCAL Builder &c, LOCAL Operator &op, uint state) {
    emit(c, Push);
    op.target = (op.target & (3 | BorrowReceiver | MutPointee)) | state;
    op.commas = c.pc;
}

// Load a local as the first link of an address.
GPU_NOINLINE uint address_local(LOCAL Builder &c, LOCAL Operator &op, uint slot) {
    uint mode = op.target & 3, state = 0;
    bool last = chain_end(c.b, c.i+1);
    c.type = c.types[slot];
    // Only a whole variable must be mutable: 'mut x.y' also takes a field of an immutable x.
    // Each call of a closure starts with the captured value, so its parts cannot change.
    if (mode == TakeMutable && !(op.target & MutPointee) && !c.writable[slot] &&
        (last || (slot < 32 && ((c.captured >> slot) & 1)))) return 13;
    if (box_words(c, c.type) && (c.writable[slot] || mode == TakeMutable || (op.target & BorrowReceiver))) {
        own_local(c, slot, true);
        state = OwnStorage;
    } else if (last && mode >= TakeReference && !box_words(c, c.type) && !(map_type(c.type) && mode == TakeReference)) {
        local_address(c, slot);
        state = SlotAddress;
    } else {
        load_local(c, slot, 0);
        if (sum_type(c.type) && (mode < TakeReference || !c.writable[slot])) smart_cast(c, c.i, Void);
        if (record_ref(c.type)) state = OwnStorage;
    }
    link_address(c, op, state);
    return c.error;
}

// Whether a name that is not a local stands for a global or a constant of this module.
GPU_NOINLINE bool startup_name(LOCAL Builder &c, uint name) {
    if (c.b.tokens[name].kind != Name || lookup(c, name) >= 0) return false;
    uint slot = function_slot(c.b, name, file_module(c.b, c.file), false);
    return slot < table_size(c.b) && c.b.object[slot] &&
           c.b.functions[c.b.object[slot]-1].kind == StartupDecl;
}

// Whether &name gives the address of a global or constant. C types and sums have rules of their own.
GPU_NOINLINE bool startup_address(LOCAL Builder &c, uint name) {
    if (!startup_name(c, name)) return false;
    uint slot = function_slot(c.b, name, file_module(c.b, c.file), false);
    uint type = c.b.functions[c.b.object[slot]-1].result;
    return !chain_end(c.b, name+1) || box_words(c, type) || slot_pointer(type) ||
           (sum_value(type) && !word(c.b, c.b.functions[c.b.object[slot]-1].name-1, "__global"));
}

// Use the value of a global or constant in x0 as the first link of an address.
GPU_NOINLINE void address_global(LOCAL Builder &c, LOCAL Operator &op, Function f) {
    uint state = 0;
    if (box_words(c, c.type) && word(c.b, f.name-1, "__global")) {
        emit(c, 0xd2800009 | (f.second << 9)); // mov x9, #slot
        emit(c, 0x8b090384); // add x4, x28, x9
        own_box(c, c.type, true);
        state = OwnStorage;
    } else if ((op.target & 3) >= TakeReference && slot_pointer(c.type) && chain_end(c.b, c.i+1)) {
        emit(c, 0xd2800009 | (f.second << 9)); // mov x9, #slot
        emit(c, 0x8b090380); // add x0, x28, x9
        state = SlotAddress;
    } else if (sum_value(c.type) && !word(c.b, f.name-1, "__global")) state = ConstantBox;
    link_address(c, op, state);
}

// Load the slot at x0, or keep its address, for the next link of an address.
GPU_NOINLINE void address_slot(LOCAL Builder &c, LOCAL Operator &op, uint offset, bool own, bool last) {
    uint mode = op.target & 3, state = 0;
    if (box_words(c, c.type) && own) {
        emit(c, 0x91000004 | (offset << 13)); // add x4, x0, #offset
        own_box(c, c.type, true);
        state = OwnStorage;
    } else if (last && mode >= TakeReference && !box_words(c, c.type) && !(map_type(c.type) && mode == TakeReference)) {
        if (offset) emit(c, 0x91000000 | (offset << 13)); // add x0, x0, #offset
        state = SlotAddress;
    } else {
        emit(c, 0xf9400000 | (offset << 10)); // ldr x0, [x0, #offset]
        if (sum_type(c.type) && mode < TakeReference) smart_cast(c, c.i+1, Void);
        if (record_ref(c.type)) state = OwnStorage;
    }
    link_address(c, op, state);
}

// Follow the field whose name is at c.i+1.
GPU_NOINLINE uint address_field(LOCAL Builder &c, LOCAL Operator &op) {
    uint record = c.type, offset = 0;
    bool own = record_ref(record) || ((op.target & OwnStorage) && op.commas == c.pc);
    c.type = field_type(c.b, record, c.i+1, offset, false, c.file);
    if (!c.type) return 9;
    if (c.type == AtomicSlot || pthread_slot(c.type) || native_record(c.type) || offset == UnionOffset) return 18;
    if ((op.target & (3 | MutPointee)) == TakeMutable && !own) return 13;
    pop_value(c, 0);
    if (offset >= EmbeddedOffset) {
        uint field = c.type;
        Function outer = c.b.functions[record_origin(c.b, record_id(record))];
        uint i = outer.body;
        c.type = read_type(c.b, i, false, outer.file);
        if (own && box_words(c, c.type)) {
            emit(c, 0xaa0003e4); // mov x4, x0
            own_box(c, c.type, true);
        } else emit(c, 0xf9400000); // ldr x0, [x0]
        c.type = field;
        offset -= EmbeddedOffset;
    }
    address_slot(c, op, offset, own, chain_end(c.b, c.i+2));
    c.i += 2;
    return c.error;
}

// Whether a reference to a sum is an argument of a call, or the result of the function.
GPU_NOINLINE bool sum_borrowed(LOCAL Builder &c, LOCAL Operator *ops, uint depth) {
    while (depth && ops[depth-1].kind == UnsafeExpr) depth--;
    if (!depth) return c.tail && sum_ref(c.b.functions[c.function_id].result);
    uint kind = ops[depth-1].kind;
    return (kind == Invoke || kind == InvokePointer) && sum_ref(literal_context(c, ops[depth-1]));
}

// The box in the slot of a sum stands for the address of the slot. An assignment to the slot
// stores a new box, so the reference must not outlive the value.
GPU_NOINLINE void share_sum(LOCAL Builder &c, LOCAL Operator &op) {
    if ((op.target & 3) != TakeReference) return;
    if (op.target & SlotAddress) {
        pop_value(c, 0);
        emit(c, 0xf9400000); // ldr x0, [x0]
        emit(c, Push);
    }
    op.target = TakeReference | ConstantBox;
    op.commas = c.pc;
}

// Replace the value at the end of the chain by the reference that the operator asks for.
GPU_NOINLINE uint finish_address(LOCAL Builder &c, Operator op, uint param) {
    uint mode = op.target & 3;
    bool record = c.type >= Record && c.type < Reference;
    if (mode < TakeReference) {
        if (mode == BorrowTarget && !record_ref(c.type)) return 18;
        if (record) c.type = Reference + record_id(c.type);
        return 0;
    }
    if (op.commas != c.pc) return 18; // not a variable, field or element
    if (mode == TakeReference) {
        if (record) c.type = Reference + record_id(c.type);
        else if (map_type(c.type)) c.type = MapPointer + (c.type - MapBase);
        else if (op.target & SlotAddress) c.type = slot_pointer(c.type);
        else if (op.target & ConstantBox) c.type = SumRef + sum_id(c.type);
        else return 18;
        return c.type ? 0 : 18;
    }
    if ((op.target & MutPointee) && !record_ref(c.type)) return 18;
    if (record || (record_ref(c.type) && param == Record + record_id(c.type))) {
        // The callee writes to the storage itself, as through a mutable receiver.
        pop_value(c, 0);
        if (!record) emit(c, 0xf9400000); // ldr x0, [x0]
        emit(c, 0xb2400000); // orr x0, x0, #1
        emit(c, Push);
        c.type = param;
    }
    return c.type == param ? c.error : 10;
}

// The value of a pointer conversion is the address itself. A reference has the layout of its own
// struct only, and an array or map has no address once it is a value.
GPU_NOINLINE bool pointer_cast(LOCAL Builder &c, uint dest) {
    uint from = c.type;
    if (c.literal == c.i && dest != Opaque && !(c.unsafe_depth && c.literal_value)) return false;
    if (from == dest || from == Nil || from == Opaque) return true;
    if (dest == Opaque) return pointer_type(from) || from == Bool || sequence_index(from);
    if (sum_ref(dest)) return false;
    if (is_wide(from) && sequence_index(from)) return c.unsafe_depth;
    if (record_ref(dest))
        return record_ref(from) && record_origin(c.b, record_id(from)) == record_origin(c.b, record_id(dest));
    return (scalar_pointee(from) || from == CStr) && (scalar_pointee(dest) || dest == CStr);
}

enum { DefaultPayload, FreshPayload, ExplicitPayload };

// S{...old, x: 1} starts with a copy of old instead of the default value.
GPU_NOINLINE uint finish_record_spread(LOCAL Builder &c, LOCAL Operator *ops, LOCAL uint &depth, LOCAL bool &operand) {
    GLOBAL Token *t = c.b.tokens;
    uint type = ops[depth-1].target, id = record_origin(c.b, record_id(type));
    if (c.type < Record || c.type >= ArrayUnit || record_origin(c.b, record_id(c.type)) != id) return 18;
    Function decl = c.b.functions[id];
    pop_value(c, 0);
    copy_record(c, Record + id);
    bool payload = decl.attributes & EmbedsRecord, borrowed = payload && t[decl.body+1].kind == '=';
    if (payload && !borrowed) {
        uint i = decl.body;
        emit(c, Push);
        emit(c, 0xf9400000); // ldr x0, [x0]
        copy_record(c, Record + record_id(read_type(c.b, i, false, decl.file)));
        emit(c, Pop | 1);
        emit(c, 0xf9000020); // str x0, [x1]
        emit(c, 0xaa0103e0); // mov x0, x1
    }
    emit(c, Push);
    c.type = type;
    if (t[c.i].kind == ',') c.i++;
    operand = t[c.i].kind != '}';
    if (operand) {
        if (t[c.i].kind != Name || t[c.i+1].kind != ':') return 18;
        if (depth >= 63) return 11;
        // A shared payload takes neither a replacement nor promoted fields.
        if (borrowed) ops[depth++ - 1] = Operator{PayloadFields, ExplicitPayload, 0};
        ops[depth-1] = Operator{Instance, type, c.i};
        c.i++;
    } else depth--;
    c.i++;
    return c.error;
}

GPU_NOINLINE uint skip_group(Input b, uint i);

// Whether the literal whose '{' is at open gives a field or a constant map key twice.
GPU_NOINLINE bool repeated_name(Input b, uint open, bool fields) {
    GLOBAL Token *t = b.tokens;
    uint names = open+1;
    for (uint i = names; t[i].kind && t[i].kind != '}';) {
        uint k = t[i].kind;
        if (t[i+1].kind == ':' && (t[i-1].kind == '{' || t[i-1].kind == ',' || starts_line(b, i)) &&
            (k == Name ? fields : k == StringLit || k == Number)) {
            uint size = t[i].end - t[i].start;
            for (uint j = names; j < i;) {
                uint p = 0;
                if (t[j+1].kind == ':' && t[j-1].kind != '-' && t[j].end - t[j].start == size)
                    while (p < size && b.src[t[j].start+p] == b.src[t[i].start+p]) p++;
                if (p == size) return true;
                j = t[j].kind == '{' || t[j].kind == '(' || t[j].kind == '[' ? skip_group(b, j) : j+1;
            }
        }
        i = k == '{' || k == '(' || k == '[' ? skip_group(b, i) : i+1;
    }
    return false;
}

// The type that an integer alias without methods stands for, or zero.
GPU_NOINLINE uint parent_integer(LOCAL Builder &c, uint type) {
    if (integer_alias(type))
        for (uint j = 0; j < c.b.state->count; j++) {
            Function f = c.b.functions[j];
            uint receiver = f.name - 2;
            if (f.kind == Method && read_type(c.b, receiver, false, f.file) == type) return Void;
        }
    return underlying_integer(type);
}

// A map literal keeps the map on the stack, under the key of the entry that is being compiled.
// The target of its operator is its type, which the first entry gives without a context. Then
// commas is the type of the first key.
GPU_NOINLINE uint begin_map(LOCAL Builder &c, LOCAL Operator &op, uint type, LOCAL bool &operand) {
    GLOBAL Token *t = c.b.tokens;
    if (!map_type(type)) type = Void;
    if (repeated_name(c.b, c.i, false)) return 18;
    op = Operator{MapKey, type, 0};
    c.i++;
    if (t[c.i].kind == '.' && t[c.i+1].kind == '.' && t[c.i+2].kind == '.') {
        op.kind = MapSpread;
        c.i += 3;
        return c.error;
    }
    if (t[c.i].kind == '}' && !type) return 18;
    empty_map(c);
    emit(c, Push);
    c.type = type;
    operand = t[c.i].kind != '}';
    return c.error;
}

// Continue a map literal after a key, a value or the map before the other entries. The cursor is on
// the '}' if operand stays false.
GPU_NOINLINE uint continue_map(LOCAL Builder &c, LOCAL Operator &op, LOCAL bool &operand) {
    GLOBAL Token *t = c.b.tokens;
    if (op.kind == MapKey) {
        if (t[c.i++].kind != ':') return 18;
        if (op.target) {
            if (!key_operand(c, map_key(c.b, op.target), true)) return 18;
        } else op.commas = c.type;
        op.kind = MapValue;
        operand = true;
        return c.error;
    }
    if (op.kind == MapSpread) {
        if (!map_type(c.type) || (op.target && op.target != c.type)) return 18;
        op.target = c.type;
        clone_map(c);
    } else {
        if (!op.target) op.target = map_of(c.b, op.commas, c.type);
        // Not every map of aliases has a type. Without methods, an alias works like its parent.
        for (uint pass = 1; !op.target && pass < 4; pass++) {
            uint key = pass & 1 ? parent_integer(c, op.commas) : op.commas;
            uint value = pass & 2 ? parent_integer(c, c.type) : c.type;
            if (key && value) op.target = map_of(c.b, key, value);
        }
        uint type = map_value(c.b, op.target);
        if (!type || (c.type != type && box_value(c, type, true)) || !assignable(c.b, type, c.type)) return 18;
        pop_value(c, 0);
        emit(c, 0xf9400be1); // ldr x1, [sp, #16]
        emit(c, 0xf90007e1); // str x1, [sp, #8]
        set_key(c, map_key(c.b, op.target));
    }
    op.kind = MapKey;
    if (t[c.i].kind == ',') c.i++;
    operand = t[c.i].kind != '}';
    c.type = op.target;
    return c.error;
}

GPU_NOINLINE uint begin_instance(LOCAL Builder &c, LOCAL Operator *ops, LOCAL uint &depth, LOCAL bool &operand) {
    GLOBAL Token *t = c.b.tokens;
    if (repeated_name(c.b, c.i+1, true)) return 13;
    if (t[c.i+2].kind == '.' && t[c.i+3].kind == '.' && t[c.i+4].kind == '.') {
        if (native_record(c.type) || c.b.functions[record_origin(c.b, record_id(c.type))].kind != StructDecl) return 18;
        if (!c.error) c.pc--; // no call of the constructor
        ops[depth++] = Operator{SpreadRecord, c.type, 0};
        c.i += 5;
        return c.error;
    }
    emit(c, Push);
    c.i += 2;
    bool positional = t[c.i].kind != '}' && (t[c.i].kind != Name || t[c.i+1].kind != ':');
    if (!native_record(c.type)) {
        Function decl = c.b.functions[record_origin(c.b, record_id(c.type))];
        if (positional && (decl.kind != StructDecl || !decl.argc || (decl.attributes & EmbedsRecord))) return 18;
        if (decl.mut_args || decl.offset) {
            if (t[c.i].kind == '}') return 18;
            if (depth >= 63) return 11;
            ops[depth++] = Operator{RequiredFields, decl.mut_args, decl.offset};
        }
        if ((decl.attributes & EmbedsRecord) && t[decl.body+1].kind == '=' && t[c.i].kind != '}') {
            if (depth >= 63) return 11;
            ops[depth++] = Operator{PayloadFields, DefaultPayload, 0};
        }
    }
    if (t[c.i].kind == '}') {
        c.i++;
        operand = false;
    } else if (positional) {
        ops[depth++] = Operator{Instance, c.type, PositionalField};
    } else {
        ops[depth++] = Operator{Instance, c.type, c.i};
        c.i += 2;
    }
    return c.error;
}

// Darwin arm64 stores four 64-bit flags, 20 inline control bytes, four
// padding bytes and two 64-bit speeds. V stores the control array separately
// with a length followed by one eight-byte slot per character.
LITERAL uint UnpackTermios[] = {
    0xa94013e3, // ldp x3, x4, [sp]
    0xa9001003, // stp x3, x4, [x0]
    0xa94113e3, // ldp x3, x4, [sp, #16]
    0xa9011003, // stp x3, x4, [x0, #16]
    0xa94393e3, // ldp x3, x4, [sp, #56]
    0xa9029003, // stp x3, x4, [x0, #40]
    0xf9401003, // ldr x3, [x0, #32]
    0xa94217e4, // ldp x4, x5, [sp, #32]
    0xa9009464, // stp x4, x5, [x3, #8]
    0xb94033e4, // ldr w4, [sp, #48]
    0xb9001864, // str w4, [x3, #24]
};

LITERAL uint PackTermios[] = {
    0xa9401043, // ldp x3, x4, [x2]
    0xa90013e3, // stp x3, x4, [sp]
    0xa9411043, // ldp x3, x4, [x2, #16]
    0xa90113e3, // stp x3, x4, [sp, #16]
    0xa9429043, // ldp x3, x4, [x2, #40]
    0xa90393e3, // stp x3, x4, [sp, #56]
    0xf9401043, // ldr x3, [x2, #32]
    0xa9409464, // ldp x4, x5, [x3, #8]
    0xa90217e4, // stp x4, x5, [sp, #32]
    0xb9401864, // ldr w4, [x3, #24]
    0xb90033e4, // str w4, [sp, #48]
};

GPU_NOINLINE bool termios_layout(Input b, uint type) {
    if (type < Record || type >= Reference) return false;
    Function f = b.functions[type - Record];
    if (f.argc != 7 || !word(b, f.name, "Termios")) return false;
    uint i = f.body;
    for (uint j = 0; j < 7; j++) {
        field_section(b, i, false);
        if (!word(b, i, j == 0 ? "c_iflag" : j == 1 ? "c_oflag" : j == 2 ? "c_cflag" :
                       j == 3 ? "c_lflag" : j == 4 ? "c_cc" : j == 5 ? "c_ispeed" : "c_ospeed"))
            return false;
        i++;
        uint field = read_type(b, i, false, f.file);
        if (j == 4 ? fixed_length(field) != 20 || element_type(field) != U8 :
                     underlying_integer(field) != U64) return false;
    }
    return i == f.end;
}

// Only borrow a local for the final argument of these two Darwin calls.
// On a successful read construct a fresh value so aliases keep their old data.
GPU_NOINLINE uint termios_call(LOCAL Builder &c, Operator call, uint slot) {
    if (!c.unsafe_depth) return 21;
    Function f = c.b.functions[call.target];
    bool get = word(c.b, f.name, "tcgetattr");
    if ((!get && !word(c.b, f.name, "tcsetattr")) || f.kind != Plain || f.result != I32 ||
        f.argc != (get ? 2 : 3) || call.commas+1 != f.argc ||
        param_type(c.b, f, 0) != I32 || (!get && param_type(c.b, f, 1) != I32)) return 10;
    uint param = param_type(c.b, f, call.commas);
    if (param < NamedPointer || !word(c.b, param-NamedPointer, "termios") ||
        !termios_layout(c.b, c.types[slot])) return 10;
    if (get && !c.writable[slot]) return 13;
    if (!get) pop_value(c, 1);
    pop_value(c, 0);
    emit(c, 0xd10143ff); // sub sp, sp, #80
    if (get) {
        emit(c, 0x910003e1); // mov x1, sp
        emit_call(c, call.target);
        uint failed = c.pc;
        emit(c, 0x35000000); // cbnz w0, failed
        emit_call(c, record_id(c.types[slot]));
        emit_block(c, UnpackTermios, sizeof(UnpackTermios) / sizeof(uint));
        store_local(c, slot);
        emit(c, 0x52800000); // mov w0, #0
        if (!c.error) c.b.code[failed] |= (c.pc - failed) << 5;
    } else {
        load_local(c, slot, 2);
        emit_block(c, PackTermios, sizeof(PackTermios) / sizeof(uint));
        emit(c, 0x910003e2); // mov x2, sp
        emit_call(c, call.target);
    }
    emit(c, 0x910143ff); // add sp, sp, #80
    narrow_integer(c, I32);
    c.type = I32;
    c.i += 8;
    return c.error;
}

// Only flavors 0 and 4 have a supported output layout. Materialize the
// checked constant directly so the native write cannot exceed the scratch area.
GPU_NOINLINE uint rusage_call(LOCAL Builder &c, Operator call) {
    GLOBAL Token *t = c.b.tokens;
    Function f = c.b.functions[call.target];
    ulong flavor = 0;
    if (call.kind != Invoke || lookup(c, c.i) >= 0 ||
        !shift_literal(c.b, c.file, c.i, flavor) || (flavor != 0 && flavor != 4) ||
        t[c.i+1].kind != ',' || t[c.i+2].kind != '&' || t[c.i+3].kind != Name ||
        t[c.i+4].kind != ')') return 10;
    int slot = lookup(c, c.i+3);
    if (slot < 0 || c.types[slot] != Record + record_id(f.body)) return 10;
    if (!c.writable[slot]) return 13;
    pop_value(c, 0);
    emit(c, 0x52800001 | (uint(flavor) << 5)); // mov w1, #flavor
    emit(c, 0xd104c3ff); // sub sp, sp, #304 (16 + 35*8, rounded up)
    emit(c, 0x910003e2); // mov x2, sp
    // Flavor 0 leaves the later counters untouched.
    if (!flavor) {
        load_local(c, uint(slot), 3);
        emit(c, 0x910043e4); // add x4, sp, #16
        emit(c, 0xd2800465); // mov x5, #35
        emit(c, 0xf8408c66); // ldr x6, [x3, #8]!
        emit(c, 0xf8008486); // str x6, [x4], #8
        emit(c, 0xf10004a5); // subs x5, x5, #1
        emit(c, 0x54ffffa1); // b.ne copy
    }
    emit_call(c, call.target);
    uint failed = c.pc;
    emit(c, 0x35000000); // cbnz w0, failed
    // A fresh record keeps earlier copies intact. Copy the inline UUID
    // after the length of its V array.
    emit_call(c, record_id(f.body));
    emit(c, 0xf9400003); // ldr x3, [x0]
    emit(c, 0x91002063); // add x3, x3, #8
    emit(c, 0x910003e4); // mov x4, sp
    emit(c, 0xa8c11885); // ldp x5, x6, [x4], #16
    emit(c, 0xa9009865); // stp x5, x6, [x3, #8]
    emit(c, 0xaa0003e3); // mov x3, x0
    emit(c, 0xd2800465); // mov x5, #35
    emit(c, 0xf8408486); // ldr x6, [x4], #8
    emit(c, 0xf8008c66); // str x6, [x3, #8]!
    emit(c, 0xf10004a5); // subs x5, x5, #1
    emit(c, 0x54ffffa1); // b.ne counters
    store_local(c, uint(slot));
    emit(c, 0x52800000); // mov w0, #0
    if (!c.error) c.b.code[failed] |= (c.pc - failed) << 5;
    emit(c, 0x9104c3ff); // add sp, sp, #304
    narrow_integer(c, I32);
    c.type = f.result;
    c.i += 5;
    return c.error;
}

GPU uint method_argument(Input b, Operator op);

// Infer a literal width only where the enclosing operation consumes that type.
// Comparisons use int so that an upper bound such as 256 stays representable.
// An integer literal that is too large for the other operand of an operator stays an int.
GPU_NOINLINE uint operand_literal(LOCAL Builder &c, uint type, bool negative, bool operand) {
    ulong value = 0;
    uint err = numeric_literal(c, type, negative);
    if (err == 17 && operand && !float_type(type)) err = numeric_literal(c, Int, negative);
    if (err) return err;
    err = parse_integer(c.b, c.i, negative || !unsigned_type(type) ? uint(Int) : uint(U64), negative, value);
    c.literal = c.i+1;
    c.literal_value = err ? 0 : long(value);
    return c.error;
}

GPU_NOINLINE uint literal_context(LOCAL Builder &c, Operator op) {
    if (op.kind == FillArray) return element_type(op.target);
    if (op.kind == MapKey || (op.kind == Index && map_type(op.target)))
        return op.target ? map_key(c.b, op.target) : uint(Void);
    if (op.kind == MapValue) return map_value(c.b, op.target);
    if (op.kind == IfThen || op.kind == IfElse || op.kind == IfChain || op.kind == FallbackExit ||
        op.kind == FallbackReturn) return op.target;
    if (op.kind == Invoke || op.kind == SpawnInvoke || op.kind == InvokePointer)
        return param_type(c.b, c.b.functions[op.target], op.commas);
    if (op.kind == Instance) {
        uint offset = 0;
        return field_type(c.b, op.target, op.commas, offset);
    }
    if (op.kind == MethodArgument) return method_argument(c.b, op);
    if (op.kind == Fallback || op.kind == ErrorFallback || array_literal(op.kind) ||
        op.kind == EnumHas || op.kind == EnumAll || precedence(op.kind) > 3) return op.target;
    return Void;
}

// A nil outside an unsafe block can be compared, and stand for a voidptr.
GPU_NOINLINE bool plain_nil(LOCAL Builder &c, Operator op, uint type) {
    uint next = c.b.tokens[c.i+1].kind;
    if (!type) type = literal_context(c, op);
    return op.kind == Eq || op.kind == Ne || next == Eq || next == Ne ||
           op.kind == IsNil || type == Opaque;
}

GPU_NOINLINE uint print_value(LOCAL Builder &c, bool diagnostic);

// Keep the fallback below its statement on the operator stack. Arguments
// can contain calls and further or blocks without recursing in the kernel.
GPU_NOINLINE uint fallback_statement(LOCAL Builder &c) {
    if (word(c.b, c.i, "return")) return FallbackReturn;
    if (c.b.tokens[c.i+1].kind != '(') return 0;
    if (word(c.b, c.i, "exit")) return FallbackExit;
    if (word(c.b, c.i, "eprintln")) return FallbackDiagnostic;
    if (word(c.b, c.i, "println")) return FallbackPrint;
    return 0;
}

// A return leaves the enclosing function, even with pending operands.
// The ordinary epilogue restores the stack from the frame pointer.
GPU_NOINLINE uint fallback_return(LOCAL Builder &c) {
    Function caller = c.b.functions[c.function_id];
    if ((caller.attributes & NoReturn) ||
        (caller.kind != Plain && caller.kind != Method && caller.kind != StaticMethod &&
         caller.kind != Variadic && caller.kind != ModuleInit)) return 18;
    if (c.type == Void) {
        if (caller.result) return 18;
        emit(c, 0x52800000);
    } else {
        pop_value(c, 0);
        if (c.fallible == '?' && c.type == NoneValue) {
            emit(c, 0xd2800028); // mov x8, #1
            leave(c);
            return c.error;
        }
        // Only none and errors can leave a function with several results here.
        if (caller.second && (c.fallible != '!' || caller.result == ErrorValue ||
                              (c.type != ErrorValue && box_error(c)))) return 18;
        if (c.type != ArrayUnit + caller.result && c.type != ErrorValue) {
            uint err = box_value(c, caller.result, false);
            if (err) return err;
        }
        if (!assignable(c.b, caller.result, c.type)) {
            if (caller.result != ErrorValue && c.fallible != '!') return 18;
            if (c.type != ErrorValue && box_error(c)) return 18;
            if (caller.result != ErrorValue) {
                emit(c, 0xaa0003e8); // mov x8, x0
                emit(c, 0x52800020);
                leave(c);
                return c.error;
            }
        }
    }
    if (c.fallible) emit(c, 0xd2800008);
    leave(c);
    return c.error;
}

// Drop the operands of the statements between here and the body of the innermost loop.
GPU void reset_stack(LOCAL Builder &c) {
    if (c.loop_hold) emit(c, Load | ((c.loop_hold-1) << 10) | 9);
    emit(c, c.loop_hold ? 0x9100013f : 0x910003bf); // mov sp, x9 or x29
}

// Leave the innermost loop from an 'or' block. The statement may have operands
// on the stack, which reset_stack() drops.
// Return Accepted for an exit and zero if this is not one.
GPU_NOINLINE uint loop_exit(LOCAL Builder &c, LOCAL Operator *ops, uint depth) {
    bool next = word(c.b, c.i, "continue");
    if (!next && !word(c.b, c.i, "break")) return 0;
    c.i++;
    if (c.b.tokens[c.i].kind == ';') c.i++;
    if (!c.loops || c.b.tokens[c.i].kind != '}') return 7;
    // A predicate has its own loop, which V does not let the block leave.
    while (depth--)
        if (ops[depth].kind >= ArrayAny && ops[depth].kind <= ArrayFilter) return 7;
    reset_stack(c);
    run_defers(c, c.loop_base);
    uint site = c.pc;
    emit(c, next ? c.continues : c.breaks);
    if (next) c.continues = site;
    else c.breaks = site;
    return c.error ? c.error : uint(Accepted);
}

// The indentation of the line with the source position p, in characters. To find where an expression
// begins, skip lines that continue it with an operator.
GPU_NOINLINE uint line_indent(Input b, uint p, bool begin) {
    for (;;) {
        while (p && b.src[p-1] != '\n') p--;
        uint first = p;
        while (b.src[p] == ' ' || b.src[p] == '\t') p++;
        uint ch = b.src[p];
        if (!begin || !first || (ch != '+' && ch != '-' && ch != '|' && ch != '&' && ch != '.' && ch != '/')) return p - first;
        p = first-1;
    }
}

// Whether the operator at i begins the next expression: on its own line, or in an array literal
// with a space before but not after it, as in '[1 -2]'.
GPU_NOINLINE bool prefix_operator(Input b, uint i, bool array) {
    GLOBAL Token *t = b.tokens;
    uint k = t[i].kind;
    bool pointer = k == '*' || k == '&' || k == Arrow;
    if (!pointer && k != '-' && k != '+') return false;
    if (array && k != '+' && k != Arrow && t[i].start > t[i-1].end && t[i+1].start == t[i].end) return true;
    return starts_line(b, i) &&
           (pointer || line_indent(b, t[i].start, false) <= line_indent(b, t[i-1].start, !array));
}

// A statement ends before a closing brace, a literal or a name or bracket on the next line.
GPU bool statement_end(Input b, uint i) {
    uint k = b.tokens[i].kind;
    return !k || k == '}' || k == ';' || k == '$' ||
           (k >= FloatLit && k <= RuneLit) || array_line_break(b, i) ||
           (k == '[' && starts_line(b, i)) || prefix_operator(b, i, false);
}

GPU bool assignment(uint k) {
    return k == Inc || k == Dec || k == Declare || k == '=' || k == AddAssign ||
           k == SubAssign || k == OrAssign || k == AndAssign || k == Append || k == Arrow ||
           (k >= MulAssign && k <= UshrAssign);
}

// Skip a bracketed group that starts at i.
GPU_NOINLINE uint skip_group(Input b, uint i) {
    uint depth = 0;
    for (;; i++) {
        uint k = b.tokens[i].kind;
        if (!k) return i;
        if (k == '{' || k == '(' || k == '[') depth++;
        if ((k == '}' || k == ')' || k == ']') && !--depth) return i+1;
    }
}

// A typed global has a type directly after its name and uses default initialization.
GPU bool typed_storage(Function f) {
    return f.kind == StartupDecl && f.body == f.name+1;
}

// The storage that an assignment or a call with a mutable receiver changes: a local or a
// global, followed by fields and indices, or a dereferenced pointer. The index values are
// on the expression stack. walk_target() leaves x0 and offset for the last slot.
struct Target {
    uint first, end, indices, type, offset;
    // Storage of the native width of the type instead of a slot, and a whole record.
    bool native, record;
    // A method only changes a copy of the initial value of a key that is not in the map.
    bool detached;
    // The length of the array in the slot.
    bool length;
    // The path goes through a reference. Then a method, unlike an assignment, can change a target
    // that is not mutable.
    bool linked, relaxed;
};

// Skip the names, fields and indices that start at i. Stop at a method call.
GPU_NOINLINE uint target_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    while (t[i].kind == '*') i++;
    if (t[i].kind == '(' && t[i+1].kind == '*' && t[i+2].kind == Name && t[i+3].kind == ')') i += 4;
    else if (t[i].kind == Name) i++;
    else return 0;
    for (;;) {
        if (t[i].kind == '.' && t[i+1].kind == Name && t[i+2].kind != '(') i += 2;
        else if (t[i].kind == '[' && !starts_line(b, i)) i = skip_group(b, i);
        else return i;
    }
}

GPU Target make_target(Input b, uint first, uint end) {
    Target d = {first, end, 0, Void, 0, false, false, false, false, false, false};
    for (uint i = first; i < end;) {
        if (b.tokens[i].kind == '[') {
            d.indices++;
            i = skip_group(b, i);
        } else i++;
    }
    return d;
}

// Find the operator of an assignment to something other than a plain name.
GPU_NOINLINE uint target_operator(Input b, uint i) {
    uint end = target_end(b, i);
    uint k = end && end != i+1 ? b.tokens[end].kind : 0;
    return assignment(k) && k != Declare && k != Arrow ? end : 0;
}

GPU_NOINLINE uint raw_pointee(Input b, uint type) {
    if (alias_pointer(type)) return alias_pointee(b, type);
    return record_link(type) ? Reference + (type - RecordLink) : scalar_pointee(type);
}

// Find the key at a stack entry in the map in x0, inserting it if it is missing. Leave
// the node in x1 and x0. The caller stores a value that it does not ask to initialize. A
// detached node does not become a part of the map.
GPU_NOINLINE uint map_entry(LOCAL Builder &c, uint type, uint entry, bool initialize,
                            bool detached) {
    emit(c, 0xaa0003e1); // mov x1, x0
    emit(c, 0xf94003e0 | (entry << 11)); // ldr x0, [sp, #entry]
    emit(c, 0xa9bf07e0); // stp x0, x1, [sp, #-16]!
    find_key(c, map_key(c.b, type));
    uint found = c.pc;
    emit(c, 0xb5000001); // cbnz x1, found
    if (initialize) {
        emit(c, Push | 2);
        uint err = default_value(c, map_value(c.b, type));
        if (err) return err;
        emit(c, Pop | 2);
    } else emit(c, 0xd2800000);
    emit(c, Push);
    if (detached) {
        emit(c, 0x52800300); // mov w0, #24
        library_call(c, CallMalloc);
        emit(c, 0xaa0003e1); // mov x1, x0
    } else insert_key(c);
    emit(c, Pop);
    emit(c, 0xf9000420); // str x0, [x1, #8]
    if (c.pc - found >= (1u << 18)) return 11;
    if (!c.error) c.b.code[found] |= (c.pc - found) << 5;
    emit(c, 0x910043ff); // found: add sp, sp, #16
    emit(c, 0xaa0103e0); // mov x0, x1
    return c.error;
}

// Load the value of a local, or of the slot at an offset from x0.
GPU void target_value(LOCAL Builder &c, int slot, uint offset) {
    if (slot >= 0) load_local(c, uint(slot), 0);
    else emit(c, 0xf9400000 | (offset << 10));
}

// Ordinary record values can be shared. Give the one in a slot its own storage before a
// write, and leave its address in x0. A mutable argument can point to the record itself.
GPU_NOINLINE void own_record(LOCAL Builder &c, uint type, int slot, uint offset) {
    if (slot >= 0) { own_local(c, uint(slot), false); return; }
    offset_address(c, 0, offset*8);
    emit(c, 0xaa0003e4); // mov x4, x0
    own_box(c, type, false);
}

// The record type that is embedded in another one, which it starts.
GPU uint embedded_type(Input b, uint type) {
    if (type < Record || type >= ArrayUnit) return Void;
    Function f = b.functions[record_origin(b, record_id(type))];
    if (!(f.attributes & EmbedsRecord)) return Void;
    uint i = f.body;
    return read_type(b, i, false, f.file);
}

// Follow a target up to the token stop. Without code, only find its type. Otherwise the
// indices are below 'above' other entries of the expression stack. A target that is
// not overwritten needs initialized storage.
GPU_NOINLINE uint walk_target(LOCAL Builder &c, LOCAL Target &d, uint stop, bool code = false,
                              uint above = 0, bool initialize = true) {
    GLOBAL Token *t = c.b.tokens;
    uint i = d.first, derefs = 0, index = d.indices;
    while (t[i].kind == '*') { i++; derefs++; }
    bool group = t[i].kind == '(';
    if (group) i += 2;
    int slot = lookup(c, i);
    uint type;
    bool open = c.unsafe_depth || d.relaxed;
    d.offset = 0;
    d.native = d.record = d.linked = false;
    if (slot >= 0) {
        type = c.types[slot];
        // A dereferenced pointer can change what it points to, even in an immutable local.
        if (!c.writable[slot] && !open) return derefs && raw_pointee(c.b, type) ? 21 : 13;
        if (type == Timespec) return 13;
    } else {
        uint entry = function_slot(c.b, i, file_module(c.b, c.file), false);
        if (entry == table_size(c.b) || !c.b.object[entry]) return 9;
        uint id = c.b.object[entry]-1;
        Function f = c.b.functions[id];
        if (f.kind != StartupDecl || (!typed_storage(f) && !word(c.b, f.name-1, "__global"))) return 13;
        // V does not know the result of a function that initializes a global here.
        uint call = word(c.b, f.name-1, "__global") && t[f.body].kind == Name && t[f.body+1].kind == '(' ?
            function_slot(c.b, f.body, file_module(c.b, f.file), false) : table_size(c.b);
        if (call != table_size(c.b) && c.b.object[call] && c.b.functions[c.b.object[call]-1].kind == Plain)
            return 13;
        type = f.result;
        if (code) {
            emit_call(c, id); // the initializer runs first, even before a write
            offset_address(c, 28, uint(f.second)*16);
        }
    }
    if (group && !record_ref(type) && !array_pointer(type) && !map_pointer(type)) return 18;
    i += group ? 2 : 1;
    while (i < stop) {
        if (array_pointer(type)) {
            if (code) target_value(c, slot, d.offset);
            slot = -1;
            d.offset = 0;
            type = array_pointee(type);
        } else if (map_pointer(type)) type = map_pointee(type);
        if (d.native && !fixed_length(type)) return 13;
        if (t[i].kind == '.') {
            if (array_type(type) && !fixed_length(type) && i+2 == d.end && word(c.b, i+1, "len")) {
                if (!c.unsafe_depth) return 21;
                d.length = true;
                d.type = Int;
                if (code && slot >= 0) local_address(c, uint(slot));
                return c.error;
            }
            if (native_record(type)) return 13;
            uint offset = 0, outer = type;
            d.linked |= record_ref(type);
            uint field = field_type(c.b, type, i+1, offset, !open, c.file);
            if (field && offset >= EmbeddedOffset && offset != UnionOffset) field = Void;
            if (!field) {
                outer = embedded_type(c.b, type);
                uint name = 0;
                if (outer) name = c.b.functions[record_origin(c.b, record_id(type))].body;
                if (outer && t[name+1].kind == '.') name += 2;
                if (outer && same(c.b, name, i+1)) {
                    // The embedded record itself, by the name of its type.
                    offset = 0;
                    field = outer;
                    outer = type;
                } else field = outer ? field_type(c.b, outer, i+1, offset, !open, c.file) : uint(Void);
            }
            if (!field || field == AtomicSlot || pthread_slot(field)) return 13;
            if (offset >= EmbeddedOffset && offset != UnionOffset) return 13;
            if (code) {
                if (record_ref(type)) target_value(c, slot, d.offset);
                else own_record(c, type, slot, d.offset);
                if (outer != type) {
                    if (record_ref(outer)) emit(c, 0xf9400000);
                    else own_record(c, outer, -1, 0);
                }
            }
            d.native = offset == UnionOffset;
            d.offset = d.native ? 0 : offset;
            type = field;
            slot = -1;
            i += 2;
            continue;
        }
        uint entry = (above + --index) << 11;
        if (map_type(type)) {
            if (code) {
                target_value(c, slot, d.offset);
                bool last = skip_group(c.b, i) == d.end;
                uint err = map_entry(c, type, entry >> 11, initialize || !last || derefs, d.detached);
                if (err) return err;
            }
            d.offset = 1;
            type = map_value(c.b, type);
            // A missing map of references needs an 'or' block.
            if (map_type(type) && record_ref(map_value(c.b, type)) && !c.unsafe_depth &&
                skip_group(c.b, i) != d.end) return 13;
        } else if (d.native) {
            // The bytes of a union member.
            if (code) {
                emit(c, 0xf94003e1 | entry); // ldr x1, [sp, #index]
                emit(c, 0xf100003f | (fixed_length(type) << 10)); // cmp x1, #length
                emit(c, 0x54000043); // b.lo in_bounds
                emit(c, 0xd4200020);
                emit(c, 0x8b010000); // add x0, x0, x1
            }
            type = element_type(type);
        } else if (array_type(type)) {
            uint shift = element_shift(type);
            if (code) {
                target_value(c, slot, d.offset);
                emit(c, 0xf94003e1 | entry);
                emit(c, 0xf9400002); // ldr x2, [x0]
                emit(c, 0xeb02003f); // cmp x1, x2
                emit(c, 0x54000043); // b.lo in_bounds
                emit(c, 0xd4200020);
                emit(c, 0x8b010000 | (shift << 10)); // add x0, x0, x1, lsl #shift
                if (shift < 3) emit(c, 0x91002000); // add x0, x0, #8
            }
            d.native = shift < 3;
            d.offset = shift < 3 ? 0 : 1;
            type = element_type(type);
        } else {
            uint pointee = type == CStr ? uint(U8) : raw_pointee(c.b, type);
            if (!pointee) return 18;
            if (!c.unsafe_depth) return 21;
            if (code) {
                target_value(c, slot, d.offset);
                emit(c, 0xf94003e1 | entry);
                uint shift = 0;
                pointer_element(c.b, type, shift);
                emit(c, 0x8b010000 | (shift << 10)); // add x0, x0, x1, lsl #shift
            }
            d.native = !record_link(type);
            d.offset = 0;
            type = pointee;
        }
        slot = -1;
        i = skip_group(c.b, i);
    }
    while (derefs--) {
        if (d.native) return 18;
        uint pointee = raw_pointee(c.b, type);
        bool whole = record_ref(type) || array_pointer(type);
        if (!pointee && !whole) return 18;
        if (!whole && !c.unsafe_depth) return 21;
        if (code) target_value(c, slot, d.offset);
        d.native = !whole && !record_link(type);
        d.record = record_ref(type);
        d.offset = 0;
        slot = -1;
        type = record_ref(type) ? Record + record_id(type) : whole ? array_pointee(type) : pointee;
    }
    d.type = type;
    if (code && slot >= 0) local_address(c, uint(slot));
    return c.error;
}

// Whether the value of the 'or' block that ends at the cursor is the one of a return, so that none or
// an error in it leaves the function. It can be in parentheses, unsafe blocks and arms of an 'if'.
GPU_NOINLINE bool returned_fallback(LOCAL Builder &c, LOCAL Operator *ops, uint depth) {
    Input b = c.b;
    uint i = c.i+1;
    while (depth) {
        uint op = ops[--depth].kind;
        if (op == FallbackReturn) break;
        if (op == Group) {
            if (b.tokens[i++].kind != ')') return false;
            continue;
        }
        bool arm = op == IfThen || op == IfElse;
        if (!arm && op != UnsafeExpr) return false;
        i += b.tokens[i].kind == ';';
        if (b.tokens[i++].kind != '}') return false;
        while (arm && word(b, i, "else")) {
            while (b.tokens[i].kind != '{') i++;
            i = skip_group(b, i);
        }
    }
    return (depth || c.tail) && statement_end(b, i);
}

// Hand an 'or' block over to statements() if it ends its statement and needs more than
// the calls, prints and exits that expression() compiles.
GPU_NOINLINE bool statement_fallback(LOCAL Builder &c, Operator op, bool needed, bool discarded) {
    Input b = c.b;
    if (c.or_site != 1 || (!needed && !discarded) || (op.kind != Fallback && op.kind != ErrorFallback)) return false;
    c.or_site = 0;
    if (b.tokens[c.i-1].kind != '{' || !statement_end(b, skip_group(b, c.i-1))) return false;
    uint depth = 1;
    for (uint i = c.i; depth; i++) {
        uint k = b.tokens[i].kind;
        if (!k) return false;
        if (k == '{') depth++;
        if (k == '}') depth--;
        bool found = needed || assignment(k);
        if (!found && k == Name) {
            if (depth == 1) {
                found = word(b, i, "for") || word(b, i, "defer") || word(b, i, "match");
                if (word(b, i, "if") && (i == c.i || array_line_break(b, i))) {
                    uint j = i;
                    while (b.tokens[j].kind && b.tokens[j].kind != '{') j++;
                    found = !word(b, skip_group(b, j), "else");
                }
            } else found = word(b, i, "return") || word(b, i, "continue") || word(b, i, "break") ||
                           word(b, i, "println") || word(b, i, "eprintln") || word(b, i, "assert");
        }
        if (found) {
            c.type = op.target;
            c.or_site = (op.commas << 1) | uint(op.kind == ErrorFallback);
            return true;
        }
    }
    return false;
}

// On success the payload is already in x0. A terminating failure path
// needs no replacement value and must not change the type at the join.
GPU_NOINLINE uint finish_fallback(LOCAL Builder &c, Operator fallback, bool terminal) {
    if (fallback.kind == ErrorFallback) {
        c.locals--;
        while (c.names[c.locals] & View) c.locals--; // smart casts in the block
    }
    if (!terminal) {
        if (!fallback.target || box_value(c, fallback.target, true) ||
            (c.type != fallback.target && ((c.type != Nil && !array_type(c.type)) || !assignable(c.b, fallback.target, c.type)))) return 18;
        pop_value(c, 0);
    }
    if (c.error || c.pc - fallback.commas >= (1u << 18)) return 11;
    c.b.code[fallback.commas] |= (c.pc - fallback.commas) << 5;
    c.type = fallback.target;
    read_box(c, c.type); // the success path can come from an element
    if (c.type) emit(c, Push);
    return c.error;
}

// Both omitted and named arguments use the final by-value @[params] struct.
GPU_NOINLINE uint params_type(LOCAL Builder &c, Function f, uint supplied, bool named = false) {
    if (supplied+1 != f.argc || f.external ||
        (f.kind != Plain && f.kind != Method && f.kind != StaticMethod) ||
        (supplied < 32 && (f.mut_args & (1u << supplied)))) return Void;
    uint type = param_type(c.b, f, supplied);
    if (type < Record || type >= Reference) return Void;
    Function decl = c.b.functions[type - Record];
    if (decl.kind != StructDecl || !(named || (decl.attributes & ParamsStruct)) ||
        (decl.attributes & NoInit)) return Void;
    return type;
}

GPU_NOINLINE bool default_argument(LOCAL Builder &c, Function f, uint supplied) {
    uint type = params_type(c, f, supplied);
    if (!type) return false;
    Function decl = c.b.functions[type - Record];
    if (decl.mut_args || decl.offset) return false;
    emit_call(c, type - Record);
    return true;
}

GPU_NOINLINE bool immutable_root(LOCAL Builder &c, uint first);

// The first token of the names, fields and indices that end at a token, or zero.
GPU_NOINLINE uint chain_start(Input b, uint end) {
    GLOBAL Token *t = b.tokens;
    for (;;) {
        for (uint depth = 0; t[end].kind == ']' || depth; end--) {
            uint k = t[end].kind;
            if (!k) return 0;
            depth += k == ']';
            depth -= k == '[';
            if (!depth) { end--; break; }
        }
        if (t[end].kind == ']') continue;
        if (t[end].kind != Name) return 0;
        if (t[end-1].kind != '.') return end;
        end -= 2;
    }
}

// The type of a cast such as &Node(ptr) or &u32(ptr), or zero. Move to its operand.
GPU_NOINLINE uint pointer_cast(LOCAL Builder &c) {
    uint next = c.i;
    if (lookup(c, c.i+1) >= 0) return Void;
    uint type = read_type(c.b, next, false, c.file);
    if (c.b.tokens[next].kind != '(' || !type ||
        (!record_ref(type) && !(type > Opaque && type < AliasPointer) && !alias_pointer(type))) return Void;
    c.i = next+1;
    return type;
}

// A `mut t T` argument stands for a reference where the context wants one, as in `Node{ parent: t }`,
// and `*t` is a copy of its struct.
GPU_NOINLINE bool argument_reference(LOCAL Builder &c, LOCAL Operator *ops, uint depth, uint expected, uint slot) {
    if (!mutable_record(c, slot) || !chain_end(c.b, c.i+1)) return false;
    while (depth && (ops[depth-1].kind == UnsafeExpr || ops[depth-1].kind == Group)) depth--;
    Operator op = depth ? ops[depth-1] : Operator{Void, 0, 0};
    uint reference = Reference + record_id(c.types[slot]);
    bool pointer = op.kind == Deref || op.kind == IsNil ||
                   (op.kind == CastValue && (record_ref(op.target) || op.target == Opaque));
    if (!pointer && (depth ? literal_context(c, op) : expected) != reference) return false;
    own_local(c, slot, true);
    c.type = reference;
    return true;
}

// The `mut *p` argument for a variable with a reference or a pointer to an array.
GPU_NOINLINE bool mut_pointee(LOCAL Builder &c, uint param) {
    int slot = lookup(c, c.i+2);
    if (slot < 0 || !chain_end(c.b, c.i+3)) return false;
    uint type = c.types[slot];
    bool record = param >= Record && param < Reference && type == param + (Reference - Record);
    if (!record && !(array_pointer(type) && array_pointee(type) == param)) return false;
    load_local(c, uint(slot), 0);
    if (record) emit(c, 0xb2400000); // orr x0, x0, #1, as in mutable_receiver()
    emit(c, Push);
    c.type = param;
    c.i += 3;
    return true;
}

GPU_NOINLINE uint mutable_receiver(LOCAL Builder &c, Function f) {
    if (c.receiver == c.i) return 0;
    // A reference can mutate its target even when the binding is immutable.
    if (record_ref(c.type)) {
        pop_value(c, 0);
        emit(c, 0xb2400000); // orr x0, x0, #1
        emit(c, Push);
        return c.error;
    }
    if (f.kind == InterfaceMethod) {
        // The value has a reference to the object. Only the variable at the start matters.
        uint first = chain_start(c.b, c.i-1);
        return first && !immutable_root(c, first) ? c.error : 13;
    }
    int slot = lookup(c, c.i-1);
    Function caller = c.b.functions[c.function_id];
    if (!slot && caller.kind == Method && c.b.tokens[caller.name-3].kind == '&' && c.types[0] == c.type &&
        c.b.tokens[c.i-2].kind != '.') {
        // The reference that the caller got is in x0.
        pop_value(c, 0);
        emit(c, 0xb2400000); // orr x0, x0, #1
        emit(c, Push);
        return c.error;
    }
    if (slot < 0 || !c.writable[slot] || c.types[slot] != c.type ||
        (c.i >= 2 && c.b.tokens[c.i-2].kind == '.')) return 13;
    pop_value(c, 0);
    local_address(c, uint(slot));
    emit(c, Push);
    return c.error;
}

GPU_NOINLINE bool convert_sequence(LOCAL Builder &c) {
    bool bytes = c.type == Str && word(c.b, c.i+1, "bytes");
    bool number = plain_integer(c.type) && word(c.b, c.i+1, "str"), hex = word(c.b, c.i+1, "hex");
    if (!bytes && !number && !(c.type == Str && word(c.b, c.i+1, "runes")) &&
        !(c.type == ArrayUnit + Rune && word(c.b, c.i+1, "string")) &&
        !(c.type == Rune && word(c.b, c.i+1, "str")) &&
        !(c.type == ArrayUnit + U8 && (hex || word(c.b, c.i+1, "bytestr")))) return false;
    pop_value(c, 0);
    if (number) {
        decimal_string(c, signed_type(c.type));
        c.type = Str;
    } else if (c.type == Str) string_array(c, bytes);
    else if (c.type == ArrayUnit + U8) bytes_text(c, hex);
    else encode_runes(c);
    emit(c, Push);
    return true;
}

// Copy x1 elements at the address x0 to an array.
LITERAL uint PointerElements[] = {
    0x36f80041, // tbz w1, #31, Lvalid
    0xd4200020, // brk #1
    0xa9bf07e0, // Lvalid: stp x0, x1, [sp, #-16]!
    0xaa0103e0, // mov x0, x1
    0xd37df000, // lsl x0, x0, #3
    0x91002000, // add x0, x0, #8
    CallMalloc,
    0xa8c10be1, // ldp x1, x2, [sp], #16
    0xf9000002, // str x2, [x0]
    0x91002003, // add x3, x0, #8
    0xb40000a2, // Lnext: cbz x2, Ldone
    0xf8408424, // ldr x4, [x1], #8
    0xf8008464, // str x4, [x3], #8
    0xd1000442, // sub x2, x2, #1
    0x17fffffc, // b Lnext
    // Ldone
};

GPU_NOINLINE void pointer_elements(LOCAL Builder &c, uint shift) {
    c.reloc_count++; // CallMalloc
    emit_elements(c, PointerElements, sizeof(PointerElements) / sizeof(uint), shift);
}

// Methods of arrays and maps with one argument, for any receiver. MethodArgument holds
// the receiver type and one of these.
enum { FindFirst = 1, FindLast, HasElement, RepeatArray, ReserveSlots, DeleteKey, SortWith, SortedWith, CopyBytes };

GPU_NOINLINE uint collection_method(Input b, uint name, uint type) {
    if (type == U8Pointer || type == Opaque) return word(b, name, "vbytes") ? CopyBytes : 0;
    if (map_type(type)) return word(b, name, "delete") ? DeleteKey : word(b, name, "reserve") ? ReserveSlots : 0;
    if (!array_type(type) || fixed_length(type)) return 0;
    if (word(b, name, "index")) return FindFirst;
    if (word(b, name, "last_index")) return FindLast;
    if (word(b, name, "contains")) return HasElement;
    if (word(b, name, "repeat")) return RepeatArray;
    if (word(b, name, "ensure_cap") || word(b, name, "grow_cap")) return ReserveSlots;
    if (word(b, name, "sort_with_compare")) return SortWith;
    return word(b, name, "sorted_with_compare") ? SortedWith : 0;
}

// The type of the argument, which gives a literal its type.
GPU uint method_argument(Input b, Operator op) {
    return op.commas <= HasElement ? element_type(op.target) : op.commas == DeleteKey ? map_key(b, op.target) :
           op.commas <= ReserveSlots || op.commas == CopyBytes ? uint(Int) : uint(Void);
}

// Leave the index of the slot equal to x0 in the array x1 in x0, or -1.
GPU_NOINLINE void find_slot(LOCAL Builder &c, uint type, bool wide, bool last) {
    uint load = indexed_load(type, 4, 1, 3);
    emit(c, 0xf9400022); // ldr x2, [x1]
    emit(c, 0x91002021); // add x1, x1, #8
    emit(c, last ? 0xaa0203e3 : 0xd2800003); // mov x3, x2 or #0
    if (last) {
        emit(c, 0xb40000c3); // next: cbz x3, done
        emit(c, 0xd1000463); // sub x3, x3, #1
        emit(c, load);
        emit(c, wide ? 0xeb00009f : 0x6b00009f); // cmp x4, x0
        emit(c, 0x54ffff81); // b.ne next
        emit(c, 0x14000002); // b found
        emit(c, 0x92800003); // done: mov x3, #-1
        emit(c, 0xaa0303e0); // found: mov x0, x3
        return;
    }
    emit(c, 0xeb02007f); // next: cmp x3, x2
    emit(c, 0x540000c2); // b.hs missing
    emit(c, load);
    emit(c, 0x91000463); // add x3, x3, #1
    emit(c, wide ? 0xeb00009f : 0x6b00009f); // cmp x4, x0
    emit(c, 0x54ffff61); // b.ne next
    emit(c, 0x14000002); // b found
    emit(c, 0xd2800003); // missing: mov x3, #0
    emit(c, 0xd1000460); // found: sub x0, x3, #1
}

// A mut method needs a mutable variable, unless a reference leads to the value.
GPU_NOINLINE bool immutable_root(LOCAL Builder &c, uint first) {
    int slot = c.b.tokens[first].kind == Name ? lookup(c, first) : -1;
    return slot >= 0 && !c.writable[slot] && !record_ref(c.types[slot]) && !sum_ref(c.types[slot]);
}

GPU_NOINLINE void sort_slots(LOCAL Builder &c, uint type, bool addresses) {
    uint shift = element_shift(type);
    if (shift < 3) {
        // Sort a copy with eight bytes for each element.
        emit(c, 0xa9bf07e0); // stp x0, x1, [sp, #-16]!
        emit(c, 0xf9400000); // ldr x0, [x0]
        array_size(c, 3);
        library_call(c, CallMalloc);
        emit(c, 0xa9400be1); // ldp x1, x2, [sp]
        emit(c, 0xf9400024); // ldr x4, [x1]
        emit(c, 0xf9000004); // str x4, [x0]
        emit(c, 0x91002021); // add x1, x1, #8
        emit(c, 0x91002003); // add x3, x0, #8
        emit(c, 0xb40000a4); // cbz x4, copied
        emit(c, element_code(0xf8408425, shift) ^ (signed_elements(type) ? 0xc00000 : 0)); // loop: load and advance x1
        emit(c, 0xf8008465); // str x5, [x3], #8
        emit(c, 0xf1000484); // subs x4, x4, #1
        emit(c, 0x54ffffa1); // b.ne loop
        emit(c, 0xf90007e0); // copied: str x0, [sp, #8]
        emit(c, 0xaa0203e1); // mov x1, x2
    }
    emit(c, 0xd2800002 | (uint(addresses) << 5)); // mov x2, #addresses
    c.reloc_count++; // CallMalloc
    emit_block(c, SortSlots, sizeof(SortSlots) / sizeof(uint));
    if (shift < 3) {
        emit(c, 0xa8c107e0); // ldp x0, x1, [sp], #16
        emit(c, 0xf9400004); // ldr x4, [x0]
        emit(c, 0x91002003); // add x3, x0, #8
        emit(c, 0x91002021); // add x1, x1, #8
        emit(c, 0xb40000a4); // cbz x4, done
        emit(c, 0xf8408425); // loop: ldr x5, [x1], #8
        emit(c, element_code(0xf8008465, shift)); // str x5, [x3], #size
        emit(c, 0xf1000484); // subs x4, x4, #1
        emit(c, 0x54ffffa1); // b.ne loop
    }
}

// Copy the array on the expression stack before sorting it.
GPU void copy_receiver(LOCAL Builder &c) {
    emit(c, Push | 31); // start at zero
    slice_sequence(c, false, false);
    emit(c, Push);
}

// Close a comparison that starts after the branch in site, and load its address into x1.
GPU_NOINLINE void end_comparison(LOCAL Builder &c, uint site) {
    emit(c, 0xd65f03c0); // ret
    if (c.error || c.pc - site >= (1u << 18)) {
        c.error = 11;
        return;
    }
    c.b.code[site] |= c.pc - site;
    emit(c, 0x10000001 | (((site+1 - c.pc) & 0x7ffff) << 5)); // adr x1, comparison
}

// sort() and sorted() without an argument. The receiver is on the expression stack.
GPU_NOINLINE uint sort_elements(LOCAL Builder &c, bool copied) {
    uint type = underlying_integer(element_type(c.type)), site = c.pc;
    if (copied) {
        copy_receiver(c);
        site = c.pc;
    }
    emit(c, Branch);
    if (type == Str || string_alias(type)) {
        emit(c, 0xf81f0ffe); // str x30, [sp, #-16]!
        compare_strings(c);
        emit(c, 0x93407c00); // sxtw x0, w0
        emit(c, 0xf84107fe); // ldr x30, [sp], #16
    } else if (float_type(type)) {
        // NaN values come last.
        uint wide = type == F64 ? 1u << 22 : 0;
        emit(c, type == F64 ? 0x9e670000 : 0x1e270000); // fmov d0, x0
        emit(c, type == F64 ? 0x9e670021 : 0x1e270021); // fmov d1, x1
        emit(c, 0x1e212000 | wide); // fcmp d0, d1
        emit(c, 0x9a9fd7e0); // cset x0, gt
        emit(c, 0x1e202000 | wide); // fcmp d0, d0
        emit(c, 0x54000067); // b.vc done
        emit(c, 0x1e212020 | wide); // fcmp d1, d1
        emit(c, 0x9a9f67e0); // cset x0, vc
    } else if (signed_type(type) || unsigned_type(type)) {
        emit(c, 0xeb01001f); // cmp x0, x1
        emit(c, unsigned_type(type) ? 0x9a9f97e0 : 0x9a9fd7e0); // cset x0, hi or gt
    } else return 18;
    end_comparison(c, site);
    emit(c, copied ? 0xf94003e0 : Pop); // ldr x0, [sp]
    sort_slots(c, c.type, false);
    return c.error;
}

// Compile the comparison of sort(a.x < b.x) as a function that shares this frame. It is
// true if a belongs before b, and the sort passes the later element first.
GPU_NOINLINE uint begin_sort(LOCAL Builder &c, LOCAL Operator &op, bool copied) {
    GLOBAL Token *t = c.b.tokens;
    // Like V, allow only < or > between selectors, elements and method calls of a and b.
    uint depth = 1, names[2] = {0, 0}, compares = 0;
    for (uint i = c.i+3; depth && t[i].kind; i++) {
        uint k = t[i].kind;
        bool open = k == '(' || k == '[';
        if (k == ')' || k == ']') depth--;
        else if (k == Name && t[i-1].kind != '.') {
            bool second = word(c.b, i, "b");
            if (!second && !word(c.b, i, "a")) return 9;
            if (!names[second]) names[second] = i;
        } else if (depth == 1 && (k == '<' || k == '>')) compares++;
        else if (depth == 1 && k != Name && k != '.' && !open) return 18;
        depth += open;
    }
    if (compares != 1) return 18;
    if (!names[0] || !names[1]) return 18;
    if (c.locals + 2 > c.slots) return 11;
    if (copied) copy_receiver(c);
    op = Operator{SortBody, c.type, c.pc << 1 | uint(copied)};
    emit(c, Branch);
    emit(c, 0xf81f0ffe); // str x30, [sp, #-16]!
    for (uint j = 0; j < 2; j++) {
        emit(c, Store | (c.locals << 10) | (1-j));
        c.names[c.locals] = names[j];
        c.types[c.locals] = element_type(c.type);
        c.writable[c.locals++] = false;
    }
    return c.error;
}

GPU_NOINLINE uint finish_sort(LOCAL Builder &c, Operator op) {
    if (c.type != Bool) return 18;
    pop_value(c, 0);
    emit(c, 0xf84107fe); // ldr x30, [sp], #16
    end_comparison(c, op.commas >> 1);
    emit(c, op.commas & 1 ? 0xf94003e0 : Pop); // ldr x0, [sp]
    sort_slots(c, op.target, false);
    if (op.commas & 1) emit(c, Pop);
    c.locals -= 2;
    c.type = op.commas & 1 ? op.target : uint(Void);
    return c.error;
}

// The comparison functions of sort_with_compare() take references to two elements. One
// to a record is the element itself, and any other one the address of its slot.
GPU_NOINLINE uint sort_with(LOCAL Builder &c, uint type, bool copied) {
    uint elem = element_type(type);
    if (!callback_type(c.type)) return 10;
    Function f = c.b.functions[c.type - CallbackBase];
    if (f.argc != 2 || f.result != Int || f.second || error_kind(f) || f.mut_args) return 10;
    bool record = elem >= Record && elem < Reference;
    for (uint j = 0; j < 2; j++) {
        uint param = param_type(c.b, f, j);
        if (param != Opaque && !(record ? record_ref(param) && record_id(param) == elem - Record :
            elem && (param == slot_pointer(elem) || param == slot_pointer(underlying_integer(elem))))) return 10;
    }
    pop_value(c, 1);
    if (copied) {
        emit(c, Push | 1);
        emit(c, 0xf9400be0); // ldr x0, [sp, #16]
        emit(c, Push);
        copy_receiver(c);
        emit(c, Pop);
        emit(c, Pop | 1);
        emit(c, 0xf90003e0); // str x0, [sp]
    } else emit(c, Pop);
    sort_slots(c, type, !record);
    if (copied) emit(c, Pop);
    return c.error;
}

// Finish a method of an array or a map. Without a result c.type is Void.
GPU_NOINLINE uint finish_method(LOCAL Builder &c, Operator op) {
    uint type = op.target, method = op.commas, expected = method_argument(c.b, op);
    if (method == SortWith || method == SortedWith) {
        uint err = sort_with(c, type, method == SortedWith);
        c.type = method == SortWith ? uint(Void) : type;
        return err;
    }
    if (expected == Int ? !sequence_index(c.type) && c.type != Int && !(map_type(type) && unsigned_type(c.type)) :
        method == DeleteKey ? underlying_integer(c.type) != underlying_integer(expected) :
        c.type != expected) return 10;
    if (method == ReserveSlots) {
        // The capacity is not visible. Only evaluate the argument.
        pop_value(c, 0);
        emit(c, 0x910043ff); // add sp, sp, #16
        c.type = Void;
        return c.error;
    }
    if (method == DeleteKey) {
        pop_value(c, 0);
        emit(c, Pop | 1);
        delete_key(c, expected);
        c.type = Void;
        return c.error;
    }
    if (method == CopyBytes) {
        if (!c.unsafe_depth) return 21;
        pop_value(c, 1);
        emit(c, Pop);
        pointer_elements(c, 0);
        c.type = ArrayUnit + U8;
        return c.error;
    }
    pop_value(c, method == RepeatArray ? 1 : 0);
    emit(c, method == RepeatArray ? uint(Pop) : Pop | 1);
    if (method == RepeatArray) {
        c.reloc_count++; // CallMalloc
        emit_elements(c, RepeatSlots, sizeof(RepeatSlots) / sizeof(uint), element_shift(type));
        c.type = type;
        return c.error;
    }
    if (expected == Str && method != FindLast) search_strings(c, method == FindFirst);
    else {
        if (!signed_type(underlying_integer(expected)) && !unsigned_type(underlying_integer(expected)) &&
            !enum_type(expected) && expected != Bool) return 18;
        find_slot(c, type, is_wide(expected), method == FindLast);
        if (method == HasElement) {
            emit(c, 0xb100041f); // cmn x0, #1
            emit(c, 0x1a9f07e0); // cset w0, ne
        }
    }
    c.type = method == HasElement ? Bool : Int;
    return c.error;
}

// Methods without arguments. Return zero for any other name, or else Accepted or an
// error. Without a result c.type is Void, and otherwise the result is on the stack.
GPU_NOINLINE uint plain_method(LOCAL Builder &c, uint first, bool statement) {
    uint name = c.i+1, type = c.type;
    bool array = array_type(type) && !fixed_length(type), map = map_type(type);
    if (map && word(c.b, name, "values")) {
        c.type = collected_array(map_value(c.b, type));
        map_keys(c, c.type, 8);
        return Accepted;
    }
    if (map && word(c.b, name, "move")) {
        if (immutable_root(c, first)) return 13;
        // Move the contents to a new header, and leave the old one empty.
        emit(c, 0x52800200); // mov w0, #16
        library_call(c, CallMalloc);
        emit(c, 0xf94003e1); // ldr x1, [sp]
        emit(c, 0xa9400c22); // ldp x2, x3, [x1]
        emit(c, 0xa9000c02); // stp x2, x3, [x0]
        emit(c, 0xa9007c3f); // stp xzr, xzr, [x1]
        emit(c, 0xf90003e0); // str x0, [sp]
        return Accepted;
    }
    if (array && word(c.b, name, "sorted")) {
        uint err = sort_elements(c, true);
        return err ? err : uint(Accepted);
    }
    bool lengths = word(c.b, name, "sort_by_len");
    if (type == ArrayUnit + Str && (lengths || word(c.b, name, "sort_ignore_case"))) {
        if (!statement) return 18;
        if (immutable_root(c, first)) return 13;
        uint id = library_function(c, lengths ? "compare_strings_by_len" : "compare_lower_strings", Token{});
        if (c.error) return c.error;
        if (id == c.b.state->capacity) return 9;
        function_address(c, id);
        emit(c, 0xaa0003e1); // mov x1, x0
        emit(c, Pop);
        sort_slots(c, type, false);
        c.type = Void;
        return Accepted;
    }
    bool clear = map && word(c.b, name, "clear"), sort = array && word(c.b, name, "sort");
    bool reverse = array && word(c.b, name, "reverse_in_place");
    bool release = (array || map || type == Str || type == ErrorValue) && word(c.b, name, "free");
    if (!clear && !sort && !reverse && !release) return 0;
    if (!statement) return 18;
    if (release ? !c.unsafe_depth : immutable_root(c, first)) return release ? 21 : 13;
    c.type = Void;
    if (sort) {
        c.type = type;
        uint err = sort_elements(c, false);
        c.type = Void;
        return err ? err : uint(Accepted);
    }
    pop_value(c, 0); // the value to free stays valid, as no memory is reused
    if (clear) emit(c, 0xa9007c1f); // stp xzr, xzr, [x0] (head, count)
    if (reverse) emit_elements(c, ReverseSlots, sizeof(ReverseSlots) / sizeof(uint), element_shift(type));
    return Accepted;
}

// Keep the running result below the cursor and remaining length so calls
// and nested predicates can use the ordinary expression stack.
GPU_NOINLINE uint begin_predicate(LOCAL Builder &c, uint kind) {
    uint slot = c.locals++;
    c.names[slot] = c.i; // the method dot represents the implicit 'it'
    c.types[slot] = element_type(c.type);
    c.writable[slot] = false;
    pop_value(c, 0);
    emit(c, 0xf9400001); // ldr x1, [x0]
    emit(c, 0x91002002); // add x2, x0, #8
    emit(c, 0xd10083ff); // sub sp, sp, #32
    if (kind == ArrayFilter || kind == ArrayMap) {
        // Reserve one slot per input plus the length. The predicate may
        // have side effects, so never run it a second time to size the result.
        emit(c, 0xa90007e2); // stp x2, x1, [sp]
        emit(c, 0x91000420); // add x0, x1, #1
        emit(c, 0xd37df000); // lsl x0, x0, #3
        library_call(c, CallMalloc);
        emit(c, 0xf900001f); // str xzr, [x0]
        emit(c, 0xa94007e2); // ldp x2, x1, [sp]
    } else emit(c, kind == ArrayAll ? 0x52800020 : 0x52800000);
    emit(c, 0xf9000be0); // loop: str x0, [sp, #16]
    uint done = c.pc;
    emit(c, 0xb4000001); // cbz x1, done
    emit(c, element_code(0xf8408440, element_shift(c.type)) ^ (signed_elements(c.type) ? 0xc00000 : 0)); // load and advance x2
    emit(c, 0xd1000421); // sub x1, x1, #1
    emit(c, 0xa90007e2); // stp x2, x1, [sp]
    read_box(c, c.types[slot]);
    emit(c, Store | (slot << 10));
    return done;
}

// Types with an ordinary eight-byte slot in a dynamic array. A bare function
// name has a callback type, but V calls it for each element instead.
GPU bool mapped_element(LOCAL Builder &c, uint type) {
    return type && type < 32 * ArrayUnit && type != Nil && type != NoneValue && type != TypeParam &&
           type != Timespec && !native_record(type) && !fixed_length(type) && !callback_type(type) &&
           !handler_type(type) && !optional_payload(c.b.functions, type);
}

// As in V's array lowering, evaluate the predicate for every element.
GPU_NOINLINE uint finish_predicate(LOCAL Builder &c, Operator op) {
    bool map = op.kind == ArrayMap;
    if (map) c.type = element_tag(c.type);
    if (map ? !mapped_element(c, c.type) : c.type != Bool) return 18;
    c.locals = op.commas;
    pop_value(c, 0);
    emit(c, 0xf9400be1); // ldr x1, [sp, #16]
    uint loop = op.target;
    if (map) {
        emit(c, 0xf9400022); // ldr x2, [x1]
        c.type = array_of(c.type);
        emit(c, 0x91002023); // add x3, x1, #8
        emit(c, indexed_store(element_shift(c.type), 0, 3, 2));
        emit(c, 0x91000442); // add x2, x2, #1
        emit(c, 0xf9000022); // str x2, [x1]
    } else if (op.kind == ArrayFilter) {
        // x1 still points to the result. Append the saved 'it' to it.
        c.type = collected_array(c.types[op.commas]);
        emit(c, 0x340000e0); // cbz w0, skip
        emit(c, 0xf9400022); // ldr x2, [x1]
        emit(c, Load | (op.commas << 10) | 3);
        emit(c, 0x91002024); // add x4, x1, #8
        emit(c, indexed_store(element_shift(c.type), 3, 4, 2));
        emit(c, 0x91000442); // add x2, x2, #1
        emit(c, 0xf9000022); // str x2, [x1]
    } else {
        if (op.kind == ArrayCount) c.type = Int;
        emit(c, op.kind == ArrayCount ? 0x8b000020 : op.kind == ArrayAll ? 0x0a000020 : 0x2a000020); // add/and/orr
        loop--; // store the new boolean before testing the remaining length
    }
    emit(c, 0xa94007e2); // skip: ldp x2, x1, [sp]
    emit(c, Branch | ((loop - c.pc) & 0x3ffffff));
    if (c.error || c.pc - op.target >= (1u << 18)) return 11;
    c.b.code[op.target] |= (c.pc - op.target) << 5;
    emit(c, 0x910043ff); // done: drop cursor, leaving the result on the stack
    return c.error;
}

// Give the slots after the locals the types of a call's results.
GPU_NOINLINE uint result_types(LOCAL Builder &c, uint fn, uint count) {
    if (count == 1) return 18;
    if (c.locals + count > c.slots) return 11;
    Function f = c.b.functions[fn];
    uint i = f.name + f.second;
    for (uint j = 1; j < count; j++) {
        uint type = read_type(c.b, i, false, f.file);
        if (!type || c.b.tokens[i].kind != (j+1 == count ? ')' : ',')) return 18;
        i++;
        c.types[c.locals+j] = type;
    }
    return c.error;
}

// The end of the 'if' chain, 'match' or unsafe block at i, or zero if it cannot have a value.
GPU_NOINLINE uint block_end(Input b, uint i) {
    bool chain = word(b, i, "if");
    if (!chain && !word(b, i, "match") && !(word(b, i, "unsafe") && b.tokens[i+1].kind == '{')) return 0;
    for (;;) {
        i++;
        while (b.tokens[i].kind != '{' || word(b, i-1, "or")) {
            uint k = b.tokens[i].kind;
            if (!k) return 0;
            i = k == '(' || k == '[' || k == '{' ? skip_group(b, i) : i+1;
        }
        i = skip_group(b, i);
        if (!chain) return i;
        if (!word(b, i++, "else")) return 0;
        if (!word(b, i, "if")) return skip_group(b, i);
    }
}

GPU bool statement_keyword(Input b, uint i) {
    return word(b, i, "return") || word(b, i, "continue") || word(b, i, "break") || word(b, i, "for") ||
           word(b, i, "defer") || word(b, i, "mut") || word(b, i, "assert") || word(b, i, "println") || word(b, i, "eprintln") ||
           (word(b, i, "exit") && b.tokens[i+1].kind == '(');
}

// Whether the call at i never returns.
GPU_NOINLINE bool noreturn_call(LOCAL Builder &c, uint i) {
    GLOBAL Token *t = c.b.tokens;
    bool qualified = t[i+1].kind == '.';
    if (t[i].kind != Name || t[i + (qualified ? 3 : 1)].kind != '(' || lookup(c, i) >= 0) return false;
    if (!qualified && (word(c.b, i, "panic") || word(c.b, i, "exit"))) return true;
    uint mod = qualified ? qualifier_module(c.b, c.file, i) : file_module(c.b, c.file);
    if (qualified && !mod) return false;
    uint slot = visible_slot(c.b, c.file, i + (qualified ? 2 : 0), mod, qualified);
    uint fn = slot != table_size(c.b) && c.b.object[slot] ? c.b.object[slot]-1 : c.b.state->capacity;
    if (fn == c.b.state->capacity && !qualified && library_module(c.b)) fn = library_function(c, "", t[i]);
    return fn != c.b.state->capacity && c.b.functions[fn].kind != EnumDecl &&
           (c.b.functions[fn].attributes & NoReturn) != 0;
}

// Whether the block with the first token i is just an expression for expression(). Anything
// unclear is not. Advance i to the closing brace.
GPU_NOINLINE bool plain_block(LOCAL Builder &c, LOCAL uint &i) {
    Input b = c.b;
    uint start = i;
    if (statement_keyword(b, i) || noreturn_call(c, i)) return false;
    while (b.tokens[i].kind != '}') {
        uint k = b.tokens[i].kind;
        if (!k || k == ';' || k == ',' || (assignment(k) && k != Append)) return false;
        if (i != start && k != '.' && k != And && k != Or && k != '+' && starts_line(b, i)) return false;
        if (word(b, i, "if")) {
            i = block_end(b, i);
            if (!i) return false; // without a value
        } else i = k == '(' || k == '[' || k == '{' ? skip_group(b, i) : i+1;
    }
    return i != start;
}

// Whether expression() can compile the 'if' at the cursor: the arms are plain and no
// condition declares or narrows a name.
GPU_NOINLINE bool plain_arms(LOCAL Builder &c, uint hint) {
    Input b = c.b;
    if (!word(b, c.i, "if") || sum_value(hint) || interface_type(hint) ||
        optional_payload(b.functions, hint)) return false;
    uint i = c.i;
    bool last = false;
    for (;;) {
        for (i++; !last && b.tokens[i].kind != '{';) {
            uint k = b.tokens[i].kind;
            if (!k || k == Declare || word(b, i, "is") || word(b, i, "or")) return false;
            i = k == '(' || k == '[' ? skip_group(b, i) : i+1;
        }
        if (!last) i++;
        if (word(b, i, "none") || word(b, i, "error") || !plain_block(c, i)) return false;
        if (last) return true;
        if (!word(b, ++i, "else")) return false;
        last = !word(b, ++i, "if");
    }
}

// Whether expression() can compile the 'or' block at the cursor: calls that print or exit, and
// then a value, a return or a loop exit.
GPU_NOINLINE bool plain_fallback(LOCAL Builder &c) {
    Input b = c.b;
    for (uint i = c.i;;) {
        if (word(b, i, "continue") || word(b, i, "break")) return b.tokens[i+1].kind != Name; // a label
        if (b.tokens[i].kind == '}') return true;
        if (b.tokens[i+1].kind == '(' && (word(b, i, "println") || word(b, i, "eprintln") || word(b, i, "exit"))) {
            bool leaves = word(b, i, "exit");
            i = skip_group(b, i+1);
            if (b.tokens[i].kind == ';') i++;
            if (leaves && b.tokens[i].kind != '}') return false; // the rest never runs
            continue;
        }
        if (word(b, i, "return") && b.tokens[++i].kind == '}') return true;
        return plain_block(c, i);
    }
}

// expression() does not compile statements. When it gets to a block that has some, the whole
// statement stops with NeedValue, statements() compiles the block at this point of the code, and
// the statement starts over. It emits the same code again up to the block, skips that and goes on
// with its value in x0. A record of five words per block lies at the end of the instruction range.
enum { NeedValue = 26, RecordWords = 5, FrameWords = 8 };
enum { SeveralValues = 0xffff0000u }; // a hint for a block with this plus the count of values
GPU_NOINLINE uint finished_value(LOCAL Builder &c, uint hint) {
    for (uint at = c.limit; at < c.frame; at += RecordWords) {
        GLOBAL uint *value = c.b.code + at;
        if (value[0] != c.i) continue;
        c.i = value[1];
        c.pc = value[2];
        c.reloc_count = value[3];
        c.type = value[4];
        return c.error;
    }
    c.want = hint;
    return NeedValue;
}

GPU bool pop_method(Input b, uint name) {
    return word(b, name, "pop") || word(b, name, "pop_left");
}

// Find a method call with a receiver that the method or a built-in pop() can change, and that
// is a field, an element or a global. Return the '.' before the name.
GPU_NOINLINE uint place_receiver(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    uint end = target_end(c.b, c.i);
    if (!end || t[end].kind != '.' || t[end+1].kind != Name || t[end+2].kind != '(') return 0;
    if (end == c.i+1 && lookup(c, c.i) >= 0 && !pop_method(c.b, end+1)) return 0;
    Target d = make_target(c.b, c.i, end);
    c.unsafe_depth++;
    uint err = walk_target(c, d, end);
    c.unsafe_depth--;
    uint type = d.type;
    if (err || d.native) return 0;
    if (pop_method(c.b, end+1) && array_type(type) && !fixed_length(type)) return end;
    uint owner = sum_value(type) ? sum_id(type) : (integer_alias(type) || string_alias(type)) ? type & 65535 :
                 named_bytes(type) ? type - ByteArrayBase : enum_type(type) && type != ChanState ? type - EnumBase :
                 type >= Record && type < Reference ? record_id(type) : ~0u;
    if (owner == ~0u) return 0;
    uint slot = function_slot(c.b, end+1, MethodScope + owner, false);
    if (slot == table_size(c.b) || !c.b.object[slot]) return 0;
    Function f = c.b.functions[c.b.object[slot]-1];
    return f.kind == Method && (f.mut_args & 1) ? end : 0;
}

// Whether a method with a reference receiver can change the receiver or keep a reference to it. It
// cannot if it only reads fields.
GPU_NOINLINE bool needs_address(Input b, Function f) {
    GLOBAL Token *t = b.tokens;
    if (f.kind != Method || (f.mut_args & 1) || t[f.name-3].kind != '&') return false;
    if (f.end - f.body > 400) return true;
    for (uint i = f.body; i < f.end; i++) {
        if (t[i].kind == StringLit)
            for (uint p = t[i].start; p < t[i].end; p++)
                if (b.src[p] == '$') return true; // the names in an interpolation are elsewhere
        if (t[i].kind != Name || t[i-1].kind == '.' || !same(b, i, f.name-4)) continue;
        uint end = target_end(b, i), k = t[end].kind;
        if (end == i+1 ? t[i-1].kind != '*' : t[i-1].kind == '&' || word(b, i-1, "mut") || k == '.' || assignment(k))
            return true;
    }
    return false;
}

// Whether the variable, field or element at the cursor is the receiver of such a method.
GPU_NOINLINE bool borrowed_receiver(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    uint end = target_end(c.b, c.i);
    if (!end || t[end].kind != '.' || t[end+1].kind != Name || t[end+2].kind != '(') return false;
    Target d = make_target(c.b, c.i, end);
    int slot = lookup(c, c.i);
    if (slot < 0) return false;
    if (end == c.i+1) d.type = c.types[slot];
    else {
        c.unsafe_depth++;
        uint err = walk_target(c, d, end);
        c.unsafe_depth--;
        if (err) return false;
    }
    if (d.native || d.type < Record || d.type >= Reference || !box_words(c, d.type)) return false;
    uint found = function_slot(c.b, end+1, MethodScope + record_id(d.type), false);
    return found != table_size(c.b) && c.b.object[found] && needs_address(c.b, c.b.functions[c.b.object[found]-1]);
}

// Continue after an index of a receiver, or at its start. The operator holds its first token
// and the number of values on the stack. Leave the address of the receiver there.
GPU_NOINLINE uint next_receiver(LOCAL Builder &c, LOCAL Operator &op, LOCAL bool &operand) {
    GLOBAL Token *t = c.b.tokens;
    uint first = op.commas >> 7, done = op.commas & 127;
    uint end = target_end(c.b, first);
    Target d = make_target(c.b, first, end);
    if (d.indices > 100) return 11;
    c.unsafe_depth++;
    d.relaxed = !walk_target(c, d, end) && d.linked;
    c.unsafe_depth--;
    for (uint i = first, n = 0; done < d.indices; i++) {
        if (t[i].kind != '[') continue;
        if (n++ < done) { i = skip_group(c.b, i)-1; continue; }
        uint err = walk_target(c, d, i);
        if (err) return err;
        uint type = map_pointer(d.type) ? map_pointee(d.type) : d.type;
        op.target = map_type(type) ? map_key(c.b, type) : uint(Int);
        op.commas++;
        c.i = i+1;
        operand = true;
        return c.error;
    }
    d.detached = true;
    uint err = walk_target(c, d, end, true);
    if (err) return err;
    c.type = d.type;
    offset_address(c, 0, d.offset*8);
    bool left = word(c.b, end+1, "pop_left");
    if (pop_method(c.b, end+1) && array_type(c.type)) {
        if (t[end+3].kind != ')') return 10;
        emit(c, Push);
        emit(c, 0xf9400000);
        emit(c, Push);
        array_end(c, !left);
        emit(c, 0xf9400be0); // ldr x0, [sp, #16] (the slot)
        if (left) emit(c, 0xd2800001); // mov x1, #0
        store_edit(c, d.type, false, left, false);
        emit(c, Pop);
        emit(c, 0x910043ff); // add sp, sp, #16
        c.type = element_type(d.type);
        c.i = end+4;
    } else {
        c.receiver = end;
        c.i = end;
    }
    if (d.indices) emit(c, 0x910003ff | (d.indices << 14)); // add sp, sp, #indices
    emit(c, Push);
    operand = false;
    return c.error;
}

// Whether a statement goes on with a member or an element of the result of its call.
GPU bool call_chain(LOCAL Builder &c, uint i) {
    return c.type && (c.b.tokens[i].kind == '.' || (c.b.tokens[i].kind == '[' && !starts_line(c.b, i)));
}

// Whether the callee could reach the array of the range at [first, open) in another way: through
// its receiver, or an argument that is the array, holds it or is another 'mut' range of it. It
// would not see the changes to the copy then.
GPU_NOINLINE bool shared_range(Input b, uint first, uint open) {
    GLOBAL Token *t = b.tokens;
    uint call = first;
    for (uint depth = 1; depth; ) {
        uint k = t[--call].kind;
        if (!k) return true;
        if (k == ')' || k == ']' || k == '}') depth++;
        if (k == '(' || k == '[' || k == '{') depth--;
    }
    uint end = skip_group(b, call)-1;
    bool receiver = t[call-2].kind == '.';
    uint i = receiver ? chain_start(b, call-3) : call+1;
    while (i && i < end) {
        bool writes = word(b, i, "mut");
        uint at = i + uint(writes || t[i].kind == '&'), n = 0;
        uint last = receiver ? call-2 : 0;
        while (first+n < open && at+n != last && same(b, at+n, first+n) && t[at+n].kind == t[first+n].kind) n++;
        uint k = t[at+n].kind;
        if (n && at != first && (last ? at+n == last : k == ',' || k == ')' || (first+n == open && k == '[' && writes)))
            return true;
        if (receiver) {
            receiver = false;
            i = call+1;
            continue;
        }
        while (i < end && t[i].kind != ',')
            i = t[i].kind == '(' || t[i].kind == '[' || t[i].kind == '{' ? skip_group(b, i) : i+1;
        i++;
    }
    return false;
}

// Give the array of a 'mut []T{}' argument a slot, and replace it with the address of that.
GPU_NOINLINE void new_cell(LOCAL Builder &c);
GPU_NOINLINE void lent_literal(LOCAL Builder &c) {
    uint i = c.i, depth = 0;
    for (;;) {
        uint k = c.b.tokens[--i].kind;
        if (!k || k == '{') return;
        if (k == ')' || k == ']' || k == '}') {
            for (depth = 1; depth;) {
                k = c.b.tokens[--i].kind;
                if (k == ')' || k == ']' || k == '}') depth++;
                if (!k || k == '(' || k == '[' || k == '{') depth--;
            }
        } else if (k == '(' || k == ',') break;
    }
    if (!word(c.b, i+1, "mut") || c.b.tokens[i+2].kind != '[') return;
    emit(c, Pop);
    new_cell(c);
    emit(c, Push);
}

// Load the array of a 'mut a[i..j]' argument and move to its range.
GPU_NOINLINE uint lent_array(LOCAL Builder &c, uint range) {
    Target d = make_target(c.b, c.i+1, range);
    if (d.indices || shared_range(c.b, c.i+1, range)) return 10;
    c.unsafe_depth++; // V takes a view of an immutable array too
    uint err = walk_target(c, d, range, true);
    c.unsafe_depth--;
    if (err) return err;
    if (!array_type(d.type) || d.native) return 10;
    uint elem = element_type(d.type);
    if (elem != Str && !signed_type(underlying_integer(elem)) && !unsigned_type(underlying_integer(elem)) &&
        !enum_type(elem) && elem != Bool && !float_type(elem)) return 10;
    int slot = range == c.i+2 ? lookup(c, c.i+1) : -1;
    target_value(c, slot, d.offset);
    c.type = d.type;
    c.i = range+1;
    return c.error;
}

// The state of expression() for its parts. Metal compiles one large function with far more memory than
// several small ones. A part returns Next to try the following part, Again after it consumed tokens,
// or the result of expression().
struct Parse {
    Operator ops[64];
    uint k, depth, tuple, first, locals, start_pc, start_relocs, start_breaks, start_continues, result_count, expected;
    bool operand, views, condition, call_statement, borrow_arm;
};
enum { Next = ~1u, Again = ~2u };

// An operand in the place that the pending operator gives it: an or block, an argument.
GPU_NOINLINE uint pending_operand(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL uint &tuple = p.tuple;
    LOCAL bool &operand = p.operand;
    uint result_count = p.result_count;
    bool call_statement = p.call_statement;
    if (depth == 64) return 11;
    if (c.or_site && depth == 1 && statement_fallback(c, ops[0], tuple, call_statement)) {
        if (tuple && !call_statement) return result_types(c, tuple-1, result_count);
        if (tuple) c.type = Void;
        return result_count == 1 ? c.error : 18;
    }
    if (tuple) return 19;
    if (in_fallback(ops, depth) && t[c.i-1].kind == '{' && !plain_fallback(c)) {
        c.i--;
        uint err = finished_value(c, ops[depth-1].target);
        if (err) return err;
        bool leaves = !c.type;
        if (!leaves) emit(c, Push);
        err = finish_fallback(c, ops[--depth], leaves);
        if (err || (!c.type && !depth)) return err ? err : c.error;
        operand = false;
        return Again;
    }
    if (k == Name && in_fallback(ops, depth)) {
        uint err = loop_exit(c, ops, depth);
        if (err == Accepted) {
            err = finish_fallback(c, ops[--depth], true);
            if (err) return err;
            c.i++;
            if (!c.type && !depth) return c.error;
            operand = false;
            return Again;
        }
        if (err) return err;
        uint action = fallback_statement(c);
        if (action) {
            uint hint = action == FallbackReturn ? c.b.functions[c.function_id].result :
                        action == FallbackExit ? Int : Void;
            ops[depth++] = Operator{action, hint, 0};
            c.i += action == FallbackReturn ? 1 : 2;
            if (action == FallbackReturn && t[c.i].kind == '}') {
                c.type = Void;
                operand = false;
            }
            return Again;
        }
    }
    // C literals are legal only in an explicit &char argument position.
    if (depth && (ops[depth-1].kind == Invoke || ops[depth-1].kind == SpawnInvoke ||
                  ops[depth-1].kind == SpawnPointer || ops[depth-1].kind == InvokePointer)) {
        Operator call = ops[depth-1];
        Function target = c.b.functions[call.target];
        if (call.kind == Invoke && k == Name && t[c.i+1].kind == ':') {
            uint type = params_type(c, target, call.commas, true);
            if (!type || (c.b.functions[type-Record].attributes & EmbedsRecord)) return 10;
            if (depth >= 63) return 11;
            emit_call(c, type - Record);
            emit(c, Push);
            // The two masks track supplied fields until the call's closing ')'.
            ops[depth++] = Operator{NamedFields, 0, 0};
            ops[depth++] = Operator{Instance, type, c.i};
            c.i += 2;
            return Again;
        }
        bool packed = target.attributes & PackedArgs;
        if (packed && call.kind == Invoke && call.commas+1 == target.argc && k == '.' &&
            t[c.i+1].kind == '.' && t[c.i+2].kind == '.') {
            ops[depth-1].kind = Spread;
            c.i += 3;
            return Again;
        }
        if (packed ? call.commas >= 4095 : (call.commas >= (target.external ? 16 : 32) ||
            (call.commas >= target.argc && target.kind != Variadic))) return 10;
        if (call.commas < 32 && (target.mut_args & (1u << call.commas))) {
                    bool pointee = word(c.b, c.i, "mut") && t[c.i+1].kind == '*' && t[c.i+2].kind == Name;
                    if (pointee && mut_pointee(c, param_type(c.b, target, call.commas))) {
                        operand = false;
                        return Again;
                    }
                    if (pointee && lookup(c, c.i+2) >= 0 && !chain_end(c.b, c.i+3)) {
                        ops[depth++] = Operator{Address, TakeMutable | MutPointee, 0};
                        c.i += 2;
                        return Again;
                    }
            uint range = word(c.b, c.i, "mut") && lookup(c, c.i+1) >= 0 ? lent_range(c.b, c.i+1) : 0;
            if (range) {
                uint err = lent_array(c, range);
                if (err) return err;
                emit(c, Push);
                ops[depth++] = Operator{Index, c.type, LentSlice};
                        return Again;
                    }
            if (word(c.b, c.i, "mut") && t[c.i+1].kind == Name && lookup(c, c.i+1) >= 0 &&
                !chain_end(c.b, c.i+2)) {
                ops[depth++] = Operator{Address, TakeMutable, 0};
                c.i++;
                return Again;
            }
            if (word(c.b, c.i, "mut") && call.kind == Invoke && (t[c.i+1].kind == '&' || t[c.i+1].kind == '*')) {
                bool through = t[c.i+1].kind == '*';
                ops[depth++] = Operator{MutArgument, param_type(c.b, target, call.commas), through};
                c.i += 1 + uint(through);
                return Again;
            }
            if (word(c.b, c.i, "mut") && t[c.i+1].kind == '[') {
                k = t[++c.i].kind; // a literal, see lent_literal()
                return Next;
            }
            if (!word(c.b, c.i, "mut") || t[c.i+1].kind != Name ||
                (t[c.i+2].kind != ',' && t[c.i+2].kind != ')')) return 10;
            int slot = lookup(c, c.i+1);
            if (slot < 0 || !c.writable[slot]) return 13;
            uint param = param_type(c.b, target, call.commas);
            c.type = c.types[slot];
            if (record_ref(c.type) && param >= Record && param < Reference &&
                record_id(c.type) == record_id(param)) {
                load_local(c, uint(slot), 0);
                emit(c, 0xb2400000); // orr x0, x0, #1, as in mutable_receiver()
                c.type = param;
            } else if (c.type == param) {
                // A thread can outlive a record that is not a reference.
                if (call.kind >= SpawnInvoke && call.kind <= SpawnPointer &&
                    param >= Record && param < Reference) return 10;
                local_address(c, uint(slot));
            } else return 10;
            c.i += 2;
            emit(c, Push);
            operand = false;
            return Again;
        }
        if (target.external && call.kind == Invoke && call.commas < target.argc &&
            k == '&' && t[c.i+1].kind == Name && t[c.i+2].kind == '.' && t[c.i+3].kind == Name &&
            (t[c.i+4].kind == ',' || t[c.i+4].kind == ')')) {
            int slot = lookup(c, c.i+1);
            uint offset = 0;
            uint type = slot < 0 ? Void : field_type(c.b, c.types[slot], c.i+3, offset);
            if (pthread_slot(type) && offset < EmbeddedOffset) {
                c.type = param_type(c.b, target, call.commas);
                if (c.type != Opaque && !(c.type >= NamedPointer &&
                    pthread_type(c.b, c.type - NamedPointer) == type)) return 10;
                load_local(c, uint(slot), 0);
                emit(c, 0xf9400000 | (offset << 10)); // ldr x0, [x0, #field]
                emit(c, Push);
                c.i += 4;
                operand = false;
                return Again;
            }
        }
        if (target.kind == ProcRusage && call.commas == 1) {
            uint err = rusage_call(c, call);
            if (err) return err;
            depth--;
            if (!depth && call_statement) return c.error;
            emit(c, Push);
            operand = false;
            return Again;
        }
        if (target.kind == IntrinsicOp && !call.commas && k == '&' && word(c.b, c.i+1, "voidptr") &&
            t[c.i+2].kind == '(' && t[c.i+3].kind == '&') {
            // &voidptr(&ch.field) addresses the slot, not its contents.
            if (t[c.i+4].kind != Name || t[c.i+5].kind != '.' ||
                t[c.i+6].kind != Name || t[c.i+7].kind != ')' ||
                t[c.i+8].kind != (target.argc == 1 ? ')' : ',')) return 10;
            int slot = lookup(c, c.i+4);
            uint offset = 0;
            if (slot < 0 || !record_ref(c.types[slot]) ||
                field_type(c.b, c.types[slot], c.i+6, offset, target.argc == 2) != AtomicSlot ||
                offset >= EmbeddedOffset) return 10;
            load_local(c, uint(slot), 0);
            if (offset) emit(c, 0x91000000 | (offset << 13));
            emit(c, Push);
            c.type = Opaque;
            c.i += 8;
            operand = false;
            return Again;
        }
        if (target.external && call.kind == Invoke && k == '&' && word(c.b, c.i+1, "C") &&
            t[c.i+2].kind == '.' && word(c.b, c.i+3, "termios") && t[c.i+4].kind == '(' &&
            t[c.i+5].kind == Name && t[c.i+6].kind == ')' && t[c.i+7].kind == ')') {
            int slot = lookup(c, c.i+5);
            if (slot >= 0 && c.types[slot] != Opaque) {
                uint err = termios_call(c, call, uint(slot));
                if (err) return err;
                depth--;
                if (!depth && call_statement) return c.error;
                emit(c, Push);
                operand = false;
                return Again;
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
            return Again;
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
            return Again;
        }
        if (k == Name && (t[c.i+1].kind == ',' || t[c.i+1].kind == ')') && lookup(c, c.i) >= 0 &&
            param_type(c.b, target, call.commas) == Opaque) {
            // V passes the address of a variable that is not a pointer.
            uint slot = uint(lookup(c, c.i)), type = c.types[slot];
            bool box = box_words(c, type);
            if (box || sequence_index(type) || float_type(type) || type == Bool || type == Str || array_type(type)) {
                if (!box) local_address(c, slot);
                else if (c.writable[slot]) own_local(c, slot, true);
                else load_local(c, slot, 0);
                c.type = Opaque;
                c.i++;
                emit(c, Push);
                operand = false;
                return Again;
            }
        }
        bool target_of = k == '*';
        if ((k == Name || target_of) && lookup(c, c.i+uint(target_of)) >= 0 &&
            record_ref(param_type(c.b, target, call.commas))) {
            ops[depth++] = Operator{Address, target_of ? uint(BorrowTarget) : uint(Borrow), 0};
            c.i += uint(target_of);
            return Again;
        }
        if (word(c.b, c.i, "c") && t[c.i+1].kind == StringLit) {
            uint text = param_type(c.b, target, call.commas);
            if ((text != CStr && text != U8Pointer && text != Opaque) ||
                (t[c.i+2].kind != ',' && t[c.i+2].kind != ')')) return 10;
            uint err = string_literal(c, t[c.i+1], false);
            if (err) return err;
            c.i += 2;
            c.type = text;
            emit(c, Push);
            operand = false;
            return Again;
        }
    }
    return Next;
}

// Operands that start with a keyword, a bracket or a prefix operator.
GPU_NOINLINE uint keyword_operand(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL bool &operand = p.operand;
    uint expected = p.expected;
    bool call_statement = p.call_statement;
    if (k == '.' && t[c.i+1].kind == '.' && depth && ops[depth-1].kind == Index &&
        !(ops[depth-1].commas & SliceStart)) {
        c.type = Int;
        emit(c, 0x52800000);
        emit(c, Push);
        operand = false;
        return Again;
    }
    if (k == Name && word(c.b, c.i, "err")) {
        int slot = expression_local(c, t[c.i]);
        if (slot >= 0 && c.types[slot] == ErrorValue) {
            load_local(c, slot, 0);
            c.type = ErrorValue;
            smart_cast(c, c.i, depth ? literal_context(c, ops[depth-1]) : expected);
            emit(c, Push);
            c.i++;
            operand = false;
            return Again;
        }
    }
    if (t[c.i+1].kind == '(' && (word(c.b, c.i, "error") ||
        word(c.b, c.i, "error_with_code"))) {
        ops[depth++] = Operator{MakeError, word(c.b, c.i, "error") ? 1u : 2u, 0};
        c.i += 2;
        return Again;
    }
    // Keep pending operands (including earlier arguments) below the
    // condition and its two arms. Only the selected arm runs.
    if (k == Name && (word(c.b, c.i, "if") || word(c.b, c.i, "match"))) {
        uint hint = depth ? literal_context(c, ops[depth-1]) : expected;
        if (!plain_arms(c, hint)) {
            uint err = finished_value(c, hint);
            if (err) return err;
            emit(c, Push);
            operand = false;
            return Again;
        }
        ops[depth++] = Operator{IfTest, hint, 0};
        c.i++;
        return Again;
    }
    if (word(c.b, c.i, "unsafe") && t[c.i+1].kind == '{' && !nil_literal(c.b, c.i)) {
        uint inner = c.i+2;
        if (!plain_block(c, inner)) {
            uint err = finished_value(c, depth ? literal_context(c, ops[depth-1]) : expected);
            if (err) return err;
            emit(c, Push);
            operand = false;
            return Again;
        }
        ops[depth++] = Operator{UnsafeExpr, 0, 0};
        c.unsafe_depth++;
        c.i += 2;
        return Again;
    }
    if (k == '$' && word(c.b, c.i+1, "embed_file")) {
        if (!text_embed(c.b, c.i)) return 15;
        uint file = embedded_file(c.b, c.i);
        if (file == c.b.state->file_count) {
            // Only layout may publish a request to the host.
            c.b.functions[c.function_id].pos = c.i;
            return NeedEmbed;
        }
        emit_call(c, c.b.code[c.b.files[file]*8]);
        c.type = Str;
        c.i += 9;
        emit(c, Push);
        operand = false;
        return Again;
    }
    if (k == '$') {
        uint close = 0, resume = 0;
        uint err = select_branch(c.b, c.i, close, resume, c.function_id);
        if (err) return err;
        if (!close || close == c.i) return 8;
        ops[depth++] = Operator{Selected, close, resume};
        return Again;
    }
    if (k == Arrow) {
        ops[depth++] = Operator{Receive, 0, 0};
        c.i++;
        return Again;
    }
    if (word(c.b, c.i, "chan")) {
        c.type = read_type(c.b, c.i, false, c.file);
        if (!channel_type(c.type) || t[c.i].kind != '{') return 18;
        if (word(c.b, c.i+1, "cap") && t[c.i+2].kind == ':') {
            ops[depth++] = Operator{Capacity, c.type, 0};
            c.i += 3;
            return Again;
        }
        if (t[c.i+1].kind != '}') return 18;
        c.i += 2;
        emit(c, 0xd2800000);
        uint err = make_channel(c);
        if (err) return err;
        emit(c, Push);
        operand = false;
        return Again;
    }
    if (callback_type(k)) {
        uint err = function_literal(c, k - CallbackBase);
        if (err) return err;
        operand = false;
        return Again;
    }
    if (word(c.b, c.i, "spawn")) {
        uint mod = file_module(c.b, c.file);
        c.i++;
        if (callback_type(t[c.i].kind) || lookup(c, c.i) >= 0) {
            ops[depth++] = Operator{SpawnTarget, 0, 0};
            return Again;
        }
        bool qualified = qualified_name(c.b, c.i);
        if (qualified) {
            mod = qualifier_module(c.b, c.file, c.i);
            if (!mod) return 9;
            c.i += 2;
        }
        if (t[c.i].kind != Name || t[c.i+1].kind != '(') return 8;
        uint slot = visible_slot(c.b, c.file, c.i, mod, qualified);
        if (slot == table_size(c.b) || !c.b.object[slot]) return 9;
        uint id = c.b.object[slot]-1;
        Function fn = c.b.functions[id];
        if (qualified && !is_exported(fn)) return 9;
        if (fn.kind != Plain || fn.specialization) return 18;
        c.i += 2;
        if (t[c.i].kind != ')') {
            ops[depth++] = Operator{SpawnInvoke, id, 0};
            return Again;
        }
        if (fn.argc) return 10;
        uint err = spawn_call(c, id, false, call_statement && !depth);
        if (err || !c.type) return err;
        operand = false;
        return Again;
    }
    if (k == '[') {
        // A bare [] takes its dynamic array type from the context. The next token or line
        // separates it from a type such as []int. Operators and the elements of an
        // outer literal do not provide a context.
        uint after = t[c.i+1].kind != ']' ? 0 : starts_line(c.b, c.i+2) ? uint(',') : t[c.i+2].kind;
        uint hint = Void;
        if (!depth) hint = after && statement_end(c.b, c.i+2) ? expected : Void;
        else if ((after == '}' || after == ')' || after == ',') && ops[depth-1].kind > Negate &&
                 ops[depth-1].kind != FillArray && !array_literal(ops[depth-1].kind))
            hint = literal_context(c, ops[depth-1]);
        if (array_type(hint) && !fixed_length(hint)) {
            c.type = hint;
            make_array(c, 0);
            emit(c, Push);
            c.i += 2;
            operand = false;
            return Again;
        }
        uint scalar = dimension_end(c.b, c.i);
        if (scalar && starts_line(c.b, scalar)) scalar = 0; // a list, and the next statement
        if (scalar && t[scalar].kind == '[')
            scalar = t[scalar+1].kind == ']' ? scalar+2 : dimension_end(c.b, scalar);
        if (scalar && t[scalar].kind == '&') scalar++;
        if (scalar && t[scalar].kind == Name && t[scalar+1].kind == '.') scalar += 2;
        if (t[c.i+1].kind == ']' || (scalar && t[scalar].kind == Name && t[scalar+1].kind == '{')) {
            c.type = read_type(c.b, c.i, false, c.file);
            if (!array_type(c.type) || t[c.i].kind != '{') return 18;
            if (fixed_length(c.type) && element_type(c.type) == Opaque && !c.unsafe_depth) return 21;
            if (t[c.i+1].kind != '}') {
                c.i++;
                ops[depth++] = Operator{0, c.type, 0};
                uint err = begin_array_field(c, ops[depth-1]);
                if (err) return err;
                return Again;
            }
            if ((fixed_sums(c.type) || fixed_refs(c.type)) && !c.unsafe_depth) return 21;
            c.i += 2;
            if (fixed_length(c.type)) zero_array(c, c.type);
            else make_array(c, 0);
            emit(c, Push);
            operand = false;
        } else if (t[c.i+1].kind == '.' && t[c.i+2].kind == '.' && t[c.i+3].kind == '.') {
            ops[depth++] = Operator{SpreadArray, Void, 0};
            c.i += 4;
        } else {
            uint hint = depth && (ops[depth-1].kind == Contains || ops[depth-1].kind == NotContains)
                && enum_type(ops[depth-1].target) ? ops[depth-1].target : Void;
            uint context = depth ? literal_context(c, ops[depth-1]) : expected;
            if (array_type(context) && (interface_type(element_type(context)) || sum_value(element_type(context)) ||
                                        (enum_type(element_type(context)) && t[c.i+1].kind == '.')))
                hint = element_type(context);
            ops[depth++] = Operator{ArrayLiteral, hint, 0};
            c.i++;
        }
        return Again;
    }
    if (k == '-' || k == '(' || k == '!' || k == '~' || k == '*') {
        ops[depth++] = Operator{uint(k == '-' ? Negate : k == '!' ? Not : k == '~' ? Complement : k == '*' ? Deref : Group), 0, 0};
        c.i++;
        return Again;
    }
    return Next;
}

// Casts, sizes and addresses.
GPU_NOINLINE uint conversion_operand(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL bool &operand = p.operand;
    if (t[c.i+1].kind == '(' && word(c.b, c.i, "isnil")) {
        ops[depth++] = Operator{IsNil, 0, 0};
        c.i += 2;
        return Again;
    }
    if (t[c.i+1].kind == '(' && (word(c.b, c.i, "_likely_") || word(c.b, c.i, "_unlikely_"))) {
        ops[depth++] = Operator{Group, Bool, 0};
        c.i += 2;
        return Again;
    }
    if (t[c.i+1].kind == '(' && word(c.b, c.i, "sizeof")) {
        uint bytes = size_of(c);
        if (!bytes) return 18;
        load_u32(c, bytes);
        c.type = Int;
        emit(c, Push);
        operand = false;
        return Again;
    }
    uint type = t[c.i+1].kind != '(' ? uint(Void) : word(c.b, c.i, "IError") ? uint(ErrorValue) :
                numeric_type(c.b, c.i);
    uint binding = c.b.functions[c.function_id].specialization;
    if (binding && binding != Str && binding != Bool &&
        same(c.b, c.i, c.b.functions[c.function_id].name+2)) {
        if (t[c.i+1].kind == '(') type = binding;
        if (t[c.i+1].kind == '{' && t[c.i+2].kind == '}') {
            emit(c, 0x52800000);
            c.type = binding;
            c.i += 3;
            emit(c, Push);
            operand = false;
            return Again;
        }
    }
    if (type) {
        ops[depth++] = Operator{CastValue, type, 0};
        c.i += 2;
        return Again;
    }
    if (k == '&' && t[c.i+1].kind == Name && lookup(c, c.i+1) >= 0 && !chain_end(c.b, c.i+2)) {
        uint slot = uint(lookup(c, c.i+1)), root = c.types[slot];
        uint holder = depth;
        while (holder && ops[holder-1].kind == CastValue) holder--;
        bool argument = holder && (ops[holder-1].kind == Invoke || ops[holder-1].kind == MutArgument);
        if (t[c.i+2].kind == '[' && array_type(root) && !c.unsafe_depth &&
            (fixed_length(root) ? !argument : c.writable[slot])) return 21;
        ops[depth++] = Operator{Address, TakeReference, 0};
        c.i++;
        return Again;
    }
    if (k == '&' && startup_address(c, c.i+1)) {
        ops[depth++] = Operator{Address, TakeReference, 0};
        c.i++;
        return Again;
    }
    if (k == '&' && t[c.i+1].kind == '(') {
        if (!c.unsafe_depth) return 21;
        ops[depth++] = Operator{FieldAddress, 0, 0};
        c.i++;
        return Again;
    }
    if (k == And) {
        uint dest = read_type(c.b, c.i, false, c.file);
        if ((!record_link(dest) && dest != CStrPointer && dest != U16PointerPointer) || t[c.i].kind != '(') return 18;
        ops[depth++] = Operator{CastValue, dest, 0};
        c.i++;
        return Again;
    }
    if (depth && ops[depth-1].kind == CastValue && t[c.i+1].kind == ')' && t[c.i-1].kind == '(' &&
        (ops[depth-1].target == Opaque || record_ref(ops[depth-1].target))) {
        // A mutable argument is a pointer for V.
        int slot = lookup(c, c.i);
        if (slot >= 0 && indirect(c, uint(slot)) && box_words(c, c.types[slot])) {
            own_local(c, uint(slot), true);
            c.type = Reference + record_id(c.types[slot]);
            c.i++;
            emit(c, Push);
            operand = false;
            return Again;
        }
    }
    if (word(c.b, c.i, "voidptr") && t[c.i+1].kind == '(') {
        ops[depth++] = Operator{CastValue, Opaque, 0};
        c.i += 2;
        return Again;
    }
    if (k == '&' && word(c.b, c.i+1, "char") && t[c.i+2].kind == '(') {
        ops[depth++] = Operator{CastValue, CStr, 0};
        c.i += 3;
        return Again;
    }
    if (t[c.i+1].kind == '(' && (word(c.b, c.i, "byteptr") || word(c.b, c.i, "charptr"))) {
        ops[depth++] = Operator{CastValue, word(c.b, c.i, "charptr") ? uint(CStr) : uint(U8Pointer), 0};
        c.i += 2;
        return Again;
    }
    if (word(c.b, c.i, "string") && t[c.i+1].kind == '(') {
        ops[depth++] = Operator{CastValue, Str, 1};
        c.i += 2;
        return Again;
    }
    if (word(c.b, c.i, "cstring_to_vstring") && t[c.i+1].kind == '(') {
        if (!c.unsafe_depth) return 21;
        ops[depth++] = Operator{CastValue, Str, 0};
        c.i += 2;
        return Again;
    }
    if (k == '&' && t[c.i+1].kind == Name) {
        uint dest = pointer_cast(c);
        if (dest) {
            ops[depth++] = Operator{CastValue, dest, 0};
            return Again;
        }
    }
    return Next;
}

// Replace the value in x0 with the address of a cell that holds it.
GPU_NOINLINE void new_cell(LOCAL Builder &c) {
    emit(c, Push);
    emit(c, 0x52800100); // mov w0, #8
    library_call(c, CallMalloc);
    emit(c, Pop | 1);
    emit(c, 0xf9000001); // str x1, [x0]
}

// A literal with its address taken, and a name of this or another module.
GPU_NOINLINE uint reference_operand(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL uint &tuple = p.tuple;
    LOCAL bool &operand = p.operand;
    uint expected = p.expected;
    bool condition = p.condition;
    bool call_statement = p.call_statement;
    bool borrow_arm = p.borrow_arm;
    bool reference = k == '&';
    if (reference) {
        uint next = c.i;
        int slot = lookup(c, c.i+1);
        if (slot >= 0) {
            // Borrow the local for a call or a conditional output pointer.
            uint local_type = c.types[slot];
            if (array_type(local_type)) {
                if (!c.unsafe_depth && (!depth || (ops[depth-1].kind != Invoke &&
                    ops[depth-1].kind != CastValue && ops[depth-1].kind != InvokePointer))) return 21;
                c.type = array_address_type(local_type);
                if (!c.type) return 18;
                local_address(c, uint(slot));
                c.i += 2;
                emit(c, Push);
                operand = false;
                return Again;
            }
            if (native_record(local_type) && depth &&
                (ops[depth-1].kind == Invoke || ops[depth-1].kind == InvokePointer)) {
                load_local(c, uint(slot), 0);
                c.type = TimespecPointer + (local_type - CTimespec);
                c.i += 2;
                emit(c, Push);
                operand = false;
                return Again;
            }
            if (local_type >= Record && local_type < Reference) {
                if (c.writable[slot]) own_local(c, uint(slot), true);
                else load_local(c, uint(slot), 0);
                c.type = Reference + record_id(local_type);
                c.i += 2;
                emit(c, Push);
                operand = false;
                return Again;
            }
            if ((sum_value(local_type) && !c.writable[slot]) || map_type(local_type)) {
                load_local(c, uint(slot), 0);
                c.type = map_type(local_type) ? MapPointer + (local_type - MapBase) :
                         SumRef + sum_id(local_type);
                c.i += 2;
                emit(c, Push);
                operand = false;
                return Again;
            }
            bool native_arg = depth && ops[depth-1].kind == Invoke &&
                              c.b.functions[ops[depth-1].target].external;
            bool worker = local_type == Pthread && native_arg && !ops[depth-1].commas &&
                          c.b.functions[ops[depth-1].target].kind == WorkerCreate;
            if (worker && !c.writable[slot]) return 13;
            bool mask = local_type == U32 && native_arg;
            bool clock = local_type == Timespec && native_arg;
            if (mask && !c.writable[slot]) {
                // os.signal_ignore_internal initializes a local mask through libc.
                uint name = c.b.functions[ops[depth-1].target].name;
                if (!word(c.b, name, "sigemptyset") && !word(c.b, name, "sigaddset") &&
                    !word(c.b, name, "sigprocmask")) return 10;
            }
            bool alias = integer_alias(local_type);
            bool cast = depth && Opaque == (ops[depth-1].kind == CastValue ? ops[depth-1].target : literal_context(c, ops[depth-1]));
            if (!worker && !mask && !clock && !slot_pointer(local_type) && !(cast && (pointer_type(local_type) || sequence_index(local_type)))) return 10;
            // The slot outlives a call, but not the function.
            uint holder = depth;
            while (holder > 1 && (ops[holder-1].kind == CastValue || ops[holder-1].kind == Group || (holder < depth &&
                   ops[holder-1].kind == UnsafeExpr))) holder--;
            bool argument = holder && (ops[holder-1].kind == Invoke || ops[holder-1].kind == MutArgument || (holder < depth &&
                                       ops[holder-1].kind == Deref) ||
                                       ops[holder-1].kind == InvokePointer);
            bool stable = argument || (borrow_arm && !depth && t[c.i+2].kind == '}') || c.writable[slot] == CellSlot;
            if (!stable && (c.writable[slot] || worker || mask || clock)) return 18;
            if (stable) local_address(c, uint(slot));
            else { // a constant value
                load_local(c, uint(slot), 0);
                new_cell(c);
            }
            c.type = worker ? PthreadPointer : clock ? TimespecPointer : mask ? U32Pointer :
                     alias ? AliasPointer + (local_type & 65535) : slot_pointer(local_type) ? slot_pointer(local_type) : uint(Opaque);
            c.i += 2;
            emit(c, Push);
            operand = false;
            return Again;
        }
        if (depth && ops[depth-1].kind == Instance && t[c.i+1].kind == Name &&
            sum_ref(literal_context(c, ops[depth-1]))) {
            uint entry = function_slot(c.b, c.i+1, file_module(c.b, c.file), false);
            if (entry == table_size(c.b) || !c.b.object[entry]) return 9;
            uint id = c.b.object[entry]-1;
            Function value = c.b.functions[id];
            if (value.kind != StartupDecl || !sum_value(value.result) ||
                !word(c.b, value.name-1, "const")) return 18;
            c.type = SumRef + sum_id(value.result);
            emit_call(c, id);
            c.i += 2;
            emit(c, Push);
            operand = false;
            return Again;
        }
        if (depth && ops[depth-1].kind == Invoke &&
            c.b.functions[ops[depth-1].target].external && t[c.i+1].kind == Name) {
            uint entry = function_slot(c.b, c.i+1, file_module(c.b, c.file), false);
            if (entry < table_size(c.b) && c.b.object[entry]) {
                uint id = c.b.object[entry]-1;
                Function global_value = c.b.functions[id];
                if (global_value.kind == StartupDecl && (global_value.result == CMutex ||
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
                    return Again;
                }
            }
        }
        uint dest = read_type(c.b, next, false, c.file);
        if ((dest > Opaque || record_ref(dest) || sum_ref(dest)) && t[next].kind == '(') {
            ops[depth++] = Operator{CastValue, dest, 0};
            c.i = next+1;
            return Again;
        }
        if (native_pointer(dest) && t[next].kind == '{' && t[next+1].kind == '}') {
            native_storage(c, CTimespec + (dest - TimespecPointer), false);
            c.type = dest;
            c.i = next+2;
            emit(c, Push);
            operand = false;
            return Again;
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
                return Again;
            }
            if (word(c.b, c.i, "errno")) {
                library_call(c, CallErrno);
                emit(c, 0xb9800000); // ldrsw x0, [x0]
                c.type = Int;
            } else if (word(c.b, c.i, "SIG_ERR")) {
                emit(c, 0x92800000); // mov x0, #-1
                c.type = SignalError;
            } else if (listed_word(c.b, c.i, "stdin stdout stderr environ ")) {
                uint fn = library_function(c, "c_", t[c.i]);
                if (c.error) return c.error;
                emit_call(c, fn);
                c.type = Opaque;
            } else if (word(c.b, c.i, "SIG_DFL") || word(c.b, c.i, "SIG_IGN")) {
                emit(c, word(c.b, c.i, "SIG_IGN") ? 0xd2800020 : 0xd2800000);
                c.type = Opaque;
            } else if (word(c.b, c.i, "MAP_FAILED") || word(c.b, c.i, "EOF")) {
                emit(c, 0x92800000); // mov x0, #-1
                c.type = word(c.b, c.i, "EOF") ? Int : Opaque;
            } else {
                uint order = memory_order_value(c.b, c.i);
                uint code = order == ~0u ? darwin_constant(c.b, c.i) : order;
                if (code == ~0u) return 9;
                emit(c, 0x52800000 | ((code & 0xffff) << 5));
                if (code >> 16) emit(c, 0x72a00000 | ((code >> 16) << 5));
                if (code >> 31) emit(c, 0x93407c00); // sxtw x0, w0
                c.type = order == ~0u ? Int : I32;
            }
            emit(c, Push);
            c.i++;
            operand = false;
            return Again;
        }
    }
    if (k == '{') {
        uint type = depth ? literal_context(c, ops[depth-1]) : expected;
        if (in_fallback(ops, depth) && t[c.i+1].kind == '}') return 18;
        uint err = begin_map(c, ops[depth], type, operand);
        if (err) return err;
        depth += ops[depth].kind == MapSpread || operand;
        c.i += !operand;
        return Again;
    }
    if (k == '?') {
        uint dest = read_type(c.b, c.i, false, c.file);
        if (!optional_payload(c.b.functions, dest) || t[c.i].kind != '(') return 18;
        ops[depth++] = Operator{CastValue, dest, 0};
        c.i++;
        return Again;
    }
    if (word(c.b, c.i, "none")) {
        emit(c, 0xd2800000);
        c.type = NoneValue;
    } else if (word(c.b, c.i, "nil") && (c.unsafe_depth || plain_nil(c, depth ? ops[depth-1] : Operator{0, 0, 0}, depth ? Void : expected))) {
        emit(c, 0xd2800000);
        c.type = Nil;
    } else if (nil_literal(c.b, c.i)) {
        emit(c, 0xd2800000);
        c.type = Nil;
        c.i += 3;
    } else if (k == RuneLit) {
        uint ch = rune_literal(c.b, t[c.i]);
        if (ch == ~0u) return 15;
        uint context = !depth ? expected : precedence(ops[depth-1].kind) ? uint(Void) : literal_context(c, ops[depth-1]);
        if (context == U8 && ch > 255) return 17;
        load_u32(c, ch);
        c.type = context == U8 || context == Int ? context : Rune;
    } else if (word(c.b, c.i, "map")) {
        c.type = read_type(c.b, c.i, false, c.file);
        if (!map_type(c.type) || t[c.i].kind != '{' || t[c.i+1].kind != '}') return 18;
        c.i++;
        empty_map(c);
    } else if (k == StringLit || k == '@') {
        uint written = k == '@' ? pseudo_text(c) : 0;
        if (written && written != Accepted) return written;
        if (written) {
            c.i += 2;
            emit(c, Push);
            operand = false;
            return Again;
        }
        Token literal = t[c.i];
        if (k == '@') {
            uint last = compiler_string_end(c.b, c.i);
            if (!last) return 8;
            uint status = compiler_literal(c.b, c.i, last, literal);
            if (status) return status;
            c.i = last;
        }
        uint pieces = 0, group = 0;
        uint err = string_pieces(c, literal, true, 0, pieces, group);
        if (err) return err;
        if (group) {
            // Its braces hold tokens outside the main stream.
            ops[depth++] = Operator{Interpolation, c.i, pieces};
            c.i = group+1;
            return Again;
        }
        c.type = Str;
    } else if (word(c.b, c.i, "true") || word(c.b, c.i, "false")) {
        emit(c, word(c.b, c.i, "true") ? 0x52800020 : 0x52800000);
        c.type = Bool;
    } else if (word(c.b, c.i, "max_i64") || word(c.b, c.i, "min_i64")) {
        emit(c, word(c.b, c.i, "max_i64") ? 0x92f00000 : 0xd2f00000);
        c.type = Wide;
    } else if (k == Number && depth &&
               (ops[depth-1].target == CStr || (c.unsafe_depth && record_ref(ops[depth-1].target))) &&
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
        c.literal = c.i+1;
    } else if (k == Number) {
        bool negative = depth && ops[depth-1].kind == Negate;
        if (negative) depth--;
        uint hint = underlying_integer(expected);
        uint type = !depth && (hint == I8 || hint == I16 || hint == I32 || hint == Wide ||
                    (unsigned_type(hint) && !negative)) ? expected : Int;
        if (!depth && expected == OptionalU32 && !negative) type = U32;
        if (!depth && float_type(hint) && decimal_literal(c.b, t[c.i])) type = hint;
        if (depth) {
            Operator op = ops[depth-1];
            if (op.kind == CastValue && op.target != Str && op.target != ErrorValue && !string_alias(op.target) &&
                !(op.target >= Record && op.target < Reference) &&
                !float_type(op.target) && !pointer_type(op.target) && !sum_type(op.target) &&
                !interface_type(op.target) && !enum_type(op.target) && !optional_payload(c.b.functions, op.target) && !named_bytes(op.target) &&
                (!negative || signed_type(op.target) || op.target == U8))
                type = op.target;
            uint context = literal_context(c, op);
            if (!negative && (context == OptionalU32 ||
                (op.kind == CastValue && op.target == OptionalU32))) type = U32;
            hint = underlying_integer(context);
            if (float_type(hint) && decimal_literal(c.b, t[c.i])) type = hint;
            if (hint != Rune && (signed_type(hint) || (unsigned_type(hint) && !negative))) type = context;
            if (op.kind == TargetIndex || (op.kind == Index && map_type(op.target))) {
                uint key = op.kind == TargetIndex ? op.target : map_key(c.b, op.target);
                if (signed_type(key) || (!negative && unsigned_type(key))) type = key;
            }
            uint left = underlying_integer(op.target);
            if (negative && precedence(op.kind) == 3 && unsigned_type(left)) return 18;
            if (precedence(op.kind) && (left == U32 || left == U64) && !negative) type = op.target;
        }
        uint err = operand_literal(c, type, negative, depth && precedence(ops[depth-1].kind) > 3);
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
        } else if (op.kind == FillArray || op.kind == MapKey || op.kind == MapValue ||
                 (op.kind == Index && map_type(op.target))) type = literal_context(c, op);
        else if (op.kind != Eq && op.kind != Ne && op.kind != '|' && !array_literal(op.kind) &&
                   op.kind != FallbackReturn && op.kind != IfThen && op.kind != IfElse &&
                   op.kind != CastValue && op.kind != EnumHas && op.kind != EnumAll && op.kind != MethodArgument) return 18;
        if (optional_enum(type)) type = optional_payload(c.b.functions, type);
        c.i++;
        uint err = enum_member(c, type);
        if (err) return err;
    } else if (k == Name && !qualified && !(depth && ops[depth-1].kind == Address) && place_receiver(c)) {
        ops[depth++] = Operator{TargetIndex, Int, c.i << 7};
        uint err = next_receiver(c, ops[depth-1], operand);
        if (err) return err;
        if (!operand) depth--;
        return Again;
    } else if (k == Name && !qualified && !addressing(ops, depth) && borrowed_receiver(c)) {
        if (depth >= 63) return 11;
        ops[depth++] = Operator{Address, Borrow | BorrowReceiver, 0};
        return Again;
    } else if (k == Name && (qualified || lookup(c, c.i) < 0)) {
        uint slot = external ? function_slot(c.b, c.i, mod, true) :
                    visible_slot(c.b, c.file, c.i, mod, qualified);
        uint found = slot == table_size(c.b) || !c.b.object[slot] ? c.b.state->capacity : c.b.object[slot]-1;
        if (found == c.b.state->capacity && !qualified && !word(c.b, c.i, "max_u64") &&
            !word(c.b, c.i, "ChanState")) {
            // Public functions of the builtin module need no qualifier.
            found = library_function(c, "", t[c.i]);
            if (c.error) return c.error;
            if (found == c.b.state->capacity || !is_exported(c.b.functions[found])) return 9;
        }
        if (found == c.b.state->capacity) {
            // C functions of builtin are visible in every module as well.
            if (external && !library_module(c.b)) return NeedLibrary;
            if (qualified) return 9;
            if (word(c.b, c.i, "max_u64")) {
                emit(c, 0x92800000); // movn x0, #0
                c.type = U64;
            } else {
                if (!word(c.b, c.i, "ChanState") || !qualified_name(c.b, c.i)) return 9;
                c.i += 2;
                uint err = enum_member(c, ChanState);
                if (err) return err;
            }
            c.i++;
            emit(c, Push);
            operand = false;
            return Again;
        }
        uint fn = concrete_function(c, found, c.i);
        if (fn == c.b.state->capacity) return 10;
        // Selected types obey the same construction and visibility rules.
        if (!external && file_module(c.b, c.b.functions[fn].file) != file_module(c.b, c.file))
            qualified = true;
        if (qualified && !external && !is_exported(c.b.functions[fn])) return 9;
        if (static_owner(c.b.functions[fn].kind) && t[c.i+1].kind == '.' &&
            t[c.i+2].kind == Name && t[c.i+3].kind == '(') {
            c.i += 2;
            uint method = function_slot(c.b, c.i, StaticScope + fn, false);
            if (method == table_size(c.b) || !c.b.object[method]) {
                if (!flag_enum(c.b, c.b.functions[fn].result) || !word(c.b, c.i, "zero") ||
                    t[c.i+2].kind != ')') return 9;
                emit(c, 0x52800000); // a value without flags
                emit(c, Push);
                c.type = c.b.functions[fn].result;
                c.i += 3;
                operand = false;
                return Again;
            }
            fn = c.b.object[method]-1;
            if (qualified && !is_exported(c.b.functions[fn])) return 9;
        }
        if (c.b.functions[fn].kind == Signature) {
            if (t[c.i+1].kind != '(') return 18;
            ops[depth++] = Operator{CastValue, CallbackBase + fn, 0};
            c.i += 2;
            return Again;
        }
        if (c.b.functions[fn].kind == ModuleInit || c.b.functions[fn].kind == ReferenceAlias) return 18;
        c.type = c.b.functions[fn].result;
        if (record_decl(c.b.functions[fn].kind)) {
            if (!reference && t[c.i+1].kind == '(' && c.b.functions[fn].kind != UnionDecl) {
                ops[depth++] = Operator{CastValue, c.type, 0};
                c.i += 2;
                return Again;
            }
            uint origin = record_origin(c.b, fn);
            if ((c.b.functions[origin].attributes & NoInit) &&
                file_module(c.b, c.b.functions[origin].file) != file_module(c.b, c.file)) return 18;
            if (reference) c.type = Reference + fn;
            if (t[c.i+1].kind != '{') return 18;
            emit_call(c, fn);
            uint err = begin_instance(c, ops, depth, operand);
            if (err) return err;
            return Again;
        }
        if (c.b.functions[fn].kind == EnumDecl && t[c.i+1].kind == '(' && !reference) {
            ops[depth++] = Operator{CastValue, c.type, 0};
            c.i += 2;
            return Again;
        }
        if (c.b.functions[fn].kind == EnumDecl) {
            if (t[c.i+1].kind != '.' || t[c.i+2].kind != Name) return 18;
            c.i += 2;
            uint err = enum_member(c, c.type);
            if (err) return err;
            c.i++;
            emit(c, Push);
            operand = false;
            return Again;
        }
        if (c.b.functions[fn].kind == SumDecl || c.b.functions[fn].kind == InterfaceDecl ||
            c.b.functions[fn].kind == IntegerAlias || c.b.functions[fn].kind == StringAlias ||
            c.b.functions[fn].kind == ByteArrayAlias) {
            if (t[c.i+1].kind != '(') return 18;
            ops[depth++] = Operator{CastValue, c.type, 0};
            c.i += 2;
            return Again;
        }
        if (c.b.functions[fn].kind == ConstantDecl || c.b.functions[fn].kind == StartupDecl) {
            if (t[c.i+1].kind == '(') return 9;
            if (c.type == CMutex) return 18; // mutex storage cannot be copied
            emit_call(c, fn);
            literal_constant(c, c.b.functions[fn]);
            if (addressing(ops, depth)) address_global(c, ops[depth-1], c.b.functions[fn]);
            else {
                if (native_record(c.type) && t[c.i+1].kind != '.') native_storage(c, c.type, true);
                detach_fixed(c, c.i+1, c.type);
                emit(c, Push);
            }
            c.i++;
            operand = false;
            return Again;
        }
        if (t[c.i+1].kind != '(') {
            Function target = c.b.functions[fn];
            if (target.external || target.second ||
                target.attributes || target.kind != Plain) return 18;
            function_address(c, fn);
            c.type = CallbackBase + fn;
            emit(c, Push);
            c.i++;
            operand = false;
            return Again;
        }
        if (!c.type && !(call_statement && !depth) && !in_fallback(ops, depth) &&
            (depth || !(c.b.functions[fn].attributes & NoReturn))) return 9;
        c.i += 2;
        if (t[c.i].kind != ')') {
            ops[depth++] = Operator{Invoke, fn, 0};
            return Again;
        }
        if (c.b.functions[fn].attributes & PackedArgs) {
            if (c.b.functions[fn].argc != 1) return 10;
            make_array(c, 0);
        } else if (c.b.functions[fn].argc && !default_argument(c, c.b.functions[fn], 0)) return 10;
        if (c.b.functions[fn].second) tuple = fn+1;
        uint before = depth;
        uint err = finish_call(c, fn, ops, depth, call_statement);
        if (err) return err;
        if (before != depth) return Again;
        c.type = c.result;
        if (!depth && ((call_statement && !call_chain(c, c.i+1)) || c.diverged)) { c.i++; return condition ? 14 : c.error; }
    } else if (k == Name) {
        int slot = lookup(c, c.i);
        if (slot < 0) return 9;
        if (addressing(ops, depth)) {
            uint err = address_local(c, ops[depth-1], uint(slot));
            if (err) return err;
            c.i++;
            operand = false;
            return Again;
        }
                if (argument_reference(c, ops, depth, expected, uint(slot))) {
                    c.i++;
                    emit(c, Push);
                    operand = false;
                    return Again;
                }
        c.type = c.types[slot];
        if (array_type(c.type) && depth && (t[c.i+1].kind == ',' || t[c.i+1].kind == ')') &&
            (ops[depth-1].kind == Invoke || ops[depth-1].kind == InvokePointer) &&
            array_pointer(literal_context(c, ops[depth-1]))) {
            c.type = array_address_type(c.type);
            if (!c.type) return 18;
            local_address(c, uint(slot));
        } else if (c.type == Timespec) {
            // Keep literal timespec locals on the stack until a value escapes.
            local_address(c, uint(slot));
            c.type = CTimespec;
        } else {
            load_local(c, uint(slot), 0);
            if (castable(c)) smart_cast(c, c.i, depth ? literal_context(c, ops[depth-1]) : expected);
        }
        // Borrowed parameters allow direct indexing.
        if (t[c.i+1].kind == '[' && uint(slot) < c.b.functions[c.function_id].argc) {
            if (map_pointer(c.type)) c.type = map_pointee(c.type);
            else if (array_pointer(c.type)) {
                emit(c, 0xf9400000);
                c.type = array_pointee(c.type);
            }
        }
        if (t[c.i+1].kind != '.') {
            if (fixed_length(c.type)) detach_fixed(c, c.i+1, c.type);
            else if (native_record(c.type)) native_storage(c, c.type, true);
            else if (mutable_record(c, uint(slot))) copy_record(c, c.type);
                    else if (c.writable[slot] || c.takes_parts) read_box(c, c.type);
        }
    } else return 8;
    c.i++;
    if (c.type) emit(c, Push);
    operand = false;
    return Again;
}

// What ends or follows an operand: several results, options, type tests, calls of function values.
GPU_NOINLINE uint value_suffix(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL uint &tuple = p.tuple;
    LOCAL bool &operand = p.operand;
    LOCAL bool &views = p.views;
    uint result_count = p.result_count;
    bool call_statement = p.call_statement;
    if (k == '.' && t[c.i+1].kind == '.' && depth && (ops[depth-1].kind == Contains || ops[depth-1].kind == NotContains)) {
        // `x in from .. to`, the start is on the stack.
        uint value = underlying_integer(ops[depth-1].target), start = underlying_integer(c.type);
        if (!sequence_index(value) || !sequence_index(start)) return 18;
        ops[depth-1].kind = ops[depth-1].kind == Contains ? InRange : NotInRange;
        c.i += 2;
        operand = true;
        return Again;
    }
    if (!c.type && in_fallback(ops, depth)) {
        // A cleanup produces no operand. Resume the surrounding block
        // or close it if its value can be discarded.
        if (k == ';') c.i++;
        if (t[c.i].kind != '}') {
            c.diverged = false;
            operand = true;
            return Again;
        }
        Operator outer = ops[--depth];
        if (outer.target && (!call_statement || depth) && !c.diverged) return 7;
        if (!c.diverged) outer.target = Void;
        c.diverged = false;
        uint err = finish_fallback(c, outer, true);
        if (err) return err;
        c.i++;
        if (!depth && !c.type) return c.error;
        return Again;
    }
    if (tuple) {
        if (c.tail && !depth && (k == ';' || k == '}'))
            return forward_results(c, tuple-1);
        if (k == '}' && depth && ops[depth-1].kind == UnsafeExpr) {
            depth--;
            c.unsafe_depth--;
            c.i++;
            return Again;
        }
        if (depth || result_count == 1 || precedence(k) || k == '.' || k == '[' || k == ',') return 18;
        pop_value(c, 0);
        uint err = result_types(c, tuple-1, result_count);
        for (uint j = 1; j < result_count; j++) emit(c, Store | ((c.locals+j) << 10) | j);
        return err ? err : c.error;
    }
    if (addressing(ops, depth) && chain_end(c.b, c.i)) {
        Operator op = ops[--depth];
        if (sum_value(c.type) && op.commas == c.pc && sum_borrowed(c, ops, depth)) share_sum(c, op);
        uint err = finish_address(c, op, depth ? literal_context(c, ops[depth-1]) : Void);
        if (err) return err;
    }
    if (c.type == StringPointer && k == '.') {
        pop_value(c, 0);
        emit(c, 0xf9400000); // ldr x0, [x0]
        emit(c, Push);
        c.type = Str;
    }
    if (array_pointer(c.type) && (k == '.' || k == '[')) {
        if (k == '[' && !c.unsafe_depth) return 21;
        read_array_slot(c);
    }
    if (k == '.' && array_type(c.type) && t[c.i+2].kind == '(') {
        uint kind = word(c.b, c.i+1, "all") ? ArrayAll : word(c.b, c.i+1, "any") ? ArrayAny :
                    word(c.b, c.i+1, "filter") ? ArrayFilter : word(c.b, c.i+1, "map") ? ArrayMap :
                    word(c.b, c.i+1, "count") ? ArrayCount : 0;
        if (kind) {
            if (depth == 64 || c.locals == c.slots) return 11;
            uint slot = c.locals;
            uint done = begin_predicate(c, kind);
            ops[depth++] = Operator{kind, done, slot};
            c.i += 3;
            operand = true;
            return Again;
        }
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
        c.type = many ? array_of(result) : result;
        emit(c, Push);
        return Again;
    }
    if (k == '?' && optional_payload(c.b.functions, c.type) && propagates(c, '?')) {
        uint err = propagate_none(c);
        if (err) return err;
        return Again;
    }
    if (optional_payload(c.b.functions, c.type) && word(c.b, c.i, "or") && t[c.i+1].kind == '{') {
        if (depth == 64) return 11;
        pop_value(c, 0);
        if (boxed_optional(c.type)) unwrap_optional(c);
        ops[depth++] = Operator{Fallback, optional_payload(c.b.functions, c.type), c.pc};
        emit(c, boxed_optional(c.type) ? 0xb5000001 : 0xb5000000); // cbnz presence, success
        c.i += 2;
        operand = true;
        return Again;
    }
    if (c.type == ErrorValue && (word(c.b, c.i, "is") || (k == '!' && word(c.b, c.i+1, "is"))) &&
        !word(c.b, c.i+1 + uint(k == '!'), "none")) {
        uint path = c.i-1;
        c.i += k == '!' ? 2 : 1;
        uint variant = read_type(c.b, c.i, false, c.file);
        if (!error_struct(c.b, variant)) return 18;
        pop_value(c, 0);
        type_id(c, variant, 1);
        emit(c, 0xb4000040); // cbz x0, .+8 (none has no type)
        emit(c, 0xf9401000); // ldr x0, [x0, #32]
        emit(c, 0xeb01001f); // cmp x0, x1
        emit(c, k == '!' ? 0x1a9f07e0 : 0x1a9f17e0);
        emit(c, Push);
        c.type = Bool;
        if (depth >= ViewAfter) return 11;
        add_view(c, path, variant, depth | (k == '!' ? uint(ViewNot) : 0));
        views = true;
        return Again;
    }
    if ((k == Eq || k == Ne) && word(c.b, c.i+1, "none") && (!depth || precedence(ops[depth-1].kind) < 3) &&
        !(depth && (ops[depth-1].kind == Not || ops[depth-1].kind == Negate)) &&
        optional_payload(c.b.functions, c.type)) {
        pop_value(c, 0);
        emit(c, 0xf100001f); // cmp x0, #0
        emit(c, k == Eq ? 0x1a9f17e0 : 0x1a9f07e0);
        emit(c, Push);
        if (depth >= ViewAfter) return 11;
        add_view(c, c.i-1, optional_payload(c.b.functions, c.type), depth | (k == Eq ? uint(ViewNot) : 0));
        views = true;
        c.type = Bool;
        c.i += 2;
        return Again;
    }
    if (c.type == ErrorValue && word(c.b, c.i + uint(k == '!'), "is") &&
        word(c.b, c.i+1 + uint(k == '!'), "none")) {
        pop_value(c, 0);
        emit(c, 0xf100001f); // cmp x0, #0
        emit(c, k == '!' ? 0x1a9f07e0 : 0x1a9f17e0);
        emit(c, Push);
        c.type = Bool;
        c.i += k == '!' ? 3 : 2;
        return Again;
    }
    if (k == '.' && c.type == ErrorValue && t[c.i+2].kind == '(' && t[c.i+3].kind == ')') {
        bool text = word(c.b, c.i+1, "str"), message = text || word(c.b, c.i+1, "msg");
        if (word(c.b, c.i+1, "free")) {
            uint err = plain_method(c, c.i, call_statement && !depth);
            c.i += 4;
            return err == Accepted ? c.error : err;
        }
        if (!message && !word(c.b, c.i+1, "code")) return 9;
        pop_value(c, 0);
        if (text) error_text(c);
        else error_property(c, message);
        emit(c, Push);
        c.type = message ? Str : Int;
        c.i += 4;
        return Again;
    }
    if (k == '(' && callback_type(c.type)) {
        uint fn = c.type - CallbackBase;
        Function sig = c.b.functions[fn];
        bool spawn = spawned(ops, depth);
        if (!sig.result && !spawn && !(call_statement && !depth) && !in_fallback(ops, depth)) return 9;
        c.i++;
        if (t[c.i].kind != ')') {
            if (depth == 64) return 11;
            ops[depth++] = Operator{uint(spawn ? SpawnPointer : InvokePointer), fn, 0};
            operand = true;
            return Again;
        }
        if (sig.argc) return 10;
        if (spawn) {
            uint err = spawn_call(c, fn, true, call_statement && !depth);
            if (err || !c.type) return err;
            return Again;
        }
        uint before = depth;
        uint err = finish_call(c, fn, ops, depth, call_statement, true);
        if (err) return err;
        if (before != depth) { operand = true; return Again; }
        c.i++;
        c.type = c.result;
        if (call_statement && !depth && !call_chain(c, c.i)) return c.error;
        if (c.type) emit(c, Push);
        return Again;
    }
    if (k == '.' && (native_record(c.type) || native_pointer(c.type))) {
        uint offset = 0;
        uint record = native_pointer(c.type) ? CTimespec + (c.type - TimespecPointer) : c.type;
        uint code = native_field(c.b, record, c.i+1, offset);
        c.type = native_field_type(code);
        if (!c.type) return 9;
        pop_value(c, 0);
        native_load(c, code, offset);
        if (addressing(ops, depth)) {
            // &entry.d_name[0] is where the characters start.
            if (code != 'c' || t[c.i+2].kind != '[' || !word(c.b, c.i+3, "0") || t[c.i+4].kind != ']' ||
                !chain_end(c.b, c.i+5) || (ops[depth-1].target & 3) != TakeReference) return 18;
            depth--;
            c.i += 3;
        }
        emit(c, Push);
        c.i += 2;
        return Again;
    }
    if (k == '.' && t[c.i+2].kind == '(' && generated_text(c)) {
        if (c.error) return c.error;
        return Again;
    }
    if (k == '.' && integer_alias(c.type) && t[c.i+2].kind == '(') {
        // An alias has the methods of its integer type.
        uint slot = function_slot(c.b, c.i+1, MethodScope + (c.type & 65535), false);
        if (slot == table_size(c.b) || !c.b.object[slot]) c.type = underlying_integer(c.type);
    }
    return Next;
}

// Fields and methods of records.
GPU_NOINLINE uint member_suffix(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL uint &tuple = p.tuple;
    LOCAL bool &operand = p.operand;
    uint expected = p.expected;
    bool call_statement = p.call_statement;
    if (string_alias(c.type) && (k == '[' || k == '#' || (k == '.' && t[c.i+2].kind != '('))) c.type = Str;
    if (k == '.' && t[c.i+1].kind == Name && ((c.type >= Record && c.type < ArrayUnit) ||
        sum_type(c.type) || enum_type(c.type) || integer_alias(c.type) || string_alias(c.type) || interface_type(c.type) ||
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
            if (c.type == ChanState) return 9;
            uint owner = enum_type(c.type) ? c.type - EnumBase : sum_type(c.type) ? sum_id(c.type) :
                         (integer_alias(c.type) || string_alias(c.type)) ? c.type & 65535 :
                         named_bytes(c.type) ? c.type - ByteArrayBase : record_id(c.type);
            uint slot = function_slot(c.b, c.i+1, MethodScope + owner, false);
            if (slot != table_size(c.b) && c.b.object[slot]) fn = c.b.object[slot]-1;
        }
        if (fn != c.b.state->capacity) {
            Function f = c.b.functions[fn];
            if (!is_exported(f) && file_module(c.b, f.file) != file_module(c.b, c.file)) return 9;
            if (addressing(ops, depth) && (ops[depth-1].target & BorrowReceiver)) depth--;
            bool spawn = spawned(ops, depth);
            if (!f.result && !spawn && !(call_statement && !depth) && !in_fallback(ops, depth)) return 9;
            if (f.mut_args & 1) {
                // A thread can outlive a receiver that is not a reference.
                if (spawn && !record_ref(c.type)) return 10;
                uint err = mutable_receiver(c, f);
                if (err) return err;
            }
            fn = concrete_function(c, fn, c.i+1);
            if (fn == c.b.state->capacity || t[c.i+2].kind != '(') return 10;
            f = c.b.functions[fn];
            c.i += 3;
            if (t[c.i].kind != ')') {
                if (depth == 64) return 11;
                ops[depth++] = Operator{uint(spawn ? SpawnInvoke : Invoke), fn, 1};
                operand = true;
                return Again;
            }
            if (spawn) {
                if (f.argc != 1) return 10;
                uint err = spawn_call(c, fn, false, call_statement && !depth);
                if (err || !c.type) return err;
                return Again;
            }
            if (f.attributes & PackedArgs) {
                if (f.argc != 2) return 10;
                make_array(c, 0);
                emit(c, 0xaa0003e1); // mov x1, x0
            } else if (f.argc != 1) {
                if (!default_argument(c, f, 1)) return 10;
                emit(c, 0xaa0003e1); // mov x1, x0
            }
            pop_value(c, 0);
            if (f.second) tuple = fn+1;
            uint before = depth;
            uint err = finish_call(c, fn, ops, depth, call_statement);
            if (err) return err;
            if (before != depth) { operand = true; return Again; }
            c.i++;
            c.type = c.result;
            if (call_statement && !depth && !call_chain(c, c.i)) return c.error;
            if (c.type) emit(c, Push);
            return Again;
        }
        if (uint test = flag_test(c)) {
            if (depth == 64) return 11;
            ops[depth++] = Operator{test, c.type, 0};
            c.i += 3;
            operand = true;
            return Again;
        }
        if (enum_type(c.type) && flags_empty(c)) return Again;
        if (string_alias(c.type) || named_bytes(c.type)) {
            // Without its own method, an alias has the methods of its base type.
            c.type = named_bytes(c.type) ? uint(ArrayUnit + U8) : uint(Str);
            return Again;
        }
        if (sum_type(c.type) && t[c.i+1].kind == Name) {
            uint err = sum_field(c, depth ? literal_context(c, ops[depth-1]) : expected);
            if (err) return err;
            return Again;
        }
        if (integer_alias(c.type) || sum_type(c.type) || enum_type(c.type)) return 9;
        if ((c.b.functions[record_id(c.type)].attributes & EmbedsError) &&
            t[c.i+2].kind == '(' && t[c.i+3].kind == ')' &&
            (word(c.b, c.i+1, "msg") || word(c.b, c.i+1, "code"))) {
            bool message = word(c.b, c.i+1, "msg");
            pop_value(c, 0);
            default_error_property(c, message);
            emit(c, Push);
            c.type = message ? Str : Int;
            c.i += 4;
            return Again;
        }
        uint offset = 0;
        if (depth && ops[depth-1].kind == FieldAddress) {
            uint type = field_type(c.b, c.type, c.i+1, offset, true);
            // A link to the field slot needs a stable record. A read-only
            // map reference retains the separate map allocation instead.
            if (!map_type(type) && !record_ref(c.type)) return 18;
            if ((!record_ref(type) && !map_type(type)) || offset >= EmbeddedOffset) return 13;
            depth--;
            pop_value(c, 0);
            if (map_type(type)) {
                emit(c, 0xf9400000 | (offset << 10));
                c.type = MapPointer + (type - MapBase);
            } else {
                if (offset) emit(c, 0x91000000 | (offset << 13)); // add x0, x0, #field
                c.type = RecordLink + record_id(type);
            }
            emit(c, Push);
            c.i += 2;
            return Again;
        }
        if (addressing(ops, depth)) {
            uint err = address_field(c, ops[depth-1]);
            if (err) return err;
            return Again;
        }
        c.type = field_type(c.b, c.type, c.i+1, offset, false, c.file);
        if (!c.type) return 9;
        if (c.type == AtomicSlot || pthread_slot(c.type)) return 18;
        pop_value(c, 0);
        if (offset == UnionOffset) union_load(c, c.type);
        else {
            if (offset >= EmbeddedOffset) {
                emit(c, 0xf9400000); // ldr x0, [x0]
                offset -= EmbeddedOffset;
            }
            emit(c, 0xf9400000 | (offset << 10)); // ldr x0, [x0, #field]
        }
        if (castable(c)) smart_cast(c, c.i+1, depth ? literal_context(c, ops[depth-1]) : expected);
        if (t[c.i+2].kind != '.') {
            if (native_record(c.type)) native_storage(c, c.type, true);
            else read_box(c, c.type);
        }
        c.i += 2;
        if (offset < UnionOffset) detach_fixed(c, c.i, c.type);
        emit(c, Push);
        return Again;
    }
    return Next;
}

// 'value in [Variant, Other]' tests the variant of a sum, like several 'is' tests. Other lists have
// values of the sum.
GPU_NOINLINE uint variant_list(LOCAL Builder &c, LOCAL Operator *ops, LOCAL uint &depth) {
    GLOBAL Token *t = c.b.tokens;
    bool negate = t[c.i].kind == '!';
    uint i = c.i + 1 + uint(negate), mask = 0;
    if (t[i].kind != '[' || t[i+1].kind != Name || lookup(c, i+1) >= 0) return Accepted;
    do {
        uint next = ++i, variant = read_type(c.b, next, false, c.file);
        uint tag = variant ? sum_tag(c.b, c.type, variant) : 32;
        if (tag == 32) return mask ? 18 : Accepted;
        mask |= 1u << tag;
        i = next;
    } while (t[i].kind == ',' && t[i+1].kind != ']');
    i += t[i].kind == ',';
    if (t[i].kind != ']') return Accepted;
    if (sum_ref(c.type) && depth && ops[depth-1].kind == Deref) depth--; // both read the same box
    pop_value(c, 0);
    emit(c, 0xb9400001); // ldr w1, [x0]
    load_u32(c, mask);
    emit(c, 0x1ac12400); // lsr w0, w0, w1
    emit(c, 0x12000000); // and w0, w0, #1
    if (negate) emit(c, 0x52000000); // eor w0, w0, #1
    emit(c, Push);
    c.type = Bool;
    c.i = i + 1;
    return c.error;
}

// Methods of builtin types, indexing and sum type casts.
GPU_NOINLINE uint method_suffix(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL uint &tuple = p.tuple;
    LOCAL bool &operand = p.operand;
    LOCAL bool &views = p.views;
    uint first = p.first;
    bool call_statement = p.call_statement;
    if (k == '.' && t[c.i+2].kind == '(' && t[c.i+3].kind == ')' &&
        convert_sequence(c)) {
        c.i += 4;
        return Again;
    }
    if (k == '.' && (map_type(c.type) || map_pointer(c.type)) && word(c.b, c.i+1, "keys") &&
        t[c.i+2].kind == '(' && t[c.i+3].kind == ')') {
        map_keys(c, collected_array(map_key(c.b, c.type)));
        c.type = array_of(map_key(c.b, map_pointer(c.type) ? map_pointee(c.type) : c.type));
        c.i += 4;
        return Again;
    }
    if (k == '.' && word(c.b, c.i+1, "clone") && t[c.i+2].kind == '(' &&
        t[c.i+3].kind == ')' && (c.type == Str || array_type(c.type) || map_type(c.type))) {
        if (map_type(c.type)) clone_map(c);
        else if (c.type == Str) {
            clone_string(c);
            emit(c, Push);
        }
        else if (!fixed_length(c.type)) {
            emit(c, Push | 31); // start at zero
            slice_sequence(c, false, false);
            emit(c, 0xd2800009); // mov x9, #0
            value_elements(c, element_type(c.type));
            emit(c, Push);
        }
        c.i += 4;
        return Again;
    }
    if (k == '.' && (c.type == Str || c.type == Rune) &&
        t[c.i+2].kind == '(' && t[c.i+3].kind == ')') {
        bool lower = word(c.b, c.i+1, "to_lower");
        if (lower || word(c.b, c.i+1, "to_upper")) {
            uint err = change_case(c, lower);
            if (err) return err;
            c.i += 4;
            return Again;
        }
    }
    if (k == '.' && t[c.i+2].kind == '(' && t[c.i+3].kind == ')') {
        if (c.type == U8 && byte_test(c)) {
            c.i += 4;
            return Again;
        }
        if (c.type == Str && ascii_case(c, t[c.i+1])) {
            emit(c, Push);
            c.i += 4;
            return Again;
        }
        uint sides = c.type != Str ? 0 : word(c.b, c.i+1, "trim_space") ? uint(TrimBoth) :
                     word(c.b, c.i+1, "trim_space_left") ? uint(TrimLeft) :
                     word(c.b, c.i+1, "trim_space_right") ? uint(TrimRight) : 0;
        if (sides) {
            trim_space(c, sides);
            c.i += 4;
            return Again;
        }
        // V has no string conversions named after the isize and uint types.
        uint number = c.type == Str ? integer_type(c.b, c.i+1) : Void;
        if (number && number != ISize && number != USize) {
            uint bits = is_wide(number) ? 64 : number == I32 || number == U32 ? 32 :
                        number == I16 || number == U16 ? 16 : 8;
            pop_value(c, 0);
            emit(c, 0x92800001); // mov x1, #-1
            emit(c, 0xd340fc21 | ((64 - bits) << 16)); // lsr x1, x1, #(64-bits)
            emit(c, 0x52800002 | (uint(signed_type(number)) << 5)); // mov w2, #signed
            emit_block(c, ParseInteger, sizeof(ParseInteger) / sizeof(uint));
            emit(c, Push);
            c.type = number;
            c.i += 4;
            return Again;
        }
        if (c.type == Str && word(c.b, c.i+1, "split_into_lines")) {
            c.reloc_count++;
            emit_block(c, SplitLines, sizeof(SplitLines) / sizeof(uint));
            emit(c, Push);
            c.type = ArrayUnit + Str;
            c.i += 4;
            return Again;
        }
    }
    if (k == '.' && t[c.i+1].kind == Name && t[c.i+2].kind == '(') {
        bool statement = call_statement && !depth, plain = t[c.i+3].kind == ')';
        uint method = plain ? plain_method(c, first, statement) : collection_method(c.b, c.i+1, c.type);
        if (plain && method) {
            if (method != Accepted) return method;
            c.i += 4;
            if (!c.type) return c.error;
            return Again;
        }
        if (!plain && depth == 64) return 11;
        bool sort = !plain && array_type(c.type) && !fixed_length(c.type) && word(c.b, c.i+1, "sort");
        if (sort || (!plain && array_type(c.type) && !fixed_length(c.type) && word(c.b, c.i+1, "sorted"))) {
            if (sort && (!statement || immutable_root(c, first))) return statement ? 13 : 18;
            uint err = begin_sort(c, ops[depth++], !sort);
            if (err) return err;
            method = SortBody;
        } else if (method) {
            if (method == ReserveSlots || method == DeleteKey || method == SortWith) {
                if (!statement) return 18;
                if (immutable_root(c, first)) return 13;
                if (!c.unsafe_depth && word(c.b, c.i+1, "grow_cap")) return 21;
            }
            ops[depth++] = Operator{MethodArgument, c.type, method};
        }
        if (method) {
            c.i += 3;
            operand = true;
            return Again;
        }
    }
    uint string_op = k == '.' && t[c.i+2].kind == '(' ? string_method(c) : 0;
    if (string_op) {
        if (depth == 64) return 11;
        ops[depth++] = Operator{StringArgument, string_op, 0};
        operand = true;
        c.i += 3;
        return Again;
    }
    if (k == '.' && channel_type(c.type) && t[c.i+1].kind == Name) {
        uint before = depth;
        uint err = channel_member(c, ops, depth, call_statement && !depth);
        if (err || (!c.type && !depth)) return err;
        operand = before != depth;
        return Again;
    }
    if (k == '.' && t[c.i+1].kind == Name && t[c.i+2].kind == '(') {
        uint fn = library_method(c);
        if (c.error) return c.error;
        if (fn != c.b.state->capacity) {
            Function f = c.b.functions[fn];
            c.i += 3;
            if (t[c.i].kind != ')') {
                if (depth == 64) return 11;
                ops[depth++] = Operator{Invoke, fn, 1};
                operand = true;
                return Again;
            }
            if (f.argc != 1) return 10;
            pop_value(c, 0);
            if (f.second) tuple = fn+1;
            uint before = depth;
            uint err = finish_call(c, fn, ops, depth, call_statement);
            if (err) return err;
            if (before != depth) { operand = true; return Again; }
            c.i++;
            c.type = c.result;
            if (call_statement && !depth && !call_chain(c, c.i)) return c.error;
            if (c.type) emit(c, Push);
            return Again;
        }
    }
    if (k == '.' && c.type == Str && word(c.b, c.i+1, "str")) {
        c.type = U8Pointer;
        c.i += 2;
        return Again;
    }
    if (k == '.' && c.type == ArrayUnit + CStr && word(c.b, c.i+1, "data")) {
        // The pointer slots already have the native argv layout.
        pop_value(c, 0);
        emit(c, 0x91002000); // add x0, x0, #8
        emit(c, Push);
        c.type = CStrPointer;
        c.i += 2;
        return Again;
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
        return Again;
    }
    if (k == '.' && array_type(c.type) && t[c.i+2].kind == '(' && t[c.i+3].kind == ')' &&
        (word(c.b, c.i+1, "last") || word(c.b, c.i+1, "first"))) {
        array_end(c, word(c.b, c.i+1, "last"));
        c.i += 4;
        return Again;
    }
    if (k == '.' && array_type(c.type) && !fixed_length(c.type) && word(c.b, c.i+1, "reverse") &&
        t[c.i+2].kind == '(') {
        if (t[c.i+3].kind != ')') return 10;
        reverse_array(c);
        c.i += 4;
        return Again;
    }
    // Dynamic arrays allocate exactly len slots.
    if (k == '.' && (word(c.b, c.i+1, "len") ||
        (word(c.b, c.i+1, "cap") && array_type(c.type) && !fixed_length(c.type)))) {
        pop_value(c, 0);
        if (!sequence_length(c, c.type)) return 18;
        c.type = Int;
        emit(c, Push);
        c.i += 2;
        return Again;
    }
    if (k == '.' && array_header_field(c, depth && (ops[depth-1].kind == Eq || ops[depth-1].kind == Ne))) return Again;
    // A bracket on the next line starts an array, not an index.
    bool clamped = k == '#' && t[c.i+1].kind == '[';
    if (clamped && c.type != Str && !array_type(c.type)) return 18;
    if (clamped || (k == '[' && !starts_line(c.b, c.i))) {
        uint shift = 0;
        if (c.type != CStr && pointer_element(c.b, c.type, shift)) {
            if (!c.unsafe_depth) return 21;
        } else if (c.type != Str && !array_type(c.type) && !map_type(c.type)) return 18;
        if (depth == 64) return 11;
        ops[depth++] = Operator{Index, c.type, clamped ? uint(ClampedSlice) : 0u};
        c.i += 1 + uint(clamped);
        operand = true;
        return Again;
    }
    if (sum_type(c.type) && (k == '!' || k == Name) && word(c.b, c.i + uint(k == '!'), "in")) {
        uint err = variant_list(c, ops, depth);
        if (err != Accepted) return err ? err : uint(Again);
    }
    if (sum_type(c.type) && (word(c.b, c.i, "is") || word(c.b, c.i, "as") ||
        (k == '!' && word(c.b, c.i+1, "is")))) {
        bool cast = word(c.b, c.i, "as");
        uint path = c.i-1;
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
            if (t[c.i].kind != ';') {
                if (depth >= ViewAfter) return 11;
                add_view(c, path, variant, depth | (k == '!' ? uint(ViewNot) : 0));
                views = true;
            }
            emit(c, k == '!' ? 0x1a9f07e0 : 0x1a9f17e0);
            c.type = Bool;
        }
        emit(c, Push);
        return Again;
    }
    if (depth && ops[depth-1].kind == Receive) {
        uint before = --depth;
        uint err = receive(c, ops, depth);
        if (err) return err;
        operand = before != depth;
        return Again;
    }
    return Next;
}

// Apply the pending operators that bind tighter than the next token, and push that one.
GPU_NOINLINE uint reduce_operands(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL bool &operand = p.operand;
    LOCAL bool &views = p.views;
    uint locals = p.locals;
    if (word(c.b, c.i, "in")) k = Contains;
    else if (k == '!' && word(c.b, c.i+1, "in")) { k = NotContains; c.i++; }
    else if (k == '.' && t[c.i+1].kind == Name && t[c.i+2].kind == '(') return 9; // no such method
    uint prec = prefix_operator(c.b, c.i, depth && array_literal(ops[depth-1].kind)) ? 0 : precedence(k);
    while (depth) {
        uint op = ops[depth-1].kind;
        if (k == '.' && (op == Contains || op == NotContains)) return Again; // the start of a range is complete
        if (op == Address || op == FieldAddress || op == SpawnTarget) return 18;
        if (op == Capacity || op == FillArray || op == IfTest || op == IfThen || op == IfElse) break;
        if (op == Group || op == IsNil || op == Selected || op == UnsafeExpr || op == Invoke || op == SpawnInvoke || op == SpawnPointer ||
            op == InvokePointer || op == Spread || op == Index || op == TargetIndex || (op >= StringArgument && op <= ArrayLiteral) || (op >= Fallback && op <= FallbackReturn) ||
            op == MakeError || op == Instance || op == CastValue || op == Interpolation) break;
        if (op != Negate && op != Not && op != Complement && op != Deref && op != MutArgument && precedence(op) < prec) break;
        uint err = reduce_op(c, ops[--depth]);
        if (err) return err;
        if (views) settle_views(c, locals, depth, op);
    }
    if (views && (k == ',' || k == ':')) settle_views(c, locals, depth, Void);
    if (k == Append || k == ShiftRight) {
        // A local numeric constant can supply the same immediate as a literal.
        uint type = underlying_integer(c.type);
        uint width = 8u << integer_shift(type), bits = max(width, 32u);
        if (!sequence_index(type)) return 18;
        uint count = c.i+1;
        ulong amount = 0;
        bool local = t[count].kind == Name && lookup(c, count) >= 0;
        if (!local && shift_literal(c.b, c.file, count, amount)) {
            if (amount >= width) return 18;
        } else {
            if (depth == 64) return 11;
            ops[depth++] = Operator{k, c.type, literal_operand(c)};
            operand = true;
            c.i++;
            return Again;
        }
        bool literal = c.literal == c.i;
        pop_value(c, 0);
        uint n = uint(amount);
        uint inst = bits == 64 ? 0xd3400000 : 0x53000000;
        if (k == ShiftRight) {
            if (signed_type(type)) inst &= ~0x40000000u; // sbfm instead of ubfm
            emit(c, inst | (n << 16) | ((bits-1) << 10));
        } else emit(c, inst | (((bits-n) % bits) << 16) | ((bits-1-n) << 10)); // lsl
        store_width(c, type);
        if (integer_alias(c.type)) c.type = type;
        emit(c, Push);
        c.i = count + 1;
        if (literal) {
            c.literal = c.i;
            c.literal_value = literal_result(k, c.literal_value, n);
        }
        return Again;
    }
    if (prec) {
        if (depth == 64) return 11;
        uint patch = 0;
        if (views) settle_views(c, locals, depth, k);
        if (k == And || k == Or) {
            if (c.type != Bool) return 18;
            pop_value(c, 0);
            patch = c.pc;
            emit(c, k == And ? 0x34000000 : 0x35000000);
        }
        if (prec >= 3) patch = literal_operand(c);
        ops[depth++] = Operator{k, c.type, patch};
        operand = true;
    } else if (k == '{' && depth && ops[depth-1].kind == IfTest) {
        if (c.type != Bool) return 14;
        pop_value(c, 0);
        // A void fallback can end with a guarded return. On false,
        // skip its epilogue and join the success path of the call.
        bool guarded = in_fallback(ops, depth-1) && !ops[depth-2].target &&
                       word(c.b, c.i+1, "return");
        ops[depth-1].kind = guarded ? FallbackReturn : IfThen;
        if (views) {
            settle_views(c, locals, depth-1, guarded ? uint(And) : uint(Group));
            split_views(c, locals, depth-1);
        }
        ops[depth-1].commas = c.pc;
        emit(c, 0x34000000); // cbz w0, else
        operand = true;
        if (guarded) {
            ops[depth-1].target = c.b.functions[c.function_id].result;
            c.i++; // return
            if (t[c.i+1].kind == '}') {
                c.type = Void;
                operand = false;
            }
        }
    } else if (k == '}' && depth && (ops[depth-1].kind == IfThen || ops[depth-1].kind == IfElse)) {
        Operator arm = ops[depth-1];
        if (!c.type) return 18;
        pop_value(c, 0);
        if (arm.kind == IfThen) {
            // An 'else if' stays below the operator of the next condition.
            bool chain = word(c.b, c.i+2, "if");
            if (!word(c.b, c.i+1, "else") || (!chain && t[c.i+2].kind != '{')) return 7;
            ops[depth-1] = Operator{chain ? IfChain : IfElse, c.type, c.pc};
            if (views) swap_views(c, locals, depth-1);
            emit(c, Branch);
            if (c.error || c.pc - arm.commas >= (1u << 18)) return 11;
            c.b.code[arm.commas] |= (c.pc - arm.commas) << 5;
            c.i += chain ? 1 : 2;
            operand = true;
        } else {
            do {
                arm = ops[--depth];
                uint type = arm.target;
                if (!join_type(c, type)) return 18;
                c.b.code[arm.commas] |= c.pc - arm.commas;
            } while (depth && ops[depth-1].kind == IfChain);
            if (views) settle_views(c, locals, depth, Void);
            // Join in x0 before pushing so pop_value can elide the push on both paths.
            emit(c, Push);
        }
    } else if ((k == '}' || k == ':') && depth && ops[depth-1].kind == Interpolation) {
        LOCAL Operator &string = ops[depth-1];
        uint err = interpolated_value(c);
        if (err) return err;
        uint group = 0;
        string.commas++;
        err = string_pieces(c, t[string.target], true, 0, string.commas, group, t[c.i].end);
        if (err) return err;
        if (group) {
            c.i = group;
            operand = true;
        } else {
            c.i = string.target;
            depth--;
            c.type = Str;
            emit(c, Push);
        }
    } else if (depth && (ops[depth-1].kind == ArrayLen || ops[depth-1].kind == Capacity ||
                         ops[depth-1].kind == FillArray)) {
        uint err = end_array_field(c, ops[depth-1]);
        if (err) return err;
        operand = ops[depth-1].kind != 0;
        depth -= !operand;
        return Again;
    } else if (depth && ops[depth-1].kind >= MapKey && ops[depth-1].kind <= MapSpread) {
        uint err = continue_map(c, ops[depth-1], operand);
        if (err) return err;
        if (operand) return Again;
        depth--;
    } else if (depth && ops[depth-1].kind == SpreadRecord) {
        uint err = finish_record_spread(c, ops, depth, operand);
        if (err) return err;
        return Again;
    } else if (k == '}' && depth && ops[depth-1].kind == UnsafeExpr) {
        depth--;
        c.unsafe_depth--;
    } else if (k == '}' && depth && ops[depth-1].kind == Selected) {
        Operator selected = ops[--depth];
        if (c.i != selected.target) return 8;
        c.i = selected.commas;
        return Again;
    } else return Next;
    c.i++;
    return Again;
}

// Finish the field of a record literal, an error or an or block.
GPU_NOINLINE uint finish_instance(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL bool &operand = p.operand;
    uint expected = p.expected;
    bool call_statement = p.call_statement;
    if (depth && ops[depth-1].kind == Instance) {
        LOCAL Operator &instance = ops[depth-1];
        uint offset = 0;
        bool named = depth >= 2 && ops[depth-2].kind == NamedFields;
        uint expected;
        if (named) {
            Function decl = c.b.functions[instance.target - Record];
            bool imported = file_module(c.b, decl.file) != file_module(c.b, c.file);
            expected = direct_field(c.b, decl, t[instance.commas], offset, false, imported);
        } else expected = field_type(c.b, instance.target, instance.commas, offset);
        bool payload = depth >= 2 && ops[depth-2].kind == PayloadFields;
        uint below = depth-1-uint(payload);
        bool required = below && ops[below-1].kind == RequiredFields;
        if (named) {
            if (!expected || offset >= RequiredFieldBits) return 18;
            LOCAL Operator &fields = ops[below-1];
            uint mask = 1u << (offset & 31);
            if ((offset < 32 ? fields.target : fields.commas) & mask) return 13;
            if (offset < 32) fields.target |= mask;
            else fields.commas |= mask;
        }
        if (required && offset < RequiredFieldBits) {
            if (offset < 32) ops[below-1].target &= ~(1u << offset);
            else ops[below-1].commas &= ~(1u << (offset-32));
        }
        fill_record(c, expected, true);
        if (box_value(c, expected, true)) return 18;
        if (!assignable(c.b, expected, c.type)) return 18;
        if (payload && (!offset || offset >= EmbeddedOffset)) {
            // Explicit references retain identity. Promoted fields need a
            // fresh payload so writes never modify the shared default.
            LOCAL Operator &fields = ops[depth-2];
            if (!offset) {
                if (fields.target != DefaultPayload || c.type == Nil) return 18;
                fields.target = ExplicitPayload;
            } else if (fields.target == ExplicitPayload) return 18;
            else if (fields.target == DefaultPayload) {
                Function outer = c.b.functions[record_origin(c.b, record_id(instance.target))];
                uint i = outer.body;
                uint inner = read_type(c.b, i, false, outer.file);
                emit_call(c, record_id(inner));
                emit(c, 0xf9400be1); // ldr x1, [sp, #16] (outer below field value)
                emit(c, 0xf9000020); // str x0, [x1]
                fields.target = FreshPayload;
            }
        }
        pop_value(c, 1);
        emit(c, 0xf94003e0); // ldr x0, [sp]
        if (native_record(instance.target)) {
            native_store(c, native_field(c.b, instance.target, instance.commas, offset), offset);
            offset = ~0u;
        } else if (offset == UnionOffset) {
            if (t[c.i + uint(k == ',')].kind != '}') return 18;
            union_store(c, expected);
            offset = ~0u;
        } else if (offset >= EmbeddedOffset) {
            emit(c, 0xf9400000); // use the fresh embedded record
            offset -= EmbeddedOffset;
        } else if (!payload && !offset && (c.b.functions[record_origin(c.b, record_id(instance.target))].attributes & EmbedsRecord)) {
            // Keep the fresh allocation independent of any supplied value.
            emit(c, 0xf9400000);
            uint count = c.b.functions[record_origin(c.b, expected-Record)].argc;
            for (uint j = 0; j < count; j++) {
                emit(c, 0xf9400022 | (j << 10)); // ldr x2, [x1, #field]
                emit(c, 0xf9000002 | (j << 10)); // str x2, [x0, #field]
            }
            offset = ~0u;
        }
        if (offset != ~0u) emit(c, 0xf9000001 | (offset << 10));
        if (k == ',') c.i++;
        if (instance.commas & PositionalField) {
            uint next = (instance.commas & ~PositionalField) + 1, ignored = 0;
            if (native_record(instance.target) ? native_field(c.b, instance.target, PositionalField | next, ignored) != 0 :
                next < c.b.functions[record_origin(c.b, record_id(instance.target))].argc) {
                if (k != ',' || t[c.i].kind == '}') return 18;
                instance.commas++;
                operand = true;
                return Again;
            }
            if (t[c.i].kind != '}') return 18;
        }
        if (t[c.i].kind == (named ? ')' : '}')) {
            c.type = instance.target;
            depth = below;
            if (named) {
                Operator fields = ops[--depth];
                Function decl = c.b.functions[c.type - Record];
                if ((decl.mut_args & ~fields.target) || (decl.offset & ~fields.commas)) return 18;
                return Again; // let Invoke consume the same closing parenthesis
            }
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
            emit(c, 0x52800600); // mov w0, #48
            library_call(c, CallMalloc);
            emit(c, op.commas ? (Pop | 2) : 0x52800002);
            emit(c, Pop | 1);
            emit(c, 0xa9000801); // stp x1, x2, [x0]
            emit(c, 0xa9017c1f); // stp xzr, xzr, [x0, #16]
            emit(c, 0xa9027c1f); // stp xzr, xzr, [x0, #32]
            emit(c, Push);
            c.type = ErrorValue;
            depth--;
        }
    } else if (depth && ops[depth-1].kind >= Fallback && ops[depth-1].kind <= FallbackReturn) {
        uint action = ops[depth-1].kind;
        bool statement = action >= FallbackPrint;
        if (statement) {
            depth--;
            if (action == FallbackReturn) {
                if (k != '}') return 7;
                uint err = fallback_return(c);
                if (err) return err;
                uint skip = ops[depth].commas;
                if (skip) {
                    if (c.pc - skip >= (1u << 18)) return 11;
                    c.b.code[skip] |= (c.pc - skip) << 5;
                    c.i++; // closing brace of the guarded return
                    if (t[c.i].kind == ';') c.i++;
                    // On a false guard, keep the fallback (and err) in
                    // scope for the unconditional return that follows.
                    if (word(c.b, c.i, "return")) {
                        operand = true;
                        return Again;
                    }
                }
            } else {
                if (k != ')') return 10;
                pop_value(c, 0);
                if (action == FallbackExit) {
                    if (c.type != Int) return 10;
                    library_call(c, CallExit);
                } else {
                    uint err = print_value(c, action == FallbackDiagnostic);
                    if (err) return err;
                }
                c.i++;
                if (t[c.i].kind == ';') c.i++;
                if (action != FallbackExit && t[c.i].kind != '}') {
                    operand = true;
                    return Again;
                }
                if (action != FallbackExit && ops[depth-1].target) {
                    if (!call_statement || depth != 1) return 7;
                    ops[depth-1].target = Void; // discarded result
                }
            }
        }
        if (t[c.i].kind != '}') return 7;
        if (!statement && (c.type == NoneValue || c.type == ErrorValue) && c.type != ops[depth-1].target &&
            returned_fallback(c, ops, depth-1)) {
            uint err = fallback_return(c);
            if (err) return err;
            statement = true;
        }
        uint err = finish_fallback(c, ops[--depth], statement);
        if (err) return err;
        if (!c.type && !depth) { c.i++; return c.error; }
    } else return Next;
    c.i++;
    return Again;
}

// Whether a slice that ends before the token has a fallback for invalid bounds.
GPU bool failing_slice(LOCAL Builder &c, uint next) {
    return (word(c.b, next, "or") && c.b.tokens[next+1].kind == '{') || index_marker(c, next);
}

// Finish such a slice at its ']'. The operator of the index is already gone.
GPU_NOINLINE uint slice_fallback(LOCAL Builder &c, LOCAL Parse &p, bool explicit_end) {
    checked_slice(c, c.type == Str, explicit_end);
    if (word(c.b, c.i+1, "or")) {
        p.ops[p.depth++] = Operator{Fallback, c.type, c.pc};
        emit(c, 0xb5000000); // cbnz x0, success
        c.i += 3;
        p.operand = true;
        return Again;
    }
    uint err = propagate(c, '!', 0xb5000000, MissingSlice);
    if (err) return err;
    emit(c, Push);
    c.i += 2;
    return Again;
}

// Finish an element of an array literal or an index.
GPU_NOINLINE uint finish_element(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL bool &operand = p.operand;
    if (depth && array_literal(ops[depth-1].kind) &&
               (k == ',' || k == ']' || k == '[' || k == '-' || k == '*' || k == '&' ||
                (k >= Name && k <= RuneLit && (k != StringLit || t[c.i-1].kind != StringLit || starts_line(c.b, c.i))))) {
        LOCAL Operator &array = ops[depth-1];
        bool spread = array.kind != ArrayLiteral;
        if (spread && !array.target) {
            if (!array_type(c.type)) return 18;
            if (fixed_length(c.type)) array.kind = SpreadFixed;
            array.target = element_tag(element_type(c.type));
        } else if (array.commas & SpreadNext) {
            if (!array_type(c.type)) return 18;
            if (element_tag(element_type(c.type)) != array.target) return 18;
            pop_value(c, 0);
            emit(c, Pop | 2);
            c.type = collected_array(array.target);
            append_array(c, c.type);
            emit(c, Push);
            array.commas = OwnedPrefix;
        } else {
            c.type = element_tag(c.type);
            if (c.type >= 32 * ArrayUnit || !c.type || c.type == NoneValue) return 18;
            if (interface_type(array.target) && box_interface(c, array.target, true)) return 18;
            if (sum_value(array.target) && c.type != array.target && box_value(c, array.target, true)) return 18;
            if (array.target && array.target != c.type) convert_number(c, array.target, true);
            if (array.target && !same_element(c.b, array.target, c.type)) return 18;
            if (!array.target) array.target = c.type;
            if ((++array.commas & 65535) > 4095) return 11;
        }
        uint next = c.i + uint(k == ',');
        if (k != ']' && t[next].kind == '.' && t[next+1].kind == '.' && t[next+2].kind == '.') {
            spread_prefix(c, array);
            c.i = next+3;
            operand = true;
            return Again;
        }
        uint count = array.commas & 65535;
        if (k != ',' && k != ']') {
            operand = true;
            return Again; // the current token starts the next element
        }
        if (k == ',' && t[c.i+1].kind != ']') operand = true;
        else {
            if (k == ',') c.i++;
            if (spread) {
                if (t[c.i+1].kind == '!') return 18;
                if (array.commas == OwnedPrefix) pop_value(c, 0);
                else spread_array(c, count, element_shift(collected_array(array.target)));
            } else make_array(c, count, element_shift(collected_array(array.target)));
            c.type = collected_array(array.target);
            if (t[c.i+1].kind == '!') {
                if (array.target >= Record && array.target < Reference)
                    c.type = FixedRecordBase + ((array.commas-1) << 16) + record_id(array.target);
                else {
                    c.type = record_ref(array.target) ? FixedRecordRefBase + ((array.commas-1) << 16) + record_id(array.target) :
                             fixed_of(underlying_integer(array.target), array.commas);
                    if (!c.type) return 18;
                }
                c.i++;
            }
            emit(c, Push);
            depth--;
        }
    } else if (k == '.' && t[c.i+1].kind == '.' && depth && ops[depth-1].kind == Index) {
        if (!sequence_index(c.type) || (ops[depth-1].commas & SliceStart) ||
            map_type(ops[depth-1].target) || alias_pointer(ops[depth-1].target)) return 18;
        if (t[c.i+2].kind != ']') {
            ops[depth-1].commas |= SliceStart;
            operand = true;
            c.i += 2;
            return Again;
        }
        c.type = ops[--depth].target;
        bool lent = ops[depth].commas & LentSlice;
        if (!lent && !ops[depth].commas && failing_slice(c, c.i+3)) {
            c.i += 2;
            return slice_fallback(c, p, false);
        }
        if (lent && lend_slice(c, depth-1, false, false)) return 11;
        slice_sequence(c, c.type == Str, false, (ops[depth].commas & ClampedSlice) != 0);
        if (lent && lend_slice(c, depth-1, false, true)) return 11;
        emit(c, Push);
        c.i += 2;
    } else if (k == ']' && depth && ops[depth-1].kind == TargetIndex) {
        uint key = ops[depth-1].target;
        if (key == Int ? !element_index(c.type) : !key_operand(c, key, true)) return 18;
        uint err = next_receiver(c, ops[depth-1], operand);
        if (err) return err;
        if (!operand) depth--;
        return Again;
    } else if (k == ']' && depth && ops[depth-1].kind == Index) {
        if (map_type(ops[depth-1].target)) {
            if (!key_operand(c, map_key(c.b, ops[depth-1].target), true)) return 18;
            pop_value(c, 0);
            pop_value(c, 1);
            find_key(c, c.type);
            c.type = map_value(c.b, ops[depth-1].target);
            if (word(c.b, c.i+1, "or") && t[c.i+2].kind == '{') {
                ops[depth-1] = Operator{Fallback, c.type, c.pc};
                emit(c, 0xb5000001); // cbnz x1, success (even if the value is zero)
                c.i += 3;
                operand = true;
                return Again;
            }
            if (index_marker(c, c.i+1)) {
                uint err = propagate(c, '!', 0xb5000001, MissingKey); // cbnz x1, success
                if (err) return err;
                emit(c, Push);
                c.i += 2;
                depth--;
                return Again;
            }
            // A miss already yields zero for scalar values. Build other defaults
            // lazily, without inserting the missing key into the outer map.
            if (depth == 1 && c.guard == 1 && t[c.i+1].kind == '{') {
                c.guard = '['; // find_key leaves a nonzero slot in x1 on success
            } else if (sum_type(c.type) || (record_ref(c.type) && !c.unsafe_depth) ||
                       (!c.unsafe_depth && (record_ref_map(c.type) ||
                        (c.type >= ArrayUnit + Reference && c.type < MatrixBase)))) return 18;
            else if (c.type == Str || map_type(c.type) || (c.type >= Record && !record_ref(c.type))) {
                uint found = c.pc;
                emit(c, 0xb5000001); // cbnz x1, found
                if (array_type(c.type)) make_array(c, 0);
                else if (map_type(c.type)) empty_map(c);
                else if (c.type >= Record) emit_call(c, c.type - Record);
                else short_text(c, 0);
                if (!c.error) c.b.code[found] |= (c.pc - found) << 5;
            }
            if (c.guard != '[' && t[c.i+1].kind != '.') read_box(c, c.type);
            emit(c, Push);
            c.i++;
            depth--;
            return Again;
        }
        if (ops[depth-1].commas ? !sequence_index(c.type) : !element_index(c.type)) return 18;
        depth--;
        if (ops[depth].commas) {
            c.type = ops[depth].target;
            if (!(ops[depth].commas & SliceStart)) return 18; // 'a#[i]' is not a slice
            if (ops[depth].commas == SliceStart && failing_slice(c, c.i+1)) return slice_fallback(c, p, true);
            bool lent = ops[depth].commas & LentSlice;
            if (lent && lend_slice(c, depth-1, true, false)) return 11;
            slice_sequence(c, c.type == Str, true, (ops[depth].commas & ClampedSlice) != 0);
            if (lent && lend_slice(c, depth-1, true, true)) return 11;
            emit(c, Push);
            c.i++;
            return Again;
        }
        uint shift = 0, pointee = pointer_element(c.b, ops[depth].target, shift);
        if (pointee) {
            c.type = pointee;
            pop_value(c, 1);
            emit(c, Pop);
            emit(c, 0x8b010000 | (shift << 10)); // add x0, x0, x1, lsl #shift
            c.i++;
            if (depth && ops[depth-1].kind == FieldAddress && chain_end(c.b, c.i)) {
                // &(pointer)[index]
                c.type = slot_pointer(pointee);
                if (!c.type) return 18;
                depth--;
                emit(c, Push);
                return Again;
            }
            if (addressing(ops, depth) && chain_end(c.b, c.i)) {
                link_address(c, ops[depth-1], SlotAddress);
                return Again;
            }
            emit(c, scalar_load(underlying_integer(c.type)));
            emit(c, Push);
            return Again;
        }
        shift = element_shift(ops[depth].target);
        bool bytes = ops[depth].target == Str;
        sequence_bounds(c, bytes, false);
        emit(c, 0xeb02003f); // cmp x1, x2
        bool fallback = word(c.b, c.i+1, "or") && t[c.i+2].kind == '{';
        if (index_marker(c, c.i+1)) {
            uint err = propagate(c, '!', 0x54000003, MissingItem); // b.lo success
            if (err) return err;
            c.i++;
        } else if (!fallback) {
            emit(c, 0x54000043); // b.lo in_bounds
            emit(c, 0xd4200020); // brk #1
        } else emit(c, bytes ? 0x54000062 : 0x54000082); // b.hs fallback
        if (addressing(ops, depth) && !fallback && !bytes) {
            bool last = chain_end(c.b, c.i+1), narrow = shift < 3;
            // A narrow element has no slot, but its address is that of a C value.
            if (narrow && (!last || (ops[depth-1].target & 3) != TakeReference)) return 18;
            emit(c, 0x8b010000 | (shift << 10)); // add x0, x0, x1, lsl #shift
            if (narrow) emit(c, 0x91002000); // skip the length
            c.type = element_type(ops[depth].target);
            if (narrow) link_address(c, ops[depth-1], SlotAddress);
            else address_slot(c, ops[depth-1], 1, true, last);
            c.i++;
            return Again;
        } else if (bytes) {
            emit(c, 0x38616800); // ldrb w0, [x0, x1]
            c.type = U8;
        } else {
            emit(c, 0x8b010000 | (shift << 10)); // add x0, x0, x1, lsl #shift
            load_element(c, ops[depth].target, 8);
            c.type = element_type(ops[depth].target);
            if (!fallback) detach_fixed(c, c.i+1, c.type);
        }
        if (fallback) {
            ops[depth++] = Operator{Fallback, c.type, c.pc};
            emit(c, 0x54000003); // b.lo success (loads preserve flags)
            c.i += 2;
            operand = true;
        } else {
            if (t[c.i+1].kind != '.' && !record_ref(c.type)) read_box(c, c.type);
            emit(c, Push);
        }
    } else return Next;
    c.i++;
    return Again;
}

// Finish an argument of a call.
GPU_NOINLINE uint finish_argument(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL uint &tuple = p.tuple;
    LOCAL bool &operand = p.operand;
    uint start_pc = p.start_pc;
    uint start_relocs = p.start_relocs;
    uint start_breaks = p.start_breaks;
    uint start_continues = p.start_continues;
    bool condition = p.condition;
    bool call_statement = p.call_statement;
    if ((k == ',' || k == ')') && depth && (ops[depth-1].kind == Invoke ||
               ops[depth-1].kind == SpawnInvoke || ops[depth-1].kind == SpawnPointer || ops[depth-1].kind == InvokePointer || ops[depth-1].kind == Spread)) {
        if (c.b.functions[ops[depth-1].target].specialization == TypeParam) {
            uint id = infer_instance(c, ops[depth-1].target, ops[depth-1].commas);
            if (id == c.b.state->capacity) return 10;
            ops[depth-1].target = id;
        }
        Operator call = ops[depth-1];
        Function f = c.b.functions[call.target];
        uint param = param_type(c.b, f, call.commas);
        if (call.kind == Spread) {
            if (k != ')') return 10;
            param = array_of(param);
        }
        if (param == RawArray && c.type != RawArray) {
            uint err = pack_array(c);
            if (err) return err;
        }
        if (map_pointer(param) && c.type == map_pointee(param)) c.type = param;
        if (call.kind == Spread && fixed_length(c.type)) return 10;
        if (value_argument(c, f, param, call.commas)) new_slot(c, param);
        bool by_address = call.commas < 32 && (f.mut_args & (1u << call.commas));
        if (by_address) {
            if (c.type != param) return 10;
            lent_literal(c);
        } else if (param >= Record && param < Reference && c.type == param + (Reference - Record)) {
            // V dereferences a reference to fill a struct parameter, but not an address.
            if (t[c.i-2].kind == '&') return 10;
            fill_record(c, param, true);
        } else if (record_ref(param) && c.type == param - (Reference - Record))
            c.type = param; // a temporary, which V passes by address
        else if (sum_value(param) && c.type == SumRef + sum_id(param)) {
            if (t[c.i-2].kind == '&') return 10;
            c.type = param;
        }
        if (!f.external) {
            uint err = param == Str && c.type != Str ? text_argument(c, f) : 0;
            if (!err) err = convert_argument(c, param);
            if (err) return err;
        }
        if (box_value(c, param, true)) return 18;
        if (f.kind == WorkerCreate && (call.commas == 0 || call.commas == 2) && c.type == Nil) return 10;
        bool native_arg = f.external && ((param == I32 && (c.type == Int || c.type == Bool)) ||
            (param == U32 && c.type == Int && !negative_literal(c)) ||
            (f.external == JoinSymbol && !call.commas && ((param == Opaque && c.type == Pthread) ||
                                                (param == Pthread && c.type == Opaque))) ||
            builtin_argument(c, param));
        // Any pointer converts to voidptr, as do zero and the integers of a variadic C function.
        if (param == Opaque && (pointer_type(c.type) || (sequence_index(c.type) &&
            ((c.literal == c.i && !c.literal_value) || (f.external && f.kind == Variadic)))) &&
            !callback_type(c.type) && !handler_type(c.type)) native_arg = true;
        if (!native_arg && !assignable(c.b, param, c.type) && !pointer_argument(c, param, f.external))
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
                make_array(c, n+1-f.argc, element_shift(array_of(param_type(c.b, f, f.argc-1))));
                emit(c, Push);
                n = f.argc;
            }
            if (n < f.argc) {
                if (call.kind != Invoke || !default_argument(c, f, n)) return 10;
                emit(c, Push);
                n++;
            }
            if (n != f.argc && f.kind != Variadic) return 10;
            if (f.attributes & Disabled) {
                // Disabled calls are statements. Check argument types as usual,
                // then discard their code, including any nested calls.
                if (!call_statement || depth || call.kind != Invoke) return 18;
                c.pc = start_pc;
                c.reloc_count = start_relocs;
                c.breaks = start_breaks;
                c.continues = start_continues;
                c.i++;
                return c.error;
            }
            if (call.kind == SpawnInvoke || call.kind == SpawnPointer) {
                uint err = spawn_call(c, call.target, call.kind == SpawnPointer, call_statement && !depth);
                if (err || !c.type) return err;
                return Again;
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
            if (before != depth) { operand = true; return Again; }
            c.type = c.result;
            if (!depth && ((call_statement && !call_chain(c, c.i+1)) || c.diverged)) { c.i++; return condition ? 14 : c.error; }
            if (c.type) emit(c, Push);
        }
    } else return Next;
    c.i++;
    return Again;
}

// Finish a cast, a method argument, a group or the whole expression.
GPU_NOINLINE uint finish_group(LOCAL Builder &c, LOCAL Parse &p) {
    GLOBAL Token *t = c.b.tokens;
    LOCAL Operator *ops = p.ops;
    LOCAL uint &k = p.k;
    LOCAL uint &depth = p.depth;
    LOCAL bool &operand = p.operand;
    LOCAL bool &views = p.views;
    uint locals = p.locals;
    uint result_count = p.result_count;
    uint expected = p.expected;
    bool condition = p.condition;
    if (k == ')' && depth && ops[depth-1].kind == CastValue) {
        uint dest = ops[--depth].target;
        if (sum_value(dest) || interface_type(dest) || dest == ErrorValue) {
            if (sum_ref(c.type)) return 18; // needs a dereference
            uint err = box_value(c, dest, true);
            if (err) return err;
            if (dest == ErrorValue && c.type != dest) return 18;
            c.i++;
            return Again;
        }
        if (record_ref(dest) || (dest > Opaque && dest < AliasPointer) || alias_pointer(dest)) {
            // Like standard V, reinterpret any pointer. The operand stays on the stack.
            if (c.type != Nil && !pointer_type(c.type) && !record_ref(c.type) && !sum_ref(c.type)) return 18;
            c.type = dest;
            c.i++;
            return Again;
        }
        if (dest >= Record && dest < Reference) {
            if (c.type < Record || c.type >= Reference ||
                record_origin(c.b, dest - Record) != record_origin(c.b, c.type - Record)) return 18;
            c.type = dest;
            c.i++;
            return Again;
        }
        if (callback_type(dest)) {
            if (c.type != HandlerBase + (dest - CallbackBase) && !assignable(c.b, dest, c.type)) return 18;
            c.type = dest;
            c.i++;
            return Again;
        }
        if (pointer_type(c.type) && sequence_index(dest)) {
            pop_value(c, 0);
            store_width(c, dest);
            emit(c, Push);
            c.type = dest;
            c.i++;
            return Again;
        }
        if (dest >= Opaque || record_ref(dest) || sum_ref(dest)) {
            if (!pointer_cast(c, dest)) {
                // &Sum(x) is the address of a new sum with the value x.
                if (!sum_ref(dest)) return 18;
                uint err = box_value(c, SumBase + sum_id(dest), true);
                if (err) return err;
            }
            c.type = dest;
            c.i++;
            return Again;
        }
        if (string_alias(dest) || (dest == Str && ops[depth].commas)) {
            if (c.type != Str && !string_alias(c.type)) return 18;
            c.type = dest;
            c.i++;
            return Again;
        }
        if (dest == CStr || dest == Str) {
            if (dest == Str) {
                if (c.type != CStr) return 18;
                // Copy borrowed libc storage before another call can change it.
                copy_c_string(c);
                emit(c, Push);
            } else if (!pointer_cast(c, dest)) return 18;
            c.type = dest;
            c.i++;
            return Again;
        }
        if ((boxed_optional(dest) || optional_sum(dest)) && box_value(c, dest, true)) return 18;
        if (named_bytes(dest) || optional_payload(c.b.functions, dest)) {
            if (optional_payload(c.b.functions, dest) ? !assignable(c.b, dest, c.type) :
                c.type != ArrayUnit + U8 && c.type != dest) return 18;
            c.type = dest;
            c.i++;
            return Again;
        }
        if (dest == c.type) {
            c.i++;
            return Again;
        }
        if (c.type == Bool) c.type = U32;
        if (!enum_type(c.type) && !signed_type(c.type) && !unsigned_type(c.type) && !float_type(c.type)) return 18;
        if (enum_type(dest) && !enum_type(c.type) && !c.unsafe_depth) return 21;
        pop_value(c, 0);
        if (float_type(dest)) {
            float_operand(c, c.type, dest, 0);
            float_result(c, dest);
        } else if (float_type(c.type)) {
            float_operand(c, c.type, c.type, 0);
            emit(c, 0x9e380000 | (c.type == F64 ? 1u << 22 : 0) |
                    (unsigned_type(dest) ? 1u << 16 : 0)); // fcvtzs or fcvtzu
        } else if (enum_type(c.type) && is_wide(dest)) narrow_integer(c, I32);
        if (narrow_type(dest) || dest == Rune || underlying_integer(dest) == I32) narrow_integer(c, dest);
        else if (enum_type(dest) && word(c.b, enum_decl(c.b, dest).name+1, "as"))
            emit(c, 0x12001c00); // and w0, w0, #255
        else if (underlying_integer(dest) == U32 || enum_type(dest)) emit(c, 0x2a0003e0); // mov w0, w0
        emit(c, Push);
        c.type = dest;
    } else if (k == ')' && depth && ops[depth-1].kind >= ArrayAny && ops[depth-1].kind <= ArrayFilter) {
        uint err = finish_predicate(c, ops[--depth]);
        if (err) return err;
    } else if (k == ',' && depth && ops[depth-1].kind == StringArgument) {
        if (c.type != Str || (ops[depth-1].target != Replace && ops[depth-1].target != SplitLimit) ||
            ops[depth-1].commas++) return 18;
        operand = true;
    } else if (k == ')' && depth && ops[depth-1].kind == StringArgument) {
        uint method = ops[depth-1].target;
        if (c.type != (method == SplitLimit ? uint(Int) : uint(Str))) return 18;
        if ((method == Replace || method == SplitLimit) && !ops[depth-1].commas) return 18;
        depth--;
        finish_string_method(c, method);
        if (method >= StringIndex) {
            // A zero offset is valid. Use the match pointer in x1 for
            // guards and or blocks without allocating a boxed integer.
            if (!depth && c.guard == 1 && t[c.i+1].kind == '{') c.guard = '[';
            else if (word(c.b, c.i+1, "or") && t[c.i+2].kind == '{') {
                ops[depth++] = Operator{Fallback, Int, c.pc};
                emit(c, 0xb5000001); // cbnz x1, success
                c.i += 3;
                operand = true;
                return Again;
            } else if (c.fallible == '?' && (t[c.i+1].kind == '?' || tail_call(c, ops, depth))) {
                if (t[c.i+1].kind == '?') c.i++;
                uint success = c.pc;
                emit(c, 0xb5000001); // cbnz x1, success
                emit(c, 0xd2800028); // mov x8, #1
                emit(c, 0x52800020); // mov w0, #1
                leave(c);
                if (c.error) return c.error;
                c.b.code[success] |= (c.pc - success) << 5;
            } else {
                emit(c, 0xaa0003e2); // mov x2, x0
                emit(c, 0xd2800000); // mov x0, #0 (none)
                uint miss = c.pc;
                emit(c, 0xb4000001); // cbz x1, done
                emit(c, 0xaa0203e0); // mov x0, x2
                uint err = box_value(c, OptionalInt, false);
                if (err) return err;
                c.b.code[miss] |= (c.pc - miss) << 5;
            }
        }
        emit(c, Push);
    } else if (k == ')' && depth && (ops[depth-1].kind == MethodArgument || ops[depth-1].kind == SortBody)) {
        Operator method = ops[--depth];
        uint err = method.kind == SortBody ? finish_sort(c, method) : finish_method(c, method);
        if (err) return err;
        if (!c.type) {
            c.i++;
            return c.error;
        }
        emit(c, Push);
    } else if (k == ')' && depth && (ops[depth-1].kind == EnumHas || ops[depth-1].kind == EnumAll)) {
        uint err = finish_flag_test(c, ops[--depth]);
        if (err) return err;
    } else if (k == ')' && depth && ops[depth-1].kind == IsNil) {
        if (!pointer_type(c.type) && c.type != Nil) return 18;
        depth--;
        pop_value(c, 0);
        emit(c, 0xf100001f); // cmp x0, #0
        emit(c, 0x1a9f17e0); // cset w0, eq
        emit(c, Push);
        c.type = Bool;
    } else if (k == ')' && depth && ops[depth-1].kind == Group) {
        if (ops[--depth].target && c.type != Bool) return 18;
        if (views) settle_views(c, locals, depth, Group);
        if (c.literal == c.i) c.literal++;
    } else {
        if (depth) return 8;
        if (result_count != 1 && k != ',') return 18; // a value list continues in multiple_values
        if (condition && c.type != Bool) return 14;
        if (!condition) c.locals = locals;
        else if (views) split_views(c, locals, 0);
        pop_value(c, 0);
        if (c.tail && sum_ref(c.type) && !sum_ref(expected) &&
            !sum_ref(c.b.functions[c.function_id].result)) {
            // Only the name of a mutable variable needs no dereference.
            int slot = t[c.i-2].kind == '.' ? -1 : lookup(c, c.i-1);
            if (slot < 0 || !c.writable[slot] || expected != SumBase + sum_id(c.type)) return 18;
            c.type = expected;
        }
        if (c.tail && c.fallible == '?' && optional_payload(c.b.functions, c.type) && c.type != expected) return c.error;
            if (sum_value(expected)) c.numbers |= float_type(c.type) ? 2 : uint(sequence_index(c.type));
        if (c.type != ArrayUnit + expected && c.type != ErrorValue)
            return box_value(c, expected, false);
        return c.error;
    }
    c.i++;
    return Again;
}

// Iterative operator precedence parser. GPU kernels cannot recurse, but
// generated functions can, including mutually recursive forward references.
GPU_NOINLINE uint expression(LOCAL Builder &c, bool condition, bool call_statement = false,
                             uint result_count = 1, uint expected = Void, bool borrow_arm = false) {
    GLOBAL Token *t = c.b.tokens;
    Parse p;
    p.first = c.i;
    p.locals = c.locals;
    p.start_pc = c.pc;
    p.start_relocs = c.reloc_count;
    p.start_breaks = c.breaks;
    p.start_continues = c.continues;
    p.result_count = result_count;
    p.expected = expected;
    p.condition = condition;
    p.call_statement = call_statement;
    p.borrow_arm = borrow_arm;
    p.depth = 0;
    p.tuple = 0;
    p.operand = true;
    p.views = false;
    while (!c.error) {
        p.k = t[c.i].kind;
        if (p.views) settle_views(c, p.locals, p.depth+1, Void);
        if (p.tuple && word(c.b, c.i-1, "none")) p.tuple = 0; // compared, see optional_result()
        uint status = Next;
        if (p.operand) {
            status = pending_operand(c, p);
            if (status == Next) status = keyword_operand(c, p);
            if (status == Next) status = conversion_operand(c, p);
            if (status == Next) status = reference_operand(c, p);
        } else {
            status = value_suffix(c, p);
            if (status == Next) status = member_suffix(c, p);
            if (status == Next) status = method_suffix(c, p);
            if (status == Next) status = reduce_operands(c, p);
            if (status == Next) status = finish_instance(c, p);
            if (status == Next) status = finish_element(c, p);
            if (status == Next) status = finish_argument(c, p);
            if (status == Next) status = finish_group(c, p);
        }
        if (status != Again) return status;
    }
    return c.error;
}

// Keep a constant's fragments in a single literal unless one needs expression().
GPU_NOINLINE uint constant_string(LOCAL Builder &c, uint end) {
    uint first = c.i, pc = c.pc, relocs = c.reloc_count, pieces = 0, group = 0;
    uint err = string_pieces(c, c.b.tokens[c.i], true, end, pieces, group);
    if (group) {
        c.i = first;
        c.pc = pc;
        c.reloc_count = relocs;
        return expression(c, false);
    }
    c.i++;
    c.type = Str;
    return err;
}

struct MatchState {
    uint seen[8], miss, done;
    // Each body worker keeps 32 entries. There are at most 256 enum
    // cases in the seen mask and 64 slots in the local frame.
    ushort covered;
    uchar base;
    bool wildcard, all_returned, arm_returned;
    bool optional; // no arm has to match
    uchar path; // the tokens in a subject that a smart cast applies to
};

// Compare the subject with any values and inclusive ranges, which are evaluated in order.
GPU_NOINLINE uint value_patterns(LOCAL Builder &c, LOCAL MatchState &m) {
    GLOBAL Token *t = c.b.tokens;
    uint type = c.types[m.base], hits = 0;
    bool text = type == Str || string_alias(type), uns = unsigned_type(type);
    for (;;) {
        if (type == Bool && (word(c.b, c.i, "true") || word(c.b, c.i, "false"))) {
            uint bit = word(c.b, c.i, "true") ? 1 : 2;
            if (m.seen[0] & bit) return 4;
            m.seen[0] |= bit;
            m.covered++;
        }
        bool range = false;
        uint match = 0x54000000, miss = 0x54000001; // b.eq and b.ne
        for (;;) {
            bool negative = t[c.i].kind == '-';
            uint err = expression(c, false, false, 1, type);
            if (err) return err == NeedValue ? 7 : err;
            if (uns && negative) return 18;
            if (text ? c.type != Str && !string_alias(c.type) :
                underlying_integer(c.type) != underlying_integer(type) &&
                !(signed_type(type) && signed_type(c.type)) &&
                !(underlying_integer(type) == U8 && c.type == Rune)) return 18;
            if (range || t[c.i].kind != '.' || t[c.i+1].kind != '.' || t[c.i+2].kind != '.') break;
            if (!uns && !signed_type(type)) return 18;
            emit(c, Push);
            c.i += 3;
            range = true;
        }
        load_local(c, m.base, 1);
        if (range) {
            emit(c, Pop | 2);
            emit(c, 0xeb02003f); // cmp x1, x2
            emit(c, uns ? 0xfa402022 : 0xfa40a020); // ccmp x1, x0, #outside, hs or ge
            match = uns ? 0x54000009 : 0x5400000d; // b.ls or b.le
            miss = uns ? 0x54000008 : 0x5400000c;
        } else if (text) {
            compare_strings(c);
            emit(c, 0x7100001f); // cmp w0, #0
        } else emit(c, 0xeb00003f); // cmp x1, x0
        bool more = t[c.i].kind == ',';
        uint site = c.pc;
        emit(c, more ? hits : miss);
        if (!more) m.miss = site;
        else {
            // Link the hits through two words, as they can use different conditions.
            emit(c, match);
            hits = site;
            c.i++;
            continue;
        }
        if (c.error) return c.error;
        while (hits) {
            uint at = hits;
            hits = c.b.code[at];
            if (c.pc - at >= (1u << 18)) return 11;
            c.b.code[at] = c.b.code[at+1] | ((c.pc - at) << 5);
            c.b.code[at+1] = 0xd503201f; // nop
        }
        return 0;
    }
}

// Plain string literals have a fixed layout: ADR, branch, padded data.
// Chain labels through their ADR slots until the match closes. Comparing
// emitted bytes catches equivalent escapes without decoding a second time.
GPU_NOINLINE uint string_patterns(LOCAL Builder &c, LOCAL MatchState &m) {
    GLOBAL uint *code = c.b.code;
    uint hits = 0;
    for (;;) {
        Token label = c.b.tokens[c.i];
        if (label.kind != StringLit) return 7;
        uint start = c.pc;
        uint err = string_literal(c, label, false);
        if (err) return err;
        uint bucket = (code[start+3] ^ code[start+2]) & 7;
        for (uint prev = m.seen[bucket]; prev; prev = code[prev]) {
            uint j = 1;
            while (start+j < c.pc && code[start+j] == code[prev+j]) j++;
            if (start+j == c.pc) return 4;
        }
        code[start] = m.seen[bucket];
        m.seen[bucket] = start;
        load_local(c, m.base, 1);
        compare_strings(c);
        c.i++;
        if (c.b.tokens[c.i].kind != ',') break;
        c.i++;
        uint site = c.pc;
        emit(c, hits);
        hits = site;
    }
    m.miss = c.pc;
    emit(c, 0x35000000); // cbnz w0, next arm
    if (c.error) return c.error;
    while (hits) {
        uint site = hits;
        hits = code[site];
        if (c.pc - site >= (1u << 18)) return 11;
        code[site] = 0x34000000 | ((c.pc - site) << 5); // cbz w0, arm body
    }
    return 0;
}

// Whether all the patterns of an arm are string literals without interpolations.
GPU bool plain_strings(Input b, uint i) {
    for (;; i += 2) {
        if (b.tokens[i].kind != StringLit) return false;
        for (uint p = b.tokens[i].start; p < b.tokens[i].end; p++)
            if (b.src[p] == '$' && b.src[p+1] == '{') return false;
        if (b.tokens[i+1].kind != ',') return b.tokens[i+1].kind == '{';
    }
}

// Whether all the patterns of an arm are names of enum values, with or without the enum.
GPU_NOINLINE bool enum_patterns(LOCAL Builder &c, uint i, uint type) {
    GLOBAL Token *t = c.b.tokens;
    for (;;) {
        if (t[i].kind != '.') {
            uint id = named_decl(c.b, i, c.file, true);
            if (id == ~0u || c.b.functions[id].kind != EnumDecl || c.b.functions[id].result != type) return false;
            i++;
        }
        if (t[i].kind != '.' || t[i+1].kind != Name || (t[i+2].kind != ',' && t[i+2].kind != '{')) return false;
        if (t[i+2].kind == '{') return true;
        i += 3;
    }
}

GPU_NOINLINE uint match_arm(LOCAL Builder &c, LOCAL MatchState &m) {
    GLOBAL Token *t = c.b.tokens;
    if (m.wildcard) return 7;
    m.arm_returned = false;
    m.miss = 0;
    if (word(c.b, c.i, "else")) {
        m.wildcard = true;
        c.i++;
    } else if (c.types[m.base] == Str && plain_strings(c.b, c.i)) {
        uint err = string_patterns(c, m);
        if (err) return err;
    } else if (!sum_type(c.types[m.base]) && !(enum_type(c.types[m.base]) && enum_patterns(c, c.i, c.types[m.base]))) {
        uint err = value_patterns(c, m);
        if (err) return err;
    } else if (enum_type(c.types[m.base])) {
        Function decl = enum_decl(c.b, c.types[m.base]);
        if (decl.end - decl.body > 256) return 11;
        load_local(c, m.base, 1);
        bool first = true;
        for (;;) {
            while (t[c.i+1].kind != ',' && t[c.i+1].kind != '{') c.i++; // skip the enum's name
            uint j = enum_index(c, decl);
            if (j == decl.end - decl.body) return 9;
            uint bit = 1u << (j % 32);
            if (m.seen[j/32] & bit) return 4;
            m.seen[j/32] |= bit;
            m.covered++;
            // Compare actual enum values, including explicit assignments.
            load_u32(c, enum_value(c.b, decl, j));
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
            if (m.path) add_view(c, c.names[m.base] + m.path, variant, 0);
        } else {
            emit(c, 0x52800022); // mov w2, #1
            emit(c, 0x9ac12042); // lsl x2, x2, x1 (tag 32 leaves w2 zero)
            emit(c, 0x52800003 | ((bits & 65535) << 5));
            if (bits >> 16) emit(c, 0x72a00003 | ((bits >> 16) << 5));
            emit(c, 0x6a03005f); // tst w2, w3
            m.miss = c.pc;
            emit(c, 0x54000000); // b.eq next
            uint slot = c.locals;
            if (m.path) add_view(c, c.names[m.base] + m.path, bits, 0);
            if (slot != c.locals) c.names[slot] |= ViewSet;
        }
    }
    if (t[c.i].kind != '{') return 7;
    c.i++;
    return c.error;
}

// The '{' that begins the body of a select arm, or zero, and the first arrow before it.
GPU_NOINLINE uint select_header(Input b, uint i, LOCAL uint &arrow) {
    arrow = 0;
    for (;;) {
        uint k = b.tokens[i].kind;
        if (!k || k == '}' || k == ')' || k == ']' || k == ';') return 0;
        if (k == Arrow && !arrow) arrow = i;
        if (k != '{' && k != '(' && k != '[') {
            i++;
            continue;
        }
        uint next = skip_group(b, i), after = b.tokens[next].kind;
        // A struct literal is followed by the rest of the header.
        if (k == '{' && after != '{' && after != '.' && after != ',') return i;
        i = next;
    }
}

GPU bool receiving_arm(Input b, uint i, uint arrow) {
    return arrow == i || b.tokens[arrow-1].kind == Declare || b.tokens[arrow-1].kind == '=';
}

// The element type of a channel expression, whose code is dropped.
GPU_NOINLINE uint element_of(LOCAL Builder &c, uint i) {
    uint pc = c.pc, relocs = c.reloc_count, breaks = c.breaks, continues = c.continues, at = c.i;
    c.i = i;
    uint err = expression(c, false);
    c.pc = pc;
    c.reloc_count = relocs;
    c.breaks = breaks;
    c.continues = continues;
    c.i = at;
    if (err && !c.error) c.error = err;
    if (!c.error && !channel_type(c.type)) c.error = 18;
    return c.error ? 0 : handle_payload(c.type);
}

GPU_NOINLINE uint select_arm(LOCAL Builder &c, LOCAL MatchState &m) {
    GLOBAL Token *t = c.b.tokens;
    m.arm_returned = false;
    uint i = c.i, arrow = 0, body = select_header(c.b, i, arrow);
    if (!body) return 7;
    load_local(c, m.base, 1);
    emit(c, 0xf9400020); // ldr x0, [x1]
    if (arrow) emit(c, 0xf100001f | (uint(m.covered++) << 10)); // cmp x0, #case
    else if (word(c.b, i, "else")) emit(c, 0xb100041f | (1 << 10)); // cmn x0, #2
    else emit(c, 0xb100041f); // cmn x0, #1
    m.miss = c.pc;
    emit(c, word(c.b, i, "else") && !arrow ? 0x5400000c : 0x54000001); // b.gt or b.ne
    if (arrow > i && receiving_arm(c.b, i, arrow)) {
        bool writable = word(c.b, i, "mut"), declare = t[arrow-1].kind == Declare;
        uint name = i + uint(writable);
        if (t[name].kind != Name || name+2 != arrow) return 7;
        if (!word(c.b, name, "_")) {
            uint type = element_of(c, arrow+1);
            int slot = lookup(c, name);
            if (c.error) return c.error;
            if (declare ? slot >= 0 : slot < 0 || !c.writable[slot] || c.types[slot] != type) return 13;
            if (c.locals == c.slots) return 11;
            emit(c, 0xf9400420); // ldr x0, [x1, #8]
            emit(c, 0xf9400822); // ldr x2, [x1, #16]
            uint open = c.pc;
            emit(c, 0xb5000002); // cbnz x2, open
            uint err = default_value(c, type);
            if (err) return err;
            if (!c.error) c.b.code[open] |= (c.pc - open) << 5;
            store_local(c, declare ? c.locals : uint(slot));
            if (declare) {
                c.types[c.locals] = type;
                c.names[c.locals] = name;
                c.writable[c.locals++] = writable;
            }
        }
    }
    c.i = body+1;
    return c.error;
}

// Like V, evaluate the values to send, then the channels, then the time to wait.
GPU_NOINLINE uint begin_select(LOCAL Builder &c, LOCAL MatchState &m) {
    GLOBAL Token *t = c.b.tokens;
    uint start = c.i, first = c.i+2, count = 0, sends = 0, cases = 0, exception = 0, err = 0;
    if (t[first].kind == '}') return 7;
    for (uint pass = 0; pass < 2; pass++) {
        cases = 0;
        for (uint i = first; t[i].kind != '}';) {
            uint arrow = 0, body = select_header(c.b, i, arrow);
            if (!body) return 7;
            if (!arrow) {
                if (exception && exception != i) return 7;
                exception = i;
            } else {
                bool receives = receiving_arm(c.b, i, arrow);
                if (cases == 16) return 11;
                if (pass) {
                    c.i = receives ? arrow+1 : i;
                    err = expression(c, false);
                    if (err) return err;
                    if (!channel_type(c.type) || c.i != (receives ? body : arrow)) return 18;
                } else if (!receives) {
                    uint type = element_of(c, i);
                    if (c.error) return c.error;
                    c.i = arrow+1;
                    err = value_expression(c, type);
                    if (err) return err;
                    if (!assignable(c.b, type, c.type)) return 18;
                    if (c.i != body) return 7;
                    sends |= 1u << cases;
                }
                if (pass || !receives) {
                    emit(c, Push);
                    count++;
                }
                cases++;
            }
            i = skip_group(c.b, body);
        }
    }
    if (!exception) emit(c, 0x92f00000); // mov x0, #max_i64
    else if (word(c.b, exception, "else")) emit(c, 0x92800000); // mov x0, #-1
    else {
        c.i = exception;
        err = expression(c, false);
        if (err) return err;
        if (!signed_type(underlying_integer(c.type)) || t[c.i].kind != '{') return 18;
    }
    emit(c, Push);
    make_array(c, count+1);
    emit(c, 0x52800001 | (sends << 5)); // mov w1, #sends
    err = channel_call(c, "vgpu_channel_select");
    if (err) return err;
    if (c.locals == c.slots) return 11;
    m = MatchState{};
    m.optional = true;
    m.base = c.locals;
    store_local(c, c.locals);
    c.types[c.locals] = Void; // tells select from match
    c.names[c.locals] = start;
    c.writable[c.locals++] = false;
    c.i = first;
    return select_arm(c, m);
}

GPU_NOINLINE uint begin_match(LOCAL Builder &c, LOCAL MatchState &m, bool optional) {
    uint start = ++c.i;
    if (word(c.b, start, "mut") && c.b.tokens[start+1].kind == Name) start = ++c.i;
    uint err = expression(c, false);
    if (err) return err;
    if (!sum_type(c.type) && !enum_type(c.type) && c.type != Str && c.type != Bool &&
        !signed_type(c.type) && !unsigned_type(c.type) && !string_alias(c.type)) return 18;
    if (c.b.tokens[c.i].kind != '{') return 7;
    if (c.locals == c.slots) return 11;
    m = MatchState{};
    m.all_returned = true;
    m.optional = optional;
    m.base = c.locals;
    m.path = path_start(c.b, c.i-1) == start && c.i - start < 64 ? c.i - start : 0;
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
GPU_NOINLINE uint finish_arm(LOCAL Builder &c, LOCAL MatchState &m, uint depth, LOCAL bool &finished) {
    if (c.b.tokens[c.i].kind != '}') return 7;
    c.i++;
    c.locals = m.base+1;
    restore_views(c, m.base, depth);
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
    uint type = c.types[m.base];
    if (!finished) return type ? match_arm(c, m) : select_arm(c, m);
    if (!type) m.all_returned = false;
    else if (type == Bool) {
        if (!m.wildcard && m.covered != 2) return 18;
    } else if (type == Str) {
        if (!m.wildcard) {
            if (!m.optional) return 18;
            m.all_returned = false;
        }
        for (uint j = 0; j < 8; j++) {
            uint site = m.seen[j];
            while (site) {
                uint prev = c.b.code[site];
                c.b.code[site] = Text;
                site = prev;
            }
        }
    } else if (!m.wildcard) {
        Function decl = {};
        if (!enum_type(type) && !sum_type(type)) {
            if (!m.optional) return 18;
            m.all_returned = false;
            decl.argc = m.covered;
        } else decl = enum_type(type) ? enum_decl(c.b, type) : c.b.functions[sum_id(type)];
        if (m.covered != (enum_type(type) ? decl.end - decl.body : decl.argc)) return 18;
    }
    while (m.done) {
        uint site = m.done;
        m.done = c.b.code[site];
        c.b.code[site] = Branch | (c.pc - site);
    }
    c.locals = m.base;
    c.i++;
    return 0;
}

GPU uint println_call(LOCAL Builder &c, bool diagnostic) {
    GLOBAL Token *t = c.b.tokens;
    if (t[++c.i].kind != '(') return 7;
    c.i++;
    uint err = expression(c, false);
    if (err) return err;
    if (t[c.i].kind != ')') return 7;
    c.i++;
    return print_value(c, diagnostic);
}

GPU uint external_slot(LOCAL Builder &c, LITERAL const char *name) {
    uint slot = function_slot(c.b, Token{}, 0, true, name);
    return slot != table_size(c.b) ? c.b.object[slot] : 0u;
}

// The output of C functions stays in a buffer. Write it before the text in x0, which does
// not go through the buffer.
GPU_NOINLINE void flush_streams(LOCAL Builder &c) {
    uint fn = external_slot(c, "fflush");
    if (!fn) {
        if (external_slot(c, "printf") || external_slot(c, "puts") || external_slot(c, "putchar") ||
            external_slot(c, "fputs") || external_slot(c, "fprintf") || external_slot(c, "fwrite")) c.error = NeedLibrary;
        return;
    }
    emit(c, Push);
    emit(c, 0xd2800000); // mov x0, #0 (every stream)
    emit_call(c, fn-1);
    emit(c, Pop);
}

// Write the string in x0 and a line feed with one system call.
GPU_NOINLINE void write_line(LOCAL Builder &c, uint fd) {
    flush_streams(c);
    string_size(c, 0, 3);
    emit(c, 0xaa0003e2); // mov x2, x0
    emit(c, Literal);
    emit(c, Branch | 2);
    emit(c, 10); // "\n"
    emit(c, 0xd2800024); // mov x4, #1
    emit(c, 0xd10083ff); // sub sp, sp, #32
    emit(c, 0xa9000fe2); // stp x2, x3, [sp]
    emit(c, 0xa90113e0); // stp x0, x4, [sp, #16]
    emit(c, 0x52800000 | (fd << 5)); // mov w0, #fd
    emit(c, 0x910003e1); // mov x1, sp
    emit(c, 0x52800042); // mov w2, #2
    library_call(c, CallWritev);
    emit(c, 0x910083ff); // add sp, sp, #32
}

GPU_NOINLINE uint print_value(LOCAL Builder &c, bool diagnostic) {
    if (!plain_integer(c.type) || text_method(c, c.type) != c.b.state->capacity) {
        uint err = text_value(c, c.type);
        if (err) return err == 15 ? 18 : err;
        if (c.type == Opaque) {
            // Only print shows the prefix.
            emit(c, Push);
            short_text(c, 2, 0x7830);
            emit(c, Pop | 1);
            emit(c, Push);
            emit(c, Push | 1);
            join_strings(c, 2);
        }
        write_line(c, diagnostic ? 2 : 1);
        return c.error;
    }
    // Darwin varargs are passed on the stack.
    emit(c, Push);
    emit(c, Literal);
    if (is_wide(c.type)) {
        emit(c, Branch | 3);
        emit(c, underlying_integer(c.type) == U64 ? 0x756c6c25 : 0x646c6c25); // "%lld\n"
        emit(c, 10);
    } else {
        emit(c, Branch | 2);
        emit(c, underlying_integer(c.type) == U32 ? 0x000a7525 : 0x000a6425); // "%d\n"
    }
    emit(c, 0xaa0003e1); // mov x1, x0 (format)
    emit(c, 0x52800000 | (diagnostic ? 2u << 5 : 1u << 5)); // mov w0, #fd
    library_call(c, CallDprintf);
    emit(c, Pop);
    return c.error;
}

GPU uint value_expression(LOCAL Builder &c, uint expected) {
    return expression(c, false, false, 1, expected);
}

// Find the operator after one or more targets or declared names.
GPU_NOINLINE uint assign_token(Input b, uint i) {
    for (;;) {
        if (word(b, i, "mut")) i++;
        uint end = target_end(b, i);
        if (!end) return i;
        if (b.tokens[end].kind != ',') return end;
        i = end+1;
    }
}

// Combine the old value in x0 with the operand in x1. An integer result has the type on
// the left, and the slots already hold both operands in full.
GPU_NOINLINE uint combine(LOCAL Builder &c, uint type, uint op) {
    uint left = underlying_integer(type), right = underlying_integer(c.type);
    bool shift = op >= ShlAssign && op <= UshrAssign;
    uint binary = op == Inc || op == AddAssign ? '+' : op == Dec || op == SubAssign ? '-' :
                  op == MulAssign ? '*' : op == DivAssign ? '/' : op == ModAssign ? '%' :
                  op == OrAssign ? '|' : op == AndAssign ? '&' : op == XorAssign ? '^' :
                  op == ShlAssign ? uint(Append) : op == ShrAssign ? uint(ShiftRight) : uint(UShiftRight);
    bool flags = enum_type(type) && c.type == type && flag_enum(c.b, type) &&
                 (op == OrAssign || op == AndAssign || op == XorAssign);
    if (!flags && (shift || !(signed_type(left) || unsigned_type(left)) || !(signed_type(right) || unsigned_type(right)))) {
        emit(c, Push);
        emit(c, Push | 1);
        uint err = reduce_op(c, Operator{binary, type, 0});
        if (err) return err;
        pop_value(c, 0);
        if (float_type(type) && float_type(c.type) && c.type != type) {
            float_operand(c, c.type, type, 0);
            float_result(c, type);
        }
        return assignable(c.b, type, c.type) ? c.error : 18;
    }
    bool division = op == DivAssign || op == ModAssign;
    if (unsigned_type(left) && op != Inc && op != Dec && negative_literal(c)) return 18;
    if (division && ((left == U32 && right == I32) || (left == I32 && right == U32))) return 18;
    bool uns = (unsigned_type(left) && unsigned_type(right)) || left == U64 || right == U64;
    if (division) check_divisor(c, 0x80000000u);
    switch (binary) {
        case '+': emit(c, 0x8b010000); break;
        case '-': emit(c, 0xcb010000); break;
        case '*': emit(c, 0x9b017c00); break;
        case '&': emit(c, 0x8a010000); break;
        case '|': emit(c, 0xaa010000); break;
        case '^': emit(c, 0xca010000); break;
        default:
            emit(c, (uns ? 0x9ac10800 : 0x9ac10c00) | (binary == '%' ? 2u : 0u));
            if (binary == '%') emit(c, 0x9b018040); // msub x0, x2, x1, x0
    }
    if (left == U32) emit(c, 0x2a0003e0); // mov w0, w0
    else narrow_integer(c, type);
    c.type = type;
    return c.error;
}

// Convert the value in x0 for its destination. An array takes an element or another array.
GPU_NOINLINE uint convert_value(LOCAL Builder &c, uint type, uint op) {
    if (op == Append) {
        if (!array_type(type) || fixed_length(type)) return 18;
        uint element = element_type(type);
        if (c.type == type && !(sum_value(element) && sum_tag(c.b, element, type) != 32)) return 0;
        if (c.type == type) {
            // The array can also be one element. V appends a literal and a variable as an element.
            uint i = c.i-1, k = c.b.tokens[i].kind;
            if (k == ')' || ((k == '!' || k == '?') && c.b.tokens[i-1].kind == ')')) return 0;
            if (k == ']')
                for (uint level = 0;; i--) {
                    level += uint(c.b.tokens[i].kind == ']') - uint(c.b.tokens[i].kind == '[');
                    if (!level) break;
                }
            if (k == ']' ? c.b.tokens[i-1].kind != Append : !path_start(c.b, i)) return 18;
        }
        type = element;
    } else if (op != '=') return 0;
    fill_record(c, type, false);
    if (type == Opaque && pointer_type(c.type)) c.type = type;
    uint err = box_value(c, type, false);
    return err ? err : assignable(c.b, type, c.type) ? c.error : 18;
}

// Compile the operand of an assignment operator into x0.
GPU_NOINLINE uint assigned_value(LOCAL Builder &c, uint type, uint op) {
    c.or_site = 0;
    if (op == Inc || op == Dec) {
        if (!signed_type(type) && !unsigned_type(type) && !float_type(type)) return 18;
        emit(c, 0xd2800020);
        c.type = Int;
        return c.error;
    }
    if (op == Append && (!array_type(type) || fixed_length(type))) return 18;
    uint err = value_expression(c, op == Append ? element_type(type) :
                                   op >= ShlAssign && op <= UshrAssign ? uint(Int) : type);
    return err ? err : convert_value(c, type, op);
}

// Evaluate the indices of a target from left to right.
GPU_NOINLINE uint target_indices(LOCAL Builder &c, LOCAL Target &d) {
    GLOBAL Token *t = c.b.tokens;
    uint type = c.type, next = c.i, pushed = 0;
    c.or_site = 0;
    for (uint i = d.first; i < d.end;) {
        if (t[i].kind != '[') { i++; continue; }
        uint err = walk_target(c, d, i);
        if (err) return err;
        uint key = map_pointer(d.type) ? map_pointee(d.type) : d.type;
        key = map_type(key) ? map_key(c.b, key) : Void;
        c.i = i+1;
        err = expression(c, false, false, 1, key ? key : uint(Int));
        if (err) return err;
        if (t[c.i].kind != ']' || !(key ? key_operand(c, key, false) : element_index(c.type))) return 13;
        emit(c, Push);
        i = c.i+1;
        pushed++;
        if (key && pushed < d.indices) {
            // A missing key gets its value before the next index runs.
            Target outer = make_target(c.b, d.first, d.end);
            outer.indices = pushed;
            err = walk_target(c, outer, i, true);
            if (err) return err;
        }
    }
    c.type = type;
    c.i = next;
    return c.error;
}

// Whether the value after an assignment operator has parts that V moves to statements of
// their own, which run before the rest of the assignment.
GPU_NOINLINE bool hoisted_value(Input b, uint i) {
    uint depth = 0;
    for (uint j = i; ; j++) {
        uint k = b.tokens[j].kind;
        if (k == '(' || k == '[' || k == '{') depth++;
        else if (!k || ((k == ')' || k == ']' || k == '}') && !depth--)) return false;
        else if (!depth && j > i && statement_end(b, j)) return false;
        else if (k == '?' || (k == '!' && b.tokens[j-1].kind == ')')) return true;
        else if (k == Name && (word(b, j, "or") || word(b, j, "if") || word(b, j, "match") ||
                                word(b, j, "it"))) return true;
    }
}

// V evaluates the value before the indices if the target is a field, or if the value needs
// statements. This is the other way around for an appended value. Only the operators that
// modify the old value do so for a target in a map.
GPU_NOINLINE bool value_first(LOCAL Builder &c, LOCAL Target &d) {
    GLOBAL Token *t = c.b.tokens;
    uint op = t[d.end].kind;
    bool field = t[d.end-1].kind == Name;
    if (!d.indices || op == Inc || op == Dec) return false;
    bool hoisted = hoisted_value(c.b, d.end+1);
    if (op == Append ? hoisted : !field && !hoisted) return false;
    if (op != '=' && op != Append) return true;
    for (uint i = d.first; i < d.end; i++) {
        if (t[i].kind != '[') continue;
        if (walk_target(c, d, i) || map_type(d.type) || map_pointer(d.type)) return false;
        i = skip_group(c.b, i)-1;
    }
    return true;
}

// Copy the array in x2 with the length in x0. Further elements are zero.
LITERAL uint ResizeArray[] = {
    0xa9bf0be0, // stp x0, x2, [sp, #-16]!
    0xb6f80040, // tbz x0, #63, valid
    0xd4200020,
    0xd37df000, // valid: lsl x0, x0, #3
    0x91002000, // add x0, x0, #8
    CallMalloc, // bl _malloc
    0xa8c10be1, // ldp x1, x2, [sp], #16
    0xf9000001, // str x1, [x0]
    0xf9400043, // ldr x3, [x2]
    0xeb03003f, // cmp x1, x3
    0x9a83b023, // csel x3, x1, x3, lt
    0xcb030021, // sub x1, x1, x3
    0x91002004, // add x4, x0, #8
    0x91002042, // add x2, x2, #8
    0xb40000a3, // copy: cbz x3, zero
    0xf8408445, // ldr x5, [x2], #8
    0xf8008485, // str x5, [x4], #8
    0xd1000463, // sub x3, x3, #1
    0x17fffffc, // b copy
    0xb4000081, // zero: cbz x1, done
    0xf800849f, // str xzr, [x4], #8
    0xd1000421, // sub x1, x1, #1
    0x17fffffd  // b zero
};

// Store the value at a stack entry in a target, or combine both. The type of the value is
// in c.type. The indices are below 'above' other entries.
GPU_NOINLINE uint store_target(LOCAL Builder &c, LOCAL Target &d, uint op, uint value, uint above) {
    uint from = c.type;
    uint err = walk_target(c, d, d.end, true, above, op != '=');
    if (err) return err;
    uint type = d.type, scalar = underlying_integer(type);
    if (d.record) {
        if (op != '=') return 18;
        emit(c, Push);
        emit(c, 0xf94003e0 | ((value+1) << 11)); // ldr x0, [sp, #value+16]
        copy_record(c, type);
        emit(c, 0xaa0003e1); // mov x1, x0
        emit(c, Pop);
        uint count = record_words(c, type);
        if (!count) return c.error;
        load_u32(c, count, 2);
        emit(c, 0xd1000442); // copy: sub x2, x2, #1
        emit(c, 0xf8627823); // ldr x3, [x1, x2, lsl #3]
        emit(c, 0xf8227803); // str x3, [x0, x2, lsl #3]
        emit(c, 0xb5ffffa2); // cbnz x2, copy
        return c.error;
    }
    if (d.length) {
        offset_address(c, 0, d.offset*8);
        emit(c, Push);
        emit(c, 0xf9400002); // ldr x2, [x0]
        value = (value+1) << 11;
        if (op == '=') emit(c, 0xf94003e0 | value);
        else {
            emit(c, Push | 2);
            emit(c, 0xf9400040); // ldr x0, [x2]
            emit(c, 0xf9400be1 + value); // ldr x1, [sp, #value+16]
            err = combine(c, Int, op);
            if (err) return err;
            emit(c, Pop | 2);
        }
        c.reloc_count++;
        emit_elements(c, ResizeArray, sizeof(ResizeArray) / sizeof(uint), element_shift(type));
        emit(c, Pop | 1);
        emit(c, 0xf9000020); // str x0, [x1]
        return c.error;
    }
    if (op == '=') emit(c, 0xf94003e1 | (value << 11)); // ldr x1, [sp, #value]
    else {
        offset_address(c, 0, d.offset*8);
        d.offset = 0;
        emit(c, Push);
        value = (value+1) << 11;
        c.type = from;
        if (op == Append) {
            emit(c, 0xf9400002); // ldr x2, [x0]
            emit(c, 0xf94003e0 | value);
            append_array(c, type);
        } else {
            emit(c, d.native ? scalar_load(scalar) : 0xf9400000);
            emit(c, 0xf94003e1 | value);
            err = combine(c, type, op);
            if (err) return err;
        }
        emit(c, 0xaa0003e1); // mov x1, x0
        emit(c, Pop);
    }
    if (op == '=' && !d.native && box_words(c, type)) {
        offset_address(c, 0, d.offset*8);
        emit(c, 0xaa0003e4); // mov x4, x0
        emit(c, 0xaa0103e0); // mov x0, x1
        store_box(c, type);
    } else if (!d.native) emit(c, 0xf9000001 | (d.offset << 10)); // str x1, [x0, #offset]
    else if (fixed_length(type)) union_store(c, type);
    else scalar_store(c, scalar, 0);
    return c.error;
}

// Store the value in x0. The indices are on the stack unless the value comes first.
GPU_NOINLINE uint finish_target(LOCAL Builder &c, LOCAL Target &d, bool early) {
    emit(c, Push);
    if (early) {
        uint err = target_indices(c, d);
        if (err) return err;
    }
    uint err = store_target(c, d, c.b.tokens[d.end].kind, early ? d.indices : 0, early ? 0 : 1);
    emit(c, 0x910003ff | ((d.indices+1) << 14)); // add sp, sp, #entries
    return err ? err : c.error;
}

// Store the value in x0 in a local, or combine both.
GPU_NOINLINE uint finish_local(LOCAL Builder &c, uint slot, uint op) {
    uint type = c.types[slot], err = convert_value(c, type, op);
    if (!err && op == Append) {
        load_local(c, slot, 2);
        append_array(c, type);
    } else if (!err && op != '=') {
        emit(c, 0xaa0003e1); // mov x1, x0
        load_local(c, slot, 0);
        err = combine(c, type, op);
    }
    if (err) return err;
    store_local(c, slot, true);
    return c.error;
}

// Assign to a local with any operator. The cursor is at the operator.
GPU_NOINLINE uint assign_local(LOCAL Builder &c, uint slot) {
    uint op = c.b.tokens[c.i++].kind;
    if (!c.writable[slot]) return 13;
    uint err = assigned_value(c, c.types[slot], op);
    return err ? err : finish_local(c, slot, op);
}

// Assign to a field, an element or a dereferenced pointer with any operator.
GPU_NOINLINE uint assign_target(LOCAL Builder &c, uint first, uint end) {
    Target d = make_target(c.b, first, end);
    bool early = value_first(c, d);
    uint err = walk_target(c, d, end);
    if (err) return err;
    uint type = d.type;
    if (!early) {
        err = target_indices(c, d);
        if (err) return err;
    }
    c.i = end+1;
    err = assigned_value(c, type, c.b.tokens[end].kind);
    return err ? err : finish_target(c, d, early);
}

// map_clone_sharing_keys(&x, &y) is x = y.clone() for maps of one type. The variable or field x gets
// a map of its own, so other structs that hold its old map keep that.
GPU_NOINLINE uint clone_map_statement(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    uint first = c.i+3, end = target_end(c.b, first);
    if (!c.unsafe_depth) return 21;
    if (t[c.i+2].kind != '&' || t[first].kind != Name || t[end].kind != ',') return 10;
    int slot = end == first+1 ? lookup(c, first) : -1;
    Target d = make_target(c.b, first, end);
    uint err = slot < 0 ? walk_target(c, d, end) : 0;
    if (err) return err;
    uint type = slot < 0 ? d.type : c.types[slot];
    if (!map_type(type) || (slot < 0 && d.indices)) return 18;
    if (slot >= 0 && !c.writable[slot]) return 13;
    c.i = end+1;
    err = expression(c, false);
    if (err) return err;
    if (!map_pointer(c.type) || map_pointee(c.type) != type || t[c.i].kind != ')') return 10;
    c.i++;
    emit(c, Push);
    clone_map(c);
    pop_value(c, 0);
    c.type = type;
    if (slot >= 0) return finish_local(c, slot, '=');
    emit(c, Push);
    err = store_target(c, d, '=', 0, 1);
    emit(c, 0x910043ff); // add sp, sp, #16
    return err ? err : c.error;
}

// Assign to a field of a native record in a local variable, which owns its storage.
GPU_NOINLINE uint field_assignment(LOCAL Builder &c, uint slot) {
    uint record = c.types[slot], offset = 0;
    bool stack = record == Timespec;
    if (stack) record = CTimespec;
    uint type = field_type(c.b, record, c.i+2, offset, true);
    uint code = native_field(c.b, record, c.i+2, offset);
    if (!type || !c.writable[slot]) return 13;
    c.i += 3;
    uint op = c.b.tokens[c.i++].kind;
    if (op != '=' && (record != CTimespec || (op != Inc && op != Dec && op != AddAssign && op != SubAssign)))
        return 13;
    if (op == Inc || op == Dec) emit(c, 0x52800020);
    else {
        uint err = value_expression(c, type);
        if (err) return err;
        if (!assignable(c.b, type, c.type)) return 18;
    }
    // Native values were copied when read. Write their private storage directly.
    emit(c, 0xaa0003e1); // mov x1, x0
    if (stack) local_address(c, slot);
    else load_local(c, slot, 0);
    if (op != '=') {
        emit(c, 0xf9400002 | ((offset/8) << 10)); // ldr x2, [x0, #offset]
        emit(c, op == Inc || op == AddAssign ? 0x8b010041 : 0xcb010041);
    }
    native_store(c, code, offset);
    return c.error;
}

// A body worker tracks up to 32 nested blocks. The local count never exceeds
// 64, and a loop and an else branch cannot occupy the same stack entry.
enum BlockKind : uchar { RegularBlock, LoopBlock, ElseBlock, DeferBlock, OrBlock };
enum : uint { EndlessLoop = 0xb400001d, MatchBlock = ~0u }; // cbz x29, end
// What the arms of a block leave: nothing, a value for named destinations of an 'or' block, a value
// in x0 for the statement that stopped at the block, or results that return from the function.
enum ArmKind : uchar { NoValue, NamedValue, ArmValue, ArmReturn };
enum { Finished = 1, Returned = 2, FallsThrough = 4 }; // the last one is for earlier arms of the chain
// In breaks of a block without a header. An unsafe block has none.
struct Block {
    uint start, patch;
    uchar locals;
    BlockKind kind;
    ArmKind binding;
    uchar finished;
    uint breaks;
};
static_assert(sizeof(Block) == 16 && sizeof(MatchState) == 48, "body worker stack layout");

// Attach the exits from a statement's 'or' blocks to the innermost loop.
GPU_NOINLINE void attach_exits(LOCAL Builder &c, LOCAL Block *blocks, uint depth) {
    if (c.error) return;
    while (depth && blocks[depth-1].kind != LoopBlock) depth--;
    if (!depth) { c.error = 7; return; }
    LOCAL Block &loop = blocks[depth-1];
    while (c.continues) {
        uint site = c.continues;
        c.continues = c.b.code[site];
        c.b.code[site] = Branch | ((loop.start - site) & 0x3ffffff);
    }
    while (c.breaks) {
        uint site = c.breaks;
        c.breaks = c.b.code[site];
        c.b.code[site] = loop.breaks;
        loop.breaks = site;
    }
}

// Load the array of a 'for mut' loop from a mutable local or from a chain of its
// mutable fields into x0. The body can replace the array, so each iteration loads it.
GPU_NOINLINE uint mutable_source(LOCAL Builder &c, uint i, uint end) {
    GLOBAL Token *t = c.b.tokens;
    int slot = t[i].kind == Name ? lookup(c, i) : -1;
    if (slot < 0 || !c.writable[slot]) return 13;
    uint type = c.types[slot];
    load_local(c, uint(slot), 0);
    while (++i < end) {
        uint offset = 0;
        if (t[i].kind != '.' || t[i+1].kind != Name || native_record(type)) return 13;
        type = field_type(c.b, type, ++i, offset, true);
        if (!type || offset >= MaxFields) return 13;
        emit(c, 0xf9400000 | (offset << 10)); // ldr x0, [x0, #field]
    }
    return array_type(type) ? c.error : 18;
}

// Save the bound or sequence once, except for the array of a 'for mut' loop.
// Both the back edge and continue target the increment, while the first
// iteration jumps straight to the test.
GPU_NOINLINE uint iteration(LOCAL Builder &c, LOCAL Block &block) {
    GLOBAL Token *t = c.b.tokens;
    bool writable = word(c.b, c.i, "mut");
    if (writable) c.i++;
    if (t[c.i].kind != Name) return 7;
    uint first = c.i++, second = 0;
    if (!writable && t[c.i].kind == ',') {
        c.i++;
        writable = word(c.b, c.i, "mut");
        if (writable) c.i++;
        if (t[c.i].kind != Name) return 7;
        second = c.i++;
    }
    if (!word(c.b, c.i, "in")) return 7;
    uint hidden = c.i++;
    uint err = expression(c, false);
    if (err) return err;
    uint type = map_pointer(c.type) ? map_pointee(c.type) : c.type, base = c.locals;
    uint source_end = c.i;
    if (writable && !array_type(type)) {
        Target d = make_target(c.b, hidden+1, source_end);
        if (!map_type(type) || target_end(c.b, hidden+1) != source_end || walk_target(c, d, source_end)) return 13;
    }
    // A blank variable has a name that lookup() does not find.
    if (word(c.b, first, "_")) first = hidden;
    if (second && word(c.b, second, "_")) second = hidden;
    bool range = sequence_index(type);
    if (base + (range ? 2 : 3) > c.slots) return 11;
    if ((first != hidden && (lookup(c, first) >= 0 || (second && same(c.b, first, second)))) ||
        (second && second != hidden && lookup(c, second) >= 0)) return 13;
    if (map_type(type)) {
        if (!second || t[c.i].kind != '{') return 7;
        c.i++;
        c.names[base] = first;
        c.types[base] = map_key(c.b, type);
        c.names[base+1] = second;
        c.types[base+1] = map_value(c.b, type);
        c.names[base+2] = hidden;
        c.types[base+2] = Opaque;
        c.writable[base] = c.writable[base+2] = false;
        c.writable[base+1] = writable ? MapValueSlot : 0;
        c.locals += 3;
        emit(c, 0xf9400000); // head
        emit(c, Branch | 2);
        block.start = c.pc;
        load_local(c, base+2, 0);
        block.patch = c.pc;
        emit(c, 0xb4000000); // cbz x0, end
        // Save the successor before executing the body, including continue.
        for (uint j = 0; j < 3; j++) {
            if (writable && j == 1) emit(c, 0x91002001); // add x1, x0, #8
            else emit(c, 0xf9400001 | (j << 10));
            emit(c, Store | ((base+j) << 10) | 1);
        }
        if (!writable && box_words(c, c.types[base+1])) {
            load_local(c, base+1, 0);
            read_box(c, c.types[base+1]);
            store_local(c, base+1);
        }
        return c.error;
    }
    if (range) {
        if (second || t[c.i].kind != '.' || t[c.i+1].kind != '.') return 7;
        store_local(c, base);
        c.i += 2;
        err = expression(c, false);
        if (err) return err;
        if (!sequence_index(c.type)) return 18;
    } else if (type != Str && !array_type(type)) return 18;
    if (t[c.i].kind != '{') return 7;
    c.i++;
    store_local(c, base+1);
    if (!range) {
        emit(c, 0x52800000);
        store_local(c, base);
    }
    c.names[base] = range || second ? first : hidden;
    c.types[base] = range ? type : uint(Int);
    c.names[base+1] = hidden;
    c.types[base+1] = range ? Int : type;
    c.writable[base] = c.writable[base+1] = false;
    c.locals += 2;
    uint skip = c.pc;
    emit(c, Branch);
    block.start = c.pc;
    load_local(c, base, 0);
    emit(c, 0x91000400);
    if (range) store_width(c, type);
    store_local(c, base);
    if (!c.error) c.b.code[skip] |= c.pc - skip;
    load_local(c, base, 1);
    if (writable) {
        err = mutable_source(c, hidden+1, source_end);
        if (err) return err;
    } else load_local(c, base+1, 0);
    if (type == Str) {
        string_size(c, 0, 2);
        emit(c, 0xeb02003f); // cmp x1, x2
        block.patch = c.pc;
        emit(c, 0x5400000a); // b.ge end
        emit(c, 0x38616800); // ldrb w0, [x0, x1]
    } else {
        if (!range) emit(c, 0xf9400002); // length
        emit(c, range ? 0xeb00003f : 0xeb02003f); // cmp x1, bound
        block.patch = c.pc;
        emit(c, 0x5400000a); // b.ge end
        if (!range) {
            emit(c, 0x8b010000 | (element_shift(type) << 10)); // add x0, x0, x1, lsl #shift
            if (writable) emit(c, 0x91002000); // add x0, x0, #8
            else load_element(c, type, 8);
            if (!writable) read_box(c, element_type(type));
        }
    }
    if (!range) {
        c.names[c.locals] = second ? second : first;
        c.types[c.locals] = type == Str ? U8 : element_type(type);
        store_local(c, base+2);
        c.writable[c.locals++] = writable ? MapValueSlot : 0;
    }
    return c.error;
}

// Optional errors use a null pointer for none. Fallible calls instead return
// a separate status in x8, so a successful zero value still enters the arm.
// Count the names of 'if a, mut b := f() {' and move to its value. Zero means a plain condition.
GPU_NOINLINE uint guard_names(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    uint i = c.i, count = 0;
    for (;; i += 2) {
        if (word(c.b, i, "mut")) i++;
        if (t[i].kind != Name) return 0;
        count++;
        if (t[i+1].kind != ',') break;
    }
    if (t[i+1].kind != Declare) return 0;
    if (count > 8 || c.locals + count > c.slots) c.error = 11;
    for (uint j = c.i; j <= i && !c.error; j++) {
        if (t[j].kind != Name || word(c.b, j, "mut") || word(c.b, j, "_")) continue;
        if (lookup(c, j) >= 0) c.error = 13;
        for (uint n = c.i; n < j; n++)
            if (same(c.b, n, j)) c.error = 13;
    }
    c.i = i+2;
    return count;
}

// The first result is in x0 and the slots after the locals hold the others. Name them all.
GPU_NOINLINE void bind_guard(LOCAL Builder &c, uint name, uint count) {
    for (uint j = 0; j < count; j++) {
        bool writable = word(c.b, name, "mut");
        if (writable) name++;
        // The token after a blank name cannot be looked up as a local.
        c.names[c.locals] = name + uint(word(c.b, name, "_"));
        c.writable[c.locals] = writable;
        if (!j) emit(c, Store | (c.locals << 10));
        c.locals++;
        name += 2;
    }
}

GPU_NOINLINE uint branch_condition(LOCAL Builder &c, LOCAL Block &block) {
    GLOBAL Token *t = c.b.tokens;
    uint name = c.i;
    uint bind = block.kind != LoopBlock ? guard_names(c) : 0;
    if (c.error) return c.error;
    if (bind) c.guard = 1;
    uint declare = c.i-1;
    uint err = expression(c, !bind, false, bind ? bind : 1);
    if (err) return err;
    if (t[c.i].kind != '{') return 7;
    if (bind) {
        if (c.guard == 1 && !optional_payload(c.b.functions, c.type)) return 18;
        c.types[c.locals] = c.guard == 1 ? optional_payload(c.b.functions, c.type) : c.type;
        if (c.guard == 1 && boxed_optional(c.type)) {
            unwrap_optional(c);
            c.guard = '['; // like a map lookup, presence is in x1
        }
        bind_guard(c, name, bind);
        // A non-loop block has no back edge. Save the := token for an else error slot.
        if (c.guard == '!') block.start = declare;
    }
    block.patch = c.pc;
    emit(c, !bind ? 0x34000000 : c.guard == 1 ? 0xb4000000 :
            c.guard == '[' ? 0xb4000001 : 0xb5000008);
    c.guard = 0;
    if (bind && box_words(c, c.types[c.locals-1])) {
        load_local(c, c.locals-1, 0);
        read_box(c, c.types[c.locals-1]);
        store_local(c, c.locals-1);
    }
    return c.error;
}

// Place a Darwin timespec directly in two adjacent eight-byte frame slots.
// This also gives nanosleep independent request and remainder buffers.
GPU_NOINLINE uint timespec_local(LOCAL Builder &c, uint name, bool writable, int slot) {
    GLOBAL Token *t = c.b.tokens;
    bool declare = t[c.i].kind == Declare;
    if (declare) {
        if (slot >= 0) return 13;
        if (c.locals + 2 > c.slots) return 11;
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

// Tell an assignment or a call whose result is unused from the value of an arm. In a
// discarded block, this includes a call at the end.
GPU_NOINLINE bool arm_statement(Input b, uint start, bool discarded) {
    GLOBAL Token *t = b.tokens;
    if (t[start].kind == '*' || t[start].kind == '(') return target_operator(b, start) != 0;
    if (t[start].kind != Name) return false;
    if (word(b, start, "mut")) return true;
    bool call = false;
    uint i = start+1;
    for (;;) {
        uint k = t[i].kind;
        if (k == '.' && t[i+1].kind == Name) { i += 2; call = false; }
        else if (k == '(' || (k == '[' && !starts_line(b, i))) { i = skip_group(b, i); call = k == '('; }
        else break;
    }
    if (t[i].kind == Append) return false; // a shift, or field_append()
    if (t[i].kind == ',') {
        // Targets before ':=' or '=', or the values for several destinations.
        i = assign_token(b, start);
        return t[i].kind == Declare || t[i].kind == '=';
    }
    if (assignment(t[i].kind)) return true;
    if (!call) return false;
    if (t[i].kind == '!' || t[i].kind == '?') i++;
    else if (word(b, i, "or") && t[i+1].kind == '{') i = skip_group(b, i+1);
    return (discarded || t[i].kind != '}') && statement_end(b, i);
}

// Tell 'items << value' at the start of an arm from a shift.
GPU_NOINLINE bool field_append(LOCAL Builder &c) {
    uint end = target_end(c.b, c.i);
    if (!end || c.b.tokens[end].kind != Append) return false;
    int slot = end == c.i+1 ? lookup(c, c.i) : -1;
    if (slot >= 0) return array_type(c.types[slot]) || array_pointer(c.types[slot]);
    Target d = make_target(c.b, c.i, end);
    return !walk_target(c, d, end) && (array_type(d.type) || array_pointer(d.type));
}

// Count the targets on the left of a declaration or an assignment.
GPU uint target_count(Input b, uint name) {
    uint count = 1;
    for (uint i = target_end(b, name); b.tokens[i].kind == ','; count++) {
        i += word(b, i+1, "mut") ? 2 : 1;
        i = target_end(b, i);
    }
    return count;
}

GPU_NOINLINE uint arm_value(LOCAL Builder &c, LOCAL Block &arm) {
    GLOBAL Token *t = c.b.tokens;
    if (arm.finished) return 7;
    bool fallback = arm.kind == OrBlock;
    if (arm_statement(c.b, c.i, !arm.binding) || field_append(c)) return 0;
    uint count = fallback && arm.binding ? target_count(c.b, arm.breaks) : 1;
    for (uint j = 0; j < count; j++) {
        if (j) {
            if (t[c.i++].kind != ',') return 18;
            emit(c, Push);
        }
        uint slot = arm.locals-count+j;
        uint type = arm.binding ? c.types[slot] : arm.breaks;
        c.or_site = count > 1 && !j;
        uint err = expression(c, false, false, j ? 1 : count, fallback ? type : uint(Void), !fallback);
        if (err) return err;
        if (c.or_site > 1 || (count > 1 && !j && !c.diverged && t[c.i].kind == '}')) {
            // The results of a call.
            for (; j < count; j++) {
                if (c.types[slot+j] != (j ? c.types[c.locals+j] : c.type)) return 18;
                if (j && c.or_site < 2) emit(c, Load | ((c.locals+j) << 10) | j);
            }
            arm.finished = Finished;
            return c.error;
        }
        c.or_site = 0;
        if (!j && c.diverged) {
            c.diverged = false;
            break;
        }
        if (type && type != c.type) convert_number(c, type, false);
        if (!c.type || c.type == NoneValue || (type && type != c.type)) return 18;
        if (arm.binding) c.types[slot] = c.type;
    }
    if (t[c.i].kind != '}') return 7;
    if (count > 1 && c.type) {
        emit(c, 0xaa0003e0 | (count-1)); // mov xN, x0
        while (--count) emit(c, Pop | (count-1));
    }
    arm.finished = Finished;
    return 0;
}

// Store the values on the stack in several targets from left to right.
GPU_NOINLINE uint store_values(LOCAL Builder &c, LOCAL uint *names, LOCAL uint *types, uint count) {
    uint next = c.i;
    for (uint j = 0; j < count; j++) {
        uint value = count-1-j;
        if (word(c.b, names[j], "_")) continue;
        Target d = make_target(c.b, names[j], target_end(c.b, names[j]));
        if (d.end == names[j]+1) {
            emit(c, 0xf94003e0 | (value << 11)); // ldr x0, [sp, #value]
            store_local(c, uint(lookup(c, names[j])), true);
            continue;
        }
        uint err = target_indices(c, d);
        if (err) return err;
        c.type = types[j];
        err = store_target(c, d, '=', value + d.indices, 0);
        if (err) return err;
        if (d.indices) emit(c, 0x910003ff | (d.indices << 14)); // add sp, sp, #indices
    }
    emit(c, 0x910003ff | (count << 14)); // add sp, sp, #values
    c.i = next;
    return c.error;
}

// Declare or assign several locals from a call with multiple results or a
// list of values. Keep the listed values on the stack until all of them have
// been evaluated, so 'a, b = b, a' swaps and a later value sees the old locals.
// A call can leave its 'or' block to statements(). Once that is closed, called finds the
// results in registers and their types in the slots after the locals.
GPU_NOINLINE uint multiple_values(LOCAL Builder &c, uint name, bool writable, bool called = false) {
    GLOBAL Token *t = c.b.tokens;
    uint names[8], types[8], count = 0, muts = 0, places = 0;
    for (;;) {
        names[count] = name;
        c.i = target_end(c.b, name);
        if (c.i != name+1) places |= 1u << count;
        muts |= uint(writable) << count++;
        if (t[c.i].kind != ',') break;
        if (count == 8) return 11;
        c.i++;
        writable = word(c.b, c.i, "mut");
        if (writable) c.i++;
        if (!target_end(c.b, c.i)) return 13;
        name = c.i;
    }
    bool declare = t[c.i].kind == Declare;
    if (declare ? places != 0 : t[c.i].kind != '=' || muts) return 13;
    if (c.locals + count > c.slots) return 11;
    for (uint j = 0; j < count; j++) {
        types[j] = Void;
        if (word(c.b, names[j], "_")) continue;
        if (places & (1u << j)) {
            Target d = make_target(c.b, names[j], target_end(c.b, names[j]));
            uint err = walk_target(c, d, d.end);
            if (err) return err;
            types[j] = d.type;
            continue;
        }
        int slot = lookup(c, names[j]);
        if (declare ? slot >= 0 : slot < 0 || !c.writable[slot]) return 13;
        for (uint n = 0; n < j; n++)
            if (same(c.b, names[n], names[j])) return 13;
        if (!declare) {
            types[j] = c.types[slot];
            if (types[j] == Timespec) return 18; // occupies two slots
        }
    }
    c.i++;
    uint end = called ? 0 : block_end(c.b, c.i);
    if (end && (statement_end(c.b, end) || t[end].kind == '}')) {
        uint err = finished_value(c, SeveralValues + count);
        if (err) return err;
        called = true;
        c.types[c.locals] = c.type;
    }
    bool list = true;
    for (uint j = 0; list && j < count; j++) {
        if (j && t[c.i++].kind != ',') return 18;
        bool first = called || (!j && !word(c.b, c.i, "if") && !word(c.b, c.i, "match"));
        uint err = 0;
        if (called) {
            c.type = c.types[c.locals];
            for (uint n = 1; n < count; n++) emit(c, Store | ((c.locals+n) << 10) | n);
        } else if (first) {
            c.or_site = 1;
            err = expression(c, false, false, count, types[j]);
            if (c.or_site > 1) return err;
            c.or_site = 0;
        } else err = value_expression(c, types[j]);
        if (err) return err;
        // After a call, x0 holds the first result and the free slots the rest.
        list = !called && (!first || t[c.i].kind == ',');
        if (list) fill_record(c, types[j], false);
        for (uint n = j; n < (list ? j+1 : count); n++) {
            uint type = n == j ? c.type : c.types[c.locals+n];
            if (!type || type == NoneValue || type == Timespec) return 18;
            // Results arrive unconverted, so they cannot fill an optional local.
            if (types[n] && types[n] != type && (!assignable(c.b, types[n], type) ||
                (!list && optional_payload(c.b.functions, types[n])))) return 18;
            if (!types[n]) types[n] = type;
        }
        if (list) emit(c, Push);
    }
    if (list && t[c.i].kind == ',') return 18;
    if (places) {
        if (!list) for (uint j = 0; j < count; j++) {
            if (j) emit(c, Load | ((c.locals+j) << 10));
            emit(c, Push);
        }
        return store_values(c, names, types, count);
    }
    for (uint j = count; j--;) {
        uint n = list ? j : count-1-j; // save the call's first result before reusing x0
        if (list) pop_value(c, 0);
        else if (n) emit(c, Load | ((c.locals+n) << 10));
        if (declare) emit(c, Store | ((c.locals+n) << 10));
        else if (!word(c.b, names[n], "_")) store_local(c, uint(lookup(c, names[n])), true);
    }
    if (!declare) return c.error;
    for (uint j = 0; j < count; j++) {
        // The token after a blank name cannot be looked up as a local.
        c.names[c.locals] = names[j] + uint(word(c.b, names[j], "_"));
        c.types[c.locals] = types[j];
        c.writable[c.locals++] = (muts >> j) & 1;
    }
    return c.error;
}

// Build an array from x2 with x4 elements removed at index x1 and the elements of array x3
// inserted there. Other holders of the original array keep their contents.
LITERAL uint SpliceArray[] = {
    0xf9400045, // ldr x5, [x2]
    0xeb0400a6, // subs x6, x5, x4
    0x54000063, // b.lo Ltrap
    0xeb06003f, // cmp x1, x6
    0x54000049, // b.ls Lvalid
    0xd4200020, // Ltrap: brk #1
    0xa9be0be1, // Lvalid: stp x1, x2, [sp, #-32]!
    0xa90113e3, // stp x3, x4, [sp, #16]
    0xf9400060, // ldr x0, [x3]
    0x8b060000, // add x0, x0, x6
    0xd37df000, // lsl x0, x0, #3
    0x91002000, // add x0, x0, #8
    CallMalloc, // bl _malloc
    0xa94113e3, // ldp x3, x4, [sp, #16]
    0xa8c20be1, // ldp x1, x2, [sp], #32
    0x91002007, // add x7, x0, #8
    0xf9400065, // ldr x5, [x3]
    0xf9400046, // ldr x6, [x2]
    0xcb0400c6, // sub x6, x6, x4
    0x8b0600a9, // add x9, x5, x6
    0xf9000009, // str x9, [x0]
    0xcb0100c6, // sub x6, x6, x1
    0x91002042, // add x2, x2, #8
    0x91002063, // add x3, x3, #8
    0xb40000a1, // Lhead: cbz x1, Linsert
    0xf8408449, // ldr x9, [x2], #8
    0xf80084e9, // str x9, [x7], #8
    0xd1000421, // sub x1, x1, #1
    0x17fffffc, // b Lhead
    0xb40000a5, // Linsert: cbz x5, Lskip
    0xf8408469, // ldr x9, [x3], #8
    0xf80084e9, // str x9, [x7], #8
    0xd10004a5, // sub x5, x5, #1
    0x17fffffc, // b Linsert
    0x8b040c42, // Lskip: add x2, x2, x4, lsl #3
    0xb40000a6, // Ltail: cbz x6, Ldone
    0xf8408449, // ldr x9, [x2], #8
    0xf80084e9, // str x9, [x7], #8
    0xd10004c6, // sub x6, x6, #1
    0x17fffffc, // b Ltail
};

// Replace the array on the expression stack with a reversed copy.
LITERAL uint ReverseArray[] = {
    0xf94003e0, // ldr x0, [sp]
    0xf9400000, // ldr x0, [x0]
    0xd37df000, // lsl x0, x0, #3
    0x91002000, // add x0, x0, #8
    CallMalloc, // bl _malloc
    0xf94003e1, // ldr x1, [sp]
    0xf9400022, // ldr x2, [x1]
    0xf90003e0, // str x0, [sp]
    0xf9000002, // str x2, [x0]
    0x91002000, // add x0, x0, #8
    0x8b020c21, // add x1, x1, x2, lsl #3
    0x91002021, // add x1, x1, #8
    0xb40000a2, // Lloop: cbz x2, Ldone
    0xf85f8c23, // ldr x3, [x1, #-8]!
    0xf8008403, // str x3, [x0], #8
    0xd1000442, // sub x2, x2, #1
    0x17fffffc, // b Lloop
};

GPU_NOINLINE void reverse_array(LOCAL Builder &c) {
    c.reloc_count++;
    emit_elements(c, ReverseArray, sizeof(ReverseArray) / sizeof(uint), element_shift(c.type));
}

// Replace the array in the slot at x0. An added value is in x3 and the index in x1. If it
// is sized, x4 has the number of elements to remove. Parse
// nothing here, because expression() also gets here through pop_receiver().
GPU_NOINLINE void store_edit(LOCAL Builder &c, uint type, bool add, bool remove, bool many, bool sized) {
    emit(c, Push);
    emit(c, 0xf9400002); // ldr x2, [x0]
    if (!add && !remove && !sized) { // the last element
        emit(c, 0xf9400041); // ldr x1, [x2]
        emit(c, 0xd1000421); // sub x1, x1, #1
    }
    if (!many) {
        emit(c, 0xd2800000 | (uint(add) << 5)); // mov x0, #length
        emit(c, 0xa9bf0fe0); // stp x0, x3, [sp, #-16]!
        emit(c, 0x910003e3); // mov x3, sp
    }
    if (!sized) emit(c, 0xd2800004 | (uint(!add) << 5)); // mov x4, #removed
    c.reloc_count++;
    emit_elements(c, SpliceArray, sizeof(SpliceArray) / sizeof(uint), element_shift(type));
    if (!many) emit(c, 0x910043ff); // add sp, sp, #16
    emit(c, Pop | 1);
    emit(c, 0xf9000020); // str x0, [x1]
}

// Methods that only take numbers and change the length of an array.
enum { TrimEnd = 1, DropFirst, DeleteMany, GrowLength, GrowCapacity, PushMany };
GPU_NOINLINE uint resize_method(Input b, uint name) {
    if (word(b, name, "trim")) return TrimEnd;
    if (word(b, name, "drop")) return DropFirst;
    if (word(b, name, "delete_many")) return DeleteMany;
    if (word(b, name, "grow_len")) return GrowLength;
    if (word(b, name, "push_many")) return PushMany;
    return word(b, name, "grow_cap") ? GrowCapacity : 0;
}

// Change the array in the slot at x0. The argument is at the top of the expression stack,
// and the first one of delete_many() is above it.
GPU_NOINLINE void resize_array(LOCAL Builder &c, uint type, uint method) {
    if (method == GrowCapacity) return; // appending allocates
    emit(c, 0xf94003e1); // ldr x1, [sp]
    emit(c, 0xf9400002); // ldr x2, [x0]
    emit(c, 0xf9400043); // ldr x3, [x2]
    if (method == TrimEnd) {
        emit(c, 0xeb010064); // subs x4, x3, x1
        emit(c, 0x9a9fc084); // csel x4, x4, xzr, gt
        emit(c, 0xcb040061); // sub x1, x3, x4
    } else if (method == DropFirst) {
        emit(c, 0xeb03003f); // cmp x1, x3
        emit(c, 0x9a83b024); // csel x4, x1, x3, lt
        emit(c, 0xf100009f); // cmp x4, #0
        emit(c, 0x9a9fc084); // csel x4, x4, xzr, gt
        emit(c, 0xd2800001); // mov x1, #0
    } else if (method == DeleteMany) {
        emit(c, 0xaa0103e4); // mov x4, x1
        emit(c, 0xf9400be1); // ldr x1, [sp, #16]
    }
    else { // the new elements are in the argument
        emit(c, 0xaa0303e5); // mov x5, x3
        emit(c, 0xaa0103e3); // mov x3, x1
        emit(c, 0xaa0503e1); // mov x1, x5
        emit(c, 0xd2800004); // mov x4, #0
    }
    store_edit(c, type, false, false, method == GrowLength || method == PushMany, true);
}

// Find a call of one of the methods that V builds into arrays or maps, and that change
// them. The receiver ends at the '.' before the name.
GPU_NOINLINE uint edit_receiver(Input b, uint i) {
    uint end = b.tokens[i].kind == Name ? target_end(b, i) : 0;
    if (!end || b.tokens[end].kind != '.' || b.tokens[end+1].kind != Name) return 0;
    uint name = end+1;
    return word(b, name, "delete") || word(b, name, "clear") || word(b, name, "insert") ||
           word(b, name, "prepend") || word(b, name, "pop") || word(b, name, "delete_last") ||
           word(b, name, "pop_left") || word(b, name, "set") || word(b, name, "toggle") || resize_method(b, name) ||
           word(b, name, "set_all") || word(b, name, "clear_all") ? end : 0;
}

// Change the flags of an enum with one of the methods that V adds to it.
GPU_NOINLINE uint flag_statement(LOCAL Builder &c, LOCAL Target &d, uint name) {
    uint type = d.type;
    bool every = word(c.b, name, "set_all"), none = word(c.b, name, "clear_all");
    bool set = word(c.b, name, "set"), toggle = word(c.b, name, "toggle");
    if (!every && !none && !set && !toggle && !word(c.b, name, "clear")) return 0;
    uint method = function_slot(c.b, name, MethodScope + (type - EnumBase), false);
    if (method == table_size(c.b) || c.b.object[method]) return 0;
    uint err = walk_target(c, d, d.end);
    if (!err) err = target_indices(c, d);
    if (err) return err;
    c.i = name+2;
    Function decl = c.b.functions[type - EnumBase];
    if (every || none) load_u32(c, every ? 0xffffffffu >> (32 - (decl.end - decl.body)) : 0);
    else {
        err = value_expression(c, type);
        if (err) return err;
        if (c.type != type) return 18;
        if (!set && !toggle) emit(c, 0x2a2003e0); // mvn w0, w0
    }
    if (c.b.tokens[c.i].kind != ')') return 10;
    c.i++;
    emit(c, Push);
    c.type = type;
    d.detached = true;
    err = store_target(c, d, every || none ? '=' : set ? OrAssign : toggle ? XorAssign : AndAssign, 0, 1);
    emit(c, 0x910003ff | ((d.indices+1) << 14)); // add sp, sp, #entries
    return err;
}

// Leave an array with the elements that push_many() adds in x0. They are another array's, or
// a number of them at an address.
GPU_NOINLINE uint pushed_elements(LOCAL Builder &c, uint type) {
    GLOBAL Token *t = c.b.tokens;
    uint i = c.i;
    if (t[i].kind == Name && t[i+1].kind == '.' && word(c.b, i+2, "data") && t[i+3].kind == ',' &&
        same(c.b, i, i+4) && t[i+5].kind == '.' && word(c.b, i+6, "len") && t[i+7].kind == ')') {
        int slot = lookup(c, i);
        if (slot < 0) return 9;
        if (c.types[slot] != type) return 10;
        load_local(c, uint(slot), 0);
        c.i += 7;
        return c.error;
    }
    if (!plain_elements(type)) return 18;
    uint err = value_expression(c, Opaque);
    if (err) return err;
    if (!scalar_pointee(c.type) && c.type != CStr && c.type != Opaque) return 10;
    emit(c, Push);
    if (t[c.i++].kind != ',') return 10;
    err = value_expression(c, Int);
    if (err) return err;
    if (!sequence_index(c.type)) return 10;
    emit(c, 0xaa0003e1); // mov x1, x0
    emit(c, Pop);
    pointer_elements(c, element_shift(type));
    return c.error;
}

// Handle mutating collection methods without adding more name and type
// checks to the statement loop. Leave ordinary methods for expression().
GPU_NOINLINE uint collection_statement(LOCAL Builder &c, uint end) {
    GLOBAL Token *t = c.b.tokens;
    Target d = make_target(c.b, c.i, end);
    uint name = end+1;
    // The type decides before immutable storage is an error.
    c.unsafe_depth++;
    uint err = walk_target(c, d, end);
    c.unsafe_depth--;
    uint type = map_pointer(d.type) ? map_pointee(d.type) : d.type;
    bool map = map_type(type);
    if (!err && flag_enum(c.b, type)) return flag_statement(c, d, name);
    if (err || (!map && (!array_type(type) || fixed_length(type)))) return 0;
    bool clear = word(c.b, name, "clear"), remove = word(c.b, name, "delete");
    bool prepend = word(c.b, name, "prepend"), add = prepend || word(c.b, name, "insert");
    bool many = false, left = word(c.b, name, "pop_left");
    if (map && !clear && !remove) return 0;
    d.relaxed = d.linked;
    err = walk_target(c, d, end);
    if (!err) err = target_indices(c, d);
    if (err) return err;
    c.i = name+2;
    uint pushed = 0, resize = map ? 0 : resize_method(c.b, name);
    if (resize == GrowLength && !c.unsafe_depth) return 21;
    if (resize == PushMany) {
        err = pushed_elements(c, type);
        if (err) return err;
        emit(c, Push);
        pushed++;
    }
    for (uint n = resize == PushMany ? 0 : resize == DeleteMany ? 2 : resize ? 1 : 0; n; n--) {
        err = expression(c, false);
        if (err) return err;
        emit(c, Push);
        err = convert_argument(c, Int);
        if (err) return err;
        if (underlying_integer(c.type) != Int) return 18;
        if (n == 2 && t[c.i++].kind != ',') return 10;
        if (resize == GrowLength) {
            pop_value(c, 0);
            err = default_array(c, type);
            if (err) return err;
            emit(c, Push);
        }
        pushed++;
    }
    if (remove || (add && !prepend)) {
        uint key = map ? map_key(c.b, type) : uint(Int);
        err = expression(c, false, false, 1, key);
        if (err) return err;
        if (!(map ? key_operand(c, key, false) : element_index(c.type))) return 18;
        if (add && t[c.i++].kind != ',') return 10;
        emit(c, Push);
        pushed++;
    }
    if (add) {
        err = value_expression(c, element_type(type));
        if (err) return err;
        many = c.type == type;
        fill_record(c, element_type(type), false);
        if (!many && !assignable(c.b, element_type(type), c.type)) return 18;
        emit(c, Push);
        pushed++;
    }
    if (t[c.i].kind != ')') return 10;
    c.i++;
    d.detached = clear || (!map && t[end-1].kind == ']');
    err = walk_target(c, d, end, true, pushed);
    if (err) return err;
    if (map) {
        emit(c, 0xf9400001 | (d.offset << 10)); // ldr x1, [x0, #offset]
        if (clear) emit(c, 0xa9007c3f); // stp xzr, xzr, [x1] (head, count)
        else {
            emit(c, 0xf94003e0); // ldr x0, [sp]
            delete_key(c, map_key(c.b, type));
        }
    } else if (clear) {
        offset_address(c, 0, d.offset*8);
        emit(c, Push);
        make_array(c, 0);
        emit(c, Pop | 1);
        emit(c, 0xf9000020); // str x0, [x1]
    } else {
        offset_address(c, 0, d.offset*8);
        if (resize) resize_array(c, type, resize);
        if (add) emit(c, 0xf94003e3); // ldr x3, [sp]
        if (prepend || left) emit(c, 0xd2800001); // mov x1, #0
        else if (add || remove) emit(c, add ? 0xf9400be1 : 0xf94003e1); // ldr x1, [sp, #16 or #0]
        if (!resize) store_edit(c, type, add, remove || left, many);
    }
    uint entries = d.indices + pushed;
    if (entries) emit(c, 0x910003ff | (entries << 14)); // add sp, sp, #entries
    return c.error;
}

// Exit if the condition is false, after printing the message. The message runs only then.
GPU_NOINLINE uint assertion(LOCAL Builder &c) {
    c.i++;
    uint err = expression(c, true);
    if (err) return err;
    uint holds = c.pc;
    emit(c, 0x35000000); // cbnz w0, holds
    if (c.b.tokens[c.i].kind == ',') {
        c.i++;
        err = value_expression(c, Str);
        if (err) return err;
        if (c.type != Str) return 18;
        err = print_value(c, true);
        if (err) return err;
    }
    emit(c, 0x52800020); // mov w0, #1
    library_call(c, CallExit);
    if (c.error || c.pc - holds >= (1u << 18)) return 11;
    c.b.code[holds] |= (c.pc - holds) << 5;
    return c.error;
}

// Only the representation of arrays in standard V has flags. Skip a statement that changes them.
GPU_NOINLINE bool array_flags(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    uint end = target_end(c.b, c.i), i = end;
    if (!end || !word(c.b, end-1, "flags") || t[end-2].kind != '.') return false;
    bool call = t[i].kind == '.' && (word(c.b, i+1, "set") || word(c.b, i+1, "clear")) && t[i+2].kind == '(';
    if (!call && t[i].kind != OrAssign) return false;
    i += call ? 3 : 1;
    for (;; i++) {
        if (t[i].kind != '.' || t[i+1].kind != Name) return false;
        i += 2;
        if (t[i].kind != '|') break;
    }
    if (call && t[i++].kind != ')') return false;
    Target d = make_target(c.b, c.i, end-2);
    if (walk_target(c, d, end-2) || !array_type(d.type) || fixed_length(d.type)) return false;
    c.i = i;
    return true;
}

// Whether the statement sends to the channel in a variable, a field, an element or a result.
GPU_NOINLINE bool send_statement(Input b, uint i) {
    if (b.tokens[i].kind != Name) return false;
    for (i++;;) {
        uint k = b.tokens[i].kind;
        if (k == Arrow) return true;
        if (k == '.' && b.tokens[i+1].kind == Name) i += 2;
        else if (k == '[' || k == '(') i = skip_group(b, i);
        else return false;
    }
}

// 'mut static x := value' names the slot of a startup value.
GPU_NOINLINE uint static_variable(LOCAL Builder &c) {
    uint name = c.i+2, id = c.function_id;
    if (!c.unsafe_depth && !(c.b.functions[id].attributes & RequiresUnsafe)) return 21;
    if (lookup(c, name) >= 0) return 13;
    while (++id < c.b.state->count && (c.b.functions[id].kind != StartupDecl || c.b.functions[id].name != name)) {}
    if (id == c.b.state->count) return 7;
    Function f = c.b.functions[id];
    if (c.locals == c.slots) return 11;
    emit(c, 0x91400380 | ((uint(f.second) >> 8) << 10)); // add x0, x28, #slot & ~4095
    emit(c, 0x91000000 | ((uint(f.second) & 255) << 14)); // add x0, x0, #slot & 4095
    emit(c, Store | (c.locals << 10));
    c.names[c.locals] = name;
    c.types[c.locals] = f.result;
    c.writable[c.locals++] = CellSlot;
    c.i = f.end;
    return c.error;
}

// *(pointer + n) = value
GPU_NOINLINE uint store_pointee(LOCAL Builder &c) {
    if (!c.unsafe_depth) return 21;
    c.i++;
    uint err = expression(c, false);
    if (err) return err;
    uint type = scalar_pointee(c.type);
    if (!type || c.b.tokens[c.i].kind != '=') return 18;
    emit(c, Push);
    c.i++;
    err = value_expression(c, type);
    if (err) return err;
    if (!assignable(c.b, type, c.type)) return 18;
    emit(c, Pop | 1);
    scalar_store(c, underlying_integer(type), 1);
    return c.error;
}

// Whether the body takes the address of a variable. A binary '&' also counts.
GPU_NOINLINE bool address_taken(LOCAL Builder &c, uint name) {
    Function f = c.b.functions[c.function_id];
    for (uint i = name; i < f.end; i++)
        if (c.b.tokens[i].kind == '&' && c.b.tokens[i+1].kind == Name && same(c.b, i+1, name)) return true;
    return false;
}

// (&array(&x)).free() and (&map(&x)).free() release the storage of a variable but not its elements.
// No memory is reused, so there is nothing to do.
GPU_NOINLINE bool release_storage(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    uint i = c.i, name = i+5;
    bool list = word(c.b, i+2, "array");
    if (t[i].kind != '(' || t[i+1].kind != '&' || (!list && !word(c.b, i+2, "map")) || t[i+3].kind != '(' ||
        t[i+4].kind != '&' || t[name].kind != Name || t[i+6].kind != ')' || t[i+7].kind != ')' ||
        t[i+8].kind != '.' || !word(c.b, i+9, "free") || t[i+10].kind != '(' || t[i+11].kind != ')') return false;
    int slot = lookup(c, name);
    uint type = slot >= 0 ? c.types[slot] : uint(Void);
    if (slot < 0) {
        uint entry = function_slot(c.b, name, file_module(c.b, c.file), false);
        if (entry == table_size(c.b) || !c.b.object[entry]) return false;
        Function f = c.b.functions[c.b.object[entry]-1];
        if (f.kind != StartupDecl && f.kind != ConstantDecl) return false;
        type = f.result;
    }
    if (list ? !array_type(type) || fixed_length(type) : !map_type(type)) return false;
    if (!c.unsafe_depth) c.error = 21;
    c.i += 12;
    return true;
}

// Compile a statement that does not open a block: an assignment, a declaration, an edit of
// a collection or a call. If an 'or' block follows that needs statements, or_site is above
// 1, and name and writable describe what the block gives a value to.
GPU_NOINLINE uint simple_statement(LOCAL Builder &c, LOCAL uint &name, LOCAL bool &writable) {
    GLOBAL Token *t = c.b.tokens;
    if (array_flags(c) || release_storage(c)) return c.error;
    if (send_statement(c.b, c.i)) {
        uint err = expression(c, false);
        if (err) return err;
        if (!channel_type(c.type) || t[c.i].kind != Arrow) return 18;
        uint payload = handle_payload(c.type);
        emit(c, Push);
        c.i++;
        err = value_expression(c, payload);
        if (err) return err;
        if (!assignable(c.b, payload, c.type)) return 18;
        emit(c, 0xaa0003e1); // mov x1, x0
        pop_value(c, 0);
        return channel_call(c, "vgpu_channel_send");
    }
    if (static_local(c.b, c.i)) return static_variable(c);
    if (t[c.i].kind == '*' && t[c.i+1].kind == '(' && t[c.i+2].kind != '*' && t[skip_group(c.b, c.i+1)].kind == '=')
        return store_pointee(c);
    uint target = target_operator(c.b, c.i);
    if (target) {
        int slot = target == c.i+3 && t[c.i+1].kind == '.' ? lookup(c, c.i) : -1;
        if (slot >= 0 && (c.types[slot] == Timespec || native_record(c.types[slot])))
            return field_assignment(c, slot);
        name = c.i;
        return assign_target(c, name, target);
    }
    if (word(c.b, c.i, "map_clone_sharing_keys") && t[c.i+1].kind == '(') return clone_map_statement(c);
    target = edit_receiver(c.b, c.i);
    if (target) {
        uint start = c.i, err = collection_statement(c, target);
        if (err || c.i != start) return err;
    }
    writable = word(c.b, c.i, "mut");
    if (writable) c.i += 1 + uint(word(c.b, c.i+1, "volatile") && t[c.i+2].kind == Name);
    uint first = c.i, after = target_end(c.b, first);
    uint op = t[after].kind;
    bool literal = callback_type(t[first].kind);
    if (t[first].kind != Name && !literal) return 7;
    if (!writable && (literal || word(c.b, first, "spawn") || generic_call(c.b, first) ||
        !(op == ',' || (after == first+1 && assignment(op))))) {
        c.or_site = 1;
        uint err = expression(c, false, true);
        if (err) return err;
        uint last = t[c.i-1].kind;
        return c.or_site < 2 && last != ')' && last != '}' && last != '?' && last != '!' ? 7 : 0;
    }
    name = first;
    c.i = after;
    int slot = c.i == name+1 ? lookup(c, name) : -1;
    if ((op == Declare || op == '=') && t[c.i+1].kind == Name &&
        ((op == Declare && word(c.b, c.i+1, "C") && t[c.i+2].kind == '.' && word(c.b, c.i+3, "timespec")) ||
         (slot >= 0 && c.types[slot] == Timespec)))
        return timespec_local(c, name, writable, slot);
    if (!writable && (op == '=' || op == Declare) && word(c.b, name, "_")) {
        c.i++;
        return value_expression(c);
    }
    // A global, or an unknown name.
    if (slot < 0 && !writable && op != Declare && op != ',' && assignment(op)) return assign_target(c, name, c.i);
    if (op == ',') return multiple_values(c, name, writable);
    if (op != Declare) {
        if (!assignment(op) || op == Arrow) return 7;
        return slot < 0 || writable ? 13 : assign_local(c, uint(slot));
    }
    if (slot >= 0) return 13;
    if (c.locals == c.slots) return 11;
    c.i++;
    if (writable && t[c.i].kind == '&' && t[c.i+1].kind == Name) {
        int source = lookup(c, c.i+1);
        if (source >= 0 && !c.writable[source] && (statement_end(c.b, c.i+2) ||
            box_words(c, c.types[source]))) return 13;
    }
    c.or_site = !word(c.b, c.i, "if") && !word(c.b, c.i, "match");
    uint err = value_expression(c);
    if (err || c.or_site > 1) return err;
    if (c.diverged || c.type == NoneValue || word(c.b, name, "nil")) return 18;
    slot = int(c.locals++);
    c.names[slot] = name;
    c.writable[slot] = writable;
    c.types[slot] = writable && c.type == Nil ? uint(Opaque) : c.type; // nil is a voidptr
    if (writable && slot_pointer(c.type) && !array_type(c.type) && address_taken(c, name)) {
        new_cell(c);
        emit(c, Store | (uint(slot) << 10));
        c.writable[slot] = CellSlot;
        return c.error;
    }
    store_local(c, uint(slot));
    return c.error;
}

// Find the ';' after the first clause of a loop, or after any clause if braces can be a
// part of it. Other loops reach their body first.
GPU_NOINLINE uint loop_clause(Input b, uint i, bool declares = false) {
    GLOBAL Token *t = b.tokens;
    while (t[i].kind && t[i].kind != '}') {
        uint k = t[i].kind;
        if (k == ';') return i;
        declares = declares || k == Declare;
        if (k == '{' && !declares) return 0;
        i = k == '(' || k == '[' || k == '{' ? skip_group(b, i) : i+1;
    }
    return 0;
}

// Keep the post clause before the test, as in range iteration. The first
// entry skips it, while both continue and the back edge run it. All clauses are optional.
GPU_NOINLINE uint counter_loop(LOCAL Builder &c, LOCAL Block &block) {
    GLOBAL Token *t = c.b.tokens;
    uint name = 0, err = 0;
    bool writable = false;
    if (t[c.i].kind != ';') err = simple_statement(c, name, writable);
    if (err) return err;
    if (t[c.i].kind != ';' || c.or_site > 1) return 7;
    for (uint j = block.locals; j < c.locals; j++) c.writable[j] = true;
    c.or_site = 0;
    c.diverged = false;
    uint test = c.i+1, locals = c.locals, skip = c.pc;
    c.i = loop_clause(c.b, test, true);
    if (!c.i++) return 7;
    if (t[c.i].kind != '{') {
        emit(c, Branch);
        block.start = c.pc;
        err = simple_statement(c, name, writable);
        if (err) return err;
        if (c.error) return c.error;
        if (t[c.i].kind != '{' || c.or_site > 1 || c.locals != locals) return 7;
        c.or_site = 0;
        c.diverged = false;
        c.b.code[skip] = Branch | (c.pc - skip);
    } else block.start = c.pc;
    uint body = c.i+1;
    c.i = test;
    if (t[test].kind == ';') {
        block.patch = c.pc;
        emit(c, EndlessLoop);
    } else {
        err = expression(c, true);
        if (err) return err;
        if (t[c.i].kind != ';') return 7;
        block.patch = c.pc;
        emit(c, 0x34000000); // cbz w0, end
    }
    c.i = body;
    return c.error;
}

// Open the scope of an 'or' block that expression() left to statements(). The success
// path jumps over it with the results in registers. Without a name, the block can end in a
// value of the same type, which is discarded. With one, it must leave a value for each
// destination or exit. As in an if initializer, these are hidden until the end.
GPU_NOINLINE uint begin_or(LOCAL Builder &c, LOCAL Block &block, uint name, bool writable) {
    uint site = c.or_site;
    c.or_site = 0;
    block = Block{c.locals - (site & 1), site >> 1, 0, OrBlock, name ? NamedValue : NoValue, 0, name ? name : c.type};
    if (name) {
        if (!c.type || c.type == ErrorValue) return 18;
        uint count = target_count(c.b, name), hidden = assign_token(c.b, name);
        if (c.locals + count > c.slots) return 11;
        c.types[c.locals] = c.type;
        while (count--) {
            c.names[c.locals] = hidden;
            c.writable[c.locals++] = writable;
        }
    }
    block.locals = uchar(c.locals);
    return c.error;
}

GPU_NOINLINE uint end_or(LOCAL Builder &c, Block block) {
    if (block.binding && !block.finished) return 7;
    c.i++;
    c.locals = block.start;
    if (c.error || c.pc - block.patch >= (1u << 18)) return 11;
    c.b.code[block.patch] |= (c.pc - block.patch) << 5;
    if (block.binding != NamedValue) return 0;
    uint name = block.breaks;
    uint count = target_count(c.b, name);
    if (count > 1) {
        for (uint j = 0; j < count; j++) c.types[c.locals+j] = c.types[block.locals-count+j];
        uint next = c.i;
        uint err = multiple_values(c, name, c.writable[block.locals-1], true);
        c.i = next;
        return err;
    }
    uint slot = c.locals;
    c.type = c.types[block.locals-1];
    c.names[slot] = name;
    c.types[slot] = c.type;
    c.writable[slot] = c.writable[block.locals-1];
    c.locals++;
    store_local(c, slot);
    return c.error;
}

// Close an 'or' block that gives the values of the block around it. They stay in registers.
GPU_NOINLINE uint end_nested_or(LOCAL Builder &c, Block block, LOCAL Block &outer) {
    uint count = target_count(c.b, block.breaks);
    if (!block.finished) return 7;
    for (uint j = 1; j <= count; j++)
        if (c.types[block.locals-j] != c.types[outer.locals-j]) return 18;
    c.i++;
    c.locals = block.start;
    if (c.error || c.pc - block.patch >= (1u << 18)) return 11;
    c.b.code[block.patch] |= (c.pc - block.patch) << 5;
    return c.b.tokens[c.i].kind == '}' ? 0 : 7;
}

// Compile the body where it is declared and skip it. Every exit from the scope calls it.
GPU_NOINLINE uint begin_defer(LOCAL Builder &c, LOCAL Block &block, uint second) {
    if (c.in_defer) return 7;
    uint slots = 1;
    if (!c.defer_top) {
        c.defer_saves = 1 + uint(c.fallible != 0);
        for (uint i = second; i;) {
            read_type(c.b, i, false, c.file);
            c.defer_saves++;
            if (c.b.tokens[i++].kind == ')') break;
        }
        slots += c.defer_saves;
    }
    if (c.locals + slots > c.slots) return 11;
    for (uint j = 0; j < slots; j++) {
        c.names[c.locals] = c.i; // the keyword cannot name a local
        c.types[c.locals] = Opaque;
        c.writable[c.locals++] = 0;
    }
    block = Block{c.loops, c.pc, uchar(c.locals), DeferBlock, NoValue, 0, 0};
    emit(c, Branch);
    emit(c, Store | ((c.locals-1) << 10) | 30);
    c.loops = 0;
    c.in_defer = true;
    c.i += 2;
    return c.error;
}

GPU_NOINLINE void end_defer(LOCAL Builder &c, Block block) {
    uint slot = block.locals-1;
    emit(c, Load | (slot << 10) | 30);
    emit(c, 0xd65f03c0); // ret
    c.locals = block.locals;
    c.types[slot] = block.patch+1;
    c.writable[slot] = uchar(c.defer_top);
    c.defer_top = block.locals;
    c.loops = block.start;
    c.in_defer = false;
    c.i++;
    if (!c.error) c.b.code[block.patch] |= c.pc - block.patch;
}

// Code after this point in the block does not run. This also holds for the code after an
// enclosing block without a condition.
GPU_NOINLINE void leave_block(LOCAL Block *blocks, LOCAL MatchState *matches, uint depth,
                              LOCAL bool &returned, bool whole) {
    uint flags = Finished | (whole ? Returned : 0);
    for (; depth; depth--) {
        blocks[depth-1].finished |= flags;
        if (blocks[depth-1].patch == MatchBlock) matches[depth-1].arm_returned |= whole;
        if (blocks[depth-1].patch) return;
    }
    returned |= whole;
}

// Where a statement begins, to compile it again with the value of a block in it. start tells how.
struct Origin { uint i, pc, relocs, locals, unsafe_depth, start, finished; };
enum { Ordinary, ValueStart, ReturnStart, ChainStart };
enum { PlainScope = 1 }; // the breaks of a block that is not unsafe

// Save the origin of the statement and the operands on the stack while the block at the cursor
// compiles. The frame takes eight words at the end of the instruction range.
GPU_NOINLINE void begin_value(LOCAL Builder &c, Origin at) {
    if (c.locals == c.slots || c.limit < c.pc + FrameWords) { c.error = 11; return; }
    c.limit -= FrameWords;
    GLOBAL uint *frame = c.b.code + c.limit;
    frame[0] = at.i;
    frame[1] = at.pc;
    frame[2] = at.relocs;
    frame[3] = at.locals | (at.unsafe_depth << 8) | (c.hold << 24);
    frame[4] = at.start;
    frame[5] = c.frame;
    frame[6] = c.i;
    frame[7] = c.want;
    c.frame = c.limit;
    // The types of all values but the first are in hidden locals, the last one first.
    if (c.want > SeveralValues)
        for (uint n = c.want - SeveralValues; n > 1; n--) {
            if (c.locals+1 == c.slots) { c.error = 11; return; }
            c.names[c.locals] = c.i;
            c.types[c.locals] = Void;
            c.writable[c.locals++] = false;
        }
    if (!c.hold) c.numbers = 0;
    emit(c, 0x910003e9); // mov x9, sp
    emit(c, Store | (c.locals << 10) | 9);
    c.names[c.locals] = c.i; // the keyword cannot name a local
    c.types[c.locals] = Void;
    c.writable[c.locals] = false;
    c.hold = ++c.locals;
    c.breaks = c.continues = c.or_site = c.guard = c.tail = 0;
}

// Record the value in x0 at the end of the block and go back to the origin.
GPU_NOINLINE uint end_value(LOCAL Builder &c, LOCAL uint &start) {
    GLOBAL uint *frame = c.b.code + c.frame;
    uint type = c.types[c.hold-1];
    uint saved = frame[3], previous = frame[5], token = frame[6], next = c.i, pc = c.pc, relocs = c.reloc_count;
    uint others = frame[7] > SeveralValues ? frame[7] - SeveralValues - 1 : 0;
    // The replayed statement takes them from the free slots, as after a call.
    uint moved[8];
    for (uint n = 0; n < others && n < 8; n++) moved[n] = c.types[c.hold-2-n];
    for (uint n = 0; n < others && n < 8; n++) c.types[(saved & 255) + 1 + n] = moved[n];
    // Every arm leaves the block. Only an 'or' block can do without a value.
    if (!type && c.b.tokens[token].kind != '{') {
        type = frame[7];
        if (!type) return 18;
    }
    c.i = frame[0];
    c.pc = frame[1];
    c.reloc_count = frame[2];
    c.locals = saved & 255;
    c.unsafe_depth = (saved >> 8) & 65535;
    c.hold = saved >> 24;
    start = frame[4];
    c.limit = c.frame + FrameWords - RecordWords;
    c.frame = previous;
    GLOBAL uint *value = c.b.code + c.limit;
    value[0] = token;
    value[1] = next;
    value[2] = pc;
    value[3] = relocs;
    value[4] = type;
    c.again = true;
    return c.error;
}

// Whether the statement at the cursor is the value of its arm.
GPU_NOINLINE bool final_value(LOCAL Builder &c) {
    Input b = c.b;
    uint end = block_end(b, c.i);
    if (end) return b.tokens[end].kind == '}';
    if (statement_keyword(b, c.i) || b.tokens[c.i].kind == '$' || noreturn_call(c, c.i)) return false;
    return !word(b, c.i, "if") && !word(b, c.i, "match") && !(word(b, c.i, "unsafe") && b.tokens[c.i+1].kind == '{') &&
           !arm_statement(b, c.i, false) && !field_append(c);
}

// Convert the value in x0 to the type that the earlier arms have in a slot. Nil takes the type of
// another arm.
GPU_NOINLINE bool arm_type(LOCAL Builder &c, uint slot) {
    uint type = c.types[slot];
    bool joined = !type || join_type(c, type);
    c.types[slot] = type ? type : c.type;
    return c.type && joined;
}

// The values of an arm are a list or the results of a call. Leave them in x0 to x7.
GPU_NOINLINE uint final_values(LOCAL Builder &c, uint count) {
    if (count > 8) return 11;
    for (uint n = 0; n < count; n++) {
        if (n && (c.b.tokens[c.i++].kind != ',' || word(c.b, c.b.code[c.frame+6], "unsafe"))) return 18;
        uint slot = c.hold-1-n;
        bool block = !n && block_end(c.b, c.i);
        c.or_site = !n && !block;
        uint err = block ? finished_value(c, SeveralValues + count) :
                   expression(c, false, false, n ? 1 : count, c.types[slot], !c.types[slot]);
        if (err) return err;
        if (!arm_type(c, slot)) return 18;
        block = block || c.or_site > 1;
        if (!block) c.or_site = 0;
        if (block || (!n && c.b.tokens[c.i].kind == '}')) {
            for (n = 1; n < count; n++) {
                if (c.types[slot-n] && c.types[slot-n] != c.types[c.locals+n]) return 18;
                c.types[slot-n] = c.types[c.locals+n];
                // A nested block and the 'or' block of a call leave them in registers.
                if (!block) emit(c, Load | ((c.locals+n) << 10) | n);
            }
            return c.error;
        }
        emit(c, Push);
    }
    if (c.b.tokens[c.i].kind != '}') return 7;
    while (count--) pop_value(c, count);
    return c.error;
}

GPU_NOINLINE uint final_expression(LOCAL Builder &c) {
    uint want = c.b.code[c.frame+7], slot = c.hold-1;
    if (want > SeveralValues) return final_values(c, want - SeveralValues);
    uint before = c.numbers;
    c.numbers = 0;
    uint err = expression(c, false, false, 1, want ? want : c.types[slot], !want);
    if (err) return err;
    // V converts integers in some arms to the floating-point type of others before it makes a sum.
    c.numbers |= before;
    if (c.numbers == 3 && !c.tail) return 18;
    return arm_type(c, slot) ? c.b.tokens[c.i].kind == '}' ? 0 : 7 : 18;
}

// The local count after the slot that holds the stack pointer for the innermost value block.
GPU uint hold_of(LOCAL Block *blocks, LOCAL MatchState *matches, uint depth) {
    while (depth--)
        if (blocks[depth].binding == ArmValue && (blocks[depth].patch || !blocks[depth].start) &&
            (blocks[depth].kind != OrBlock || blocks[depth].patch == 1))
            return blocks[depth].patch == MatchBlock ? matches[depth].base : blocks[depth].locals;
    return 0;
}

// A label is a hidden local named by its ':'. Its type is the code position.
GPU_NOINLINE int find_label(LOCAL Builder &c, uint name) {
    for (uint j = c.locals; j; j--) {
        uint id = c.names[j-1];
        if (!(id & View) && c.b.tokens[id].kind == ':' && same(c.b, id-1, name)) return int(j-1);
    }
    return -1;
}

GPU_NOINLINE uint label(LOCAL Builder &c, uint depth) {
    if (find_label(c, c.i) >= 0) return 13;
    // The names of loops are unique in the function.
    for (uint i = c.b.functions[c.function_id].body; i < c.i; i++)
        if (c.b.tokens[i].kind == ':' && word(c.b, i+1, "for") && same(c.b, i-1, c.i)) return 13;
    if (c.locals == c.slots) return 11;
    c.names[c.locals] = c.i+1;
    c.types[c.locals] = c.pc;
    c.writable[c.locals++] = uchar(depth);
    c.i += 2;
    return 0;
}

// Discard what the value blocks around the cursor have on the stack, except the one with a hold.
GPU_NOINLINE void leave_value(LOCAL Builder &c, uint hold) {
    uint loop = c.loop_hold;
    c.loop_hold = hold;
    if (c.hold != hold) reset_stack(c);
    c.loop_hold = loop;
}

// Jump back to a label of this block or an outer one.
GPU_NOINLINE uint goto_label(LOCAL Builder &c, LOCAL Block *blocks, LOCAL MatchState *matches, uint depth) {
    int slot = find_label(c, c.i+1);
    if (slot < 0) return 9;
    if (c.defer_top > uint(slot)) return 7;
    while (depth > c.writable[slot]) if (blocks[--depth].kind == DeferBlock) return 7;
    leave_value(c, hold_of(blocks, matches, depth));
    emit(c, Branch | ((c.types[slot] - c.pc) & 0x3ffffff));
    c.i += 2;
    return c.error;
}

// The 'or' block of a call whose several results are the value of a block. It leaves other
// values or exits.
GPU_NOINLINE uint or_arm(LOCAL Builder &c, LOCAL Block *blocks, LOCAL uint &depth) {
    if (depth == 32) return 11;
    uint err = begin_or(c, blocks[depth++], 0, false);
    blocks[depth-1].binding = ArmValue;
    blocks[depth-1].breaks = 0;
    return err ? err : c.error;
}

// Compile one statement, or the header or end of a block.
GPU uint statement(LOCAL Builder &c, uint end, uint result, uint second, bool noreturn, LOCAL Block *blocks,
                   LOCAL MatchState *matches, LOCAL uint &depth, LOCAL bool &returned, LOCAL uint &mode) {
    GLOBAL Token *t = c.b.tokens;
    uint start = mode;
    mode = Ordinary;
    {
        if (c.breaks || c.continues) attach_exits(c, blocks, depth);
        if (t[c.i].kind == ';') { c.i++; return c.error; }
        bool value = false;
        if (!start && depth && blocks[depth-1].binding >= ArmValue && t[c.i].kind != '}') {
            // Statements after an exit from the function never run and give no value.
            if (!(blocks[depth-1].finished & Finished)) value = final_value(c);
            else if (!(blocks[depth-1].finished & Returned)) return 7;
        }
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
            return c.error;
        }
        if (word(c.b, c.i, "defer") && t[c.i+1].kind == '{') {
            if (depth == 32) return 11;
            if (depth && blocks[depth-1].binding) return 7;
            uint err = begin_defer(c, blocks[depth], second);
            if (err) return err;
            depth++;
            return c.error;
        }
        if (start == ValueStart && t[c.i].kind == '{') {
            if (depth == 32) return 11;
            blocks[depth++] = Block{0, 1, uchar(c.locals), OrBlock, ArmValue, 0, 0};
            c.i++;
            return c.error;
        }
        if (!value && word(c.b, c.i, "unsafe") && t[c.i+1].kind == '{') {
            if (depth == 32) return 11;
            // An unconditional scope has no branch to patch or tokens to skip.
            blocks[depth++] = Block{0, 0, uchar(c.locals), RegularBlock, start ? ArmValue : NoValue, 0, 0};
            c.unsafe_depth++;
            c.i += 2;
            return c.error;
        }
        if (!start && !value && t[c.i].kind == '{') {
            if (depth == 32) return 11;
            blocks[depth++] = Block{0, 0, uchar(c.locals), RegularBlock, NoValue, 0, PlainScope};
            c.i++;
            return c.error;
        }
        if (t[c.i].kind == '$') {
            uint close = 0, resume = 0;
            uint err = select_branch(c.b, c.i, close, resume, c.function_id);
            if (err) return err;
            if (!close) return c.error;
            if (depth == 32) return 11;
            // No runtime branch to patch. Resume after the entire $if chain.
            ArmKind binding = depth && blocks[depth-1].binding >= ArmValue ? blocks[depth-1].binding : NoValue;
            blocks[depth++] = Block{resume, 0, uchar(c.locals), RegularBlock, binding, 0, 0};
            return c.error;
        }
        if (t[c.i].kind == '}') {
            if (!depth) return 6;
            leave_views(c, depth);
            Block block = blocks[--depth];
            if (block.kind == DeferBlock) {
                end_defer(c, block);
                return c.error;
            }
            uint scope = block.patch == MatchBlock ? matches[depth].base+1 : uint(block.locals);
            close_scope(c, scope);
            if (block.binding == ArmValue && (block.kind == OrBlock ? block.patch == 1 : (!block.patch && !block.start))) {
                if (!(block.finished & Finished)) return 7;
                c.i++;
                return end_value(c, mode);
            }
            if (block.kind == OrBlock) {
                bool nested = depth && block.binding == NamedValue && blocks[depth-1].kind == OrBlock &&
                              blocks[depth-1].binding == NamedValue && blocks[depth-1].breaks == block.breaks;
                uint err = nested ? end_nested_or(c, block, blocks[depth-1]) : end_or(c, block);
                if (err) return err;
                return c.error;
            }
            if (block.binding >= ArmValue && block.patch && !(block.finished & Finished)) return 7;
            if (block.patch == MatchBlock) {
                bool finished = false;
                uint err = finish_arm(c, matches[depth], depth+1, finished);
                if (err) return err;
                if (!finished) blocks[depth++].finished = 0;
                else if (block.binding == ArmValue) return end_value(c, mode);
                else if (matches[depth].all_returned) leave_block(blocks, matches, depth, returned, true);
                return c.error;
            }
            if (!block.patch) {
                if (block.binding && (block.finished & Finished)) blocks[depth-1].finished |= Finished;
                if (block.start) c.i = block.start;
                else {
                    c.locals = block.locals;
                    c.unsafe_depth -= block.breaks != PlainScope;
                    c.i++;
                }
                return c.error;
            }
            uint locals = c.locals;
            c.locals = block.locals;
            c.i++;
            if (block.kind == LoopBlock) {
                emit(c, Branch | ((block.start - c.pc) & 0x3ffffff));
                c.loops--;
                // The label of this loop ends with it.
                uint named = c.locals ? c.names[c.locals-1] : View;
                if (!(named & View) && t[named].kind == ':' && word(c.b, named+1, "for")) c.locals--;
                c.loop_base = c.loop_hold = 0;
                for (uint d = depth; d && !c.loop_base; d--)
                    if (blocks[d-1].kind == LoopBlock) {
                        c.loop_base = blocks[d-1].locals;
                        c.loop_hold = hold_of(blocks, matches, d-1);
                    }
                // Nothing follows an endless loop that has no break.
                if (!c.error && c.b.code[block.patch] == EndlessLoop && !block.breaks)
                    leave_block(blocks, matches, depth, returned, true);
            }
            bool alt = block.kind == RegularBlock && word(c.b, c.i, "else");
            if (block.binding && !alt && block.kind != ElseBlock) return 7;
            uchar earlier = (block.finished & Returned) && !(block.finished & FallsThrough) ? 0 : FallsThrough;
            if (alt) {
                c.i++;
                // All successful arms jump to the same join. Link their branch
                // sites until the final arm closes, as for loop breaks.
                uint site = c.pc;
                emit(c, block.breaks);
                if (c.error || c.pc - block.patch >= (1u << 18)) return 11;
                c.b.code[block.patch] |= (c.pc - block.patch) << 5;
                keep_views(c, block.locals, locals, ViewKept);
                restore_views(c, block.locals, depth+1);
                if (word(c.b, c.i, "if")) {
                    // The condition is a statement of its own.
                    blocks[depth++] = Block{0, 0, block.locals, RegularBlock, block.binding, earlier, site};
                    mode = ChainStart;
                    return c.error;
                } else {
                    c.b.code[site] = Branch;
                    blocks[depth++] = Block{0, site, block.locals, ElseBlock, block.binding, earlier, block.breaks};
                    if (block.start) {
                        emit(c, Store | (c.locals << 10) | 8);
                        c.names[c.locals] = block.start;
                        c.types[c.locals] = ErrorValue;
                        c.writable[c.locals++] = false;
                    }
                }
                if (t[c.i].kind != '{') return 7;
                c.i++;
                return c.error;
            }
            if (c.error) return c.error;
            bool chain = block.breaks != 0;
            while (block.breaks) {
                uint site = block.breaks;
                block.breaks = c.b.code[site];
                c.b.code[site] = Branch | (c.pc - site);
            }
            uint delta = c.pc - block.patch;
            if (delta >= (1u << 18)) return 11;
            c.b.code[block.patch] |= block.kind == ElseBlock ? delta : delta << 5;
            if (block.binding == ArmValue) return end_value(c, mode);
            if (block.kind == ElseBlock && !earlier) leave_block(blocks, matches, depth, returned, true);
            if (block.kind == RegularBlock && !earlier && !chain) keep_views(c, block.locals, locals, ViewAfter);
            return c.error;
        }
        if (!value && ((t[c.i].kind == Name && t[c.i+1].kind == ':') || word(c.b, c.i, "goto"))) {
            bool jump = t[c.i+1].kind != ':';
            if (jump) leave_block(blocks, matches, depth, returned, false);
            return jump ? goto_label(c, blocks, matches, depth) : label(c, depth);
        }
        if (word(c.b, c.i, "continue") || word(c.b, c.i, "break")) {
            uint d = depth;
            bool named = t[c.i+1].kind == Name && !starts_line(c.b, c.i+1);
            if (named) {
                int slot = find_label(c, c.i+1);
                if (slot < 0) return 9;
                uint outer = c.writable[slot]+1;
                while (d > outer) if (blocks[--d].kind == DeferBlock) return 7;
                if (d != outer || blocks[d-1].kind != LoopBlock) return 7;
            }
            while (d && blocks[d-1].kind != LoopBlock && blocks[d-1].kind != DeferBlock) d--;
            if (!d || blocks[d-1].kind == DeferBlock) return 7;
            leave_block(blocks, matches, depth, returned, false);
            LOCAL Block &loop = blocks[d-1];
            leave_value(c, named ? hold_of(blocks, matches, d-1) : c.loop_hold);
            run_defers(c, loop.locals);
            bool next = word(c.b, c.i, "continue");
            c.i += 1 + uint(named);
            if (next) emit(c, Branch | ((loop.start - c.pc) & 0x3ffffff));
            else {
                uint previous = loop.breaks;
                loop.breaks = c.pc;
                emit(c, previous);
            }
            return c.error;
        }
        ArmKind binding = start == ValueStart ? ArmValue : start == ReturnStart ? ArmReturn : NoValue;
        if (!value && start != ChainStart && (word(c.b, c.i, "match") || word(c.b, c.i, "if"))) leave_views(c, depth);
        bool select = !binding && word(c.b, c.i, "select") && t[c.i+1].kind == '{';
        if (!value && (select || word(c.b, c.i, "match"))) {
            if (depth == 32) return 11;
            uint err = select ? begin_select(c, matches[depth]) : begin_match(c, matches[depth], !binding);
            if (err) return err;
            blocks[depth++] = Block{0, MatchBlock, 0, RegularBlock, binding, 0, 0};
            return c.error;
        }
        if (!value && (word(c.b, c.i, "if") || word(c.b, c.i, "for"))) {
            if (depth == 32 && start != ChainStart) return 11;
            bool loop = word(c.b, c.i, "for");
            uint start_pc = c.pc;
            c.i++;
            if (!loop && !start && fold_capacity_guard(c, end)) return c.error;
            if (loop && t[c.i].kind == '{') {
                // Patch a branch outside the loop that is never taken, as x29
                // is never null. Other loops patch the exit from their test.
                emit(c, EndlessLoop);
                blocks[depth++] = Block{start_pc+1, start_pc, uchar(c.locals), LoopBlock, NoValue, 0, 0};
                c.loops++;
                c.loop_base = c.locals;
                c.loop_hold = c.hold;
                c.i++;
                return c.error;
            }
            bool counter = loop && loop_clause(c.b, c.i);
            if (counter || (loop && t[c.i].kind == Name &&
                (word(c.b, c.i+1, "in") || t[c.i+1].kind == ',' || word(c.b, c.i, "mut")))) {
                Block block = {0, 0, uchar(c.locals), LoopBlock, NoValue, 0, 0};
                uint err = counter ? counter_loop(c, block) : iteration(c, block);
                if (err) return err;
                // The sequence is evaluated once, so its exits leave an outer loop.
                if (c.breaks || c.continues) {
                    if (counter) return 7;
                    attach_exits(c, blocks, depth);
                }
                c.loops++;
                c.loop_base = block.locals;
                c.loop_hold = c.hold;
                blocks[depth++] = block;
                return c.error;
            }
            Block block = {loop ? start_pc : 0, 0, uchar(c.locals), loop ? LoopBlock : RegularBlock, binding, 0, 0};
            if (start == ChainStart) block = blocks[depth-1];
            uint err = branch_condition(c, block);
            if (err) return err;
            if (loop) {
                if (c.breaks || c.continues) return 7;
                c.loops++;
                c.loop_base = block.locals;
                c.loop_hold = c.hold;
            }
            c.i++;
            if (start == ChainStart) depth--;
            blocks[depth++] = block;
            return c.error;
        }
        bool implicit = value && blocks[depth-1].binding == ArmReturn;
        if (implicit || word(c.b, c.i, "return")) {
            if (noreturn) return 18;
            if (!implicit) c.i++;
            uint after = result || c.fallible ? block_end(c.b, c.i) : 0;
            if (after && !word(c.b, c.i, "unsafe") && (after == end || statement_end(c.b, after) || (t[after].kind != '.' && starts_line(c.b, after)))) {
                // Each arm returns its own value.
                mode = ReturnStart;
                return c.error;
            }
            leave_block(blocks, matches, depth, returned, true);
            if (c.fallible == '?' && word(c.b, c.i, "none")) {
                c.i++;
                emit(c, 0xd2800028); // mov x8, #1
                emit(c, 0x52800000);
                leave(c);
                return c.error;
            }
            bool bare = c.i == end || t[c.i].kind == '}' || t[c.i].kind == ';';
            if (result || (c.fallible && !bare)) {
                c.tail = TailValue;
                uint err = result ? value_expression(c, result) : expression(c, false, true);
                if (err) return err;
                uint tail = c.tail;
                c.tail = 0;
                if (!result && !c.type) {
                    if (tail != TailVoid) return 18;
                } else if (c.fallible == '?' && tail == TailValue && c.type != result &&
                           optional_payload(c.b.functions, c.type) &&
                           assignable(c.b, result, optional_payload(c.b.functions, c.type))) {
                    emit(c, 0xf100001f); // cmp x0, #0
                    emit(c, 0x9a9f17e8); // cset x8, eq (none)
                    if (boxed_optional(c.type)) {
                        emit(c, 0xb4000040); // cbz x0, .+8
                        emit(c, 0xf9400000); // ldr x0, [x0]
                    }
                    if (second) return 18;
                    leave(c);
                    return c.error;
                } else if (!assignable(c.b, result, c.type)) {
                    if (result != ErrorValue && c.fallible != '!') return 18;
                    if (c.type != ErrorValue) {
                        err = box_error(c);
                        if (err) return err;
                    }
                    if (result != ErrorValue) {
                        emit(c, 0xaa0003e8); // mov x8, x0
                        emit(c, 0x52800020);
                        leave(c);
                        return c.error;
                    }
                }
                if (second && tail != TailResults) {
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
            leave(c);
            return c.error;
        }
        if (word(c.b, c.i, "exit") && t[c.i+1].kind == '(') {
            c.i += 2;
            uint err = value_expression(c, Int);
            if (err) return err;
            if (c.type != Int || t[c.i].kind != ')') return 10;
            c.i++;
            library_call(c, CallExit);
            leave_block(blocks, matches, depth, returned, true);
            return c.error;
        }
        if (word(c.b, c.i, "assert")) {
            uint err = assertion(c);
            if (err) return err;
            return c.error;
        }
        bool diagnostic = word(c.b, c.i, "eprintln");
        if (diagnostic || word(c.b, c.i, "println")) {
            uint err = println_call(c, diagnostic);
            if (err) return err;
            return c.error;
        }
        if (value) {
            uint err = final_expression(c);
            if (err) return err;
            blocks[depth-1].finished |= Finished;
            return c.or_site > 1 ? or_arm(c, blocks, depth) : c.error;
        }
        // Let ordinary statements update locals before the final value. An
        // exiting arm has no value and contributes no type to the join.
        if (depth && (blocks[depth-1].binding == NamedValue || (blocks[depth-1].kind == OrBlock && blocks[depth-1].breaks))) {
            uint err = arm_value(c, blocks[depth-1]);
            if (err) return err;
            if (c.or_site > 1) {
                // The fallback is a call with its own 'or' block for the same targets.
                if (depth == 32) return 11;
                err = begin_or(c, blocks[depth], blocks[depth-1].breaks, false);
                depth++;
                return err;
            }
            if (blocks[depth-1].finished) return c.error;
        }
        uint name = 0;
        bool writable = false;
        uint err = simple_statement(c, name, writable);
        if (!err && c.or_site > 1) {
            if (depth == 32) return 11;
            err = begin_or(c, blocks[depth++], name, writable);
        }
        c.or_site = 0;
        if (err) return err;
        if (c.diverged) leave_block(blocks, matches, depth, returned, true);
        c.diverged = false;
    }
    return c.error;
}

GPU uint statements(LOCAL Builder &c, uint end, uint result, uint second, bool noreturn) {
    Block blocks[32];
    MatchState matches[32];
    uint depth = 0, mode = Ordinary;
    bool returned = false;
    while (c.i < end && !c.error) {
        // A finished statement does not need its values any more.
        if (!c.again) c.limit = c.frame;
        c.again = false;
        c.slices = 0;
        Origin at = {c.i, c.pc, c.reloc_count, c.locals, c.unsafe_depth, mode, depth ? blocks[depth-1].finished : 0u};
        uint err = statement(c, end, result, second, noreturn, blocks, matches, depth, returned, mode);
        if (err == NeedValue) {
            if (depth) blocks[depth-1].finished = at.finished;
            begin_value(c, at);
            mode = ValueStart;
        } else if (err) return err;
        else if (!c.again) end_views(c, at.i, depth);
    }
    if (c.error) return c.error;
    if (depth) return 6;
    if (result && !returned) return 12;
    if (noreturn) emit(c, 0xd4200020); // trap if a noreturn function falls through
    else if (!returned) {
        emit(c, 0x52800000);
        if (c.fallible) emit(c, 0xd2800008);
        leave(c);
    }
    return c.error;
}

// A struct declaration emits a constructor. Immutable fields occupy
// register-sized slots in declaration order and start with V defaults.
GPU_NOINLINE uint constructor(LOCAL Builder &c, Function f) {
    if (f.kind == UnionDecl) {
        load_u32(c, 16);
        library_call(c, CallMalloc);
        emit(c, 0xa9007c1f); // stp xzr, xzr, [x0]
        epilogue(c);
        return c.error;
    }
    // Darwin malloc provides 16-byte alignment. For larger boundaries
    // reserve the rounding slack and align the process-lifetime record.
    uint shift = f.second, slack = shift > 4 ? (1u << shift) - 1 : 0;
    load_u32(c, (uint(f.argc)+1) * 8 + slack); // with the mark of CopyBox
    library_call(c, CallMalloc);
    if (slack) {
        emit(c, 0x91000000 | (slack << 10)); // add x0, x0, #slack
        emit(c, 0x92400000 | ((64-shift) << 16) | ((63-shift) << 10)); // and x0, x0, #-alignment
    }
    emit(c, 0xf900001f | (uint(f.argc) << 10)); // str xzr, [x0, #mark]
    emit(c, Push);
    for (uint j = 0; j < f.argc; j++) {
        field_section(c.b, c.i, false);
        if (j || !(f.attributes & EmbedsRecord)) c.i++;
        uint type = record_field_type(c.b, f, c.i);
        uint next = field_default(c.b, c.i, type);
        uint err = 0;
        if (next != c.i) {
            bool nil = word(c.b, ++c.i, "nil"); // the indexer allows it without 'unsafe' in .c.v files
            c.unsafe_depth += nil;
            err = expression(c, false, false, 1, type);
            c.unsafe_depth -= nil;
            if (type == ErrorValue && c.type == NoneValue) c.type = type; // without a method table
            if (!err && c.type != type) err = box_value(c, type, false);
            if (!err && (c.i != next || !assignable(c.b, type, c.type))) err = 18;
        } else if (native_record(type) || pthread_slot(type)) native_storage(c, type, false);
        else err = default_value(c, type);
        if (err) return err;
        c.i = after_field(c.b, next);
        emit(c, 0xf94003e1); // ldr x1, [sp]
        emit(c, 0xf9000020 | (j << 10)); // str x0, [x1, #field]
    }
    emit(c, Pop);
    epilogue(c);
    return c.error;
}

GPU void save_argument(LOCAL Builder &c, uint count, uint index) {
    uint reg = index;
    if (count > 16) {
        // The local slots are followed by the saved x29 and x30.
        uint slot = c.slots + 2 + 2 * (count - 1 - index);
        emit(c, Load | (slot << 10) | 16);
        reg = 16;
    }
    emit(c, Store | (index << 10) | reg);
}

// Whether a call in the body has a part of a variable as a mutable argument.
GPU_NOINLINE bool takes_parts(Input b, Function f) {
    for (uint i = f.body; i < f.end; i++)
        if (word(b, i, "mut") && b.tokens[i+1].kind == Name &&
            (b.tokens[i+2].kind == '.' || b.tokens[i+2].kind == '[')) return true;
    return false;
}

// The instruction range of a function has eight words per byte of source text. Only a long one can
// need more than 64 slots.
enum { LongBody = 8 * 2048 };

GPU_NOINLINE void compile_function(Input b, uint id) {
    GLOBAL Function &f = b.functions[id];
    if (f.kind == RecordTemplate || f.kind == FunctionTemplate || f.kind == AliasPair || f.kind == ReferenceAlias ||
        f.kind == RecordAlias ||
        f.specialization == TypeParam || f.kind == LinkInput || f.kind == IntegerAlias || f.kind == StringAlias || f.kind == ByteArrayAlias ||
        f.kind == SumDecl || f.kind == InterfaceDecl ||
        f.kind == InterfaceMethod || f.kind == Signature)
        return;
    // V tells an error that is the value of a '!IError' function from one that is its failure.
    if (f.result == RefParam || (f.result == ErrorValue && error_kind(f) == '!')) {
        f.error = 18;
        f.pos = b.tokens[f.name].start;
        return;
    }
    Builder c = {b, f.body, f.base, f.limit, 0, 0, 0, f.file,
                 f.limit - f.base > LongBody ? uint(MaxSlots) : 64, {}, {}, {}, Void, f.mut_args, error_kind(f), 0, 0, id};
    c.frame = f.limit;
    if (id == b.state->entry) {
        uint slot = function_slot(b, Token{}, 0, true, "atexit");
        c.exits = slot != table_size(b) && b.object[slot];
    }
    if (f.kind == EmbeddedText) {
        f.error = string_literal(c, embedded_literal(b, f.file), false);
        emit(c, 0xd65f03c0); // ret with the literal address in x0
        f.words = c.pc - f.base;
        f.pos = b.tokens[f.body].start;
        return;
    }
    if (f.kind == EnumDecl) {
        enum_text(c, f);
        f.error = c.error;
        f.words = c.pc - f.base;
        f.reloc_count = c.reloc_count;
        f.pos = b.tokens[f.name].start;
        return;
    }
    emit(c, 0xa9bf7bfd); // stp x29, x30, [sp, #-16]!
    emit(c, 0xd10003ff | (c.slots << 13)); // sub sp, sp, #locals
    emit(c, 0x910003fd); // mov x29, sp
    if (record_decl(f.kind)) {
        c.mut_args = 0;
        f.error = constructor(c, f);
        if (f.error == NeedValue) f.error = 7; // only statements can have blocks
        if (!f.error) end_routines(c, f.base);
        if (c.error) f.error = c.error;
        f.words = c.pc - f.base;
        f.reloc_count = c.reloc_count;
        if (f.error != NeedEmbed) f.pos = b.tokens[f.name].start;
        return;
    }
    c.takes_parts = takes_parts(b, f);
    uint name = parameter_start(b, f);
    if (f.kind == Method) {
        uint receiver = f.name - 2;
        c.types[0] = read_type(b, receiver, false, f.file);
        if (sum_value(c.types[0]) && b.tokens[f.name-3].kind == '&')
            c.types[0] = SumRef + sum_id(c.types[0]);
        if (c.types[0] >= Record && c.types[0] < Reference && b.tokens[f.name-3].kind == '&')
            c.types[0] = Reference + record_id(c.types[0]);
        c.writable[0] = indirect(c, 0);
        c.names[c.locals++] = b.tokens[f.name-3].kind == '&' ? f.name-4 : f.name-3;
        save_argument(c, f.argc, 0);
    }
    for (uint j = c.locals; j < f.argc; j++) {
        if (indirect(c, j)) { name++; c.writable[j] = true; }
        bool blank = word(b, name, "_"); // any number of parameters, none of them readable
        if (!blank && lookup(c, name) >= 0) { f.error = 3; f.pos = b.tokens[name].start; return; }
        bool packed = (f.attributes & PackedArgs) && j+1 == f.argc;
        uint next = name + (packed ? 4 : 1);
        uint type = signature_type(b, next, f);
        if (type == RefParam) { f.error = 18; f.pos = b.tokens[name].start; return; }
        if (packed) type = array_of(type);
        c.types[c.locals] = type;
        c.names[c.locals++] = blank ? name-1 : name;
        name = next + 1;
        save_argument(c, f.argc, j);
    }
    // A parameter whose parts change must not share the storage of a variable of the caller.
    for (uint j = 0; j < c.locals && c.takes_parts; j++) {
        if (c.writable[j] || !box_words(c, c.types[j])) continue;
        load_local(c, j, 0);
        read_box(c, c.types[j]);
        emit(c, Store | (j << 10));
    }
    if (b.tokens[name = f.name].kind == ']') {
        f.error = bind_captures(c, f);
        if (f.error) { f.pos = b.tokens[f.name].start; return; }
    }
    if (f.kind == ConstantDecl || f.kind == StartupDecl) {
        // x28 points to the startup frame. A forward read may initialize a
        // later constant early. Trap on re-entry through a function cycle.
        uint slot = uint(f.second) << 11, ready = 0;
        if (f.kind == StartupDecl) {
            emit(c, 0xf9400781 | slot); // ldr x1, [x28, #slot+8]
            emit(c, 0xb4000081); // cbz x1, initialize
            emit(c, 0x7100083f); // cmp w1, #2
            ready = c.pc;
            emit(c, 0x54000000); // b.eq ready
            emit(c, 0xd4200020);
            emit(c, 0x52800021); // initialize: mov w1, #1
            emit(c, 0xf9000781 | slot);
        }
        if (f.kind == ConstantDecl && b.tokens[f.body].kind == '&') {
            // Struct and sum constants return the stable address of their startup storage.
            emit_call(c, f.reloc_start);
            c.i = f.end;
            c.type = f.result;
        } else if (f.kind == ConstantDecl && f.result == Str && b.tokens[f.body].kind == StringLit) {
            f.error = constant_string(c, f.end);
        } else if (typed_storage(f)) {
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
            } else if (fixed_length(f.result)) zero_array(c, f.result);
            else if (array_type(f.result)) make_array(c, 0);
            else if (f.result >= Record && f.result < Reference) {
                uint constructor_id = f.result - Record;
                Function decl = b.functions[constructor_id];
                // Default construction must obey the same rules as an empty literal.
                if (decl.mut_args || decl.offset || ((decl.attributes & NoInit) &&
                    file_module(b, decl.file) != file_module(b, f.file))) {
                    f.error = 18;
                    f.pos = b.tokens[f.body].start;
                    return;
                }
                emit_call(c, constructor_id);
            } else emit(c, 0xd2800000); // zero or nil
            c.i = f.end;
            c.type = f.result;
        } else f.error = expression(c, false, false, 1, b.tokens[c.i].kind == '{' ? f.result : uint(Void));
        if (!f.error && (c.i != f.end || c.type != f.result)) f.error = 18;
        if (f.kind == StartupDecl) {
            emit(c, 0x52800041); // mov w1, #2
            emit(c, 0xf9000380 | slot);
            emit(c, 0xf9000781 | slot);
            if (!c.error) b.code[ready] |= (c.pc - ready) << 5;
            emit(c, 0xf9400380 | slot); // ready: ldr x0, [x28, #slot]
        }
        epilogue(c);
    } else {
        uint tuple = f.kind != ModuleInit && f.second ? f.name + f.second : 0;
        f.error = statements(c, f.end, f.result, tuple, (f.attributes & NoReturn) != 0);
    }
    if (f.error == NeedValue) f.error = 7;
    if (f.error != NeedEmbed) f.pos = b.tokens[c.i].start;
    if (!f.error) end_routines(c, f.base);
    if (c.error) f.error = c.error;
    f.words = c.pc - f.base;
    f.reloc_count = c.reloc_count;
    if (f.error && f.specialization && !f.reloc_start) {
        // select_functions() restores the error of an inferred instance that is used.
        f.second = ushort(f.error);
        f.error = 0;
        f.words = f.reloc_count = 0;
    }
}

// Compile a function and the literals in it. A literal that was not reached, such as one
// in an unselected $if branch, has no code. Nested literals follow the outer ones.
GPU void compile_body(Input b, uint id) {
    Function f = b.functions[id];
    if (literal_function(b, f)) return;
    for (uint next = id;;) {
        compile_function(b, next);
        do {
            if (++next >= b.state->count) return;
            if (b.functions[next].file != f.file || b.functions[next].name >= f.end) return;
            // Skip the records of function types in the signature and the body.
        } while (!literal_function(b, b.functions[next]) || !b.functions[next].pos);
    }
}
