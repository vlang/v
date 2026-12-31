// MH_OBJECT, one __TEXT,__text section, no subsections-via-symbols.
// Local calls are PC relative within that single atom. External
// references need ARM64_RELOC_BRANCH26 entries.
enum { HeaderWords = 78 }; // 32 bytes + 152 + 24 + 24 + 80

// The object buffer is free between symbol lookup and object layout. Walk
// emitted direct calls to find initializer dependencies, including reads in
// helpers. Skip literal data just as the relocation writer does.
GPU_NOINLINE void order_startup(Input b, uint count, GLOBAL uint *order) {
    uint n = b.state->count;
    GLOBAL uint *ids = order + count;
    GLOBAL uint *seen = ids + count;
    GLOBAL uint *work = seen + n;
    GLOBAL uint *deps = work + n;
    uint stride = (count + 31) / 32;
    for (uint i = 0; i < n; i++) {
        seen[i] = 0;
        if (b.functions[i].kind == StartupDecl || b.functions[i].kind == ModuleInit)
            ids[b.functions[i].second] = i;
    }
    for (uint root = 0; root < count; root++) {
        GLOBAL uint *row = deps + root*stride;
        for (uint j = 0; j < stride; j++) row[j] = 0;
        // All storage is ready before any module init runs. An imported
        // module's init must precede that of the importing module.
        Function entry = b.functions[ids[root]];
        if (entry.kind == ModuleInit) {
            // Traverse files even in modules without an init function.
            GLOBAL uchar *reachable = (GLOBAL uchar *)(deps + count*stride);
            uint files = b.state->file_count;
            for (uint k = 0; k < files; k++)
                reachable[k] = file_module(b, k) == file_module(b, entry.file);
            bool changed = true;
            while (changed) {
                changed = false;
                for (uint k = 0; k < files; k++) {
                    if (reachable[k] != 1) continue;
                    reachable[k] = 2;
                    uint i = imports_begin(b, k);
                    while (word(b, i, "import")) {
                        uint mod = import_info(b, i)[ImportModule];
                        for (uint m = 0; m < files; m++) {
                            if (!reachable[m] && file_module(b, m) == mod) {
                                reachable[m] = 1;
                                changed = true;
                            }
                        }
                        i = import_info(b, i)[ImportNext];
                    }
                }
            }
            for (uint j = 0; j < count; j++) {
                Function dep = b.functions[ids[j]];
                if (dep.kind == StartupDecl || (j != root && reachable[dep.file]))
                    row[j/32] |= 1u << (j%32);
            }
            continue;
        }
        uint top = 1;
        work[0] = ids[root];
        while (top) {
            Function f = b.functions[work[--top]];
            for (uint j = 0; j < f.words; j++) {
                uint v = b.code[f.base+j];
                if (v == Literal) {
                    j += b.code[f.base+j+1] & 0x3ffffff;
                    continue;
                }
                if ((v & 0xfc000000) != Call) continue;
                uint id = v - Call;
                if (id >= n || seen[id] == root+1) continue;
                seen[id] = root+1;
                if (b.functions[id].kind == StartupDecl) {
                    uint slot = b.functions[id].second;
                    row[slot/32] |= 1u << (slot%32);
                } else if (!b.functions[id].external) work[top++] = id;
            }
        }
    }
    // Reuse the traversal scratch as a bitset of completed slots. Publish
    // each round together to retain declaration order among ready entries.
    for (uint j = 0; j < stride; j++) seen[j] = 0;
    // Resume each row at its first unresolved word. Earlier words remain
    // satisfied, even for a long chain that releases one slot per round.
    for (uint i = 0; i < count; i++) work[i] = 0;
    for (uint done = 0; done < count;) {
        uint before = done, pending = 0;
        for (uint i = 0; i < count; i++) {
            uint j = work[i];
            if (j == stride) continue;
            while (j < stride && !(deps[i*stride+j] & ~seen[j])) j++;
            work[i] = j;
            if (j != stride) { pending = i; continue; }
            order[done++] = ids[i];
        }
        if (before == done) return fail(b, b.functions[ids[pending]].body, 20);
        for (uint i = before; i < done; i++) {
            uint slot = b.functions[order[i]].second;
            seen[slot/32] |= 1u << (slot%32);
        }
    }
}

// Restoring more than 255 slots needs an additional page-scaled add.
GPU uint startup_words(uint count) {
    return count ? 6 + 2*count + uint(count >= 256) : 0;
}

// The entry wrapper owns one zeroed value/state pair per call initializer.
// x28 is callee-saved on Darwin. Restore it and preserve main's exit status.
GPU void write_startup(Input b, uint count) {
    GLOBAL uint *text = b.object + HeaderWords;
    uint n = b.state->count;
    uint scratch = HeaderWords + startup_words(count) + 2*count + 2*n +
                   count*((count+31)/32) + (b.state->file_count+3)/4;
    if (scratch > b.state->object_bytes / 4) return fail(b, 0, 11);
    GLOBAL uint *order = text + startup_words(count);
    order_startup(b, count, order);
    if (b.state->error) return;
    uint pc = 0;
    text[pc++] = 0xa9bf7bfc; // stp x28, x30, [sp, #-16]!
    for (uint i = 0; i < count; i++) text[pc++] = 0xa9bf7fff; // stp xzr, xzr, [sp, #-16]!
    text[pc++] = 0x910003fc; // mov x28, sp
    for (uint i = 0; i < count; i++) {
        text[pc] = Call | (b.functions[order[i]].offset - pc);
        pc++;
    }
    text[pc] = Call | (b.functions[b.state->entry].offset - pc);
    pc++;
    if (count >= 256) text[pc++] = 0x914003ff | ((count >> 8) << 10); // add sp, sp, #pages, lsl #12
    text[pc++] = 0x910003ff | ((count & 255) << 14); // remaining slots
    text[pc++] = 0xa8c17bfc; // ldp x28, x30, [sp], #16
    text[pc] = 0xd65f03c0;
}

// Main-module bodies and startup code are roots. Follow emitted references
// to imported bodies and generic instances using the former name table.
GPU_NOINLINE void select_functions(Input b) {
    uint n = b.state->count;
    GLOBAL uint *work = b.object;
    if (n > b.state->object_bytes/4) return fail(b, 0, 11);
    uint top = 0;
    for (uint i = 0; i < n; i++) {
        GLOBAL Function &f = b.functions[i];
        bool root = !f.specialization && (!file_module(b, f.file) ||
                    f.kind == StartupDecl || f.kind == ModuleInit);
        f.offset = uint(root);
        if (root && f.words) work[top++] = i;
    }
    while (top) {
        Function f = b.functions[work[--top]];
        if (f.error) continue;
        for (uint j = 0; j < f.words; j++) {
            uint op = b.code[f.base+j];
            if (op == Literal) {
                j += b.code[f.base+j+1] & 0x3ffffff;
                continue;
            }
            uint id;
            if ((op & 0xfc000000) == Call) id = op - Call;
            else if ((op & 0xffff0000) == AddressLow) id = op & 65535;
            else continue;
            if (id >= n) return fail(b, f.body, 9);
            GLOBAL Function &target = b.functions[id];
            if (target.offset) continue;
            target.offset = 1;
            work[top++] = id;
        }
    }
    // Imported C declarations can refer to unavailable compiler intrinsics.
    // Keep symbol numbers contiguous after dropping unreferenced declarations.
    uint symbol = BuiltinSymbols;
    for (uint i = 0; i < n; i++) {
        GLOBAL Function &f = b.functions[i];
        if (!f.offset) {
            f.words = f.error = f.reloc_count = 0;
            f.external = 0;
        } else if (f.external >= BuiltinSymbols && f.kind != AtomicPointerOp) {
            f.external = ushort(symbol++);
        }
    }
}

// Each lane computes relative offsets for one contiguous range. Keep main
// first and preserve declaration order for diagnostics and relocations.
struct Layout {
    uint words, relocs, symbols, strings, inputs, failed;
};

GPU Layout measure_macho(Input b, uint begin, uint end) {
    GLOBAL State &st = *b.state;
    Layout part = {};
    for (uint i = begin; i < end; i++) {
        uint id = i == 0 ? st.entry : i == st.entry ? 0 : i;
        GLOBAL Function &f = b.functions[id];
        if (f.kind == LinkInput) { part.inputs++; continue; }
        if (f.external) {
            if (f.external < BuiltinSymbols || f.kind == AtomicPointerOp) continue;
            Token name = b.tokens[f.name];
            part.strings += (f.kind == PollRevents || f.kind == CachePublish || f.kind == WorkerFree) ? 6 :
                            f.kind == SignalBinding ? 8 : name.end - name.start + 2;
            part.symbols++;
            continue;
        }
        if (f.error) {
            part.failed = id+1;
            break;
        }
        f.offset = part.words;
        part.words += f.words;
        f.reloc_start = part.relocs;
        part.relocs += f.reloc_count;
    }
    return part;
}

GPU void relocate_range(Input b, uint begin, uint end, Layout base) {
    for (uint i = begin; i < end; i++) {
        uint id = i == 0 ? b.state->entry : i == b.state->entry ? 0 : i;
        GLOBAL Function &f = b.functions[id];
        if (f.external || f.kind == LinkInput) continue;
        f.offset += base.words;
        f.reloc_start += base.relocs;
    }
}

GPU void layout_macho(Input b, Layout total) {
    GLOBAL State &st = *b.state;
    GLOBAL uint *out = b.object;
    uint initializers = st.size, nrel = total.relocs, symbols = BuiltinSymbols + total.symbols;
    uint string_bytes = 54 + total.strings, inputs = total.inputs, words = total.words;
    for (uint j = 7; j < BuiltinSymbols; j++) {
        LITERAL const char *name = runtime_symbol(j);
        string_bytes += 2;
        while (*name++) string_bytes++;
    }
    // BL immediates are signed 26-bit word offsets.
    if (words > (1u << 25)) { st.error = 11; return; }
    uint rel = (HeaderWords + words + 1) & ~1u;
    uint sym = rel + 2*nrel, str = sym + symbols*4;
    string_bytes = (string_bytes + 7) & ~7u;
    if (str + string_bytes/4 + 2*inputs > st.object_bytes / 4) { st.error = 11; return; }
    if (initializers) {
        write_startup(b, initializers);
        if (st.error) return;
    }
    if (words & 1) out[HeaderWords+words] = 0;

    for (uint i = 0; i < HeaderWords; i++) out[i] = 0;
    out[0] = 0xfeedfacf;
    out[1] = 0x0100000c; // CPU_TYPE_ARM64
    out[3] = 1;
    out[4] = 4;
    out[5] = 4*(HeaderWords-8);
    out[8] = 0x19; out[9] = 152; // LC_SEGMENT_64
    out[16] = out[20] = 4*words;
    out[18] = 4*HeaderWords;
    out[22] = out[23] = 7;
    out[24] = 1;
    out[26] = 0x65745f5f; out[27] = 0x7478; // __text
    out[30] = 0x45545f5f; out[31] = 0x5458; // __TEXT
    out[36] = 4*words;
    out[38] = 4*HeaderWords;
    out[39] = 2;
    out[40] = 4*rel;
    out[41] = nrel;
    out[42] = 0x80000400;
    out[46] = 0x32; out[47] = 24; // LC_BUILD_VERSION
    out[48] = 1; out[49] = 11 << 16;
    out[52] = 2; out[53] = 24; // LC_SYMTAB
    out[54] = 4*sym; out[55] = symbols;
    out[56] = 4*str; out[57] = string_bytes;
    out[58] = 0xb; out[59] = 80; // LC_DYSYMTAB
    out[63] = 1; out[64] = 1; out[65] = symbols - 1;

    for (uint i = sym; i < str + string_bytes/4; i++) out[i] = 0;
    out[sym] = 1; out[sym+1] = 0x10f; // _main, N_SECT | N_EXT
    out[sym+4] = 7; out[sym+5] = 1;
    out[sym+8] = 13; out[sym+9] = 1;
    out[sym+12] = 21; out[sym+13] = 1;
    out[sym+16] = 29; out[sym+17] = 1;
    out[sym+20] = 37; out[sym+21] = 1;
    out[sym+24] = 45; out[sym+25] = 1;
    LITERAL const char *names = "\0_main\0_puts\0_printf\0_malloc\0_strcmp\0_strlen\0___error";
    GLOBAL uchar *bytes = (GLOBAL uchar *)(out+str);
    for (uint i = 0; i < 54; i++) bytes[i] = names[i];
    uint pos = 54;
    for (uint j = 7; j < BuiltinSymbols; j++) {
        out[sym+4*j] = pos;
        out[sym+4*j+1] = 1;
        bytes[pos++] = '_';
        LITERAL const char *name = runtime_symbol(j);
        while (*name) bytes[pos++] = *name++;
        bytes[pos++] = 0;
    }
    for (uint i = 0; i < st.count; i++) {
        Function f = b.functions[i];
        if (f.external < BuiltinSymbols || f.kind == AtomicPointerOp) continue;
        Token name = b.tokens[f.name];
        out[sym+4*f.external] = pos;
        out[sym+4*f.external+1] = 1; // N_UNDF | N_EXT
        bytes[pos++] = '_';
        if (f.kind == PollRevents || f.kind == CachePublish || f.kind == SignalBinding || f.kind == WorkerFree) {
            LITERAL const char *symbol = f.kind == PollRevents ? "poll" : f.kind == CachePublish ? "link" :
                                         f.kind == WorkerFree ? "free" : "signal";
            while (*symbol) bytes[pos++] = *symbol++;
        } else for (uint j = name.start; j < name.end; j++) bytes[pos++] = b.src[j];
        bytes[pos++] = 0;
    }
    st.size = 4*str + string_bytes;
    // On success pos counts pairs of source offsets after the Mach-O bytes.
    st.pos = inputs;
    if (inputs) {
        uint cursor = st.size / 4;
        for (uint i = 0; i < st.count; i++) {
            Function f = b.functions[i];
            if (f.kind != LinkInput) continue;
            out[cursor++] = f.body;
            out[cursor++] = f.end;
        }
    }
}

// Each worker owns disjoint text and relocation slices. Mach-O orders
// relocations by descending PC, so fill them backwards from LC_SYMTAB.
GPU void write_function(Input b, uint id) {
    Function f = b.functions[id];
    GLOBAL uint *out = b.object;
    uint r = out[54] / 4 - 2*f.reloc_start;
    uint skip = 0;
    for (uint j = 0; j < f.words; j++) {
        uint v = b.code[f.base+j], pc = f.offset + j;
        if (skip) skip--;
        else if (v == Literal) skip = b.code[f.base+j+1] & 0x3ffffff;
        else if ((v & 0xffff0000) == AddressLow || (v & 0xffff0000) == AddressHigh) {
            bool high = (v & 0xffff0000) == AddressHigh;
            uint adr = pc - (high ? 2u : 1u);
            uint delta = (b.functions[v & 65535].offset - adr) * 4;
            uint part = high ? delta >> 16 : delta & 65535;
            v = (high ? 0x72a00009 : 0x52800009) | (part << 5); // movk/movz w9
        } else if ((v & 0xfc000000) == Call || (v >= CallPuts && v <= CallMutexInit)) {
            uint symbol = v >= CallPuts ? v - CallPuts + 1 : b.functions[v-Call].external;
            if (symbol) {
                r -= 2;
                out[r] = 4*pc;
                out[r+1] = 0x2d000000 | symbol;
                v = Call;
            } else v = Call | ((b.functions[v-Call].offset - pc) & 0x3ffffff);
        }
        out[HeaderWords+pc] = v;
    }
}
