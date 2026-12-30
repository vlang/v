// MH_OBJECT, one __TEXT,__text section, no subsections-via-symbols.
// Local calls are PC relative within that single atom. External
// references need ARM64_RELOC_BRANCH26 entries.
enum { HeaderWords = 78 }; // 32 bytes + 152 + 24 + 24 + 80

GPU void layout_macho(Input b) {
    GLOBAL State &st = *b.state;
    GLOBAL uint *out = b.object;
    uint words = 0, nrel = 0, symbols = 6, string_bytes = 45;
    for (uint i = 0; i < st.count; i++) {
        uint id = i == 0 ? st.entry : i == st.entry ? 0 : i;
        GLOBAL Function &f = b.functions[id];
        if (f.external) {
            if (f.external < 6) continue;
            Token name = b.tokens[f.name];
            string_bytes += name.end - name.start + 2;
            symbols++;
            continue;
        }
        if (f.error) {
            st.error = f.error;
            st.pos = f.pos;
            return;
        }
        f.offset = words;
        words += f.words;
        f.reloc_start = nrel;
        nrel += f.reloc_count;
    }
    // BL immediates are signed 26-bit word offsets.
    if (words > (1u << 25)) { st.error = 11; return; }
    uint rel = (HeaderWords + words + 1) & ~1u;
    uint sym = rel + 2*nrel, str = sym + symbols*4;
    string_bytes = (string_bytes + 7) & ~7u;
    if (str + string_bytes/4 > st.object_bytes / 4) { st.error = 11; return; }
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
    LITERAL const char *names = "\0_main\0_puts\0_printf\0_malloc\0_strcmp\0_strlen";
    GLOBAL uchar *bytes = (GLOBAL uchar *)(out+str);
    for (uint i = 0; i < 45; i++) bytes[i] = names[i];
    uint pos = 45;
    for (uint i = 0; i < st.count; i++) {
        Function f = b.functions[i];
        if (f.external < 6) continue;
        Token name = b.tokens[f.name];
        out[sym+4*f.external] = pos;
        out[sym+4*f.external+1] = 1; // N_UNDF | N_EXT
        bytes[pos++] = '_';
        for (uint j = name.start; j < name.end; j++) bytes[pos++] = b.src[j];
        bytes[pos++] = 0;
    }
    st.size = 4*str + string_bytes;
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
        } else if ((v & 0xfc000000) == Call || (v >= CallPuts && v <= CallStrlen)) {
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
