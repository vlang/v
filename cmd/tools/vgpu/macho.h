// MH_OBJECT, one __TEXT,__text section, no subsections-via-symbols.
// Local calls are PC relative within that single atom. Only libSystem
// references need ARM64_RELOC_BRANCH26 entries.
enum { HeaderWords = 78 }; // 32 bytes + 152 + 24 + 24 + 80

GPU void layout_macho(Input b) {
    GLOBAL State &st = *b.state;
    GLOBAL uint *out = b.object;
    uint words = 0, nrel = 0;
    for (uint i = 0; i < st.count; i++) {
        uint id = i == 0 ? st.entry : i == st.entry ? 0 : i;
        GLOBAL Function &f = b.functions[id];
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
    uint rel = (HeaderWords + words + 1) & ~1u;
    uint sym = rel + 2*nrel, str = sym + 12;
    if (str + 6 > st.object_bytes / 4) { st.error = 11; return; }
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
    out[54] = 4*sym; out[55] = 3;
    out[56] = 4*str; out[57] = 24;
    out[58] = 0xb; out[59] = 80; // LC_DYSYMTAB
    out[63] = 1; out[64] = 1; out[65] = 2;

    for (uint i = sym; i < str+6; i++) out[i] = 0;
    out[sym] = 1; out[sym+1] = 0x10f; // _main, N_SECT | N_EXT
    out[sym+4] = 7; out[sym+5] = 1;
    out[sym+8] = 13; out[sym+9] = 1;
    LITERAL const char *names = "\0_main\0_puts\0_printf";
    GLOBAL uchar *bytes = (GLOBAL uchar *)(out+str);
    for (uint i = 0; i < 21; i++) bytes[i] = names[i];
    st.size = 4*(str+6);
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
        else if ((v & 0xfc000000) == Call)
            v = Call | ((b.functions[v-Call].offset - pc) & 0x3ffffff);
        else if (v == CallPuts || v == CallPrintf) {
            r -= 2;
            out[r] = 4*pc;
            out[r+1] = 0x2d000000 | (v == CallPuts ? 1 : 2);
            v = Call;
        }
        out[HeaderWords+pc] = v;
    }
}
