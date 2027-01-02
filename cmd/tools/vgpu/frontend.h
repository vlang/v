// Shared device code. All indices are 32-bit and relative to the batch.
struct State {
    uint error, pos, size, count, file_count, capacity, object_bytes, entry;
};
struct Token {
    uint start, end, kind;
};
// Structs reuse the variadic function bit for @[params].
enum FunctionAttribute {
    NoReturn = 1,
    RequiresUnsafe = 2,
    EmbedsError = 4,
    PackedArgs = 8,
    PointerVarargs = 16,
    ParamsStruct = PointerVarargs,
    EmbedsRecord = 32,
    NoInit = 64,
    Disabled = 128
};
// AArch64 scaled loads address 4096 words of eight bytes each. Each
// initializer needs a value and a state word relative to x28.
enum { MaxStartup = 2048 };
struct Function {
    uint name, file, body, end;
    uint mut_args;
    ushort external, argc, error, second;
    uchar specialization, modifiers, attributes, kind;
    uint base, limit, words, offset, pos, reloc_count, reloc_start;
    uint result;
};
static_assert(sizeof(Token) == 12 && sizeof(Function) <= 64 && sizeof(State) == 32,
              "device buffer layout changed");
// The optional '?' or '!' token fits in six bits. Keep two flags
// alongside it so the declaration still fits in 64 bytes.
// A struct uses the second one for default values with calls.
enum { Exported = 128, HasCVariant = 64, CallDefaults = 64 };
GPU bool is_exported(Function f) { return f.modifiers & Exported; }
GPU uint error_kind(Function f) { return f.modifiers & 63; }

struct Input {
    GLOBAL uchar *src;
    GLOBAL uint *files;
    GLOBAL State *state;
    GLOBAL Token *tokens;
    GLOBAL Function *functions;
    GLOBAL uint *code;
    GLOBAL uint *object;
};

enum Kind {
    Eof = 0, Name = 256, Number, FloatLit, StringLit, EmbedLit, RuneLit, Bad, Declare, Eq, Ne, Le, Ge,
    Inc, Dec, AddAssign, SubAssign, OrAssign, AndAssign, And, Or, Append, ShiftRight, Arrow,
    MulAssign, DivAssign, ModAssign, XorAssign, ShlAssign, ShrAssign, UshrAssign, UShiftRight
};

GPU bool digit(uint c) { return c >= '0' && c <= '9'; }
GPU uint hex_digit(uint c) {
    if (digit(c)) return c - '0';
    c |= 32;
    return c >= 'a' && c <= 'f' ? c - 'a' + 10 : 16;
}
GPU bool letter(uint c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
}

// Start after /* and leave p just past the matching */.
GPU bool skip_block_comment(GLOBAL uchar *s, LOCAL uint &p, uint end) {
    uint depth = 1;
    while (p < end) {
        if (s[p] == '/' && s[p+1] == '*') { depth++; p += 2; }
        else if (s[p] == '*' && s[p+1] == '/') {
            p += 2;
            if (!--depth) return true;
        } else p++;
    }
    return false;
}

// A quote inside a braced interpolation belongs to the expression. Keep
// the whole string in one token even when only indexing declarations.
// Zero on the stack denotes an ordinary brace. A quote resumes a string.
GPU_NOINLINE bool skip_interpolation(GLOBAL uchar *s, LOCAL uint &p, uint end) {
    uint resume[32], depth = 0, quote = 0;
    while (p < end) {
        uint c = s[p++];
        if (quote) {
            if (c == '\\' && p < end) p++;
            else if (c == quote) quote = 0;
            else if (c == '$' && quote != '`' && s[p] == '{') {
                if (depth == 32) return false;
                resume[depth++] = quote;
                quote = 0;
                p++;
            }
        } else if (c == '}') {
            if (!depth) return true;
            quote = resume[--depth];
        } else if (c == '{') {
            if (depth == 32) return false;
            resume[depth++] = 0;
        } else if (c == '/' && s[p] == '/') {
            while (p < end && s[p] != '\n') p++;
        } else if (c == '/' && s[p] == '*') {
            p++;
            if (!skip_block_comment(s, p, end)) return false;
        } else if (c == '\'' || c == '"' || c == '`') quote = c;
        else if (c == 'r' && (s[p] == '\'' || s[p] == '"')) {
            uint raw = s[p++];
            while (p < end && s[p] != raw) p++;
            if (p == end) return false;
            p++;
        } else if (letter(c)) {
            while (letter(s[p]) || digit(s[p])) p++;
        }
    }
    return false;
}

// Read one token from p. Zero stands for blanks and comments.
GPU_NOINLINE uint scan_token(GLOBAL uchar *s, LOCAL uint &p, uint end) {
    uint c = s[p++], k = c;
    if (c == ' ' || c == '\n' || c == '\t' || c == '\r') return 0;
    if (c == '/' && s[p] == '/') {
        while (p < end && s[p] != '\n') p++;
        return 0;
    }
    if (c == '/' && s[p] == '*') {
        p++;
        if (skip_block_comment(s, p, end)) return 0;
        k = Bad;
    } else if (c == 'r' && (s[p] == '\'' || s[p] == '"')) {
        uint quote = s[p++];
        while (p < end && s[p] != quote) p++;
        k = p < end ? StringLit : Bad;
        if (p < end) p++;
    } else if (letter(c)) {
        while (letter(s[p]) || digit(s[p])) p++;
        k = Name;
    } else if (c == '.' && digit(s[p]) && p > 1 && (s[p-2] <= ' ' || s[p-2] == '(' || s[p-2] == '[' || s[p-2] == '-')) {
        // .5 after an operand would be a member.
        k = FloatLit;
        while (digit(s[p]) || s[p] == '_') p++;
        if (s[p] == 'e' || s[p] == 'E') {
            p++;
            if (s[p] == '+' || s[p] == '-') p++;
            while (digit(s[p])) p++;
        }
    } else if (digit(c)) {
        k = Number;
        if (c == '0' && s[p] == 'x') {
            p++;
            while (hex_digit(s[p]) < 16 || s[p] == '_') p++;
        } else if (c == '0' && s[p] == 'b') {
            p++;
            while (s[p] == '0' || s[p] == '1' || s[p] == '_') p++;
        } else {
            bool octal = c == '0' && s[p] == 'o';
            if (octal) p++;
            while (digit(s[p]) || s[p] == '_') p++;
            if (!octal && s[p] == '.' && digit(s[p+1])) {
                k = FloatLit;
                p++;
                while (digit(s[p]) || s[p] == '_') p++;
            }
            if (!octal && (s[p] == 'e' || s[p] == 'E')) {
                k = FloatLit;
                p++;
                if (s[p] == '+' || s[p] == '-') p++;
                while (digit(s[p])) p++;
            }
        }
    } else if (c == '\'' || c == '"' || c == '`') {
        while (p < end && s[p] != c) {
            if (s[p] == '$' && c != '`' && s[p+1] == '{') {
                p += 2;
                if (!skip_interpolation(s, p, end)) { p = end; break; }
                continue;
            }
            if (s[p] == '\\' && p + 1 < end) p++;
            p++;
        }
        k = p < end ? (c == '`' ? RuneLit : StringLit) : Bad;
        if (p < end) p++;
    } else if (c == 0) k = Bad;
    else if (c == '+' && s[p] == '+') { p++; k = Inc; }
    else if (c == '-' && s[p] == '-') { p++; k = Dec; }
    else if (c == '&' && s[p] == '&') { p++; k = And; }
    else if (c == '|' && s[p] == '|') { p++; k = Or; }
    else if (c == '<' && s[p] == '-') { p++; k = Arrow; }
    else if (c == '<' && s[p] == '<') { p++; k = Append; }
    else if (c == '>' && s[p] == '>') {
        p++;
        k = ShiftRight;
        if (s[p] == '>') { p++; k = UShiftRight; }
    }
    else if (s[p] == '=') {
        switch (c) {
            case ':': k = Declare; break;
            case '=': k = Eq; break;
            case '!': k = Ne; break;
            case '<': k = Le; break;
            case '>': k = Ge; break;
            case '+': k = AddAssign; break;
            case '-': k = SubAssign; break;
            case '|': k = OrAssign; break;
            case '&': k = AndAssign; break;
            case '*': k = MulAssign; break;
            case '/': k = DivAssign; break;
            case '%': k = ModAssign; break;
            case '^': k = XorAssign; break;
        }
        if (k != c) p++;
    }
    if ((k == Append || k == ShiftRight || k == UShiftRight) && s[p] == '=') {
        p++;
        k = k == Append ? ShlAssign : k == ShiftRight ? ShrAssign : UshrAssign;
    }
    return k;
}

// A file of n bytes occupies at most n tokens. The host reserves four
// additional slots for EOF and lookahead, so files can be lexed independently.
GPU uint tokenize(Input b, uint begin, uint end, LOCAL bool &conditional) {
    uint out = begin;
    for (uint p = begin; p < end;) {
        uint start = p, k = scan_token(b.src, p, end);
        if (!k) continue;
        if (k == '$') conditional = true;
        b.tokens[out++] = Token{start, p, k};
    }
    for (uint j = 0; j < 4; j++) b.tokens[out+j] = Token{end, end, Eof};
    return out;
}

// A string stays one token in the main stream. The tokens of its braced
// expressions follow the file's EOF tokens, from '{' to the matching '}'.
// Groups of strings nested in a group come after all the outer ones. Each group
// has at least two bytes more than its tokens, so this fits in the file's span and
// leaves its last slot for the bounds of the sorted outer groups.
GPU_NOINLINE void lex_interpolations(Input b, uint begin, uint out, uint end) {
    GLOBAL uchar *s = b.src;
    GLOBAL Token *t = b.tokens;
    uint first = out+4, tail = first, outer = 0;
    for (uint i = begin; ; i++) {
        if (i == out) {
            i = first;
            outer = tail;
        }
        if (outer && i >= tail) break;
        if (t[i].kind != StringLit || s[t[i].start] == 'r') continue;
        uint limit = t[i].end-1;
        for (uint p = t[i].start+1; p < limit;) {
            if (s[p] == '\\') p += 2;
            else if (s[p++] == '$' && s[p] == '{') {
                uint depth = 0;
                do {
                    uint start = p, k = scan_token(s, p, limit);
                    if (!k) continue;
                    if (k == '{') depth++;
                    if (k == '}') depth--;
                    t[tail++] = Token{start, p, k};
                } while (depth && p < limit);
            }
        }
    }
    if (tail > first) t[end+3] = Token{first, outer, Eof};
}

// Find the tokens of the interpolation whose '{' is at p. Return zero if there are none.
GPU_NOINLINE uint interpolation_group(Input b, uint file, uint p) {
    uint last = b.files[file+1]-1;
    Token bounds = b.tokens[last];
    uint lo = bounds.start, hi = bounds.end;
    while (lo < hi) {
        uint mid = (lo+hi)/2;
        if (b.tokens[mid].start < p) lo = mid+1;
        else hi = mid;
    }
    // The groups of nested strings are rare and unsorted.
    if (lo == bounds.end || b.tokens[lo].start != p)
        for (lo = bounds.end; lo < last && b.tokens[lo].start != p; lo++) {}
    return lo < last ? lo : 0;
}

// Keep the comparison loop out of the many keyword sites in the Metal kernels.
GPU bool token_word(Input b, Token t, LITERAL const char *s) {
    for (uint p = t.start; p < t.end; p++, s++)
        if (!*s || *s != b.src[p]) return false;
    return !*s;
}

GPU_NOINLINE bool word(Input b, uint i, LITERAL const char *s) {
    return token_word(b, b.tokens[i], s);
}

GPU uint type_predicate(Input b, uint caller, uint name, LOCAL uint &cursor, LOCAL bool &enabled);

// Whether a blank separated list has the word at the token.
GPU_NOINLINE bool listed_word(Input b, uint i, LITERAL const char *list) {
    Token t = b.tokens[i];
    while (*list) {
        uint p = t.start;
        while (p < t.end && *list == b.src[p]) { p++; list++; }
        if (p == t.end && *list <= ' ') return true;
        while (*list > ' ') list++;
        if (*list) list++;
    }
    return false;
}

// Return 2 for a name that V does not define. No C compiler builds the program,
// so the names of the compilers are off.
GPU uint target_flag(Input b, uint i) {
    if (listed_word(b, i, "macos darwin mac bsd posix unix arm64 aarch64 x64 little_endian")) return 1;
    return listed_word(b, i, "windows linux ios android termux freebsd openbsd netbsd dragonfly solaris qnx "
        "haiku serenity vinix plan9 wasm32_emscripten amd64 i386 x86 arm32 rv32 riscv32 rv64 riscv64 s390x ppc "
        "ppc64 ppc64le loongarch64 mips64 mips64el mips64le sparc64 wasm32 x32 big_endian debug prod test native "
        "js wasm tinyc gcc clang mingw msvc cplusplus freestanding syscalls prealloc autofree fast_math threads "
        "no_backtrace no_bounds_checking nofloat") ? 0 : 2;
}

// Whether a string literal has no prefix, escape or interpolation.
GPU_NOINLINE bool plain_text(Input b, uint literal) {
    Token t = b.tokens[literal];
    if (b.src[t.start] != '\'' && b.src[t.start] != '"') return false;
    for (uint i = t.start; i < t.end; i++) if (b.src[i] == '\\' || b.src[i] == '$') return false;
    return true;
}

// Whether two plain literals have the same contents. Their quotes can differ.
GPU_NOINLINE bool same_text(Input b, uint left, uint right) {
    Token x = b.tokens[left], y = b.tokens[right];
    if (x.end - x.start != y.end - y.start) return false;
    for (uint i = 1; i + 1 < x.end - x.start; i++) if (b.src[x.start+i] != b.src[y.start+i]) return false;
    return true;
}

// Target predicates describe the generated program, independently of the
// compute API. No optional build defines are set by the standalone driver.
GPU_NOINLINE uint select_branch(Input b, LOCAL uint &i, LOCAL uint &close, LOCAL uint &resume, uint caller = ~0u) {
    GLOBAL Token *t = b.tokens;
    uint cursor = i, first = 0;
    for (;;) {
        bool take = true, alternate = t[cursor].kind != '$';
        if (!alternate) {
            if (!word(b, cursor+1, "if")) return 7;
            cursor += 2;
            bool any = false;
            uint groups[32], depth = 0;
            for (;;) {
                bool negate = t[cursor].kind == '!';
                if (negate) cursor++;
                if (t[cursor].kind == '(') {
                    if (depth == 32) return 11;
                    // Save the outer disjunction, conjunction and group negation.
                    groups[depth++] = (uint(any) << 2) | (uint(take) << 1) | uint(negate);
                    any = false;
                    take = true;
                    cursor++;
                    continue;
                }
                bool enabled = false;
                uint key = cursor++;
                if (t[key].kind == '@' && word(b, cursor, "BACKEND")) {
                    // Only the name of this backend compares equal.
                    uint op = t[cursor+1].kind;
                    if ((op != Eq && op != Ne) || t[cursor+2].kind != StringLit) return 7;
                    enabled = (word(b, cursor+2, "'metal'") || word(b, cursor+2, "\"metal\"")) == (op == Eq);
                    cursor += 3;
                } else if (t[key].kind == StringLit && (t[cursor].kind == Eq || t[cursor].kind == Ne) &&
                           t[cursor+1].kind == StringLit) {
                    if (!plain_text(b, key) || !plain_text(b, cursor+1)) return 7;
                    bool same = same_text(b, key, cursor+1);
                    enabled = same == (t[cursor].kind == Eq);
                    cursor += 2;
                } else if (t[key].kind != Name) return 7;
                else if (caller != ~0u && word(b, cursor, "is")) {
                    uint err = type_predicate(b, caller, key, cursor, enabled);
                    if (err) return err;
                } else if (t[cursor].kind == '?') {
                    enabled = word(b, key, "new_int"); // int has 64 bits
                    cursor++;
                }
                else {
                    uint flag = target_flag(b, key);
                    if (flag > 1) return 9;
                    enabled = flag;
                }
                take = take && (enabled != negate);
                while (depth && t[cursor].kind == ')') {
                    uint outer = groups[--depth];
                    take = (outer & 2) && ((any || take) != bool(outer & 1));
                    any = outer & 4;
                    cursor++;
                }
                if (t[cursor].kind == Or) { any = any || take; take = true; }
                else if (t[cursor].kind != And) break;
                cursor++;
            }
            if (depth) return 7;
            take = take || any;
        }
        if (t[cursor].kind != '{') return 7;
        uint start = ++cursor, depth = 1;
        while (depth) {
            uint k = t[cursor++].kind;
            if (!k) return 6;
            if (k == '{') depth++;
            if (k == '}') depth--;
        }
        if (take && !first) { first = start; close = cursor-1; }
        if (alternate || t[cursor].kind != '$' || !word(b, cursor+1, "else")) break;
        cursor += 2;
    }
    resume = cursor;
    i = first ? first : resume;
    return 0;
}

GPU bool has_globals(Input b, uint i) {
    return b.tokens[i].kind == '@' && b.tokens[i+1].kind == '[' && word(b, i+2, "has_globals") &&
           b.tokens[i+3].kind == ']' && word(b, i+4, "module");
}

// Select file-scope declarations before building the type and import indexes.
// Compact only this file's tokens, preserving byte positions for diagnostics.
// Body workers handle statement and expression branches after numeric defaults.
GPU uint select_declarations(Input b, uint begin, uint end) {
    if (has_globals(b, begin)) begin += 4;
    GLOBAL Token *t = b.tokens;
    uint close[32], resume[32];
    uint i = begin, out = begin, braces = 0, depth = 0;
    while (t[i].kind) {
        if (depth && i == close[depth-1]) {
            i = resume[--depth];
            continue;
        }
        // The driver supplies no user defines. Keep the default token's
        // source span and let the ordinary expression parser handle casts.
        if (t[i].kind == '$' && word(b, i+1, "d") && t[i+2].kind == '(' &&
            t[i+3].kind == StringLit && t[i+4].kind == ',' &&
            t[i+5].kind == Number && t[i+6].kind == ')') {
            t[out++] = t[i+5];
            i += 7;
            continue;
        }
        if (!braces && t[i].kind == '$' && word(b, i+1, "if") &&
            (out == begin || t[out-1].kind != '=') && (out == begin || !word(b, out-1, "else"))) {
            uint last = 0, next = 0;
            if (depth == 32 || select_branch(b, i, last, next)) {
                t[out++] = Token{t[i].start, t[i].end, Bad};
                break;
            }
            if (last) {
                close[depth] = last;
                resume[depth++] = next;
            }
            continue;
        }
        if (t[i].kind == '{') braces++;
        if (t[i].kind == '}' && braces) braces--;
        if (out != i) t[out] = t[i];
        out++;
        i++;
    }
    for (uint j = 0; j < 4; j++) t[out+j] = Token{end, end, Eof};
    return out;
}

GPU void lex(Input b, uint begin, uint end) {
    bool conditional = false;
    uint last = tokenize(b, begin, end, conditional);
    if (conditional) last = select_declarations(b, begin, end);
    lex_interpolations(b, begin, last, end);
}

GPU_NOINLINE bool same_name(Input b, Token a, uint j) {
    Token z = b.tokens[j];
    if (a.end - a.start != z.end - z.start) return false;
    for (uint p = 0; p < a.end - a.start; p++)
        if (b.src[a.start + p] != b.src[z.start + p]) return false;
    return true;
}

GPU bool same(Input b, uint i, uint j) {
    return same_name(b, b.tokens[i], j);
}

GPU void fail(Input b, uint i, uint error) {
    b.state->error = error;
    b.state->pos = b.tokens[i].start;
}

// After the file offsets and sentinel, each file has a module ID. Zero
// denotes main. Other IDs are the first token of the import that requested
// the module. Appending files preserves token indices across dispatches.
// The high bit marks a .c.v input in both source readers.
GPU uint file_tag(Input b, uint file) {
    return b.files[b.state->file_count + 1 + file];
}

// Opaque inputs carry the requesting '$' token instead of a module ID.
// A paired .c.v input points to the earlier .v file instead of a module.
// Both file indices and token indices fit below bit 29 (32 MiB input cap).
enum { EmbedTag = 0x40000000u, PairedTag = 0x20000000u, NeedEmbed = 23, NeedRevision = 24, NeedLibrary = 25 };
GPU uint file_module(Input b, uint file) {
    uint tag = file_tag(b, file);
    if (tag & PairedTag) return file_tag(b, tag & (PairedTag-1));
    return tag & EmbedTag ? 0 : tag & 0x7fffffffu;
}

// The implicit builtin module uses its own module name token as its identity.
// Ordinary module IDs refer to import tokens in earlier files. Zero means that
// the program has not requested the module yet.
GPU_NOINLINE uint library_module(Input b) {
    for (uint file = b.state->file_count; file > 0; file--)
        if (file_tag(b, file-1) == b.files[file-1]+1) return b.files[file-1]+1;
    return 0;
}

GPU_NOINLINE bool library_file(Input b, uint file) {
    uint mod = library_module(b);
    return mod && file_tag(b, file) == mod;
}

GPU uint import_end(Input b, uint first) {
    while (b.tokens[first+1].kind == '.' && b.tokens[first+2].kind == Name) first += 2;
    return first;
}

// Keep the module identity and host path independent of the file-local alias.
GPU uint import_qualifier(Input b, uint last) {
    return word(b, last+1, "as") ? last+2 : last;
}

GPU bool same_import(Input b, uint first, uint last, uint other) {
    if (last-first != import_end(b, other)-other) return false;
    for (uint i = 0; i <= last-first; i += 2)
        if (!same(b, first+i, other+i)) return false;
    return true;
}

GPU uint imported_module(Input b, uint first) {
    uint last = import_end(b, first);
    for (uint file = 0; file < b.state->file_count; file++) {
        uint id = file_module(b, file);
        if (id && same_import(b, first, last, id)) return id;
    }
    return 0;
}

// Imports never emit instructions. Keep their resolved paths and file-local
// selections in the unused code range of the corresponding source tokens.
enum ImportWord { ImportNext, ImportModule, ImportQualifier, ImportSelections };
GPU GLOBAL uint *import_info(Input b, uint i) {
    return b.code + b.tokens[i].start * 8;
}

GPU uint imports_begin(Input b, uint file) {
    uint i = b.files[file];
    if (has_globals(b, i)) i += 4;
    return word(b, i, "module") ? i+2 : i;
}

GPU_NOINLINE uint qualifier_module(Input b, uint file, Token qualifier) {
    for (uint i = imports_begin(b, file); word(b, i, "import"); ) {
        GLOBAL uint *info = import_info(b, i);
        if (same_name(b, qualifier, info[ImportQualifier])) return info[ImportModule];
        i = info[ImportNext];
    }
    return 0;
}

GPU uint first_selection(Input b, uint file) {
    uint i = imports_begin(b, file);
    return word(b, i, "import") ? import_info(b, i)[ImportSelections] : 0;
}

GPU_NOINLINE uint selected_module(Input b, uint file, uint name) {
    for (uint i = first_selection(b, file); i; i = import_info(b, i)[ImportNext])
        if (same(b, name, i)) return import_info(b, i)[ImportModule];
    return 0;
}

GPU uint qualifier_module(Input b, uint file, uint qualifier) {
    return qualifier_module(b, file, b.tokens[qualifier]);
}

// Values use one general-purpose register. C strings are distinct from
// V strings so a V argument cannot accidentally cross the C boundary.
// Array depth occupies the high byte. Struct identity is the declaration
// index, so equal spellings in different modules remain distinct.
enum { JoinSymbol = 8, BuiltinSymbols = 16 };
GPU LITERAL const char *runtime_symbol(uint j) {
    switch (j) {
        case 1: return "writev";
        case 2: return "snprintf";
        case 3: return "malloc";
        case 4: return "memcmp";
        case 5: return "strlen";
        case 6: return "__error";
        case 7: return "pthread_create";
        case JoinSymbol: return "pthread_join";
        case 9: return "pthread_detach";
        case 10: return "dispatch_semaphore_create";
        case 11: return "dispatch_semaphore_wait";
        case 12: return "dispatch_semaphore_signal";
        case 13: return "pthread_mutex_init";
        case 14: return "dprintf";
        default: return "exit";
    }
}
enum Declaration {
    Plain,
    ConstantDecl,
    StartupDecl,
    Method,
    StaticMethod,
    IntegerAlias,
    StringAlias,
    ByteArrayAlias,
    EnumDecl,
    SumDecl,
    InterfaceDecl,
    InterfaceMethod,
    Signature,
    Variadic,
    LinkInput,
    ModuleInit,
    WorkerCreate,
    WorkerFree,
    ProcRusage,
    PollRevents,
    CachePublish,
    SignalBinding,
    StructDecl,
    RecordTemplate,
    FunctionTemplate,
    UnionDecl,
    IntrinsicOp,
    EmbeddedText,
    AliasPair,
    ReferenceAlias,
    RecordAlias,
    FloatBinding,
    ExitBinding
};
enum { EnumHeader = 2 }; // words in front of the table of an enum
GPU bool static_owner(uint kind) { return kind == StructDecl || kind == EnumDecl; }
GPU bool record_decl(uint kind) { return kind == StructDecl || kind == UnionDecl || kind == RecordAlias; }
enum ValueType {
    Void,
    Int,
    Bool,
    Str,
    CStr,
    Wide,
    U8,
    I8,
    I16,
    I32,
    U16,
    U32,
    U64,
    Nil,
    ErrorValue,
    OptionalError,
    NoneValue,
    TypeParam,
    RefParam,
    RawArray,
    SignalError,
    Timespec,
    OpaqueSlot,
    OptionalInt,
    OptionalWide,
    OptionalString,
    F32,
    F64,
    CTimespec,
    CTm,
    CTimeval,
    CTimebase,
    CStat,
    CDirent,
    CUtsname,
    CUtimbuf,
    CStatvfs,
    CTaskInfo,
    CIovec,
    Rune,
    AtomicSlot,
    CMutex,
    CCond,
    CRwLock,
    CRwLockAttr,
    CCondAttr,
    OptionalU64,
    OptionalU32,
    ISize,
    USize,
    Pthread,
    OptionalBool,
    ByteRefSlot,
    SumBase = 1 << 16, OptionalRecord = 1 << 17, SumRef = 3 << 16, CallbackBase = 1 << 18,
    StringAliasBase = CallbackBase + SumBase, HandlerBase = 1 << 19,
    OptionalEnum = HandlerBase + SumBase, OptionalSum = OptionalEnum + SumBase,
    OptionalArray = OptionalSum + SumBase, OptionalRecordArray = OptionalArray + 2 * SumBase,
    OptionalEnumArray = OptionalRecordArray + SumBase, OptionalAlias = OptionalEnumArray + SumBase,
    // Types are indexed before main, so a source enum cannot occupy the
    // last of the 65536 declaration ids. Use it for builtin.ChanState.
    EnumBase = 1 << 20, ChanState = EnumBase + 65535, InterfaceBase = 0x110000, ThreadBase = 0x120000, ChannelBase = 0x190000,
    MapBase = 1 << 21, MapChannelBase = 256, MapArrayFlag = 1 << 16,
    MapRecordFlag = 1 << 17, MapEnumFlag = 1 << 18, MapKeyUnit = 1 << 19,
    MapSpan = 4 * MapKeyUnit, NestedMapBase = MapBase + MapSpan,
    // The unused scalar slots after channel values encode i32 and i64 keys
    // without reducing the declaration id space for records and enums.
    I32Map = MapBase + MapChannelBase + 256, I32NestedMap = I32Map + 256,
    I64Map = I32NestedMap + 4 * 256, I64ArrayMap = I64Map + 256, I64MapEnd = I64ArrayMap + 256,
    // The unused array-of-scalar slots hold an inner map key, one array
    // bit for its value, and the low eight bits for the scalar type.
    MapListBase = MapArrayFlag + 256, MapListEnd = MapListBase + 4 * 512,
    // A second array dimension needs only the scalar element tag.
    MapRowsBase = MapListEnd,
    // The upper half of each scalar and scalar-array range is unused.
    // Store the record id for []&T here, or &T inside a nested map.
    // The array bit carries the high bit of the id in both forms.
    MapRefFlag = 1 << 15,
    SumRefMap = NestedMapBase + 4 * MapSpan, RecordRefMap = SumRefMap + 4 * SumBase,
    AliasMap = RecordRefMap + 4 * SumBase, AliasKeyMap = AliasMap + 4 * SumBase,
    // Scalar map values never use CStr. Reuse that tag for alias keys with named values.
    AliasPairMap = AliasKeyMap + (CStr - Int) * SumBase,
    // Reuse the previously empty slot before the first integer alias.
    AliasIntArrayMap = AliasKeyMap + U64 * SumBase,
    AliasUintMap = AliasIntArrayMap + SumBase,
    AliasBase = AliasUintMap + SumBase,
    // Integer aliases use one slot for int, then the contiguous Wide through U64 tags.
    Record = AliasBase + (2 + U64 - Wide) * SumBase, Reference = Record + SumBase, ArrayUnit = 1 << 24,
    // Rank 32 ends below 33 * ArrayUnit. Map pointers live above the
    // array range, so store just their map offset in this reserved rank.
    MapPointerList = 33 * ArrayUnit,
    // Dynamic rows need ten length bits and a record or sum declaration id.
    FixedRecordRows = 40 * ArrayUnit, FixedSumRows = FixedRecordRows + 4 * ArrayUnit,
    FixedRecordBase = 48 * ArrayUnit, FixedSumBase = FixedRecordBase + 16 * ArrayUnit,
    NestedChannelBase = ChannelBase + 256, ThreadMapBase = ThreadBase + 256,
    ByteArrayBase = ArrayUnit + (1 << 19), FixedUnit = 1 << 17,
    MatrixBase = ArrayUnit + Reference + SumBase, FixedBase = ArrayUnit + Reference + FixedUnit,
    FixedTags = 13, FixedEnd = FixedBase + FixedTags * FixedUnit,
    FixedSumRefBase = FixedSumBase + 16 * ArrayUnit, FixedRecordRefBase = FixedSumRefBase + 16 * ArrayUnit,
    Opaque = FixedRecordRefBase + 16 * ArrayUnit,
    IntPointer,
    I32Pointer,
    U32Pointer,
    U8Pointer,
    U64Pointer,
    I64Pointer,
    U16Pointer,
    U16PointerPointer,
    CStrPointer,
    VoidptrPointer,
    StringPointer,
    BoolPointer,
    F32Pointer,
    F64Pointer,
    I8Pointer,
    I16Pointer,
    RunePointer,
    TimespecPointer,
    CTmPointer,
    CTimevalPointer,
    CTimebasePointer,
    CStatPointer,
    CDirentPointer,
    CUtsnamePointer,
    CUtimbufPointer,
    CStatvfsPointer,
    CTaskInfoPointer,
    CIovecPointer,
    // V pointers carry declaration IDs. Named C pointers carry token indices.
    PthreadPointer,
    AliasPointer,
    RecordLink = AliasPointer + SumBase,
    MapPointer = RecordLink + SumBase,
    ArrayPointer = MapPointer + (AliasBase - MapBase),
    NamedPointer = ArrayPointer + 32u * ArrayUnit,
    // Token indices of C pointers end far below these. Element types without a tag above hold
    // their scalar type over the same length bits, or an enum or an array of scalars with 12 length bits.
    FixedScalarBase = 200u * ArrayUnit, FixedEnumBase = FixedScalarBase + ArrayUnit,
    FixedListBase = FixedEnumBase + 16u * ArrayUnit, FixedListEnd = FixedListBase + ArrayUnit,
    OptionalReference = FixedListEnd
};

GPU bool interface_type(uint type) { return type >= InterfaceBase && type < ThreadBase; }
GPU bool sum_value(uint type) { return type >= SumBase && type < OptionalRecord; }
GPU bool sum_ref(uint type) { return type >= SumRef && type < CallbackBase; }
GPU bool sum_type(uint type) { return sum_value(type) || sum_ref(type); }
GPU uint sum_id(uint type) { return type & 65535; }

GPU bool fixed_other(uint type) { return type >= FixedScalarBase && type < FixedListEnd; }
GPU bool array_type(uint type) { return (type >= ArrayUnit && type < Opaque) || fixed_other(type); }
// A named byte array keeps its declaration id for method lookup while
// using ordinary array slots for elements, length and iteration.
GPU bool named_bytes(uint type) { return type >= ByteArrayBase && type < ByteArrayBase + 65536; }
// Pack matrices in the gap after record reference arrays. Each scalar
// tag needs six column bits and five row bits. Flat arrays use 17 length bits.
static_assert(FixedBase % FixedUnit == 0, "fixed length bits overlap the element tag");
static_assert(MatrixBase + (FixedTags << 11) <= FixedBase && FixedEnd <= 2 * ArrayUnit,
              "array type overlap");
GPU bool matrix_type(uint type) { return type >= MatrixBase && type < MatrixBase + (FixedTags << 11); }

GPU bool fixed_rows(uint type) { return type >= FixedRecordRows && type < FixedRecordBase; }

// Fixed records, sums and their references use 12 length bits and a 16-bit declaration id.
GPU bool fixed_records(uint type) { return type >= FixedRecordBase && type < FixedSumBase; }
GPU bool fixed_sums(uint type) { return type >= FixedSumBase && type < FixedSumRefBase; }
GPU bool fixed_refs(uint type) { return type >= FixedSumRefBase && type < Opaque; }

GPU uint fixed_length(uint type) {
    if (fixed_rows(type)) return ((type >> 16) & 1023) + 1;
    if (type >= FixedRecordBase && type < Opaque) return ((type >> 16) & 4095) + 1;
    if (matrix_type(type)) return (type & 31) + 1;
    if (fixed_other(type))
        return (type < FixedEnumBase ? type & (FixedUnit-1) : type < FixedListBase ? (type - FixedEnumBase) >> 16 :
                (type - FixedListBase) >> 8) + 1;
    // Store length minus one below the element tag.
    return type >= FixedBase && type < FixedEnd ? (type & (FixedUnit-1)) + 1 : 0;
}

GPU uint fixed_tag(uint type) {
    switch (type) {
        case U8: return 1 * FixedUnit;
        case U64: return 2 * FixedUnit;
        case I32: return 3 * FixedUnit;
        case ThreadBase: return 4 * FixedUnit;
        case OpaqueSlot: return 5 * FixedUnit;
        case Str: return 6 * FixedUnit;
        case U16: return 7 * FixedUnit;
        case U32: return 8 * FixedUnit;
        case Bool: return 9 * FixedUnit;
        case I8: return 10 * FixedUnit;
        case F64: return 11 * FixedUnit;
        case USize: return 12 * FixedUnit;
        default: return 0;
    }
}

// The type of a fixed array of scalars, enums or arrays of scalars, or Void.
GPU_NOINLINE uint fixed_of(uint elem, uint count) {
    if (elem == Int || fixed_tag(elem)) return FixedBase + fixed_tag(elem) + count-1;
    if (elem == Wide || elem == I16 || elem == F32 || elem == Rune) return FixedScalarBase + elem * FixedUnit + count-1;
    if (count > 4096) return Void;
    if (elem >= EnumBase && elem < EnumBase + 65536) return FixedEnumBase + ((count-1) << 16) + (elem - EnumBase);
    if (elem > ArrayUnit && elem < ArrayUnit + 64) return FixedListBase + ((count-1) << 8) + (elem - ArrayUnit);
    return Void;
}

// Pointer tags lie outside the range of inline array element tags.
GPU uint element_tag(uint type) { return type == Opaque ? uint(OpaqueSlot) : type == U8Pointer ? uint(ByteRefSlot) : type; }
GPU uint array_of(uint type) { return ArrayUnit + element_tag(type); }

GPU_NOINLINE uint element_type(uint type) {
    if (type >= MapPointerList && type < MapPointerList + (AliasBase - MapBase))
        return MapPointer + (type - MapPointerList);
    if (fixed_rows(type)) return ArrayUnit + (type < FixedSumRows ? Record : SumBase) + (type & 65535);
    if (fixed_records(type)) return Record + (type & 65535);
    if (fixed_sums(type)) return SumBase + (type & 65535);
    if (fixed_refs(type)) return (type < FixedRecordRefBase ? SumRef : Reference) + (type & 65535);
    if (matrix_type(type))
        return FixedBase + ((type - MatrixBase) >> 11) * FixedUnit + ((type >> 5) & 63);
    if (type == ArrayUnit + OpaqueSlot) return Opaque;
    if (type == ArrayUnit + ByteRefSlot) return U8Pointer;
    if (fixed_other(type))
        return type < FixedEnumBase ? (type - FixedScalarBase) / FixedUnit :
               type < FixedListBase ? EnumBase + (type & 65535) : ArrayUnit + (type & 255);
    if (fixed_length(type)) {
        switch ((type - FixedBase) / FixedUnit) {
            case 1: return U8;
            case 2: return U64;
            case 3: return I32;
            case 4: return ThreadBase;
            case 5: return Opaque;
            case 6: return Str;
            case 7: return U16;
            case 8: return U32;
            case 9: return Bool;
            case 10: return I8;
            case 11: return F64;
            case 12: return USize;
            default: return Int;
        }
    }
    return named_bytes(type) ? U8 : type - ArrayUnit;
}

static_assert(OptionalAlias + SumBase <= EnumBase, "optional type overlap");
GPU bool optional_enum(uint type) { return type >= OptionalEnum && type < OptionalEnum + SumBase; }
GPU bool optional_sum(uint type) { return type >= OptionalSum && type < OptionalSum + SumBase; }
GPU bool optional_alias(uint type) { return type >= OptionalAlias && type < OptionalAlias + SumBase; }
GPU bool optional_reference(uint type) { return type >= OptionalReference && type < OptionalReference + SumBase; }
GPU bool boxed_optional(uint type) {
    return type == OptionalInt || type == OptionalWide || type == OptionalU64 || type == OptionalU32 || type == OptionalBool ||
           optional_enum(type) || optional_alias(type) || optional_reference(type);
}
// All optional values use a null pointer for none.
GPU_NOINLINE uint optional_payload(GLOBAL Function *decls, uint type) {
    uint id = type & 65535;
    switch (type & ~65535u) {
        case OptionalAlias: return decls[id].result;
        case OptionalSum: return SumBase + id;
        case OptionalEnum: return EnumBase + id;
        case OptionalRecord: return Record + id;
        case OptionalReference: return Reference + id;
        case OptionalArray:
        case OptionalArray + SumBase: return ArrayUnit + (type - OptionalArray);
        case OptionalRecordArray: return ArrayUnit + Record + id;
        case OptionalEnumArray: return ArrayUnit + EnumBase + id;
        default: break;
    }
    if (type == OptionalInt) return Int;
    if (type == OptionalWide) return Wide;
    if (type == OptionalU64) return U64;
    if (type == OptionalU32) return U32;
    if (type == OptionalBool) return Bool;
    if (type == OptionalString) return Str;
    if (type == OptionalError) return ErrorValue;
    return Void;
}
GPU bool callback_type(uint type) { return type >= CallbackBase && type < StringAliasBase; }
GPU bool string_alias(uint type) { return type >= StringAliasBase && type < StringAliasBase + SumBase; }
// Native handler results carry their signature but require an explicit cast before use.
GPU bool handler_type(uint type) { return type >= HandlerBase && type < OptionalEnum; }
GPU bool alias_pointer(uint type) { return type >= AliasPointer && type < RecordLink; }
GPU bool record_link(uint type) { return type >= RecordLink && type < MapPointer; }
GPU bool record_ref(uint type) { return type >= Reference && type < ArrayUnit; }
GPU bool pointer_type(uint type) {
    return type == CStr || callback_type(type) || handler_type(type) || type == SignalError ||
           record_ref(type) || sum_ref(type) || (type >= Opaque && type < OptionalReference && !fixed_other(type));
}
GPU uint record_id(uint type) { return type - (record_ref(type) ? Reference : Record); }
// Keep the alias id for signatures and method lookup. Only the original
// declaration owns the constructor and the field tokens in its module.
GPU uint record_origin(Input b, uint id) {
    return b.functions[id].kind == RecordAlias ? b.functions[id].body : id;
}
GPU bool enum_type(uint type) { return type >= EnumBase && type < EnumBase + 65536; }
// An alias retains its receiver id in the low 16 bits. Arithmetic can
// recover the scalar width without reading the declaration table.
GPU bool integer_alias(uint type) { return type >= AliasBase && type < Record; }
GPU_NOINLINE uint underlying_integer(uint type) {
    // Preserve platform types until a storage or arithmetic operation needs their width.
    if (type == ISize) return Wide;
    if (type == USize) return U64;
    if (!integer_alias(type)) return type;
    uint slot = (type - AliasBase) >> 16;
    return slot ? Wide + slot - 1 : Int;
}
GPU bool float_type(uint type) { return type == F32 || type == F64; }
GPU bool unsigned_type(uint type) {
    type = underlying_integer(type);
    return type == U8 || type == U16 || type == U32 || type == U64;
}
GPU bool signed_type(uint type) {
    type = underlying_integer(type);
    return type == Int || type == I32 || type == Wide || type == I8 || type == I16 || type == Rune;
}
GPU bool is_wide(uint type) {
    type = underlying_integer(type);
    return type == Int || type == Wide || type == U64 || type == F64;
}

// Keep the low 16 bits for a declaration id or scalar tag. Both handles
// occupy one slot and can themselves be stored in ordinary V arrays.
GPU bool thread_type(uint t) { return t >= ThreadBase && t < ChannelBase; }
GPU bool channel_type(uint t) { return t >= ChannelBase && t < MapBase; }
GPU uint handle_type(uint base, uint payload) {
    if (!payload) return base == ThreadBase ? base : Void;
    // A voidptr result fits the pthread return slot, but its type id
    // doesn't fit in the low 16 bits of the thread handle.
    if (base == ThreadBase && payload == Opaque) return ThreadBase + OpaqueSlot;
    // A map returns through the same slot as other pointers. Compress the
    // four standard key tags and scalar value into unused thread tags.
    if (base == ThreadBase && payload >= MapBase && payload < NestedMapBase) {
        uint value = (payload - MapBase) % MapKeyUnit;
        if (value >= 256 || (!signed_type(value) && !unsigned_type(value) && value != Str && value != Bool))
            return Void;
        return ThreadMapBase + ((payload - MapBase) / MapKeyUnit) * 256 + value;
    }
    bool array = array_type(payload);
    if (array) {
        if (fixed_length(payload)) return Void;
        payload -= ArrayUnit;
    }
    payload = underlying_integer(payload);
    uint kind = 0;
    if (payload >= Record && payload < Record + 65536) kind = 1;
    else if (record_ref(payload)) kind = 2;
    else if (enum_type(payload) && !array) kind = 3;
    else if (!signed_type(payload) && !unsigned_type(payload) && payload != Str && payload != Bool)
        return Void;
    return base + (array ? 0x40000 : 0) + (kind << 16) + (payload & 65535);
}

GPU uint handle_payload(uint t) {
    if (t == ThreadBase + OpaqueSlot) return Opaque;
    if (t >= ThreadMapBase && t < ThreadMapBase + 4 * 256)
        return MapBase + ((t - ThreadMapBase) >> 8) * MapKeyUnit + (t & 255);
    if (t >= NestedChannelBase && t < NestedChannelBase + 256)
        return ChannelBase + (t - NestedChannelBase);
    uint value = t - (thread_type(t) ? ThreadBase : ChannelBase);
    uint kind = (value >> 16) & 3;
    uint base = kind == 1 ? Record : kind == 2 ? Reference : kind == 3 ? EnumBase : 0;
    return (value & 0x40000 ? ArrayUnit : 0) + base + (value & 65535);
}

static_assert(I64MapEnd - MapBase <= MapRefFlag &&
              MapRowsBase + 256 <= MapArrayFlag + MapRefFlag, "map type overlap");

// Four key kinds share a value layout. The low 16 bits hold the scalar
// type or declaration id. The next three bits describe the value shape.
// Each outer key kind reserves a full MapSpan for its inner map, so
// indexing once recovers exactly the corresponding single-level type.
GPU uint map_key(Input b, uint type) {
    if (type >= I32Map && type < I64MapEnd) return type < I64Map ? I32 : Wide;
    // Alias key tags normally index an IntegerAlias or AliasPair. A struct
    // id instead identifies map[i64]Struct or map[i64]&Struct.
    if (type >= AliasKeyMap) {
        GLOBAL Function &decl = b.functions[type & 65535];
        return decl.kind == StructDecl ? Wide : decl.result;
    }
    // Reference maps have no array or nested-map flags. Each group
    // uses just two key bits above the declaration id.
    uint key = type >= SumRefMap ? ((type - SumRefMap) >> 16) & 3 :
               type >= NestedMapBase ? (type - NestedMapBase) / MapSpan : (type - MapBase) / MapKeyUnit;
    return key == 0 ? Str : key == 1 ? Int : key == 2 ? U32 : U64;
}

// A borrowed map uses the same one-word handle as the owning map. Keep
// its key and value types while distinguishing nil from an empty map.
GPU bool map_pointer(uint type) { return type >= MapPointer && type < ArrayPointer; }
GPU uint map_pointee(uint type) { return MapBase + (type - MapPointer); }

// Preserve rank and element identity, including imported record IDs.
GPU bool array_pointer(uint type) { return type >= ArrayPointer && type < NamedPointer; }
GPU uint array_pointee(uint type) { return ArrayUnit + (type - ArrayPointer); }
GPU uint array_address_type(uint type) {
    return type >= ArrayUnit && type < 33u * ArrayUnit && !fixed_length(type)
        ? ArrayPointer + (type - ArrayUnit) : Void;
}
GPU bool map_type(uint type) { return type >= MapBase && type < AliasBase; }
GPU bool record_ref_map(uint type) { return type >= RecordRefMap && type < AliasMap; }
GPU_NOINLINE uint map_value(Input b, uint type) {
    if (!map_type(type)) return Void;
    if (type >= I32Map && type < I64MapEnd) {
        if (type >= I64ArrayMap) return ArrayUnit + (type - I64ArrayMap);
        if (type >= I64Map) return type - I64Map;
        if (type < I32NestedMap) return type - I32Map;
        return MapBase + ((type - I32NestedMap) >> 8) * MapKeyUnit + (type & 255);
    }
    if (type >= AliasKeyMap) {
        // map[Alias]int always indexes an integer alias, never a struct.
        if (type < AliasKeyMap + SumBase && b.functions[type & 65535].kind == StructDecl)
            return Reference + (type - AliasKeyMap);
        if (type >= AliasUintMap) return USize;
        if (type >= AliasIntArrayMap) return ArrayUnit + Int;
        if (type >= AliasPairMap && type < AliasPairMap + SumBase) {
            Function pair = b.functions[type & 65535];
            return pair.kind == AliasPair ? pair.body : pair.result;
        }
        return Int + ((type - AliasKeyMap) >> 16);
    }
    if (type >= AliasMap) return b.functions[type & 65535].result;
    if (type >= RecordRefMap) return Reference + (type - RecordRefMap) % SumBase;
    if (type >= SumRefMap) return SumRef + sum_id(type);
    uint value = (type - MapBase) % MapKeyUnit;
    if (value < MapRecordFlag && (value & MapRefFlag)) {
        uint id = ((value & MapArrayFlag) >> 1) | (value & (MapRefFlag - 1));
        if (type >= NestedMapBase)
            return RecordRefMap + ((type - NestedMapBase) % MapSpan / MapKeyUnit) * SumBase + id;
        return ArrayUnit + Reference + id;
    }
    if (type >= NestedMapBase) return MapBase + (type - NestedMapBase) % MapSpan;
    if (value >= MapListBase && value < MapListEnd) {
        uint inner = value - MapListBase;
        return ArrayUnit + MapBase + (inner >> 9) * MapKeyUnit +
               (inner & 256 ? MapArrayFlag : 0) + (inner & 255);
    }
    if (value >= MapRowsBase && value < MapRowsBase + 256)
        return 2 * ArrayUnit + (value - MapRowsBase);
    // Only scalar values use this range without a record, array or enum flag.
    if (value >= MapChannelBase && value < MapChannelBase + 256)
        return ChannelBase + (value - MapChannelBase);
    uint flags = value & (MapRecordFlag | MapEnumFlag);
    uint base = flags == MapRecordFlag ? Record : flags == MapEnumFlag ? EnumBase : flags ? SumBase : 0;
    return (value & MapArrayFlag ? ArrayUnit : 0) + base + (value & 65535);
}

// Reuse the unfilled object buffer for an open-addressed name index.
// All body workers finish their lookups before layout overwrites it.
GPU uint table_size(Input b) {
    return min(b.state->capacity * 2, b.state->object_bytes / 4);
}

// A module scope is an import token index anywhere in the 32 MiB input.
// Keep both method namespaces above all module IDs, independent of array ranks.
enum { MethodScope = 1 << 25, StaticScope = MethodScope + SumBase };

GPU LITERAL const char *arithmetic_method(uint op) {
    switch (op) {
        case '+': return "+";
        case '-': return "-";
        case '*': return "*";
        case '/': return "/";
        case '%': return "%";
        default: return nullptr;
    }
}

// Compare a declared name with a literal prefix followed by a token.
GPU bool joined_name(Input b, LITERAL const char *prefix, uint n, Token a, uint name) {
    Token z = b.tokens[name];
    if (z.end - z.start != n + a.end - a.start) return false;
    for (uint p = 0; p < n; p++)
        if (b.src[z.start + p] != uint(prefix[p])) return false;
    for (uint p = 0; p < a.end - a.start; p++)
        if (b.src[z.start + n + p] != b.src[a.start + p]) return false;
    return true;
}

// Share the hash and probe loops across identifier and method lookups.
GPU_NOINLINE uint function_slot(Input b, Token t, uint mod, bool external, LITERAL const char *method = nullptr) {
    uint hash = external ? ~0u : mod, prefix = 0;
    // A literal name can precede the token, which is empty for a literal alone.
    if (method)
        for (; method[prefix]; prefix++) hash = (hash ^ method[prefix]) * 16777619u;
    for (uint p = t.start; p < t.end; p++) hash = (hash ^ b.src[p]) * 16777619u;
    uint n = table_size(b), slot = hash % n;
    for (uint probes = 0; probes < n; probes++) {
        uint entry = b.object[slot];
        if (!entry) return slot;
        Function f = b.functions[entry-1];
        bool matches = external == bool(f.external);
        if (!external && matches) {
            if (mod >= MethodScope) {
                bool is_static = mod >= StaticScope;
                Function owner = b.functions[mod - (is_static ? StaticScope : MethodScope)];
                matches = f.kind == (is_static ? StaticMethod : Method) &&
                          file_module(b, owner.file) == file_module(b, f.file) &&
                          same(b, f.name-2, owner.name);
            } else matches = f.kind != Method && f.kind != StaticMethod && file_module(b, f.file) == mod;
        }
        if (matches && (method ? joined_name(b, method, prefix, t, f.name) : same_name(b, t, f.name))) return slot;
        if (++slot == n) slot = 0;
    }
    return n;
}

GPU uint function_slot(Input b, uint name, uint mod, bool external) {
    return function_slot(b, b.tokens[name], mod, external);
}

// A qualified lookup must never fall back to a selection from another module.
GPU_NOINLINE uint visible_slot(Input b, uint file, uint name, uint mod, bool qualified) {
    uint slot = function_slot(b, name, mod, false);
    if (qualified || slot == table_size(b) || b.object[slot]) return slot;
    uint selected = selected_module(b, file, name);
    return selected ? function_slot(b, name, selected, false) : slot;
}

GPU_NOINLINE uint integer_type(Input b, uint i) {
    if (word(b, i, "int")) return Int;
    if (word(b, i, "i32")) return I32;
    if (word(b, i, "i64")) return Wide;
    if (word(b, i, "isize")) return ISize;
    if (word(b, i, "u8")) return U8;
    if (word(b, i, "i8")) return I8;
    if (word(b, i, "i16")) return I16;
    if (word(b, i, "u16")) return U16;
    if (word(b, i, "u32")) return U32;
    if (word(b, i, "u64")) return U64;
    if (word(b, i, "uint") || word(b, i, "usize")) return USize;
    return Void;
}

enum { PositionalField = 1u << 31 };

// Keep record and pointer tags in the same order. Other C records stay opaque.
GPU bool native_record(uint type) { return type >= CTimespec && type <= CIovec; }
GPU bool native_pointer(uint type) { return type >= TimespecPointer && type <= CIovecPointer; }

// The layouts that the Darwin arm64 ABI fixes: the C name, the size in bytes, and the fields that V
// declares, in its order, each with a code for the C and V types and the offset.
//   i i32    u u32    s u16    a u8    w i64    q u64    n int (a C long)
//   v uint for a 32-bit C field    z uint for a 64-bit one    c characters, whose value is their address
//   p voidptr
//   x reserved space of two i64 without a value
GPU_NOINLINE LITERAL const char *native_layout(uint record) {
    switch (record) {
        case CTimespec: return "timespec 16 tv_sec n0 tv_nsec n8 ";
        case CTm: return "tm 56 tm_sec i0 tm_min i4 tm_hour i8 tm_mday i12 tm_mon i16 tm_year i20 "
                         "tm_wday i24 tm_yday i28 tm_isdst i32 tm_gmtoff n40 ";
        case CTimeval: return "timeval 16 tv_sec w0 tv_usec i8 ";
        case CTimebase: return "mach_timebase_info_data_t 8 numer u0 denom u4 ";
        case CStat: return "stat 144 st_dev i0 st_mode s4 st_nlink s6 st_ino q8 st_uid u16 st_gid u20 st_rdev i24 "
                           "st_atime w32 st_atimensec w40 st_mtime w48 st_mtimensec w56 st_ctime w64 "
                           "st_ctimensec w72 st_birthtime w80 st_birthtimensec w88 st_size w96 st_blocks w104 "
                           "st_blksize i112 st_flags u116 st_gen u120 st_lspare i124 st_qspare x128 ";
        case CDirent: return "dirent 1048 d_ino q0 d_seekoff q8 d_reclen s16 d_namlen s18 d_type a20 d_name c21 ";
        case CUtsname: return "utsname 1280 sysname c0 nodename c256 release c512 version c768 machine c1024 ";
        case CUtimbuf: return "utimbuf 16 actime w0 modtime w8 ";
        case CTaskInfo: return "task_basic_info 40 resident_size q12 "; // packed to four bytes
        case CIovec: return "iovec 16 iov_base p0 iov_len z8 ";
        default: return "statvfs 64 f_bsize z0 f_frsize z8 f_blocks v16 f_bfree v20 f_bavail v24 ";
    }
}

// Darwin Mach port names are passed by value as unsigned 32-bit integers.
GPU bool mach_port_type(Input b, uint name) {
    return word(b, name, "host_t") || word(b, name, "task_t");
}

// Compare a token with the word of a layout at 'at', and move 'at' to the next word.
GPU_NOINLINE bool layout_word(Input b, uint name, LITERAL const char *layout, LOCAL uint &at) {
    Token t = b.tokens[name];
    uint p = t.start;
    bool equal = true;
    for (; layout[at] != ' '; at++) {
        equal = equal && p < t.end && b.src[p] == layout[at];
        p++;
    }
    at++;
    return equal && p == t.end;
}

GPU uint layout_number(LITERAL const char *layout, LOCAL uint &at) {
    uint number = 0;
    for (; layout[at] != ' '; at++) number = number * 10 + uint(layout[at] - '0');
    at++;
    return number;
}

GPU_NOINLINE uint native_record_type(Input b, uint name) {
    for (uint type = CTimespec; type <= CIovec; type++) {
        uint at = 0;
        if (layout_word(b, name, native_layout(type), at)) return type;
    }
    return Void;
}

GPU_NOINLINE uint native_size(uint type) {
    LITERAL const char *layout = native_layout(type);
    uint at = 0;
    while (layout[at++] != ' ');
    return layout_number(layout, at);
}

// The type code of a field, or zero. The name is a token, or PositionalField with the field's index.
GPU_NOINLINE uint native_field(Input b, uint type, uint name, LOCAL uint &offset) {
    LITERAL const char *layout = native_layout(type);
    uint at = 0, j = 0;
    while (layout[at++] != ' ');
    layout_number(layout, at);
    for (; layout[at]; j++) {
        bool found;
        if (name & PositionalField) {
            found = j == (name & ~PositionalField);
            while (layout[at++] != ' ');
        } else found = layout_word(b, name, layout, at);
        uint code = layout[at++];
        offset = layout_number(layout, at);
        if (found) return code;
    }
    return 0;
}

GPU uint native_field_type(uint code) {
    switch (code) {
        case 'i': return I32;
        case 'u': return U32;
        case 's': return U16;
        case 'a': return U8;
        case 'w': return Wide;
        case 'q': return U64;
        case 'n': return Int;
        case 'v': case 'z': return USize;
        case 'c': return CStr;
        case 'p': return Opaque;
        default: return Void;
    }
}

GPU_NOINLINE uint numeric_type(Input b, uint i) {
    if (word(b, i, "rune")) return Rune;
    if (word(b, i, "f32")) return F32;
    if (word(b, i, "f64")) return F64;
    return integer_type(b, i);
}

// Resolve a type name in the declaring file. Leave name on the final
// identifier so callers can consume both local and qualified spellings.
GPU_NOINLINE uint named_decl(Input b, LOCAL uint &name, uint file, bool member = false) {
    uint mod = file_module(b, file);
    // In Enum.member the first dot belongs to the value, not a module.
    bool qualified = b.tokens[name+1].kind == '.' && (!member || b.tokens[name+3].kind == '.');
    if (qualified) {
        mod = qualifier_module(b, file, name);
        if (!mod) return ~0u;
        name += 2;
    }
    if (b.tokens[name].kind != Name) return ~0u;
    uint slot = visible_slot(b, file, name, mod, qualified);
    if (slot == table_size(b) || !b.object[slot]) return ~0u;
    uint id = b.object[slot]-1;
    if (id >= b.state->count) return ~0u;
    Function decl = b.functions[id];
    if (file_module(b, decl.file) != file_module(b, file) && !is_exported(decl)) return ~0u;
    return id;
}

GPU uint fixed_element(Input b, LOCAL uint &i, uint file) {
    if (word(b, i, "bool")) return Bool;
    if (word(b, i, "thread")) return ThreadBase;
    if (word(b, i, "voidptr")) return OpaqueSlot;
    if (word(b, i, "string")) return Str;
    if (word(b, i, "char")) return U8;
    uint scalar = numeric_type(b, i);
    if (scalar || b.tokens[i].kind != Name) return scalar;
    uint id = named_decl(b, i, file);
    if (id == ~0u) return Void;
    Function alias = b.functions[id];
    if (alias.kind == StructDecl || alias.kind == SumDecl || alias.kind == EnumDecl) return alias.result;
    return alias.kind == IntegerAlias ? underlying_integer(alias.result) : Void;
}

GPU uint map_key_tag(Input b, uint i) {
    if (word(b, i, "string")) return 0;
    if (word(b, i, "int")) return 1;
    if (word(b, i, "u32")) return 2;
    if (word(b, i, "u64")) return 3;
    return 4;
}

GPU uint decimal_size(Input b, Token n) {
    if (n.kind != Number) return 0;
    uint count = 0;
    for (uint p = n.start; p < n.end; p++) {
        if (!digit(b.src[p])) return 0;
        count = count * 10 + b.src[p] - '0';
        if (count > FixedUnit) return 0;
    }
    return count;
}

GPU_NOINLINE uint parse_integer(Input b, uint i, uint type, bool negative, LOCAL ulong &value);

// A shift count can refer to an integer literal in the same module.
GPU bool shift_literal(Input b, uint file, uint i, LOCAL ulong &amount) {
    if (b.tokens[i].kind == Name) {
        uint slot = function_slot(b, i, file_module(b, file), false);
        if (slot == table_size(b) || !b.object[slot]) return false;
        Function bits = b.functions[b.object[slot]-1];
        if (bits.kind != ConstantDecl || bits.end != bits.body+1) return false;
        i = bits.body;
    }
    return b.tokens[i].kind == Number && !parse_integer(b, i, Int, false, amount);
}

// Return the token after the constant expression of a dimension, or zero for an array literal.
GPU uint dimension_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind != '[') return 0;
    uint first = i+1, count = 0, next = 0;
    while (t[++i].kind != ']') {
        uint k = t[i].kind;
        if (k != Name && k != Number && k != '.' && k != '+' && k != '-' && k != '*' && k != '/' && k != '%' &&
            k != '(' && k != ')' && k != Append && k != ShiftRight) return 0;
        count++;
    }
    next = i+1;
    if (count == 1 || (count == 3 && t[first].kind == Name && t[first+1].kind == '.')) return next;
    // An operator can also be part of an element. The type of an array follows without a space.
    uint k = t[next].kind;
    return count && t[next].start == t[i].end && (k == Name || k == '[' || k == '&') ? next : 0;
}

// Dimensions are needed during signature indexing, before constant bodies run, so evaluate the
// expression here. A named constant is an operand in parentheses with its own tokens.
struct Dimension { uint i, end, file, depth; };
GPU_NOINLINE uint fixed_dimension(Input b, uint i, uint file) {
    GLOBAL Token *t = b.tokens;
    Dimension outer[8];
    long values[12];
    uchar ops[12];
    uint calls = 0, depth = 0, count = 0, end = ++i;
    while (t[end].kind != ']') end++;
    bool operand = true;
    for (uint steps = 0; steps < 256; steps++) {
        uint k = i == end ? uint(')') : t[i].kind;
        if (operand) {
            if (depth == 12 || count == 12) return 0;
            if (k == '(') {
                ops[depth++] = '(';
                i++;
                continue;
            }
            if (k == Name) {
                uint id = named_decl(b, i, file);
                if (id == ~0u || b.functions[id].kind != ConstantDecl || calls == 8) return 0;
                outer[calls++] = Dimension{i+1, end, file, depth};
                i = b.functions[id].body;
                end = b.functions[id].end;
                file = b.functions[id].file;
                ops[depth++] = '(';
                continue;
            }
            ulong value = 0;
            if (k != Number || parse_integer(b, i, Int, false, value)) return 0;
            values[count++] = long(value);
            i++;
            operand = false;
            continue;
        }
        uint level = k == '+' || k == '-' ? 1 : k == ')' ? 0 : 2;
        while (depth && ops[depth-1] != '(' && (ops[depth-1] == '+' || ops[depth-1] == '-' ? 1u : 2u) >= level) {
            uint op = ops[--depth];
            long right = values[--count], left = values[count-1];
            if (((op == '/' || op == '%') && !right) || ((op == '<' || op == '>') && ulong(right) > 31)) return 0;
            left = op == '+' ? left + right : op == '-' ? left - right : op == '*' ? left * right :
                   op == '/' ? left / right : op == '%' ? left % right : op == '<' ? left << right : left >> right;
            if (left > 0xffffffffL || left < -0xffffffffL) return 0;
            values[count-1] = left;
        }
        if (level) {
            if (k != '+' && k != '-' && k != '*' && k != '/' && k != '%' && k != Append && k != ShiftRight) return 0;
            ops[depth++] = uchar(k == Append ? uint('<') : k == ShiftRight ? uint('>') : k);
            operand = true;
            i++;
        } else if (i < end) {
            if (!depth || (calls && depth-1 == outer[calls-1].depth)) return 0;
            depth--;
            i++;
        } else if (calls) {
            Dimension call = outer[--calls];
            if (--depth != call.depth) return 0;
            i = call.i;
            end = call.end;
            file = call.file;
        } else return !depth && values[0] > 0 && values[0] <= long(FixedUnit) ? uint(values[0]) : 0;
    }
    return 0;
}

// A template and its concrete record declarations form a one-based list.
// Before Mach-O layout reloc_start is free. Keep the link in the low 17 bits
// (up to 65536 declarations) and two seven-bit scalar tags above it.
enum { RecordLinkMask = (1 << 17) - 1 };
static_assert(USize < 128, "record type argument overflow");

GPU uint type_arguments(Input b, uint name) {
    GLOBAL Token *t = b.tokens;
    if (t[name+1].kind != '[' || t[name+2].kind != Name) return 0;
    if (t[name+3].kind == ']') return 3;
    return t[name+3].kind == ',' && t[name+4].kind == Name && t[name+5].kind == ']' ? 5 : 0;
}

GPU uint scalar_argument(Input b, uint i) {
    if (word(b, i, "bool")) return Bool;
    if (word(b, i, "string")) return Str;
    return numeric_type(b, i);
}

// Generic instances currently carry scalar tags only. Pointer branches stay inactive.
GPU uint type_predicate(Input b, uint caller, uint name, LOCAL uint &cursor, LOCAL bool &enabled) {
    Function f = b.functions[caller];
    if (!f.specialization || !same(b, name, f.name+2)) return 9;
    cursor++;
    if (b.tokens[cursor].kind == '$') {
        cursor++;
        uint type = f.specialization;
        enabled = (word(b, cursor, "int") && type != Bool && type != Str && !float_type(type)) ||
                  (word(b, cursor, "float") && float_type(type)) || (word(b, cursor, "string") && type == Str);
        if (!enabled && !listed_word(b, cursor,
            "int float string pointer map array array_fixed array_dynamic struct enum function interface option sumtype alias voidptr shared"))
            return 7;
        cursor++;
        return 0;
    }
    if (b.tokens[cursor].kind != Name) return 7;
    uint type = scalar_argument(b, cursor);
    if (!type) return 9;
    enabled = type == f.specialization;
    cursor++;
    return 0;
}

GPU uint record_key(Input b, uint name, uint width) {
    uint first = scalar_argument(b, name+2);
    uint second = width == 5 ? scalar_argument(b, name+4) : 0;
    if (!first || (width == 5 && !second)) return 0;
    return (first << 17) | (second << 24);
}

GPU uint record_instance(Input b, Function decl, uint key) {
    for (uint p = decl.reloc_start & RecordLinkMask; p; p = decl.reloc_start & RecordLinkMask) {
        decl = b.functions[p-1];
        if ((decl.reloc_start & ~RecordLinkMask) == key) return p-1;
    }
    return b.state->capacity;
}

GPU uint concrete_record(Input b, Function decl, LOCAL uint &name) {
    uint width = type_arguments(b, name);
    if (!width || width != type_arguments(b, decl.name)) return b.state->capacity;
    uint id = record_instance(b, decl, record_key(b, name, width));
    if (id != b.state->capacity) name += width;
    return id;
}

// The declaration of a map from a scalar or enum key to a value that no other tag can hold.
GPU_NOINLINE uint scalar_pair(Input b, uint key, uint value) {
    for (uint id = b.state->count; id; id--) {
        GLOBAL Function &pair = b.functions[id-1];
        if (pair.kind == AliasPair && pair.second && pair.result == key && pair.body == value) return AliasPairMap + id-1;
    }
    return Void;
}

// The type of an element of a scalar pair, with the cursor moved past it.
GPU_NOINLINE uint pair_value(Input b, LOCAL uint &i, uint file) {
    uint at = i;
    bool list = b.tokens[at].kind == '[' && b.tokens[at+1].kind == ']';
    if (list) at += 2;
    bool ref = b.tokens[at].kind == '&';
    if (ref) at++;
    if (b.tokens[at].kind != Name) return Void;
    uint type = ref ? uint(Void) : word(b, at, "voidptr") ? uint(Opaque) : scalar_argument(b, at);
    if (!type) {
        uint id = named_decl(b, at, file);
        if (id == ~0u) return Void;
        uint kind = b.functions[id].kind;
        if (kind == SumDecl) type = (ref ? SumRef : SumBase) + id;
        else if (kind == StructDecl) type = (ref ? Reference : Record) + id;
        else if (!ref && (kind == IntegerAlias || kind == EnumDecl)) type = b.functions[id].result;
    }
    if (!type) return Void;
    i = at+1;
    return list ? array_of(type) : type;
}

// Keys with their own map tags come first, so a type never has two tags.
GPU_NOINLINE uint scalar_key_map(Input b, LOCAL uint &i, uint file, bool reserve) {
    uint at = i+2;
    uint key = word(b, at, "voidptr") ? uint(Opaque) : scalar_argument(b, at);
    if (!key) {
        uint id = named_decl(b, at, file);
        if (id != ~0u && b.functions[id].kind == EnumDecl) key = b.functions[id].result;
    }
    if (!key || key == Str || key == Int || key == U32 || key == U64 || key == F32 || b.tokens[at+1].kind != ']') return Void;
    at += 2;
    uint value = pair_value(b, at, file);
    if (!value) return Void;
    uint type = scalar_pair(b, key, value);
    if (!type && reserve) {
        GLOBAL State &st = *b.state;
        if (st.count == st.capacity) { fail(b, i, 11); return Void; }
        Function pair = {};
        pair.kind = AliasPair;
        pair.second = 1;
        pair.result = key;
        pair.body = value;
        b.functions[st.count++] = pair;
        type = AliasPairMap + st.count-1;
    }
    if (type) i = at;
    return type;
}

// The map tag has room for one declaration id. Distinct named types share a
// pair declaration with the key type in result and the value type in body.
// Only the reservation pass extends the per-key list, before body workers run.
GPU_NOINLINE uint alias_key_map(Input b, LOCAL uint &i, uint file, bool reserve = false) {
    uint name = i+2;
    uint id = named_decl(b, name, file);
    if (id == ~0u || b.functions[id].kind != IntegerAlias || b.tokens[name+1].kind != ']')
        return scalar_key_map(b, i, file, reserve);
    if (b.tokens[name+2].kind == '[' && b.tokens[name+3].kind == ']' && word(b, name+4, "int")) {
        i = name+5;
        return AliasIntArrayMap + id;
    }
    uint value = scalar_argument(b, name+2);
    if (!value) {
        uint other = name+2;
        bool list = b.tokens[other].kind == '[' && b.tokens[other+1].kind == ']';
        if (list) other += 2;
        bool ref = b.tokens[other].kind == '&';
        if (ref) other++;
        if (b.tokens[other].kind != Name) return Void;
        uint val = named_decl(b, other, file);
        if (val == ~0u) return Void;
        uint kind = b.functions[val].kind;
        if (kind != StructDecl && kind != SumDecl && (ref || (kind != IntegerAlias && kind != EnumDecl))) return Void;
        i = other+1;
        if (val == id && !list) return AliasPairMap + id;
        GLOBAL Function &key = b.functions[id];
        uint result = kind == SumDecl ? (ref ? SumRef : SumBase) + val : ref ? Reference + val : b.functions[val].result;
        if (list) result = array_of(result);
        for (uint p = key.reloc_start; p; p = b.functions[p-1].reloc_start)
            if (b.functions[p-1].body == result) return AliasPairMap + p-1;
        if (!reserve) return Void;
        GLOBAL State &st = *b.state;
        if (st.count == st.capacity) { fail(b, other, 11); return Void; }
        Function pair = {};
        pair.kind = AliasPair;
        pair.result = key.result;
        pair.body = result;
        pair.reloc_start = key.reloc_start;
        b.functions[st.count++] = pair;
        key.reloc_start = st.count;
        return AliasPairMap + st.count-1;
    }
    if (value == USize) { i = name+3; return AliasUintMap + id; }
    if (value < Int || value > U64 || value == CStr) return Void;
    i = name+3;
    return AliasKeyMap + ((value - Int) << 16) + id;
}

// A map with i64 keys and a value that has its own map tag.
GPU_NOINLINE uint wide_key_map(Input b, LOCAL uint &i, uint file) {
    uint name = i+4;
    bool ref = b.tokens[name].kind == '&';
    bool array = b.tokens[name].kind == '[' && b.tokens[name+1].kind == ']';
    name += ref + 2*uint(array);
    if (b.tokens[name].kind != Name) return Void;
    uint value = ref ? uint(Void) : scalar_argument(b, name);
    if (!value) {
        uint id = array ? ~0u : named_decl(b, name, file);
        if (id == ~0u || b.functions[id].kind != StructDecl) return Void;
        i = name+1;
        return (ref ? AliasKeyMap : AliasPairMap) + id;
    }
    i = name+1;
    return (array ? I64ArrayMap : I64Map) + value;
}

GPU_NOINLINE uint plain_type(Input b, LOCAL uint &i, bool external, uint file) {
    uint marker = b.tokens[i].kind;
    if (callback_type(marker)) {
        i = b.functions[marker - CallbackBase].end;
        return marker;
    }
    uint start = i, rank = 0;
    while (!external && b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']') {
        if (++rank > 32) return Void;
        i += 2;
    }
    if (rank && callback_type(b.tokens[i].kind)) {
        uint element = b.tokens[i].kind;
        i = b.functions[element - CallbackBase].end;
        return rank * ArrayUnit + element;
    }
    uint after = external ? 0 : dimension_end(b, i);
    if (after) {
        uint rows = fixed_dimension(b, i, file);
        bool matrix = b.tokens[after].kind == '[';
        if (matrix && b.tokens[after+1].kind == ']') {
            uint name = after+2;
            uint elem = fixed_element(b, name, file);
            uint type = rows && elem && elem < 64 ? fixed_of(array_of(elem), rows) : uint(Void);
            if (type && !rank) {
                i = name+1;
                return type;
            }
            if (rank || !rows || rows > 1024 || (!sum_value(elem) && !(elem >= Record && elem < Reference))) {
                i = start;
                return Void;
            }
            i = name+1;
            return (sum_value(elem) ? FixedSumRows : FixedRecordRows) + ((rows-1) << 16) + (elem & 65535);
        }
        uint name = matrix ? dimension_end(b, after) : after;
        if (!name) { i = start; return Void; }
        bool ref = b.tokens[name].kind == '&';
        if (ref) name++;
        uint elem = fixed_element(b, name, file);
        if (!rank && !matrix && rows && rows <= 4096 &&
            (sum_value(elem) || (elem >= Record && elem < Reference))) {
            i = name+1;
            uint base = sum_value(elem) ? (ref ? FixedSumRefBase : FixedSumBase) :
                        (ref ? FixedRecordRefBase : FixedRecordBase);
            return base + ((rows - 1) << 16) + (elem & 65535);
        }
        uint type = ref || !rows ? uint(Void) : fixed_of(elem, rows);
        if (!type || (rank && (rank == 32 || fixed_other(type))) || (matrix && elem != Int && !fixed_tag(elem))) {
            i = start;
            return Void;
        }
        if (matrix) {
            uint cols = fixed_dimension(b, after, file);
            if (!cols || cols > 64 || rows > 32 || elem == OpaqueSlot || elem == ThreadBase) {
                i = start;
                return Void;
            }
            i = name+1;
            return rank*ArrayUnit + MatrixBase + (fixed_tag(elem) / FixedUnit << 11) +
                   ((cols-1) << 5) + rows-1;
        }
        i = name+1;
        return rank*ArrayUnit + type;
    }
    bool map = !external && word(b, i, "map") && b.tokens[i+1].kind == '[' &&
               b.tokens[i+2].kind == Name;
    uint flags = 0;
    if (map) {
        uint key = b.tokens[i+3].kind == ']' ? map_key_tag(b, i+2) : 4;
        if (key == 4 && b.tokens[i+3].kind == ']' && word(b, i+2, "i32")) {
            uint base = I32Map, at = i+4;
            if (word(b, at, "map") && b.tokens[at+1].kind == '[' && b.tokens[at+3].kind == ']') {
                uint inner = map_key_tag(b, at+2);
                if (inner == 4) return Void;
                base = I32NestedMap + (inner << 8);
                at += 4;
            }
            uint value = scalar_argument(b, at);
            if (value) {
                i = at+1;
                return base + value + rank * ArrayUnit;
            }
        }
        if (key == 4 && b.tokens[i+3].kind == ']' && word(b, i+2, "i64")) {
            uint type = wide_key_map(b, i, file);
            if (type) return type + rank * ArrayUnit;
        }
        if (key == 4) {
            uint type = alias_key_map(b, i, file);
            if (!type) { i = start; return Void; }
            return type + rank * ArrayUnit;
        }
        flags = key * MapKeyUnit;
        i += 4;
        if (word(b, i, "chan")) {
            uint payload = scalar_argument(b, i+1);
            if (!handle_type(ChannelBase, payload)) { i = start; return Void; }
            i += 2;
            return MapBase + flags + MapChannelBase + payload + rank * ArrayUnit;
        }
        bool list = b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']' && word(b, i+2, "map");
        if (list) i += 2;
        if (word(b, i, "map") && b.tokens[i+1].kind == '[' &&
            b.tokens[i+2].kind == Name && b.tokens[i+3].kind == ']') {
            uint inner = map_key_tag(b, i+2);
            if (inner == 4) { i = start; return Void; }
            i += 4;
            if (list) {
                bool array = b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']';
                if (array) i += 2;
                uint value = scalar_argument(b, i);
                if (!value || float_type(value)) { i = start; return Void; }
                i++;
                return rank * ArrayUnit + MapBase + flags + MapListBase + inner * 512 +
                       (array ? 256 : 0) + value;
            }
            flags = (key + 1) * MapSpan + inner * MapKeyUnit;
        }
        if (b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']') {
            i += 2;
            if (b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']') {
                uint value = scalar_argument(b, i+2);
                if (!value || float_type(value)) { i = start; return Void; }
                i += 3;
                return rank * ArrayUnit + MapBase + flags + MapRowsBase + value;
            }
            flags |= MapArrayFlag;
        }
    }
    uint type = external ? underlying_integer(integer_type(b, i)) : numeric_type(b, i);
    if (external && !type && !rank && !map) {
        if (word(b, i, "f32")) type = F32;
        else if (word(b, i, "f64")) type = F64;
    }
    if (type) {
        i++;
        return (map ? MapBase + flags + type : type) + rank * ArrayUnit;
    }
    if (rank == 1 && !map && b.tokens[i].kind == '&' && word(b, i+1, "char")) {
        i += 2;
        return ArrayUnit + CStr;
    }
    if (rank && !map && !external && b.tokens[i].kind == '&' && word(b, i+1, "u8")) {
        i += 2;
        return rank * ArrayUnit + ByteRefSlot;
    }
    bool link = !external && !rank && !map && b.tokens[i].kind == And;
    bool reference = b.tokens[i].kind == '&' || link;
    bool optional = !external && !rank && !map && b.tokens[i].kind == '?';
    if (optional) {
        i++;
        if (word(b, i, "IError")) { i++; return OptionalError; }
        if (word(b, i, "int")) { i++; return OptionalInt; }
        if (word(b, i, "i64")) { i++; return OptionalWide; }
        if (word(b, i, "u64")) { i++; return OptionalU64; }
        if (word(b, i, "u32")) { i++; return OptionalU32; }
        if (word(b, i, "bool")) { i++; return OptionalBool; }
        if (word(b, i, "string")) { i++; return OptionalString; }
    } else if (map && reference) {
        if (flags >= MapSpan && (flags & MapArrayFlag)) { i = start; return Void; }
        i++;
    } else if (rank && reference) {
        // Dynamic arrays store record references in ordinary pointer-sized slots.
        i++;
    } else if (!map && word(b, i, "voidptr")) type = rank ? OpaqueSlot : Opaque;
    else if (!rank && !map && b.tokens[i].kind == And && word(b, i+1, "char")) {
        i += 2;
        return CStrPointer;
    } else if (!rank && !map && b.tokens[i].kind == And && word(b, i+1, "u16")) {
        i += 2;
        return U16PointerPointer;
    } else if (link) {
        i++;
    } else if (reference) {
        if (word(b, i+1, "int")) { i += 2; return IntPointer; }
        if (word(b, i+1, "u32")) { i += 2; return U32Pointer; }
        if (word(b, i+1, "i32")) { i += 2; return I32Pointer; }
        if (word(b, i+1, "u8")) { i += 2; return U8Pointer; }
        if (word(b, i+1, "u64")) { i += 2; return U64Pointer; }
        if (word(b, i+1, "i64")) { i += 2; return I64Pointer; }
        if (word(b, i+1, "u16")) { i += 2; return U16Pointer; }
        if (word(b, i+1, "char")) { i += 2; return CStr; }
        if (word(b, i+1, "voidptr")) { i += 2; return VoidptrPointer; }
        if (word(b, i+1, "bool")) { i += 2; return BoolPointer; }
        if (word(b, i+1, "f32")) { i += 2; return F32Pointer; }
        if (word(b, i+1, "f64")) { i += 2; return F64Pointer; }
        if (word(b, i+1, "i8")) { i += 2; return I8Pointer; }
        if (word(b, i+1, "i16")) { i += 2; return I16Pointer; }
        if (word(b, i+1, "rune")) { i += 2; return RunePointer; }
        if (word(b, i+1, "byte")) { i += 2; return U8Pointer; }
        if (!external && word(b, i+1, "string")) { i += 2; return StringPointer; }
        // Only the V declaration names the pointee. Never inspect its C layout.
        if (word(b, i+1, "C") && b.tokens[i+2].kind == '.' && b.tokens[i+3].kind == Name) {
            i += 4;
            if (word(b, i-1, "pthread_t")) return PthreadPointer;
            uint record = native_record_type(b, i-1);
            if (record) return TimespecPointer + (record - CTimespec);
            return NamedPointer + (i-1);
        }
        if (external || b.tokens[i+1].kind != Name) return Void;
        i++;
    } else if (!rank && !map && word(b, i, "C") && b.tokens[i+1].kind == '.' &&
               (mach_port_type(b, i+2) || word(b, i+2, "pthread_t"))) {
        i += 3;
        return word(b, i-1, "pthread_t") ? Pthread : U32;
    } else if (word(b, i, "C") && b.tokens[i+1].kind == '.' && word(b, i+2, "time_t")) {
        i += 3;
        return rank * ArrayUnit + (map ? MapBase + flags : 0) + Wide;
    } else if (!external && !map && !rank && word(b, i, "C") && b.tokens[i+1].kind == '.') {
        uint record = native_record_type(b, i+2);
        if (record) i += 3;
        return record;
    } else if (external) {
        if (word(b, i, "charptr")) { i++; return CStr; }
        if (word(b, i, "bool")) { i++; return Bool; }
        if (!word(b, i, "C") || b.tokens[i+1].kind != '.' || !word(b, i+2, "ptrdiff_t")) return Void;
        i += 3;
        return Wide;
    } else if (word(b, i, "IError")) type = ErrorValue;
    else if (word(b, i, "bool")) type = Bool;
    else if (word(b, i, "string")) type = Str;
    if (!type && b.tokens[i].kind == Name) {
        uint mod = file_module(b, file);
        bool qualified = b.tokens[i+1].kind == '.' && b.tokens[i+2].kind == Name;
        if (qualified) {
            mod = qualifier_module(b, file, i);
            if (!mod) { i = start; return Void; }
            i += 2;
        }
        uint slot = visible_slot(b, file, i, mod, qualified);
        if (slot < table_size(b) && b.object[slot]) {
            uint index = b.object[slot]-1;
            if (index >= b.state->count) { i = start; return Void; }
            Function f = b.functions[index];
            if (f.kind == RecordTemplate && (!qualified || is_exported(f))) {
                index = concrete_record(b, f, i);
                if (index == b.state->capacity) { i = start; return Void; }
                f = b.functions[index];
            }
            if (link) {
                if (f.kind == StructDecl && (!qualified || is_exported(f))) type = RecordLink + index;
            } else if (f.kind == InterfaceDecl && !reference && (!qualified || is_exported(f)))
                type = f.result;
            else if (f.kind == SumDecl && (!qualified || is_exported(f)))
                type = (reference ? SumRef : SumBase) + index;
            else if (f.kind == Signature && (!qualified || is_exported(f)) && !reference)
                type = CallbackBase + index;
            else if ((record_decl(f.kind) || f.kind == IntegerAlias || f.kind == StringAlias ||
                      f.kind == ByteArrayAlias || f.kind == ReferenceAlias || f.kind == EnumDecl) &&
                (!qualified || is_exported(f))) {
                if (reference && f.kind == IntegerAlias && !rank && !map) type = AliasPointer + index;
                else if (reference && f.kind == ByteArrayAlias && !rank && !map) type = array_address_type(f.result);
                else if (reference) type = record_decl(f.kind) ? Reference + index : Void;
                else type = f.result;
            }
        } else if (!reference && !qualified && word(b, i, "ChanState")) type = ChanState;
    }
    if (optional) {
        if (integer_alias(type)) type = OptionalAlias + (type & 65535);
        else if (sum_value(type)) type = OptionalSum + sum_id(type);
        else if (enum_type(type)) type = OptionalEnum + (type - EnumBase);
        else if (type >= Record && type < Reference) type = OptionalRecord + (type - Record);
        else { i = start; return Void; }
    }
    if (map) {
        if (reference && (flags >= MapSpan || (flags & MapArrayFlag))) {
            if (!record_ref(type)) { i = start; return Void; }
            i++;
            uint id = record_id(type);
            uint value = MapRefFlag | ((id & MapRefFlag) << 1) | (id & (MapRefFlag - 1));
            return rank * ArrayUnit + MapBase + (flags & ~MapArrayFlag) + value;
        }
        if (integer_alias(type) && (flags >= MapSpan || flags % MapKeyUnit)) type = underlying_integer(type);
        if (sum_ref(type) || record_ref(type) || integer_alias(type)) {
            i++;
            uint group = integer_alias(type) ? AliasMap + (type & 65535) :
                         sum_ref(type) ? SumRefMap + sum_id(type) : RecordRefMap + record_id(type);
            return group + (flags / MapKeyUnit) * SumBase + rank * ArrayUnit;
        }
        if (type >= Record && type < Reference) type = MapRecordFlag + (type - Record);
        else if (sum_value(type)) type = MapRecordFlag + MapEnumFlag + sum_id(type);
        else if (enum_type(type)) type = MapEnumFlag + (type - EnumBase);
        else if (type != Bool && type != Str && !signed_type(type) && !unsigned_type(type)) type = Void;
        if (type) type += MapBase + flags;
    }
    if (!type) { i = start; return Void; }
    i++;
    return type + rank * ArrayUnit;
}

GPU_NOINLINE uint read_type(Input b, LOCAL uint &i, bool external, uint file) {
    uint start = i, j = i;
    if (!external && b.tokens[i].kind == '?' && b.tokens[i+1].kind == '[' && b.tokens[i+2].kind == ']') {
        // Dynamic arrays have a non-null length slot even when empty. Keep
        // that pointer as the payload, reserving null for none.
        i++;
        uint array = plain_type(b, i, false, file);
        uint elem = array - ArrayUnit;
        if (elem && elem < OptionalRecord) return OptionalArray + elem;
        if (elem >= Record && elem < Reference) return OptionalRecordArray + record_id(elem);
        if (enum_type(elem)) return OptionalEnumArray + (elem - EnumBase);
        i = start;
        return Void;
    }
    if (!external && b.tokens[i].kind == '?' && b.tokens[i+1].kind == '&') {
        i++;
        uint type = plain_type(b, i, false, file);
        if (record_ref(type)) return OptionalReference + record_id(type);
        i = start;
        return Void;
    }
    if (!external && b.tokens[i].kind == '&' && b.tokens[i+1].kind == '[' && b.tokens[i+2].kind == ']') {
        i++;
        uint type = array_address_type(plain_type(b, i, false, file));
        if (!type) i = start;
        return type;
    }
    if (!external && b.tokens[j].kind == '[' && b.tokens[j+1].kind == ']') j += 2;
    if (!external && b.tokens[j].kind == '&' && word(b, j+1, "map")) {
        i = j+1;
        uint type = plain_type(b, i, false, file);
        if (!map_type(type)) { i = start; return Void; }
        return (j == start ? MapPointer : MapPointerList) + (type - MapBase);
    }
    if (!external && (word(b, j, "chan") || word(b, j, "thread"))) {
        bool channel = word(b, j, "chan");
        i = j+1;
        // A reply channel is itself a single pointer in the outer queue.
        bool nested = channel && word(b, i, "chan");
        if (nested) i++;
        uint payload = plain_type(b, i, false, file);
        uint type = handle_type(channel ? ChannelBase : ThreadBase, payload);
        if (nested) type = type > ChannelBase && type < ChannelBase + 256 ?
                           NestedChannelBase + (type - ChannelBase) : Void;
        if (!type) { i = start; return Void; }
        return type + (j == start ? 0 : ArrayUnit);
    }
    return plain_type(b, i, external, file);
}

GPU uint record_argument(Input b, Function f, uint i) {
    if (same(b, f.name+2, i)) return (f.reloc_start >> 17) & 127;
    if ((f.reloc_start >> 24) && same(b, f.name+4, i)) return f.reloc_start >> 24;
    return Void;
}

// Darwin pthread objects are opaque. Only record fields and the existing
// statically initialized mutex globals provide storage for them.
GPU_NOINLINE uint pthread_type(Input b, uint name) {
    if (word(b, name, "pthread_mutex_t")) return CMutex;
    if (word(b, name, "pthread_cond_t")) return CCond;
    if (word(b, name, "pthread_rwlock_t")) return CRwLock;
    if (word(b, name, "pthread_rwlockattr_t")) return CRwLockAttr;
    if (word(b, name, "pthread_condattr_t")) return CCondAttr;
    return Void;
}

GPU bool pthread_slot(uint type) { return type >= CMutex && type <= CCondAttr; }

// Resolve parameters at each field read without rewriting shared template tokens.
GPU_NOINLINE uint record_field_type(Input b, Function f, LOCAL uint &i) {
    if (f.reloc_start) {
        GLOBAL Token *t = b.tokens;
        bool array = t[i].kind == '[' && t[i+1].kind == ']';
        uint arg = record_argument(b, f, i + (array ? 2 : 0));
        if (arg) {
            i += array ? 3 : 1;
            return array ? ArrayUnit + arg : arg;
        }
        if (word(b, i, "map") && t[i+1].kind == '[' && t[i+2].kind == Name &&
            t[i+3].kind == ']' && t[i+4].kind == Name) {
            uint key = record_argument(b, f, i+2), value = record_argument(b, f, i+4);
            if (key || value) {
                if (!key) key = scalar_argument(b, i+2);
                key = underlying_integer(key);
                if (!value) value = scalar_argument(b, i+4);
                if ((key == I32 || key == Wide) && value && !float_type(value)) {
                    i += 5;
                    return (key == I32 ? I32Map : I64Map) + value;
                }
                if (!value || float_type(value) || (key != Str && key != Int &&
                    key != U32 && key != U64)) return Void;
                i += 5;
                uint tag = key == Str ? 0 : key == Int ? 1 : key == U32 ? 2 : 3;
                return MapBase + tag * MapKeyUnit + value;
            }
        }
    }
    if (word(b, i, "C") && b.tokens[i+1].kind == '.') {
        uint slot = word(b, i+2, "atomic_uintptr_t") ? AtomicSlot : pthread_type(b, i+2);
        if (slot) { i += 3; return slot; }
    }
    return read_type(b, i, false, f.file);
}

// Callback signatures share the declaration table with regular functions.
// Index the signature once and tag its fn token for later field/argument reads.
GPU_NOINLINE uint declared_type(Input b, LOCAL uint &i, uint file, uint reserved = 0) {
    GLOBAL Token *t = b.tokens;
    if (!word(b, i, "fn") || t[i+1].kind != '(') return read_type(b, i, false, file);
    Function sig = {};
    sig.body = i;
    sig.name = reserved ? i-2 : i;
    if (reserved) sig.modifiers = b.functions[reserved-1].modifiers & Exported;
    sig.file = file;
    sig.kind = Signature;
    i += 2;
    while (t[i].kind != ')') {
        if (sig.argc == 32) return Void;
        if (word(b, i, "mut")) { sig.mut_args |= 1u << sig.argc; i++; }
        // Both fn (path string) and fn (string) describe the same input.
        if (!read_type(b, i, false, file)) {
            if (t[i].kind != Name) return Void;
            i++;
            if (!read_type(b, i, false, file)) return Void;
        }
        sig.argc++;
        if (t[i].kind == ')') break;
        if (t[i].kind != ',') return Void;
        i++;
    }
    i++;
    if (t[i].kind == '!' || t[i].kind == '?') sig.modifiers |= t[i++].kind;
    sig.result = read_type(b, i, false, file);
    sig.end = i;
    if (!reserved && b.state->count == b.state->capacity) return Void;
    uint index = reserved ? reserved-1 : b.state->count++;
    b.functions[index] = sig;
    t[sig.body].kind = CallbackBase + index;
    return CallbackBase + index;
}

GPU bool nil_literal(Input b, uint i) {
    return word(b, i, "unsafe") && b.tokens[i+1].kind == '{' &&
           word(b, i+2, "nil") && b.tokens[i+3].kind == '}';
}

// A zero-argument factory in this or an imported module.
GPU uint factory_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind != Name) return 0;
    if (t[i+1].kind == '.' && t[i+2].kind == Name) i += 2;
    return t[i+1].kind == '(' && t[i+2].kind == ')' ? i+3 : 0;
}

// Keep numeric casts in the constant evaluator. Globals only allow local calls
// with no arguments here.
GPU bool startup_call(Input b, uint i, bool storage, uint file) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind != Name) return false;
    uint name = i;
    if (!storage && t[i+1].kind == '.' && t[i+2].kind == Name) i += 2;
    if (t[i+1].kind != '(') return false;
    if (!storage && (t[i+2].kind == Name || t[i+2].kind == Number) &&
        (t[i+3].kind == ')' || (t[i+3].kind == '.' && t[i+4].kind == Name && t[i+5].kind == ')')) &&
        !numeric_type(b, i) && !word(b, i, "sizeof")) {
        // Type names are already reserved, but the callee may be declared later.
        uint id = named_decl(b, name, file);
        return id == ~0u || b.functions[id].kind == Plain;
    }
    return t[i+2].kind == ')' || (!storage &&
           (t[i+2].kind == StringLit || t[i+2].kind == '[' ||
            (t[i+2].kind == Name && t[i+3].kind == ',') || factory_end(b, i+2)));
}

GPU bool required_field(Input b, uint i) {
    return b.tokens[i].kind == '@' && b.tokens[i+1].kind == '[' &&
           word(b, i+2, "required") && b.tokens[i+3].kind == ']';
}

// Field attributes do not change storage or defaults.
GPU uint after_field(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (required_field(b, i)) return i+4;
    if (t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "json") &&
        t[i+3].kind == ':' && t[i+4].kind == StringLit && t[i+5].kind == ']') return i+6;
    return i;
}

GPU_NOINLINE uint template_group(Input b, LOCAL uint &i);

GPU bool starts_line(Input b, uint i);

// Return the token after the default of a field. The indexer, field lookup and constructor advance
// over the same tokens, and the constructor checks the expression.
GPU_NOINLINE uint field_default(Input b, uint i, uint type) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind != '=') return i;
    if (pthread_slot(type)) return 0;
    for (uint start = ++i; ; ) {
        uint k = t[i].kind;
        if (!k || k == '}' || k == ';' || (i > start && k == '@')) return i > start ? i : 0;
        if (i > start && k == Name && starts_line(b, i) && !word(b, i, "else")) {
            uint last = t[i-1].kind;
            // The '!' after a fixed array or a call is a part of the value.
            if ((last == '!' || last == '?') && i > start+1) last = t[i-2].kind == Name ? 0u : t[i-2].kind;
            if ((last >= Name && last <= RuneLit) || last == ')' || last == ']' || last == '}') return i;
        }
        if (k == '(' || k == '[' || k == '{') {
            if (template_group(b, i)) return 0;
        } else i++;
    }
}

// A generic's parameter name follows the opening bracket. Its template
// keeps TypeParam in the signature until an explicit call supplies a type.
GPU_NOINLINE uint signature_type(Input b, LOCAL uint &i, Function f) {
    // The indexer replaces the kind of a type's 'fn' token. Bodies compile in parallel and only read it.
    if (!f.external && b.tokens[i].kind == Name && word(b, i, "fn")) return declared_type(b, i, f.file);
    if (f.kind == SignalBinding && word(b, i, "SignalHandler"))
        return read_type(b, i, false, f.file);
    if (!f.external && word(b, i, "array")) {
        // Match the parser's internal_collection_types_allowed module list.
        uint mod = file_module(b, f.file);
        if (!mod || import_end(b, mod) != mod ||
            !(word(b, mod, "builtin") || word(b, mod, "os") ||
              word(b, mod, "strconv") || word(b, mod, "sync"))) return Void;
        i++;
        return RawArray;
    }
    if (f.specialization) {
        uint name = f.name+2;
        if (same(b, i, name)) { i++; return f.specialization; }
        if (b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']' && same(b, i+2, name)) {
            i += 3;
            return ArrayUnit + f.specialization;
        }
        if (word(b, i, "map") && b.tokens[i+1].kind == '[' && b.tokens[i+2].kind == Name &&
            b.tokens[i+3].kind == ']' && same(b, i+4, name)) {
            uint key = map_key_tag(b, i+2);
            if (key == 4 || float_type(f.specialization)) return Void;
            i += 5;
            return MapBase + key * MapKeyUnit + f.specialization;
        }
        if (b.tokens[i].kind == '&' && same(b, i+1, name)) {
            i += 2;
            return RefParam;
        }
    }
    return read_type(b, i, f.external != 0, f.file);
}

// Skip [T], [T Constraint] or [T mod.Constraint] on a specialized function.
GPU uint parameter_start(Input b, Function f) {
    if (!f.specialization) return (f.kind == Signature ? f.body : f.name) + 2;
    if (b.tokens[f.name+3].kind == ']') return f.name+5;
    return f.name + (b.tokens[f.name+4].kind == '.' ? 8 : 6);
}

// A function literal is a plain function whose name is its 'fn' token or the end of its
// capture list. The index pass replaces the kind of the 'fn' token by the type of the value.
GPU bool literal_function(Input b, Function f) {
    return f.kind == Plain && !f.external && !f.specialization &&
           (callback_type(b.tokens[f.name].kind) || b.tokens[f.name].kind == ']');
}

// Read the literal at the token. A function type has no body and leaves no record.
GPU_NOINLINE bool read_literal(Input b, uint i, LOCAL Function &f) {
    GLOBAL Token *t = b.tokens;
    uint captured = 0;
    i++;
    if (t[i].kind == '[') {
        do {
            i++;
            if (word(b, i, "mut")) i++;
            if (t[i++].kind != Name) return false;
            captured++;
        } while (t[i].kind == ',');
        if (t[i].kind != ']' || t[i+1].kind != '(') return false;
        f.name = i++;
    }
    i++;
    while (t[i].kind != ')') {
        if (f.argc == 32) return false;
        if (word(b, i, "mut")) { f.mut_args |= 1u << f.argc; i++; }
        if (t[i++].kind != Name || (f.attributes & PackedArgs)) return false;
        if (t[i].kind == '.' && t[i+1].kind == '.' && t[i+2].kind == '.') {
            if (f.mut_args & (1u << f.argc)) return false;
            i += 3;
            f.attributes |= PackedArgs;
        }
        uint type = declared_type(b, i, f.file, 0);
        if (!type || (type == RawArray && (f.mut_args & (1u << f.argc))) ||
            ((f.attributes & PackedArgs) && type >= 32*ArrayUnit && type != Opaque)) return false;
        f.argc++;
        if (t[i].kind == ',') i++;
        else if (t[i].kind != ')') return false;
    }
    if (f.argc + captured > 32) return false;
    i++;
    if (t[i].kind == '!' || t[i].kind == '?') f.modifiers |= t[i++].kind;
    if (t[i].kind == '(') {
        i++;
        f.result = read_type(b, i, false, f.file);
        if (!f.result || t[i++].kind != ',' || i - f.name > 255) return false;
        f.second = ushort(i - f.name);
        for (uint count = 2;; count++) {
            if (count > 8 || !read_type(b, i, false, f.file)) return false;
            if (t[i].kind == ')') break;
            if (t[i++].kind != ',') return false;
        }
        i++;
    } else if (t[i].kind != '{') {
        f.result = declared_type(b, i, f.file, 0);
        if (!f.result) return false;
    }
    if (t[i].kind != '{') return false;
    f.body = ++i;
    for (uint depth = 1; depth; i++) {
        if (!t[i].kind) return false;
        if (t[i].kind == '{') depth++;
        if (t[i].kind == '}') depth--;
    }
    f.end = i-1;
    return true;
}

// Give the function literals in a body their own records, in source order right after
// the function, and a part of its instruction range as large as their source text.
GPU bool static_local(Input b, uint i) {
    return word(b, i, "mut") && word(b, i+1, "static") && b.tokens[i+2].kind == Name && b.tokens[i+3].kind == Declare;
}

GPU_NOINLINE void index_literals(Input b, LOCAL Function &owner, LOCAL uint &initializers) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    uint first = st.count;
    for (uint i = owner.body; i < owner.end; i++) {
        if (static_local(b, i)) {
            // The variable is a startup value of its own, whose name is not visible elsewhere.
            // The body worker reports a value that is not a literal.
            uint value = i + 4 + uint(t[i+4].kind == '-'), kind = t[value].kind;
            uint reference = word(b, value, "unsafe") && t[value+1].kind == '{' && t[value+2].kind == '&' ? value+2 : 0;
            uint type = reference ? read_type(b, reference, false, owner.file) : uint(Void);
            if (type) {
                // unsafe { &Record(nil) }
                if (!record_ref(type) || t[reference].kind != '(' || !word(b, reference+1, "nil") ||
                    t[reference+2].kind != ')' || t[reference+3].kind != '}') continue;
                value = reference+3;
            } else if (kind != Number && kind != StringLit && !word(b, value, "true") && !word(b, value, "false")) continue;
            if (st.count == st.capacity || initializers == MaxStartup) return fail(b, i, 11);
            Function f = {};
            f.kind = StartupDecl;
            f.name = i+2;
            f.file = owner.file;
            f.body = i+4;
            f.end = value+1;
            f.result = type ? type : kind == Number ? Int : kind == StringLit ? Str : Bool;
            f.second = ushort(initializers++);
            uint size = (t[f.end].end - t[i].start) * 8;
            owner.limit -= size;
            f.base = owner.limit;
            f.limit = f.base + size;
            b.functions[st.count++] = f;
            i = f.end-1;
            continue;
        }
        if (!word(b, i, "fn") || (t[i+1].kind != '(' && t[i+1].kind != '[')) continue;
        Function f = {};
        f.name = i;
        f.file = owner.file;
        if (t[i-1].kind == ']' || t[i-1].kind == '&' || t[i-1].kind == '?' || word(b, i-1, "is") ||
            word(b, i-1, "as") || !read_literal(b, i, f)) {
            // A function type gets a signature record. The body worker reports other forms.
            uint type = i;
            declared_type(b, type, owner.file);
            continue;
        }
        if (st.count == st.capacity) return fail(b, i, 11);
        uint size = (t[f.end].end - t[i].start) * 8, outer = st.count;
        while (outer > first && (b.functions[outer-1].kind != Plain || b.functions[outer-1].end < i)) outer--;
        if (outer > first) f.limit = b.functions[outer-1].limit -= size;
        else f.limit = owner.limit -= size;
        f.base = f.limit;
        f.limit += size;
        t[i].kind = CallbackBase + st.count;
        b.functions[st.count++] = f;
    }
}

GPU_NOINLINE uint param_type(Input b, Function f, uint index) {
    if (f.kind == ProcRusage && index == 2) return f.body;
    if (f.kind == Variadic && index >= f.argc)
        return f.attributes & PointerVarargs ? Opaque : Int;
    if ((f.attributes & PackedArgs) && index >= f.argc) index = f.argc - 1;
    uint i = parameter_start(b, f);
    for (uint j = (f.kind == Method || f.kind == InterfaceMethod) ? 1 : 0; j <= index; j++) {
        uint type = Void;
        bool mut = j < 32 && (f.mut_args & (1u << j));
        if (mut && f.kind == Signature) { i++; mut = false; }
        if (f.kind == Signature || f.external || (f.kind == InterfaceMethod && !mut))
            type = read_type(b, i, f.external != 0, f.file);
        if (!type) {
            i += mut ? 2 : 1;
            if ((f.attributes & PackedArgs) && j+1 == f.argc) i += 3;
            type = signature_type(b, i, f);
        }
        if (j == index) return type;
        i++;
    }
    return Void;
}

// Different files may name the same C symbol with different parameter names.
// Compare named C pointees by spelling because their token offsets differ.
GPU bool same_c_type(Input b, uint a, uint z) {
    return a == z || (a >= NamedPointer && z >= NamedPointer && a < OptionalReference && z < OptionalReference && same(b, a-NamedPointer, z-NamedPointer));
}

// Darwin passes both legacy int and i32 declarations in a 32-bit C slot.
// Pointer types and V calls keep their distinct widths.
GPU uint c_slot_type(uint type) { return type == Int ? I32 : type; }

// C functions of headers and compilers that become machine instructions instead of calls.
// The names are in the order of the enumeration. The atomic functions end in the operand type.
enum Intrinsic { AtomicLoad = 1, AtomicStore, AtomicExchange, AtomicAdd, AtomicSub, AtomicStrong, AtomicWeak,
                 FetchAdd, FetchSub, FetchOr, FetchAnd, Fence, Yield, NoEffect, LockKind,
                 LeadingZeros, LeadingZeros64, TrailingZeros, TrailingZeros64, OneBits, OneBits64 };
LITERAL char intrinsic_names[] =
    "atomic_load_* atomic_store_* atomic_exchange_* atomic_fetch_add_* atomic_fetch_sub_* "
    "atomic_compare_exchange_strong_* atomic_compare_exchange_weak_* "
    "__atomic_fetch_add __atomic_fetch_sub __atomic_fetch_or __atomic_fetch_and atomic_thread_fence cpu_relax "
    "ANNOTATE_* pthread_rwlockattr_setkind_np __builtin_clz __builtin_clzll __builtin_ctz __builtin_ctzll __builtin_popcount __builtin_popcountll ";
LITERAL char intrinsic_types[] = "byte u16 u32 u64 ptr ";

// The position of the text from start to end in a list of names, or zero. rest is where
// the text continues after a name with a star.
GPU_NOINLINE uint list_position(Input b, uint start, uint end, LITERAL const char *list, LOCAL uint &rest) {
    for (uint n = 1; *list; n++) {
        uint p = start;
        while (p < end && *list == b.src[p]) { p++; list++; }
        rest = p;
        if (*list == '*' || (p == end && *list == ' ')) return n;
        while (*list++ != ' ') {}
    }
    return 0;
}

// The intrinsic with the name at the token, and the operand type above bit 7.
GPU_NOINLINE uint intrinsic(Input b, uint name) {
    Token t = b.tokens[name];
    uint rest = 0, end = 0, code = list_position(b, t.start, t.end, intrinsic_names, rest);
    if (!code || code > AtomicWeak) return code;
    uint type = list_position(b, rest, t.end, intrinsic_types, end);
    return type ? code | (type << 8) : 0;
}

// The binary logarithm of the operand width.
GPU_NOINLINE uint intrinsic_width(Input b, Function f, uint code) {
    if (code >> 8) return min((code >> 8) - 1, 3u);
    return is_wide(c_slot_type(param_type(b, f, 1))) ? 3 : 2;
}

GPU_NOINLINE bool intrinsic_signature(Input b, Function f, uint code) {
    if (f.kind != Plain || (f.attributes & ~RequiresUnsafe)) return false;
    uint op = code & 255, size = code >> 8;
    if (op == NoEffect || op == Yield) return !f.result;
    if (op == Fence) return f.argc == 1 && !f.result && signed_type(param_type(b, f, 0));
    if (op == LockKind) return f.argc == 2 && c_slot_type(f.result) == I32;
    if (op >= LeadingZeros) {
        uint type = (op - LeadingZeros) & 1 ? U64 : U32;
        return f.argc == 1 && c_slot_type(f.result) == I32 && param_type(b, f, 0) == type;
    }
    if (!f.argc || !pointer_type(param_type(b, f, 0))) return false;
    if (op >= FetchAdd) {
        uint type = f.argc == 3 ? param_type(b, f, 1) : uint(Void);
        return type == f.result && (is_wide(type) ? type != F64 : c_slot_type(type) == I32 || type == U32) &&
               signed_type(param_type(b, f, 2));
    }
    uint type = size == 1 ? U8 : size == 2 ? U16 : size == 3 ? U32 : size == 4 ? U64 : Opaque;
    bool compare = op >= AtomicStrong;
    uint last = param_type(b, f, f.argc-1);
    return f.argc == (op == AtomicLoad ? 1 : compare ? 3 : 2) &&
           f.result == (op == AtomicStore ? uint(Void) : compare ? uint(Bool) : type) &&
           (!compare || pointer_type(param_type(b, f, 1))) &&
           (op == AtomicLoad || last == type || (compare && size == 5 && is_wide(last) && signed_type(last)));
}

GPU_NOINLINE bool same_c_signature(Input b, Function a, Function z) {
    // A declaration may omit noreturn without changing the native calling convention.
    if (a.kind != z.kind || ((a.attributes ^ z.attributes) & ~NoReturn) || a.argc != z.argc ||
        !same_c_type(b, c_slot_type(a.result), c_slot_type(z.result))) return false;
    for (uint j = 0; j < a.argc; j++) {
        // Both worker callbacks were checked against the same native prototype.
        if (a.kind == WorkerCreate && j == 2) continue;
        uint x = c_slot_type(param_type(b, a, j)), y = c_slot_type(param_type(b, z, j));
        // builtin uses voidptr for Darwin's opaque thread handle.
        if (!j && word(b, a.name, "pthread_join") &&
            ((x == Pthread && y == Opaque) || (x == Opaque && y == Pthread))) continue;
        if (!same_c_type(b, x, y)) return false;
    }
    return true;
}

// A pointer to a value of V or C, but not a function or a handle.
GPU_NOINLINE bool value_pointer(uint type) {
    return type == CStr || record_ref(type) || record_link(type) || alias_pointer(type) ||
           (type >= IntPointer && type <= I16Pointer) || (type >= NamedPointer && type < OptionalReference && !array_type(type));
}

GPU_NOINLINE bool assignable(Input b, uint expected, uint actual) {
    expected = underlying_integer(expected);
    actual = underlying_integer(actual);
    if (expected == actual || (expected == Int && actual == I32)) return true;
    if ((expected == Str && string_alias(actual)) || (actual == Str && string_alias(expected))) return true;
    if (sum_ref(expected) && sum_value(actual)) return sum_id(expected) == sum_id(actual);
    if (array_type(expected) && array_type(actual) && !fixed_length(expected) && !fixed_length(actual))
        return underlying_integer(element_type(expected)) == underlying_integer(element_type(actual));
    uint payload = optional_payload(b.functions, expected);
    if (payload) return actual == NoneValue || actual == payload;
    // voidptr converts to and from pointers to values.
    if (expected == Opaque && value_pointer(actual)) return true;
    if (actual == Opaque && value_pointer(expected)) return true;
    if (record_ref(expected) || sum_ref(expected) || expected == CStr) return actual == Nil;
    if (expected >= Opaque && expected < OptionalReference && !fixed_other(expected))
        return actual == Nil || same_c_type(b, expected, actual);
    if (!callback_type(expected)) return false;
    if (actual == Nil) return true;
    if (!callback_type(actual)) return false;
    Function left = b.functions[expected - CallbackBase];
    Function right = b.functions[actual - CallbackBase];
    if (left.result != right.result || left.argc != right.argc || left.mut_args != right.mut_args ||
        left.second || right.second || ((left.attributes ^ right.attributes) & PackedArgs) ||
        error_kind(left) != error_kind(right)) return false;
    for (uint j = 0; j < left.argc; j++)
        if (param_type(b, left, j) != param_type(b, right, j)) return false;
    return true;
}

// Function values of one signature have the type of their own declaration.
GPU bool same_element(Input b, uint element, uint type) {
    return element == type || (callback_type(element) && assignable(b, element, type));
}

// Field sections persist until the next visibility or mutability marker.
GPU bool field_section(Input b, LOCAL uint &i, bool writable) {
    uint section = i;
    if (word(b, section, "pub")) section++;
    bool mut = word(b, section, "mut");
    if (mut) section++;
    if (i == section || b.tokens[section].kind != ':') return writable;
    i = section+1;
    return mut;
}

// Check the fields of a V declaration against the layout. Return the end of the fields, or zero.
GPU_NOINLINE uint native_declaration(Input b, uint record, uint i) {
    GLOBAL Token *t = b.tokens;
    for (uint j = 0;; j++) {
        uint offset = 0, found = 0, code = native_field(b, record, PositionalField | j, offset);
        if (!code) break;
        field_section(b, i, false);
        if (t[i].kind != Name || native_field(b, record, i, found) != code || found != offset) return 0;
        i++;
        if (code == 'c' && t[i].kind == '&' && word(b, i+1, "char")) i += 2;
        else if (code == 'p') {
            if (!word(b, i, "voidptr")) return 0;
            i++;
        }
        else if (code == 'c' || code == 'x') {
            if (t[i].kind != '[' || t[i+1].kind != Number || t[i+2].kind != ']' ||
                !(code == 'c' ? word(b, i+3, "char") : word(b, i+1, "2") && word(b, i+3, "i64"))) return 0;
            i += 4;
        } else {
            uint type = integer_type(b, i), want = native_field_type(code);
            if (type != want && underlying_integer(type) != want) return 0;
            i++;
        }
    }
    return t[i].kind == '}' ? i : 0;
}

// Darwin writes an inline UUID followed by 35 counters for flavor 4.
// Validate the V declaration after indexing, including forward declarations.
GPU_NOINLINE bool rusage_layout(Input b, uint ref) {
    Function f = b.functions[record_id(ref)];
    if (f.kind != StructDecl || f.argc != 36 || f.attributes || !word(b, f.name, "V3RusageInfo"))
        return false;
    uint i = f.body;
    for (uint j = 0; j < f.argc; j++) {
        field_section(b, i, false);
        if (i >= f.end || b.tokens[i].kind != Name) return false;
        if (!j && !word(b, i, "ri_uuid")) return false;
        i++;
        uint field = read_type(b, i, false, f.file);
        if (j ? field != U64 : fixed_length(field) != 16 || element_type(field) != U8)
            return false;
    }
    return i == f.end;
}

// The first slot of an embedding record holds the embedded value. The
// declaration spells the field name and type with a single identifier.
// Union members share slot zero but need loads and stores of their own width.
// ARM64 unsigned-offset loads and stores have a 12-bit slot index.
// Keep both markers outside the preceding range of field indices.
enum { MaxFields = 4096, EmbeddedOffset = MaxFields, UnionOffset = 2 * MaxFields, RequiredFieldBits = 64 };
// Positional literals index fields by ordinal instead of a name token.
GPU_NOINLINE uint direct_field(Input b, Function f, Token name, LOCAL uint &offset, bool writing,
                               bool public_only = false) {
    uint i = f.body;
    bool writable = false, visible = false;
    for (offset = 0; i < f.end; offset++) {
        uint section = i;
        writable = field_section(b, i, writable);
        if (public_only && section != i) visible = word(b, section, "pub");
        uint key = i;
        if (offset || !(f.attributes & EmbedsRecord)) i++;
        uint value = record_field_type(b, f, i);
        i = after_field(b, field_default(b, i, value));
        if (name.kind == PositionalField ? name.start == offset : same_name(b, name, key))
            return (writing && !writable) || (public_only && !visible) ? Void : value;
    }
    return Void;
}

// Given the file that reads the field, skip private fields of other modules.
GPU_NOINLINE uint field_type(Input b, uint type, uint name, LOCAL uint &offset, bool writing = false,
                             uint reader = ~0u) {
    if (native_record(type)) {
        if (writing && type != CTm && type != CTimespec) return Void;
        return native_field_type(native_field(b, type, name, offset));
    }
    if (type < Record || type >= ArrayUnit) return Void;
    Function f = b.functions[record_origin(b, record_id(type))];
    Token field = name & PositionalField ? Token{name & ~PositionalField, 0, PositionalField} : b.tokens[name];
    uint mod = reader == ~0u ? 0 : file_module(b, reader);
    uint value = direct_field(b, f, field, offset, writing, reader != ~0u && file_module(b, f.file) != mod);
    if (value && f.kind == UnionDecl) offset = UnionOffset;
    if (value || writing || !(f.attributes & EmbedsRecord)) return value;
    uint i = f.body;
    uint inner = read_type(b, i, false, f.file);
    f = b.functions[record_origin(b, record_id(inner))];
    value = direct_field(b, f, field, offset, false, reader != ~0u && file_module(b, f.file) != mod);
    offset += EmbeddedOffset;
    return value;
}

// A sum is identified by the first separator, before its variants are
// resolved. This lets signatures refer to sums declared in later files.
GPU bool sum_definition(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind == '[' && t[i+1].kind == ']') i += 2;
    if (t[i].kind != Name) return false;
    if (t[i+1].kind == '.' && t[i+2].kind == Name) i += 2;
    return t[i+1].kind == '|';
}

// Reserve record instances and alias pairs before reading signatures.
// The same module can be imported under different qualifiers.
GPU_NOINLINE void reserve_instances(Input b, bool records) {
    GLOBAL State &st = *b.state;
    GLOBAL Token *t = b.tokens;
    for (uint file = 0; file < st.file_count; file++) {
        uint start = b.files[file];
        for (uint i = start; t[i].kind; i++) {
            if (t[i].kind != Name || t[i+1].kind != '[') continue;
            if (t[i+2].kind == Name && word(b, i, "map")) {
                uint cursor = i;
                alias_key_map(b, cursor, file, true);
                if (st.error) return;
                continue;
            }
            if (!records) continue;
            uint width = type_arguments(b, i);
            if (!width) continue;
            uint key = record_key(b, i, width);
            if (!key) continue;
            bool qualified = i >= start+2 && t[i-1].kind == '.';
            uint mod = qualified ? qualifier_module(b, file, i-2) : file_module(b, file);
            if (qualified && !mod) continue;
            uint slot = visible_slot(b, file, i, mod, qualified);
            if (slot == table_size(b) || !b.object[slot]) continue;
            GLOBAL Function &decl = b.functions[b.object[slot]-1];
            if (decl.kind != RecordTemplate || type_arguments(b, decl.name) != width ||
                record_instance(b, decl, key) != st.capacity) continue;
            if (st.count == st.capacity) return fail(b, i, 11);
            Function f = decl;
            f.kind = StructDecl;
            f.result = Record + st.count;
            f.reloc_start |= key;
            b.functions[st.count++] = f;
            decl.reloc_start = st.count;
        }
    }
}

GPU uint numeric_end(Input b, uint i);

// Each lex worker classifies declarations in its own code range. The
// lower four words per byte remain available to index_imports.
GPU_NOINLINE void scan_types(Input b, uint file) {
    GLOBAL Token *t = b.tokens;
    uint cursor = b.files[file]*8 + 12;
    uint first = b.files[file], depth = 0;
    for (uint i = first; t[i].kind; i++) {
        if (t[i].kind == '{') depth++;
        else if (t[i].kind == '}' && depth) depth--;
        if (depth || t[i+1].kind != Name) continue;
        bool definition = word(b, i, "type") && t[i+2].kind == '=';
        bool bytes = definition && t[i+3].kind == '[' && t[i+4].kind == ']' && word(b, i+5, "u8");
        bool signature = definition && word(b, i+3, "fn") && t[i+4].kind == '(';
        uint integer = definition ? underlying_integer(integer_type(b, i+3)) : Void;
        bool sum = definition && sum_definition(b, i+3);
        bool reference = definition && t[i+3].kind == '&' && t[i+4].kind == Name;
        bool text = definition && word(b, i+3, "string");
        bool named = definition && !sum && !signature && !integer && !text && t[i+3].kind == Name;
        bool alias = sum || signature || bytes || integer || reference || text || named;
        bool enumeration = word(b, i, "enum");
        bool iface = word(b, i, "interface") && t[i+2].kind == '{';
        bool overlay = word(b, i, "union") && t[i+2].kind == '{';
        bool record = overlay || word(b, i, "struct");
        uint width = record ? type_arguments(b, i+1) : 0;
        // A fixed dimension can be defined later in this module. Reserve
        // literal and shifted dimensions in the same table as their users.
        bool dimension = t[i+2].kind == '=' && t[i+3].kind == Number && word(b, i, "const");
        if (!dimension && !alias && !enumeration && !iface && !(record && t[i+2+width].kind == '{')) continue;
        if (enumeration && t[i+2].kind != '{' && !word(b, i+2, "as")) continue;
        b.code[cursor] = i;
        b.code[cursor+1] = dimension ? ConstantDecl : reference ? ReferenceAlias :
            sum ? SumDecl : signature ? Signature : bytes ? ByteArrayAlias :
            text ? StringAlias : integer ? IntegerAlias : named ? RecordAlias : iface ? InterfaceDecl :
            enumeration ? EnumDecl : overlay ? UnionDecl : StructDecl;
        b.code[cursor+2] = integer;
        b.code[cursor+3] = width;
        cursor += 8;
    }
    b.code[first*8+4] = cursor;
}

// Imports append files after their callers. Reserve type identities before
// reading signatures, so file order never determines whether a type exists.
GPU_NOINLINE void declare_types(Input b) {
    bool records = false;
    uint references = 0;
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    for (uint file = 0; file < st.file_count; file++) {
        uint first = b.files[file], end = b.code[first*8+4];
        for (uint cursor = first*8+12; cursor < end; cursor += 8) {
            uint i = b.code[cursor], kind = b.code[cursor+1];
            uint integer = b.code[cursor+2], width = b.code[cursor+3];
            uint slot = function_slot(b, i+1, file_module(b, file), false);
            if (st.count == st.capacity || slot == table_size(b)) return fail(b, i+1, 11);
            if (b.object[slot]) return fail(b, i+1, 4);
            if (kind == EnumDecl && EnumBase + st.count == ChanState) return fail(b, i+1, 11);
            Function f = {};
            f.kind = kind;
            if (width) {
                if (width == 5 && same(b, i+3, i+5)) return fail(b, i+5, 3);
                f.kind = RecordTemplate;
                records = true;
            }
            f.name = i+1;
            f.file = file;
            if (i > first && word(b, i-1, "pub")) f.modifiers |= Exported;
            uint alias_slot = integer > Int ? integer - Wide + 1 : 0;
            f.result = kind == SumDecl ? SumBase + st.count : kind == ByteArrayAlias ? ByteArrayBase + st.count :
                       kind == StringAlias ? StringAliasBase + st.count :
                       integer ? AliasBase + (alias_slot << 16) + st.count : kind == Signature ? Void :
                       (kind == InterfaceDecl ? InterfaceBase : kind == EnumDecl ? EnumBase : Record) + st.count;
            if (kind == ReferenceAlias) {
                f.result = Void;
                f.pos = references;
                references = st.count+1;
            }
            if (kind == ConstantDecl) {
                f.result = Void;
                f.body = i+3;
                f.end = numeric_end(b, f.body);
                if (!f.end) return fail(b, f.body, 18);
            }
            b.functions[st.count++] = f;
            b.object[slot] = st.count;
        }
    }
    // An embedded reference can precede both the alias and its target.
    for (uint j = references; j; j = b.functions[j-1].pos) {
        GLOBAL Function &alias = b.functions[j-1];
        uint i = alias.name+2;
        uint type = read_type(b, i, false, alias.file);
        if (!record_ref(type) || b.functions[record_id(type)].kind != StructDecl)
            return fail(b, alias.name, 3);
        alias.result = type;
        alias.end = i;
    }
    reserve_instances(b, records);
}

// Interface methods occupy consecutive signature slots. The declaration
// points to the first signature and each signature records its dispatch slot.
GPU_NOINLINE void index_interface(Input b, LOCAL uint &i, uint file, uint mod, LOCAL uint &pending) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    if (t[i+1].kind != Name || t[i+2].kind != '{') return fail(b, i, 3);
    uint slot = function_slot(b, i+1, mod, false);
    if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
    GLOBAL Function &decl = b.functions[b.object[slot]-1];
    decl.body = st.count;
    i += 3;
    // Save parent IDs in the declaration's unused instruction range.
    // Their signatures may be declared later, even in another file.
    decl.base = t[decl.name].start * 8;
    while (t[i].kind == Name && t[i+1].kind != '(' && t[i+1].kind != ':') {
        uint parent = named_decl(b, i, file);
        if (parent == ~0u || b.functions[parent].kind != InterfaceDecl) return fail(b, i, 3);
        b.code[decl.base + decl.end++] = parent;
        i++;
    }
    if (decl.end) {
        decl.pos = pending;
        pending = b.object[slot];
    }
    bool mutating = false;
    while (t[i].kind != '}') {
        if (st.count == st.capacity || decl.argc == 255) return fail(b, i, 11);
        if (!mutating && word(b, i, "mut") && t[i+1].kind == ':') {
            mutating = true;
            i += 2;
        }
        Function sig = {};
        sig.mut_args = uint(mutating);
        if (t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "unsafe") && t[i+3].kind == ']') {
            sig.attributes = RequiresUnsafe;
            i += 4;
        }
        if (t[i].kind != Name || t[i+1].kind != '(') return fail(b, i, 3);
        for (uint j = 0; j < decl.argc; j++)
            if (same(b, i, b.functions[decl.body+j].name)) return fail(b, i, 4);
        sig.kind = InterfaceMethod;
        sig.file = file;
        sig.name = i;
        sig.body = ++decl.argc; // slot zero holds the receiver
        sig.argc = 1;
        sig.modifiers = decl.modifiers;
        i += 2;
        while (t[i].kind != ')') {
            if (sig.argc == 32) return fail(b, i, 3);
            bool writable = word(b, i, "mut");
            if (writable) {
                sig.mut_args |= 1u << sig.argc;
                i++;
            }
            if (writable || !read_type(b, i, false, file)) {
                if (t[i].kind != Name) return fail(b, i, 3);
                i++;
                if (!read_type(b, i, false, file)) return fail(b, i, 3);
            }
            sig.argc++;
            if (t[i].kind == ')') break;
            if (t[i].kind != ',') return fail(b, i, 3);
            i++;
        }
        i++;
        if (t[i].kind == '!' || t[i].kind == '?') sig.modifiers |= t[i++].kind;
        if (t[i].kind != '}' && t[i].kind != '@' && !(word(b, i, "mut") && t[i+1].kind == ':') &&
            !(t[i].kind == Name && t[i+1].kind == '(')) {
            sig.result = read_type(b, i, false, file);
            if (!sig.result) return fail(b, i, 3);
        }
        b.functions[st.count++] = sig;
    }
    i++;
}

// Flatten parents once, keeping each signature's source file for parameter
// lookup. Shared methods must agree exactly.
GPU_NOINLINE void resolve_interfaces(Input b, uint pending) {
    GLOBAL State &st = *b.state;
    while (pending) {
        uint deferred = 0;
        bool progress = false;
        while (pending) {
            uint current = pending;
            GLOBAL Function &decl = b.functions[current-1];
            pending = decl.pos;
            uint j = 0;
            while (j < decl.end && !b.functions[b.code[decl.base+j]].end) j++;
            if (j < decl.end) {
                decl.pos = deferred;
                deferred = current;
                continue;
            }
            uint start = st.count;
            for (uint k = 0; k <= decl.end; k++) {
                Function part = b.functions[k == decl.end ? current-1 : b.code[decl.base+k]];
                for (uint m = 0; m < part.argc; m++) {
                    Function sig = b.functions[part.body+m];
                    uint at = start;
                    while (at < st.count && !same(b, b.functions[at].name, sig.name)) at++;
                    if (at < st.count) {
                        Function prior = b.functions[at];
                        if (prior.argc != sig.argc || prior.mut_args != sig.mut_args ||
                            prior.result != sig.result || error_kind(prior) != error_kind(sig) ||
                            prior.attributes != sig.attributes) return fail(b, decl.name, 3);
                        for (uint a = 1; a < sig.argc; a++)
                            if (param_type(b, prior, a) != param_type(b, sig, a)) return fail(b, decl.name, 3);
                        continue;
                    }
                    if (st.count == st.capacity || st.count-start == 255) return fail(b, decl.name, 11);
                    sig.modifiers |= decl.modifiers & Exported;
                    sig.body = st.count-start+1;
                    b.functions[st.count++] = sig;
                }
            }
            decl.argc = ushort(st.count-start);
            decl.body = start;
            decl.end = 0;
            progress = true;
        }
        if (!progress) return fail(b, b.functions[deferred-1].name, 3); // cycle
        pending = deferred;
    }
}

// Darwin arm64 memory orders used in sync.stdatomic's V declarations.
GPU_NOINLINE uint memory_order_value(Input b, uint i) {
    if (word(b, i, "memory_order_relaxed")) return 0;
    if (word(b, i, "memory_order_acquire")) return 2;
    if (word(b, i, "memory_order_release")) return 3;
    return ~0u;
}

// Darwin ABI values from VlibcErrno in builtin/macos_bare/syscalls.v.
// Only these explicit target constants are available without C headers.
LITERAL char darwin_names[] =
    "ETIMEDOUT VM_FLAGS_FIXED VM_FLAGS_OVERWRITE VM_INHERIT_NONE "
    "CLOCK_REALTIME WNOHANG PT_TRACE_ME _SC_PHYS_PAGES "
    "PTHREAD_RWLOCK_PREFER_WRITER_NONRECURSIVE_NP CLOCK_MONOTONIC SEEK_SET SEEK_CUR SEEK_END "
    "EINTR EIO EBADF ENOMEM EAGAIN EINVAL SIG_BLOCK STDIN_FILENO STDOUT_FILENO STDERR_FILENO "
    "TCSANOW ECHO ICANON FIONREAD POLLIN POLLERR POLLHUP POLLNVAL EPERM ENOENT EACCES EEXIST "
    "O_RDONLY O_WRONLY O_RDWR O_NONBLOCK O_APPEND O_SYNC O_CREAT O_TRUNC O_EXCL O_NOCTTY "
    "LOCK_EX LOCK_NB ENOTDIR ERANGE EWOULDBLOCK O_NOFOLLOW O_DIRECTORY O_CLOEXEC AT_FDCWD "
    "AT_REMOVEDIR F_SETFD LOCK_SH LOCK_UN S_IFMT S_IFIFO S_IFDIR S_IFREG S_IFLNK S_IRUSR "
    "S_IWUSR S_IXUSR SIGHUP SIGINT SIGKILL SIGPIPE SIGTERM SIGSTOP SIGTSTP SIGCONT SIGTTIN "
    "SIGTTOU SIG_UNBLOCK _SC_PAGESIZE _SC_NPROCESSORS_ONLN MS_SYNC PROT_READ PROT_WRITE "
    "MAP_SHARED MAP_PRIVATE MAP_ANON _IOFBF _IOLBF _IONBF FD_CLOEXEC PTHREAD_PROCESS_PRIVATE "
    "PTHREAD_PROCESS_SHARED VM_FLAGS_ANYWHERE V_THREAD_STACK_SIZE PT_DETACH "
    "TASK_BASIC_INFO MACH_TASK_BASIC_INFO_COUNT KERN_SUCCESS ";
LITERAL uint darwin_values[] = {
    60, 0, 0x4000, 2,
    0, 1, 0, 200, 0, 6, 0, 1, 2, 4, 5, 9, 12, 35, 22, 1, 0, 1, 2, 0, 8, 256, 0x4004667f, 1, 8,
    16, 32, 1, 2, 13, 17, 0, 1, 2, 4, 8, 128, 512, 1024, 2048, 131072, 2, 4, 20, 34, 35, 256, 1u
    << 20, 1u << 24, uint(-2), 128, 2, 1, 8, 61440, 4096, 16384, 32768, 40960, 256, 128, 64, 1,
    2, 9, 13, 15, 17, 18, 19, 21, 22, 2, 29, 58, 16, 1, 2, 1, 2, 4096, 0, 1, 2, 1, 2, 1, 1, 8 <<
    20, 11, 18, 12, 0
};
GPU_NOINLINE uint darwin_constant(Input b, uint i) {
    Token t = b.tokens[i];
    uint rest = 0, at = list_position(b, t.start, t.end, darwin_names, rest);
    if (at) return darwin_values[at-1];
    return ~0u;
}

GPU bool starts_line(Input b, uint i) {
    for (uint p = b.tokens[i-1].end; p < b.tokens[i].start; p++)
        if (b.src[p] == '\n') return true;
    return false;
}

// Between literal elements the lexer has already skipped whitespace and comments.
GPU bool array_line_break(Input b, uint i) {
    return (b.tokens[i].kind == Name || b.tokens[i].kind == Number) && starts_line(b, i);
}

// The type of map[key]value, or Void if it has no representation.
GPU_NOINLINE uint map_of(Input b, uint key, uint value) {
    uint tag = key == Str ? 0 : key == Int ? 1 : key == U32 ? 2 : 3;
    uint type = Void, flag = 0, whole = value;
    if (value == NoneValue || value == Nil) return Void;
    if (integer_alias(key)) {
        uint id = key & 65535;
        if (value == key) type = AliasPairMap + id;
        else if (value == USize) type = AliasUintMap + id;
        else if (value == array_of(Int)) type = AliasIntArrayMap + id;
        else if (value >= Int && value <= U64 && value != CStr) type = AliasKeyMap + ((value - Int) << 16) + id;
        else for (uint p = b.functions[id].reloc_start; p && !type; p = b.functions[p-1].reloc_start)
            if (b.functions[p-1].body == value) type = AliasPairMap + p-1;
        if (!type) return Void;
    } else if (key != I32 && key != Wide && key != Int && key != U32 && key != U64 && key != Str) {
        return scalar_pair(b, key, value);
    } else if (integer_alias(value)) type = AliasMap + tag * SumBase + (value & 65535);
    else if (key == I32 || key == Wide) {
        if (value < 256) type = (key == I32 ? I32Map : I64Map) + value;
        else if (array_type(value)) type = I64ArrayMap + (value & 255);
        else if (record_ref(value)) type = AliasKeyMap + (value - Reference);
        else if (value >= Record && value < Reference) type = AliasPairMap + (value - Record);
        if (map_key(b, type) != key || map_value(b, type) != whole) return scalar_pair(b, key, value);
    } else if (record_ref(value)) type = RecordRefMap + tag * SumBase + (value - Reference);
    else if (sum_ref(value)) type = SumRefMap + tag * SumBase + sum_id(value);
    else if (map_type(value)) type = NestedMapBase + tag * MapSpan + (value - MapBase);
    else if (integer_alias(value)) type = AliasMap + tag * SumBase + (value & 65535);
    else {
        if (array_type(value)) {
            flag = MapArrayFlag;
            value = element_type(value);
        }
        if (flag && record_ref(value)) {
            uint id = value - Reference;
            flag = MapRefFlag;
            value = (id & (MapRefFlag-1)) | ((id & MapRefFlag) << 1);
        } else if (value >= Record && value < Reference) value = MapRecordFlag + (value - Record);
        else if (enum_type(value)) value = MapEnumFlag + (value - EnumBase);
        else if (sum_value(value)) value = MapRecordFlag + MapEnumFlag + sum_id(value);
        type = MapBase + tag * MapKeyUnit + flag + value;
    }
    return map_key(b, type) == key && map_value(b, type) == whole ? type : uint(Void);
}

// The type of a literal, an enum value or a converted literal, with the cursor moved past it.
GPU_NOINLINE uint literal_type(Input b, LOCAL uint &i, uint file) {
    GLOBAL Token *t = b.tokens;
    uint sign = t[i].kind == '-';
    i += sign;
    uint k = t[i].kind;
    if (k == Name && t[i+1].kind == '(') {
        uint type = numeric_type(b, i++);
        return type && !template_group(b, i) ? type : uint(Void);
    }
    if (k == Name && t[i+1].kind == '.') {
        uint id = named_decl(b, i, file, true);
        if (id == ~0u || b.functions[id].kind != EnumDecl || t[i+1].kind != '.' || t[i+2].kind != Name) return Void;
        i += 3;
        return b.functions[id].result;
    }
    if (word(b, i, "true") || word(b, i, "false")) k = Bool;
    i++;
    return k == Number ? Int : k == FloatLit ? F64 : sign ? Void : k == StringLit ? Str : k == RuneLit ? Rune : k == Bool ? Bool : Void;
}

// The first entries give the type of a constant map. Its body worker checks all of them.
GPU_NOINLINE uint constant_map_type(Input b, uint i, uint file) {
    GLOBAL Token *t = b.tokens;
    uint keys[4], depth = 0;
    while (t[i].kind == '{') {
        if (depth == 4) return Void;
        i++;
        keys[depth++] = literal_type(b, i, file);
        if (!keys[depth-1] || t[i++].kind != ':') return Void;
    }
    bool array = t[i].kind == '[';
    i += array;
    uint type = literal_type(b, i, file);
    if (array && type) type = array_of(type);
    while (type && depth) type = map_of(b, keys[--depth], type);
    return type;
}

// Identify a numeric initializer without consuming the next declaration.
// The body worker uses the ordinary expression parser for precedence.
GPU uint numeric_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    uint depth = 0;
    for (;;) {
        while (t[i].kind == '-' || t[i].kind == '(') {
            if (t[i++].kind == '(') depth++;
        }
        if (t[i].kind == Name) {
            i++;
            if (t[i].kind == '.' && t[i+1].kind == Name) i += 2;
            if (t[i].kind == '(') continue;
        } else if (t[i].kind == Number || t[i].kind == FloatLit || t[i].kind == RuneLit) i++;
        else return 0;
        while (depth && t[i].kind == ')') { depth--; i++; }
        uint k = t[i].kind;
        if (k != '+' && k != '-' && k != '*' && k != '/' && k != '%' &&
            k != '&' && k != '|' && k != '^' && k != Append) return depth ? 0 : i;
        i++;
    }
}

// Walk the dependency graph once, without device recursion. Each initializer
// temporarily uses three words of its own unused instruction range to save
// the caller, current token and inferred type while resolving a forward name.
GPU_NOINLINE void resolve_constants(Input b) {
    for (uint root = 0; root < b.state->count; root++) {
        if (b.functions[root].kind != ConstantDecl || b.functions[root].result) continue;
        uint id = root;
        for (;;) {
            GLOBAL Function &f = b.functions[id];
            GLOBAL uint *frame = b.code + f.base;
            uint type = frame[2];
            uint i = frame[1];
            for (; i < f.end; i++) {
                if (b.tokens[i].kind == FloatLit && !float_type(type)) type = F64;
                if (b.tokens[i].kind != Name) continue;
                if (b.tokens[i+1].kind == '(' && numeric_type(b, i)) {
                    type = numeric_type(b, i);
                    continue;
                }
                if (word(b, i, "C") && b.tokens[i+1].kind == '.' && darwin_constant(b, i+2) != ~0u) {
                    i += 2;
                    continue;
                }
                if (word(b, i, "max_i64") || word(b, i, "min_i64")) {
                    type = Wide;
                    continue;
                }
                if (word(b, i, "sizeof") && b.tokens[i+1].kind == '(' &&
                    b.tokens[i+2].kind == Name && b.tokens[i+3].kind == ')') {
                    bool cast = i >= f.body+2 && b.tokens[i-1].kind == '(' && numeric_type(b, i-2);
                    if (type == Int && !cast) type = U32;
                    i += 3;
                    continue;
                }
                // Leave member selection to the expression worker. The enclosing
                // cast already fixes the result type of this operand.
                if (i >= f.body+2 && b.tokens[i-1].kind == '(' && b.tokens[i+1].kind == '.' &&
                    b.tokens[i+2].kind == Name && b.tokens[i+3].kind == ')' &&
                    numeric_type(b, i-2)) {
                    uint owner = i;
                    uint id = named_decl(b, owner, f.file, true);
                    if (id != ~0u && b.functions[id].kind == EnumDecl) {
                        i += 2;
                        continue;
                    }
                }
                uint start = i, mod = file_module(b, f.file);
                bool qualified = b.tokens[i+1].kind == '.';
                if (qualified) {
                    mod = qualifier_module(b, f.file, i);
                    if (!mod) return fail(b, i, 9);
                    i += 2;
                }
                uint slot = visible_slot(b, f.file, i, mod, qualified);
                if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 9);
                uint target = b.object[slot]-1;
                Function dep = b.functions[target];
                if (qualified && !is_exported(dep)) return fail(b, i, 9);
                // A sum constructor can wrap a named constant from another
                // module. Resolve its dependency here and check the variant
                // when the body worker emits the conversion.
                if (dep.kind == SumDecl && start == f.body && b.tokens[i+1].kind == '(' &&
                    b.tokens[i+2].kind == Name && (i+4 == f.end ||
                    (i+6 == f.end && b.tokens[i+3].kind == '.')) && b.tokens[f.end-1].kind == ')') {
                    type = dep.result;
                    continue;
                }
                if (dep.kind != ConstantDecl && dep.kind != StartupDecl && dep.kind != IntegerAlias)
                    return fail(b, i, 18);
                if (!dep.result) {
                    if (target == root || b.code[dep.base]) return fail(b, i, 20);
                    frame[1] = start;
                    frame[2] = type;
                    b.code[dep.base] = id+1;
                    id = target;
                    break;
                }
                if (sum_value(type)) {
                    if (!word(b, dep.name-1, "const")) return fail(b, i, 18);
                    continue;
                }
                if (start == f.body && i+1 == f.end && !signed_type(dep.result) && !unsigned_type(dep.result) &&
                    !float_type(dep.result) && word(b, dep.name-1, "const")) {
                    type = dep.result;
                    continue;
                }
                if (!signed_type(dep.result) && !unsigned_type(dep.result) && !float_type(dep.result))
                    return fail(b, i, 18);
                if (dep.result != Int && (!float_type(type) || dep.result == F64))
                    type = start == f.body && i+1 == f.end ? dep.result : underlying_integer(dep.result);
            }
            if (i < f.end) continue;
            // The enclosing cast determines the result, even for a forward
            // reference whose initializer has a different integer width.
            uint name = f.body;
            uint cast = b.tokens[name].kind == Name && (b.tokens[name+1].kind == '(' ||
                        (b.tokens[name+1].kind == '.' && b.tokens[name+3].kind == '('))
                        ? plain_type(b, name, false, f.file) : Void;
            f.result = cast ? cast : type;
            if (id == root) break;
            id = frame[0]-1;
        }
    }
}

// Metal has no native double. Hold the digits as one large integer, then scale it by the
// power of ten exactly: multiply for a positive scale, or shift left and divide for a
// negative one. A lost remainder only matters as a sticky bit for the single rounding.
GPU_NOINLINE uint float_bits(Input b, uint i, uint type, LOCAL ulong &bits) {
    Token t = b.tokens[i];
    uint limbs[56];
    for (uint j = 0; j < 56; j++) limbs[j] = 0;
    uint count = 0, p = t.start;
    int scale = 0, exponent = 0;
    bool fraction = false, sticky = false, negative = false;
    bits = 0;
    for (; p < t.end; p++) {
        uint ch = b.src[p];
        if (ch == '.') { fraction = true; continue; }
        if (ch == '_') {
            if (!digit(b.src[p-1]) || p+1 == t.end || !digit(b.src[p+1])) return 22;
            continue;
        }
        if (!digit(ch)) break;
        ulong carry = ch - '0';
        for (uint j = 0; j < count || carry; j++) {
            if (j == 10) return 22;
            carry += ulong(limbs[j]) * 10;
            limbs[j] = uint(carry);
            carry >>= 32;
            count = max(count, j+1);
        }
        if (fraction) scale--;
    }
    if (p < t.end) {
        if (b.src[p] != 'e' && b.src[p] != 'E') return 22;
        p++;
        negative = b.src[p] == '-';
        if (negative || b.src[p] == '+') p++;
        if (p == t.end) return 22;
        for (; p < t.end; p++) {
            if (exponent > 9999 || !digit(b.src[p])) return 22;
            exponent = exponent * 10 + int(b.src[p] - '0');
        }
        scale += negative ? -exponent : exponent;
    }
    if (!count) return 0;
    if (scale < -400 || scale > 308) return 22;
    int shift = 0;
    if (scale < 0) {
        // Leave at least 64 quotient bits. Ten takes fewer than 3.4 bits per power.
        uint up = uint(-scale) * 34 / 320 + 3;
        if (count + up > 56) return 22;
        for (uint j = count; j--; ) { limbs[j+up] = limbs[j]; limbs[j] = 0; }
        count += up;
        shift = -32 * int(up);
    }
    while (scale) {
        uint power = 1;
        bool divide = scale < 0;
        for (uint j = 0; j < 9 && scale; j++) { power *= 10; scale += divide ? 1 : -1; }
        ulong carry = 0;
        if (divide) {
            for (uint j = count; j--; ) {
                carry = (carry << 32) | limbs[j];
                limbs[j] = uint(carry / power);
                carry %= power;
            }
            sticky = sticky || carry;
            continue;
        }
        for (uint j = 0; j < count || carry; j++) {
            if (j == 56) return 22;
            carry += ulong(limbs[j]) * power;
            limbs[j] = uint(carry);
            carry >>= 32;
            count = max(count, j+1);
        }
    }
    while (!limbs[count-1]) count--;
    int top = int(count) * 32 - 1;
    while (!((limbs[top >> 5] >> (top & 31)) & 1)) top--;
    int width = type == F32 ? 23 : 52, bias = type == F32 ? 127 : 1023;
    int power = top + shift + bias;
    // A subnormal keeps the bits above its fixed exponent and has no implicit one.
    int low = top - width + (power < 1 ? 1 - power : 0);
    for (int j = top; j >= low; j--) bits = (bits << 1) | (j < 0 ? 0 : (limbs[j >> 5] >> (j & 31)) & 1);
    if (low > top + 1) return 0;
    bool above_half = low > 0 && ((limbs[(low-1) >> 5] >> ((low-1) & 31)) & 1);
    for (int j = 0; j < low-1 && !sticky; j++) sticky = (limbs[j >> 5] >> (j & 31)) & 1;
    // The implicit one adds a unit to the exponent field, as does a carry out of the fraction.
    if (power > 0) bits += ulong(power-1) << width;
    if (above_half && (sticky || (bits & 1))) bits++;
    return (bits >> width) >= ulong(2*bias + 1) ? 22 : 0;
}

// Fold the sign in unsigned arithmetic so both signed minima are representable.
GPU_NOINLINE uint parse_integer(Input b, uint i, uint type, bool negative, LOCAL ulong &value) {
    Token token = b.tokens[i];
    type = underlying_integer(type);
    bool wide = is_wide(type);
    ulong limit = wide ? 0x7ffffffffffffffful : 0x7ffffffful;
    limit = unsigned_type(type) ? limit * 2 + 1 : limit + negative;
    if (type == U8) limit = 255;
    if (type == I8) limit = 127 + negative;
    if (type == I16) limit = 32767 + negative;
    if (type == U16) limit = 65535;
    uint p = token.start;
    bool octal = b.src[p+1] == 'o';
    bool hex = b.src[p+1] == 'x', binary = b.src[p+1] == 'b';
    if (octal || hex || binary) p += 2;
    if (p >= token.end) return 17;
    value = 0;
    for (; p < token.end; p++) {
        if (b.src[p] == '_') {
            if (p+1 == token.end || (hex
                ? hex_digit(b.src[p-1]) >= 16 || hex_digit(b.src[p+1]) >= 16
                : !digit(b.src[p-1]) || !digit(b.src[p+1])))
                return 17;
            continue;
        }
        uint d = b.src[p] - '0';
        if (hex) {
            d = hex_digit(b.src[p]);
            if (d > 15 || value > ((limit - d) >> 4)) return 17;
            value = (value << 4) + d;
        } else if (binary) {
            if (value > ((limit - d) >> 1)) return 17;
            value = (value << 1) + d;
        } else if (octal) {
            if (d > 7 || value > ((limit - d) >> 3)) return 17;
            value = (value << 3) + d;
        } else {
            if (value > (limit - d) / 10) return 17;
            value = value * 10 + d;
        }
    }
    if (negative) value = 0ul - value;
    if (type == U8) value &= 255;
    return 0;
}

// The code of an enum declaration returns the text of a value. It starts with a branch over
// the names and values, which initially hold initializer token indices. Resolve these after
// forward constants are known.
GPU_NOINLINE void resolve_enums(Input b) {
    for (uint id = 0; id < b.state->count; id++) {
        Function f = b.functions[id];
        if (f.kind != EnumDecl) continue;
        uint value = 0;
        for (uint j = f.body; j < f.end; j++) {
            uint slot = f.base + EnumHeader + 2*(j - f.body) + 1;
            uint i = b.code[slot];
            if (f.attributes) { // @[flag] is the only enum attribute
                if (i || j - f.body >= 32) return fail(b, b.code[slot-1], 18);
                value = 1u << (j - f.body);
            } else if (i && word(b, i, "C") && b.tokens[i+1].kind == '.') {
                value = darwin_constant(b, i+2);
                if (value == ~0u) return fail(b, i+2, 9);
            } else if (i) {
                if (b.tokens[i].kind == Name) {
                    uint pos = function_slot(b, i, file_module(b, f.file), false);
                    if (pos == table_size(b) || !b.object[pos]) return fail(b, i, 9);
                    Function dep = b.functions[b.object[pos]-1];
                    if (dep.kind != ConstantDecl || dep.result != Int ||
                        dep.end != dep.body + 1 + uint(b.tokens[dep.body].kind == '-'))
                        return fail(b, i, 18);
                    i = dep.body;
                }
                bool negative = b.tokens[i].kind == '-';
                if (negative) i++;
                if (b.tokens[i].kind != Number) return fail(b, i, 18);
                ulong literal = 0;
                uint err = parse_integer(b, i, I32, negative, literal);
                if (err) return fail(b, i, err);
                value = uint(literal);
            } else if (value == 0x80000000u) return fail(b, b.code[slot-1], 17);
            if (value > 255 && word(b, f.name+1, "as")) return fail(b, b.code[slot-1], 17);
            b.code[slot] = value++;
        }
    }
}

// Recognize a complete target directive in V source. Never expand macros
// or read a C header. A different replacement body is unsupported.
GPU_NOINLINE bool directive(Input b, LOCAL uint &i, LITERAL const char *text) {
    uint p = b.tokens[i].start;
    while (*text) if (b.src[p++] != *text++) return false;
    while (b.src[p] == ' ' || b.src[p] == '\t') p++;
    if (b.src[p] && b.src[p] != '\n' && b.src[p] != '\r') return false;
    while (b.tokens[i].kind && b.tokens[i].start < p) i++;
    return true;
}

// Keep the root-relative path as a source span for the host. Accept only
// prebuilt link inputs, never free-form linker arguments.
GPU_NOINLINE uint object_flag(Input b, LOCAL uint &i) {
    GLOBAL Token *t = b.tokens;
    uint target = i+2;
    uint line = t[i].start;
    while (b.src[line] && b.src[line] != '\n' && b.src[line] != '\r') line++;
    if (t[target].start >= line) return 2;
    if (word(b, target, "windows") || word(b, target, "linux")) {
        while (t[i].kind && t[i].start < line) i++;
        return 0;
    }
    bool insert = word(b, i+1, "insert");
    bool direct = t[target].kind == '@';
    bool module_file = direct && word(b, target+1, "VMODROOT");
    uint start, next;
    if (insert) {
        // Treat the native implementation as an opaque link dependency.
        // Only the explicit V declarations describe the exported symbols.
        if (t[target].kind != StringLit || t[target].end > line) return 2;
        LITERAL const char *prefix = "\"@VEXEROOT/";
        start = t[target].start;
        while (*prefix) {
            if (start >= t[target].end || b.src[start++] != *prefix++) return 2;
        }
        next = target+1;
        if (t[next].kind && t[next].start < line) return 2;
        line = t[target].end-1;
    } else {
        uint at = direct ? target : target+1;
        if ((!direct && t[target].kind != Name) || (!module_file && !word(b, at+1, "VEXEROOT")) ||
            t[at].kind != '@' || t[at+2].kind != '/' || t[at].end != t[at+1].start ||
            t[at+1].end != t[at+2].start) return 2;
        start = t[at+2].end;
        next = at+3;
    }
    uint end = start;
    if (start >= line) return 2;
    uint component = start;
    for (; end < line; end++) {
        uint ch = b.src[end];
        if (ch == ' ' || ch == '\t') break;
        if (ch == '/') {
            if (component == end) return 2;
            component = end+1;
        } else if (!letter(ch) && !digit(ch) && ch != '-' && (ch != '.' || component == end))
            return 2;
    }
    if (end-component < 3 || b.src[end-2] != '.') return 2;
    uint suffix = b.src[end-1];
    if (insert ? (end != line || suffix != 'h') :
                 (suffix != 'o' && suffix != 'a' && !(module_file && suffix == 'c')))
        return 2;
    while (t[next].kind && t[next].start < end) next++;
    if (t[next].kind && t[next].start < line) return 2;
    if (insert || direct || word(b, target, "darwin") || word(b, target, "macos")) {
        if (b.state->count == b.state->capacity) return 11;
        Function input = {};
        input.kind = LinkInput;
        input.body = start;
        input.end = end;
        b.functions[b.state->count++] = input;
    }
    i = next;
    return 0;
}

GPU bool generic_call(Input b, uint name) {
    GLOBAL Token *t = b.tokens;
    return t[name+1].kind == '[' && t[name+2].kind == Name && t[name+3].kind == ']' &&
           t[name+4].kind == '(';
}

GPU uint scalar_type(Input b, uint i, Function caller) {
    if (caller.specialization && same(b, i, caller.name+2)) return caller.specialization;
    return scalar_argument(b, i);
}

// Preserve the spelling of a forwarded argument for T.name. An inferred one has none.
GPU uint type_argument(Input b, uint i, Function caller) {
    return caller.specialization && same(b, i, caller.name+2) ? caller.reloc_start : i;
}

// The offset field is free until object layout. Use it for a one-based
// list of concrete instances belonging to each generic declaration.
GPU uint instance_id(Input b, uint id, uint type) {
    for (uint p = b.functions[id].offset; p; p = b.functions[p-1].offset)
        if (b.functions[p-1].specialization == type) return p-1;
    return b.state->capacity;
}

GPU uint sum_tag(Input b, uint type, uint variant) {
    Function f = b.functions[sum_id(type)];
    for (uint j = 0; j < f.argc; j++)
        if (b.code[f.base+j] == variant) return j;
    return 32;
}

// Add the instance of a template for one type. An argument without a token is inferred.
GPU_NOINLINE void add_instance(Input b, uint id, uint type, uint argument) {
    GLOBAL State &st = *b.state;
    GLOBAL Function &decl = b.functions[id];
    uint known = instance_id(b, id, type);
    if (known != st.capacity) {
        if (!b.functions[known].reloc_start) b.functions[known].reloc_start = argument;
        return;
    }
    Function f = decl;
    bool generic_map = f.result >= MapBase && f.result < NestedMapBase &&
                       (f.result - MapBase) % MapKeyUnit == TypeParam;
    // All sum tables, including those in imported files, are now complete.
    if ((decl.reloc_start && sum_tag(b, decl.reloc_start, type) == 32) || (generic_map && float_type(type))) {
        if (argument) fail(b, argument, 18);
        return;
    }
    if (st.count == st.capacity) return fail(b, decl.name, 11);
    f.specialization = uchar(type);
    f.reloc_start = argument; // free until object layout
    if (generic_map || f.result == TypeParam || f.result == ArrayUnit + TypeParam)
        f.result = f.result - TypeParam + type;
    f.pos = 0;
    b.functions[st.count++] = f;
    decl.offset = st.count;
}

// The host reserves this many instruction slots after those of the sources.
enum { InstanceWords = 1 << 19 };

GPU_NOINLINE void specialize_calls(Input b, uint templates) {
    GLOBAL State &st = *b.state;
    GLOBAL Token *t = b.tokens;
    // Newly added instances join this queue so nested calls like inner[T]()
    // are resolved with the enclosing instance's concrete type.
    for (uint id = 0; id < st.count; id++) {
        Function caller = b.functions[id];
        if (caller.specialization == TypeParam || caller.external ||
            (caller.kind != Plain && caller.kind != Method &&
             caller.kind != StaticMethod && caller.kind != ModuleInit)) continue;
        for (uint i = caller.body; i+4 < caller.end; i++) {
            // The body worker selects the instance of a call without type arguments. Reserve
            // one for each scalar type. An unused one that does not compile has no effect.
            bool inferred = t[i].kind == Name && t[i+1].kind == '(' && !word(b, i-1, "fn");
            if (!inferred && (t[i].kind != Name || !generic_call(b, i))) continue;
            uint argument = inferred ? 0 : type_argument(b, i+2, caller);
            uint type = inferred ? 0 : scalar_type(b, i+2, caller);
            if (!type && !inferred) continue;
            bool qualified = i >= caller.body+2 && t[i-1].kind == '.', resolved = false;
            uint mod = 0;
            for (uint p = templates; p; p = b.functions[p-1].pos) {
                if (!same(b, i, b.functions[p-1].name)) continue;
                if (!resolved) {
                    mod = qualified ? qualifier_module(b, caller.file, i-2) : selected_module(b, caller.file, i);
                    if (!qualified && !mod) mod = file_module(b, caller.file);
                    resolved = true;
                }
                if (b.functions[p-1].kind == Method) {
                    if (!qualified || inferred) continue;
                } else if ((qualified && !mod) || file_module(b, b.functions[p-1].file) != mod) continue;
                if (!inferred) add_instance(b, p-1, type, argument);
                else for (uint tag = Int; tag <= Rune; tag++)
                    if (tag == Bool || tag == Str || float_type(tag) || tag == Rune || tag == Int ||
                        (tag >= Wide && tag <= U64)) add_instance(b, p-1, tag, 0);
                if (st.error) return;
            }
        }
    }
    // The last instance uses the instruction range of its declaration, and the others one of
    // the same size behind the source files. Split the declaration's range when that is full.
    uint next = b.files[st.file_count] * 8, limit = next + InstanceWords;
    for (uint p = templates; p; p = b.functions[p-1].pos) {
        Function decl = b.functions[p-1];
        uint count = 0, size = decl.limit - decl.base;
        for (uint q = decl.offset; q; q = b.functions[q-1].offset) count++;
        if (count > 1 && (count-1) * size > limit - next) size /= count;
        for (uint q = decl.offset; q; q = b.functions[q-1].offset) {
            GLOBAL Function &f = b.functions[q-1];
            bool own = size != decl.limit - decl.base || !f.offset;
            f.base = own ? decl.base : next;
            f.limit = f.base + size;
            if (own) decl.base += size;
            else next += size;
        }
    }
}

// Return the final token of the supported compile-time string expression.
GPU uint compiler_string_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind != '@') return 0;
    if (listed_word(b, i+1, "VCURRENTHASH VHASH FILE DIR VMODROOT FN METHOD MOD STRUCT LINE COLUMN OS PLATFORM BACKEND"))
        return i+1;
    if (!listed_word(b, i+1, "VEXEROOT VROOT")) return 0;
    return t[i+2].kind == '+' && t[i+3].kind == StringLit ? i+3 : i+1;
}

GPU bool byte_replace(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    return t[i].kind == '.' && word(b, i+1, "replace") && t[i+2].kind == '(' &&
           t[i+3].kind == StringLit && t[i+4].kind == ',' && t[i+5].kind == StringLit &&
           t[i+6].kind == ')';
}

// A string constant can depend on a startup value in another module.
// Leave name lookup, visibility and operand types to the body worker.
GPU uint string_transform_end(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i].kind != Name && t[i].kind != StringLit) return 0;
    if (t[i].kind == Name && t[i+1].kind == '.' && t[i+2].kind == Name &&
        (t[i+3].kind == '.' || t[i+3].kind == '+')) i += 2;
    if (byte_replace(b, i+1)) i += 7;
    else if (t[i].kind != Name || t[i+1].kind != '+' || t[i+2].kind != StringLit) return 0;
    while (t[i+1].kind == '+' && t[i+2].kind == StringLit) i += 2;
    return i;
}

GPU_NOINLINE void index_fields(Input b, Function f, uint index, LOCAL uint &i) {
    GLOBAL Token *t = b.tokens;
    uint file = f.file;
    while (t[i].kind != '}') {
        field_section(b, i, false);
        if (f.argc == MaxFields || t[i].kind != Name) return fail(b, i, 3);
        if (f.kind == UnionDecl) {
            for (uint j = f.body; j < i; ) {
                field_section(b, j, false);
                if (j == i) break;
                if (same(b, i, j)) return fail(b, i, 3);
                j++;
                if (!record_field_type(b, f, j)) return fail(b, j, 3);
            }
            i++;
            if (t[i].kind == '[') {
                uint start = i;
                uint type = read_type(b, i, false, file);
                if (!fixed_length(type) || fixed_length(type) > 8 || element_type(type) != U8)
                    return fail(b, start, 3);
            } else {
                if (!numeric_type(b, i) && !word(b, i, "voidptr") && !word(b, i, "bool"))
                    return fail(b, i, 3);
                i++;
            }
            f.argc++;
            continue;
        }
        i++;
        uint type = f.reloc_start || word(b, i, "C") ?
                    record_field_type(b, f, i) : declared_type(b, i, file);
        if (!type || (fixed_records(type) && element_type(type) == f.result)) return fail(b, i, 3);
        uint next = field_default(b, i, type);
        if (!next) return fail(b, i, 3);
        if (pointer_type(type) && next == i+2 && word(b, i+1, "nil") &&
            !(file_tag(b, file) >> 31)) return fail(b, i+1, 21);
        if (required_field(b, next)) {
            // Constructors have no mutable arguments. Before layout,
            // these two words hold a bit for each required field.
            if (f.argc >= RequiredFieldBits) return fail(b, next, 11);
            if (f.argc < 32) f.mut_args |= 1u << f.argc;
            else f.offset |= 1u << (f.argc-32);
        }
        for (uint j = i; j < next; j++) if (t[j].kind == '(') f.modifiers |= CallDefaults;
        i = after_field(b, next);
        f.argc++;
    }
    if (f.kind == UnionDecl) {
        if (!f.argc) return fail(b, i, 3);
        f.argc = 1; // allocation and copy size in eight-byte slots
    }
    f.end = i++;
    f.limit = t[f.end].end * 8;
    b.functions[index] = f;
}

// Check delimiters even for templates that need no concrete body worker.
GPU_NOINLINE uint template_group(Input b, LOCAL uint &i) {
    uint closing[64], depth = 0;
    do {
        uint k = b.tokens[i].kind;
        if (!k || k == Bad) return k ? 1 : 6;
        if (k == '(' || k == '[' || k == '{') {
            if (depth == 64) return 11;
            closing[depth++] = k == '(' ? ')' : k == '[' ? ']' : '}';
        } else if (k == ')' || k == ']' || k == '}') {
            if (!depth || closing[--depth] != k) return 3;
        }
        i++;
    } while (depth);
    return 0;
}

// Inline callback parameters and factories returning Box[T] or &Box[T]
// cannot use the scalar specializer. Keep them as uncallable templates.
GPU bool deferred_signature(Input b, uint name, uint mod) {
    uint i = name+4;
    if (b.tokens[i].kind != '(' || template_group(b, i)) return false;
    for (uint j = name+5; j+1 < i; j++)
        if (word(b, j, "fn") && b.tokens[j+1].kind == '(') return true;
    if (b.tokens[i].kind == '!' || b.tokens[i].kind == '?') i++;
    if (b.tokens[i].kind == '&') i++;
    if (b.tokens[i].kind != Name || type_arguments(b, i) != 3 || !same(b, name+2, i+2)) return false;
    uint slot = function_slot(b, i, mod, false);
    return slot != table_size(b) && b.object[slot] &&
           b.functions[b.object[slot]-1].kind == RecordTemplate;
}

GPU_NOINLINE uint template_function(Input b, LOCAL uint &i) {
    if (b.tokens[i].kind != '(') return 3;
    uint err = template_group(b, i);
    if (err) return err;
    // A result may include a tuple, type arguments, arrays or a pointer.
    while (b.tokens[i].kind != '{') {
        uint k = b.tokens[i].kind;
        if (k == '(' || k == '[') {
            err = template_group(b, i);
            if (err) return err;
        } else if (k == '&' || k == '!' || k == '?' || k == '.' ||
            (k == Name && !word(b, i, "fn") && !word(b, i, "struct"))) i++;
        else return 3;
    }
    return template_group(b, i);
}

GPU_NOINLINE void index_record_template(Input b, Function f, uint id, LOCAL uint &i) {
    uint head = b.functions[id].reloc_start;
    i += type_arguments(b, i) + 1;
    uint end = i;
    uint err = template_group(b, end);
    if (err) return fail(b, end, err);
    // Split the declaration's instruction range between its constructors.
    uint count = 0;
    for (uint p = head; p; p = b.functions[p-1].reloc_start & RecordLinkMask) count++;
    if (count) {
        uint size = (b.tokens[end-1].end * 8 - f.base) / count;
        for (uint p = head; p; p = b.functions[p-1].reloc_start & RecordLinkMask) {
            Function instance = f;
            instance.reloc_start = b.functions[p-1].reloc_start;
            instance.result = Record + p-1;
            instance.body = i+1;
            uint field = instance.body;
            index_fields(b, instance, p-1, field);
            if (b.state->error) return;
            f.base += size;
            b.functions[p-1].limit = f.base;
        }
    }
    i = end;
}

// Accept a literal path and the text accessor only. The host reads the
// requested span relative to the declaring file, without parsing its bytes.
GPU_NOINLINE bool text_embed(Input b, uint i) {
    GLOBAL Token *t = b.tokens;
    if (t[i+2].kind != '(' || t[i+3].kind != StringLit || t[i+4].kind != ')' ||
        t[i+5].kind != '.' || !word(b, i+6, "to_string") ||
        t[i+7].kind != '(' || t[i+8].kind != ')') return false;
    Token path = t[i+3];
    if (path.end <= path.start+2 || b.src[path.start] == 'r') return false;
    for (uint p = path.start+1; p < path.end-1; p++)
        if (!b.src[p] || b.src[p] == '$' || b.src[p] == '\\') return false;
    return true;
}

GPU_NOINLINE uint embedded_file(Input b, uint i) {
    for (uint file = 0; file < b.state->file_count; file++)
        if (file_tag(b, file) == (EmbedTag | i)) return file;
    return b.state->file_count;
}

// A span after '@' names a path that only the host knows, such as FILE or VMODROOT.
GPU void request_embed(Input b, uint i) {
    bool pseudo = b.tokens[i].kind == '@';
    Token path = b.tokens[i + (pseudo ? 1 : 3)];
    b.state->error = NeedEmbed;
    if (pseudo) { path.start--; path.end++; }
    b.state->pos = path.start+1;
    b.state->size = path.end-path.start-2;
    b.state->count = EmbedTag | i;
}

// Finish file discovery before reserving declarations. A missing import
// only needs its path span and identity for the host to append more files.
// A failed index pass no longer needs its name table. Return a bounded
// batch of distinct (source start, length, module token) triples in that
// space. File order and the first spelling determine the module identity.
GPU_NOINLINE void request_imports(Input b, uint file, uint first) {
    GLOBAL State &st = *b.state;
    GLOBAL Token *t = b.tokens;
    uint limit = min(64u, st.object_bytes / 12);
    st.entry = 0;
    fail(b, first, 16);
    uint i = first-1;
    while (true) {
        while (word(b, i, "import")) {
            uint name = i+1;
            if (t[name].kind != Name) return;
            uint last = import_end(b, name);
            i = import_qualifier(b, last);
            if (t[i].kind != Name || word(b, i, "import") || word(b, i, "fn")) return;
            i++;
            if (name != first && imported_module(b, name)) continue;
            bool duplicate = false;
            for (uint j = 0; j < st.entry; j++) {
                if (same_import(b, name, last, b.object[j*3+2])) { duplicate = true; break; }
            }
            if (duplicate) continue;
            uint pos = 3 * st.entry++;
            b.object[pos] = t[name].start;
            b.object[pos+1] = t[last].end - t[name].start;
            b.object[pos+2] = name;
            if (st.entry == limit) return;
        }
        if (++file == st.file_count) return;
        i = b.files[file];
        if (has_globals(b, i)) i += 4;
        if (word(b, i, "module")) i += 2;
    }
}

GPU_NOINLINE void index_imports(Input b, LOCAL bool &selections) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    for (uint file = 0; file < st.file_count; file++) {
        uint i = b.files[file];
        bool globals = has_globals(b, i);
        if (globals) i += 4;
        uint mod = file_module(b, file);
        if (!t[i].kind) continue;
        if (word(b, i, "module")) {
            if (mod ? !same(b, i+1, import_end(b, mod)) : !word(b, i+1, "main"))
                return fail(b, i+1, 2);
            i += 2;
        } else if (mod) return fail(b, i, 2);
        uint head = i;
        while (word(b, i, "import")) {
            GLOBAL uint *info = import_info(b, i);
            if (i == head) info[ImportSelections] = 0;
            uint first = ++i;
            if (t[first].kind != Name) return fail(b, first, 2);
            uint last = import_end(b, first);
            i = import_qualifier(b, last);
            if (t[i].kind != Name || word(b, i, "import") || word(b, i, "fn"))
                return fail(b, i, 2);
            info[ImportQualifier] = i++;
            uint imported = imported_module(b, first);
            if (!imported) return request_imports(b, file, first);
            info[ImportModule] = imported;
            if (t[i].kind == '{') {
                selections = true;
                i++;
                for (;;) {
                    if (t[i].kind != Name) return fail(b, i, 2);
                    if (selected_module(b, file, i)) return fail(b, i, 4);
                    GLOBAL uint *item = import_info(b, i);
                    item[ImportModule] = imported;
                    item[ImportNext] = import_info(b, head)[ImportSelections];
                    import_info(b, head)[ImportSelections] = i++;
                    if (t[i].kind != ',') break;
                    i++;
                    if (t[i].kind == '}') break;
                }
                if (t[i].kind != '}') return fail(b, i, 2);
                i++;
            }
            info[ImportNext] = i;
        }
    }
}

// Check even unused selections once declarations in every module are known.
GPU_NOINLINE void validate_selections(Input b) {
    for (uint file = 0; file < b.state->file_count; file++) {
        for (uint i = first_selection(b, file); i; i = import_info(b, i)[ImportNext]) {
            uint mod = import_info(b, i)[ImportModule];
            uint slot = function_slot(b, i, mod, false);
            if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 9);
            Function f = b.functions[b.object[slot]-1];
            if (!is_exported(f) || f.kind == ConstantDecl || f.kind == StartupDecl ||
                f.kind == ModuleInit) return fail(b, i, 9);
            slot = function_slot(b, i, file_module(b, file), false);
            if (slot < table_size(b) && b.object[slot]) return fail(b, i, 4);
        }
    }
}

// All addresses of a named sum constant must refer to the same box.
GPU bool store_sum_constant(Input b, GLOBAL Function &value) {
    if (value.kind == StartupDecl) return true;
    if (b.state->size == MaxStartup) return false;
    value.kind = StartupDecl;
    value.second = ushort(b.state->size++);
    return true;
}

// The state of index_program() for the functions that read one declaration. Metal needs far more
// memory for one large function than for several small ones.
struct Declaring {
    Function f;
    uint i, file, mod, id, scope, previous;
    uint initializers, templates, embeddings, interfaces, signal_id, rusage_id, worker_id, free_id, next_symbol;
    bool globals, signal_binding, cache_binding, cmdexec_poll, poll_binding, cinit, params,
         noinit, storage, overlay, typed_global, overload, done;
};

// Read a receiver and the name, and reserve the record. A struct is complete after this.
GPU_NOINLINE void declaration_header(Input b, LOCAL Declaring &d) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    LOCAL Function &f = d.f;
    LOCAL uint &i = d.i;
    LOCAL uint &file = d.file;
    LOCAL uint &mod = d.mod;
    LOCAL uint &id = d.id;
    LOCAL uint &scope = d.scope;
    LOCAL uint &previous = d.previous;
    LOCAL uint &templates = d.templates;
    LOCAL uint &embeddings = d.embeddings;
    LOCAL uint &next_symbol = d.next_symbol;
    LOCAL bool &signal_binding = d.signal_binding;
    LOCAL bool &params = d.params;
    LOCAL bool &noinit = d.noinit;
    LOCAL bool &storage = d.storage;
    LOCAL bool &overlay = d.overlay;
    LOCAL bool &typed_global = d.typed_global;
    LOCAL bool &overload = d.overload;
    f.kind = overlay ? UnionDecl : word(b, i, "struct") ? StructDecl :
             storage || word(b, i, "const") ? ConstantDecl : Plain;
    i++;
    scope = mod;
    if (f.kind == Plain && t[i].kind == '(') {
        // Mutable methods receive the address of the caller's record slot.
        i++;
        if (word(b, i, "mut")) { f.mut_args = 1; i++; }
        if (t[i].kind != Name) return fail(b, i, 3);
        i++;
        if (!f.mut_args && t[i].kind == '&') i++;
        uint width = type_arguments(b, i);
        if (width) {
            uint owner = function_slot(b, i, mod, false);
            if (owner == table_size(b) || !b.object[owner]) return fail(b, i, 3);
            Function decl = b.functions[b.object[owner]-1];
            if (decl.kind != RecordTemplate || type_arguments(b, decl.name) != width ||
                !same(b, decl.name+2, i+2) || (width == 5 && !same(b, decl.name+4, i+4)))
                return fail(b, i, 3);
            i += width+1;
            // Generic operator methods use the same deferred body as named methods.
            uint op = t[i+1].kind;
            if (t[i].kind != ')' || (op != Name && op != Eq && op != '<' &&
                !arithmetic_method(op))) return fail(b, i, 3);
            i += 2;
            uint err = template_function(b, i);
            if (err) return fail(b, i, err);
            { d.done = true; return; }
        }
        if (t[i].kind != Name || t[i+1].kind != ')') return fail(b, i, 3);
        uint type = read_type(b, i, false, file);
        if (enum_type(type) && type != ChanState) scope = MethodScope + (type - EnumBase);
        else if (sum_value(type)) scope = MethodScope + sum_id(type);
        else if (integer_alias(type) || string_alias(type)) scope = MethodScope + (type & 65535);
        else if (named_bytes(type)) scope = MethodScope + (type - ByteArrayBase);
        else if (type >= Record && type < Reference) scope = MethodScope + (type - Record);
        else return fail(b, i, 3);
        i++;
        f.kind = Method;
        f.argc = 1;
    }
    if (f.kind == Plain && word(b, i, "C") && t[i+1].kind == '.') {
        if (signal_binding) f.kind = SignalBinding;
        else if (word(b, i+2, "v_pthread_create_with_stack")) f.kind = WorkerCreate;
        if (next_symbol > 65535) return fail(b, i, 11);
        f.external = ushort(next_symbol++);
        i += 2;
    } else if (f.kind == Plain && t[i].kind == Name && t[i+1].kind == '.') {
        uint owner = function_slot(b, i, mod, false);
        if (owner == table_size(b) || !b.object[owner] ||
            !static_owner(b.functions[b.object[owner]-1].kind)) return fail(b, i, 3);
        f.kind = StaticMethod;
        scope = StaticScope + b.object[owner]-1;
        i += 2;
    }
    overload = f.kind == Method &&
                    (t[i].kind == Eq || t[i].kind == '<' || arithmetic_method(t[i].kind));
    if (!overload && t[i].kind != Name) return fail(b, i, 3);
    typed_global = storage && t[i+1].kind != '=';
    if (!f.external && (f.kind == Plain || f.kind == Method) && t[i+1].kind == '[') {
        if (word(b, i, "main") || word(b, i, "init")) return fail(b, i, 3);
        uint width = type_arguments(b, i);
        if (f.kind == Plain && (width == 5 || (width == 3 && deferred_signature(b, i, mod)))) {
            if (width == 5 && same(b, i+2, i+4)) return fail(b, i, 3);
            uint slot = function_slot(b, i, mod, false);
            if (slot == table_size(b) || st.count == st.capacity) return fail(b, i, 11);
            if (b.object[slot]) return fail(b, i, 4);
            f.kind = FunctionTemplate;
            f.name = i;
            i += width+1;
            uint err = template_function(b, i);
            if (err) return fail(b, i, err);
            b.functions[st.count++] = f;
            b.object[slot] = st.count;
            { d.done = true; return; }
        }
        if (!generic_call(b, i)) {
            if (f.kind != Plain || t[i+2].kind != Name || t[i+3].kind != Name)
                return fail(b, i, 3);
            uint name = i+3;
            uint constraint = named_decl(b, name, file);
            if (constraint == ~0u || b.functions[constraint].kind != SumDecl ||
                t[name+1].kind != ']' || t[name+2].kind != '(') return fail(b, i+3, 3);
            // The template holds the constraint until specialization.
            f.reloc_start = b.functions[constraint].result;
        }
        f.specialization = TypeParam;
        f.pos = templates;
        templates = id+1;
    } else if (!typed_global && !record_decl(f.kind) && t[i+1].kind != (f.kind == ConstantDecl ? '=' : '('))
        return fail(b, i, 3);
    f.name = i;
    uint slot = function_slot(b, i, scope, f.external != 0);
    if (slot == table_size(b)) return fail(b, i, 11);
    if (record_decl(f.kind)) {
        if (noinit) f.attributes |= NoInit;
        if (params) f.attributes |= ParamsStruct;
        if (!b.object[slot]) return fail(b, i, 3);
        uint index = b.object[slot]-1;
        if (b.functions[index].kind == RecordTemplate) {
            index_record_template(b, f, index, i);
            if (st.error) return;
            { d.done = true; return; }
        }
        if (t[i+1].kind != '{') return fail(b, i, 3);
        i += 2;
        // The builtin Error base is empty. Its methods need no field slot.
        if (!overlay && word(b, i, "Error")) {
            f.attributes |= EmbedsError;
            i++;
        }
        f.body = i;
        f.result = Record + index;
        if (!overlay && t[i].kind == Name && b.src[t[i].start] >= 'A' && b.src[t[i].start] <= 'Z' &&
            (t[i+1].kind == '}' || t[i+1].kind == Name || t[i+1].kind == '=')) {
            uint inner = read_type(b, i, false, file);
            if (record_ref(inner)) {
                // Embed a reference alias with a named constant default.
                if (t[i].kind != '=' || t[i+1].kind != Name || word(b, i+1, "nil") ||
                    factory_end(b, i+1)) return fail(b, i, 3);
                i += 2;
            } else if (inner < Record || inner >= Reference || inner == f.result ||
                       b.functions[inner-Record].kind == UnionDecl)
                return fail(b, f.body, 3);
            f.pos = embeddings;
            embeddings = index+1;
            f.attributes |= EmbedsRecord;
            f.argc++;
        }
        index_fields(b, f, index, i);
        if (st.error) return;
        // A function literal in a default value captures nothing. It compiles on its own.
        uint first = st.count;
        f = b.functions[index];
        index_literals(b, f, d.initializers);
        b.functions[index].limit = f.limit;
        for (uint j = first, end = 0; j < st.count; j++) {
            if (!literal_function(b, b.functions[j]) || b.functions[j].name < end) continue;
            b.functions[j].modifiers |= Exported;
            end = b.functions[j].end;
        }
        { d.done = true; return; }
    }
    previous = b.object[slot];
    if (previous) {
        // Only the declaration that reserved this name can complete it.
        if (f.kind == ConstantDecl && b.functions[previous-1].name == i)
            id = previous-1;
        else if (!f.external) {
            // Keep the portable function, but still index C-only helpers.
            // A second definition in either file remains an error.
            Function prior = b.functions[previous-1];
            if (f.kind != Plain || f.specialization || prior.kind != Plain ||
                prior.specialization || prior.external || (prior.modifiers & HasCVariant) ||
                file_tag(b, file) != (0x80000000u | PairedTag | prior.file))
                return fail(b, i, 4);
            b.functions[previous-1].modifiers |= HasCVariant;
            i++;
            uint err = template_function(b, i);
            if (err) return fail(b, i, err);
            { d.done = true; return; }
        }
    } else {
        if (st.count == st.capacity) return fail(b, i, 11);
        b.object[slot] = id + 1;
        b.functions[st.count++] = f; // Reserve the slot before indexing callbacks.
    }
}

// Read the initializer of a constant or a global.
GPU_NOINLINE void constant_declaration(Input b, LOCAL Declaring &d) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    LOCAL Function &f = d.f;
    LOCAL uint &i = d.i;
    LOCAL uint &file = d.file;
    LOCAL uint &id = d.id;
    LOCAL uint &previous = d.previous;
    LOCAL uint &initializers = d.initializers;
    LOCAL bool &cinit = d.cinit;
    LOCAL bool &storage = d.storage;
    LOCAL bool &typed_global = d.typed_global;
    uint close = 0, resume = 0;
    if (t[i].kind == '$' && !word(b, i+1, "embed_file")) {
        uint err = select_branch(b, i, close, resume);
        if (err || !close) return fail(b, i, err ? err : 18);
    }
    f.body = i;
    uint transformed = storage ? 0 : string_transform_end(b, i);
    if (t[i].kind == '$' && word(b, i+1, "embed_file")) {
        if (!text_embed(b, i)) return fail(b, i, 15);
        if (embedded_file(b, i) == st.file_count) return request_embed(b, i);
        f.result = Str;
        i += 8;
    } else if (transformed) {
        f.kind = StartupDecl;
        f.result = Str;
        i = transformed;
    } else if (cinit) {
        f.result = CMutex;
        f.kind = StartupDecl;
        i += 6;
    } else if (!storage && t[i].kind == '@') {
        uint last = compiler_string_end(b, i);
        if (!last) return fail(b, i, 18);
        f.result = Str;
        i = last;
    } else if (typed_global) {
        uint type = read_type(b, i, false, file);
        if (array_type(type) && !fixed_length(type)) {
            // Typed dynamic arrays currently require a matching empty literal.
            if (t[i].kind != '=' || t[i+1].kind != '[') return fail(b, i, 3);
            i++;
            if (read_type(b, i, false, file) != type ||
                t[i].kind != '{' || t[i+1].kind != '}') return fail(b, i, 3);
            i += 2;
        } else if (!fixed_length(type) && !signed_type(type) && !unsigned_type(type) &&
                   type != Bool && !pointer_type(type) &&
                   !(type >= Record && type < Reference && b.functions[type-Record].kind == StructDecl))
            return fail(b, f.body, 3);
        f.result = type;
        f.kind = StartupDecl;
        i--; // common end handling consumes the last type token
    } else if (storage && (word(b, i, "true") || word(b, i, "false"))) {
        f.result = Bool;
        f.kind = StartupDecl;
    } else if (storage && (t[i].kind == StringLit || t[i].kind == Number ||
               (t[i].kind == '-' && t[i+1].kind == Number))) {
        f.result = t[i].kind == StringLit ? Str : Int;
        f.kind = StartupDecl;
        if (t[i].kind == '-') i++;
    } else if (!storage && t[i].kind == '&' && t[i+1].kind == Name && t[i+2].kind != '{') {
        // The referenced constant owns the startup slot.
        // Resolve its name after all declarations have been indexed.
        i++;
    } else if (!storage && ((t[i].kind == Name && t[i+1].kind == '{') ||
               (t[i].kind == '&' && t[i+1].kind == Name && t[i+2].kind == '{'))) {
        // Resolve the reserved type now. Its constructor may appear
        // later in the file and runs once in startup order.
        uint type = read_type(b, i, false, file);
        if (type < Record || type >= ArrayUnit || b.functions[record_id(type)].kind != StructDecl ||
            t[i].kind != '{' || (record_ref(type) && t[i+1].kind != '}')) return fail(b, f.body, 3);
        f.result = type;
        f.kind = StartupDecl;
        // Body workers check field names, required fields and values.
        if (t[i+1].kind == '}') i++;
        else {
            uint err = template_group(b, i);
            if (err) return fail(b, i, err);
            i--; // common end handling consumes the closing brace
        }
    } else if (storage && t[i].kind == '[') {
        f.result = read_type(b, i, false, file);
        if (!fixed_length(f.result) || t[i].kind != '{' || t[i+1].kind != '}')
            return fail(b, i, 3);
        f.kind = StartupDecl;
        i++;
    } else if (startup_call(b, i, storage, file)) {
        f.kind = StartupDecl;
        i += t[i+1].kind == '.' ? 4 : 2;
        // The expression worker checks arity, visibility and types.
        while (t[i].kind != ')') {
            if (t[i].kind == StringLit || t[i].kind == Number || (t[i].kind == Name &&
                (t[i+1].kind == ',' || t[i+1].kind == ')'))) i++;
            else if (t[i].kind == Name && t[i+1].kind == '.' &&
                     t[i+2].kind == Name && t[i+3].kind != '(') i += 3;
            else if (t[i].kind == '.' && t[i+1].kind == Name) i += 2;
            else if (t[i].kind == '[') {
                // Commas inside the literal belong to the array.
                uint err = template_group(b, i);
                if (err) return fail(b, i, err);
            } else {
                uint end = factory_end(b, i);
                if (!end) return fail(b, i, 3);
                i = end;
            }
            if (t[i].kind != ',') break;
            if (t[++i].kind == ')') return fail(b, i, 3);
        }
        if (t[i].kind != ')') return fail(b, i, 3);
        if (!storage && (t[i+1].kind == Eq || t[i+1].kind == Ne) &&
            t[i+2].kind == StringLit) i += 2;
    } else if (!storage && t[i].kind == '&') {
        f.result = read_type(b, i, false, file);
        if (!record_ref(f.result) || t[i].kind != '{' || t[i+1].kind != '}')
            return fail(b, i, 3);
        f.kind = StartupDecl;
        i++;
    } else if (storage) return fail(b, i, 3);
    else if (t[i].kind == '{') {
        f.kind = StartupDecl;
        f.result = constant_map_type(b, i, file);
        if (!f.result || template_group(b, i)) return fail(b, f.body, 18);
        i--; // common end handling consumes the closing brace
    } else if (t[i].kind == '[' && t[i+1].kind == Name &&
               (t[i+2].kind == '(' || t[i+2].kind == '.' || t[i+2].kind == '{')) {
        // Resolve named elements after all imports and signatures.
        // The body worker checks the entire array.
        f.kind = StartupDecl;
        uint depth = 1;
        while (depth) {
            i++;
            if (!t[i].kind) return fail(b, i, 6);
            if (t[i].kind == '[') depth++;
            if (t[i].kind == ']') depth--;
        }
        if (t[i+1].kind == '!') {
            uint start = f.body+1;
            if (t[start+1].kind == '.') start += 2;
            if (t[start+1].kind != '{') {
                // A leading numeric cast fixes the width of a literal table.
                uint element = numeric_type(b, f.body+1);
                if (!fixed_of(element, 1)) return fail(b, f.body+1, 18);
                uint count = 0, at = f.body+1;
                while (at < i) {
                    if (++count > 4095) return fail(b, at, 11);
                    uint end = numeric_end(b, at);
                    if (!end || (end != i && t[end].kind != ',')) return fail(b, at, 18);
                    at = end+1;
                }
                f.result = fixed_of(element, count);
            }
            i++;
        }
    } else if (t[i].kind == '[') {
        // Resolve named elements after all scalar constants have their types.
        uint first = t[i+1].kind == '-' ? t[i+2].kind : t[i+1].kind;
        uint element = first == FloatLit ? F64 : first == Number ? Int :
                       first == RuneLit ? Rune :
                       word(b, i+1, "true") || word(b, i+1, "false") ? Bool : Str;
        f.result = ArrayUnit + element;
        uint count = 0;
        i++;
        for (;;) {
            if (++count > 4095) return fail(b, i, 11);
            if (element == Int || element == F64 ||
                (first == Name && t[i].kind != StringLit)) {
                uint end = numeric_end(b, i);
                if (!end) return fail(b, i, 18);
                i = end-1;
            } else if (element == Rune) {
                if (t[i].kind != RuneLit) return fail(b, i, 18);
            } else if (t[i].kind == Name) {
                if (t[i+1].kind == '.' && t[i+2].kind == Name) i += 2;
            } else if (t[i].kind != StringLit) return fail(b, i, 18);
            i++;
            if (t[i].kind == ',') i++;
            else if (!array_line_break(b, i)) break;
            if (t[i].kind == ']') break;
        }
        if (t[i].kind != ']') return fail(b, i, 18);
        if (t[i+1].kind == '!') {
            i++;
            f.result = fixed_of(element, count);
        }
    } else if (t[i].kind == StringLit && t[i+1].kind == '.' &&
               word(b, i+2, "bytes") && t[i+3].kind == '(' && t[i+4].kind == ')') {
        f.kind = StartupDecl;
        f.result = ArrayUnit + U8;
        i += 4;
    } else if (t[i].kind == StringLit) {
        f.result = Str;
        while (t[i+1].kind == '+' && t[i+2].kind == StringLit) i += 2;
    } else if (word(b, i, "true") || word(b, i, "false")) f.result = Bool;
    else {
        uint end = previous ? b.functions[id].end : numeric_end(b, i);
        if (!end) return fail(b, i, 18);
        b.code[f.base] = 0;
        b.code[f.base+1] = i;
        b.code[f.base+2] = t[i].kind == RuneLit && end == i+1 ? Rune : Int;
        i = end-1;
    }
    // Startup declarations reuse the tuple offset for their slot.
    if (f.kind == StartupDecl) {
        if (initializers == MaxStartup) return fail(b, f.body, 11);
        f.second = ushort(initializers++);
    }
    f.end = ++i;
    if (resume) {
        if (i != close) return fail(b, i, 18);
        i = resume;
    }
    f.limit = t[i-1].end * 8;
    b.functions[id] = f;
    { d.done = true; return; }
}

// Read the parameters and the result of a function.
GPU_NOINLINE void declaration_signature(Input b, LOCAL Declaring &d) {
    GLOBAL Token *t = b.tokens;
    LOCAL Function &f = d.f;
    LOCAL uint &i = d.i;
    LOCAL uint &file = d.file;
    LOCAL uint &scope = d.scope;
    LOCAL bool &overload = d.overload;
    while (t[i].kind != ')') {
        if (f.argc == (f.external ? 16 : 32)) return fail(b, i, 3);
        if (!f.external && word(b, i, "mut")) {
            f.mut_args |= 1u << f.argc;
            i++;
        }
        // Only this binding can borrow a V record with an inline native UUID.
        uint arg = i + uint(t[i].kind == Name);
        if (f.external && f.argc == 2 && t[arg].kind == '&' &&
            word(b, arg+1, "V3RusageInfo") && word(b, f.name, "proc_pid_rusage")) {
            i = arg;
            f.body = read_type(b, i, false, file);
            if (!record_ref(f.body) || t[i].kind != ')') return fail(b, i, 3);
            f.kind = ProcRusage;
            f.argc++;
            break;
        }
        uint type = f.external ? read_type(b, i, true, file) : Void;
        if (!type) {
            if (t[i].kind == Name) i++;
            else if (!f.external || !f.argc || t[i].kind != '.') return fail(b, i, 3);
            if (f.external && f.kind != WorkerCreate && f.argc && t[i].kind == '.' && t[i+1].kind == '.' &&
                t[i+2].kind == '.' && (word(b, i+3, "int") || word(b, i+3, "voidptr"))) {
                if (f.kind == FloatBinding) return fail(b, i, 3);
                f.kind = Variadic;
                if (word(b, i+3, "voidptr")) f.attributes |= PointerVarargs;
                i += 4;
                if (t[i].kind != ')') return fail(b, i, 3);
                break;
            }
            if (!f.external && t[i].kind == '.' && t[i+1].kind == '.' && t[i+2].kind == '.') {
                if (f.mut_args & (1u << f.argc)) return fail(b, i, 3);
                i += 3;
                f.attributes |= PackedArgs;
            }
            bool map_ref = t[i].kind == '&' && word(b, i+1, "map");
            if (map_ref && (f.mut_args & (1u << f.argc))) return fail(b, i, 3);
            bool worker_callback = f.kind == WorkerCreate && f.argc == 2;
            type = (f.external && !worker_callback) || f.specialization || word(b, i, "array") || map_ref ?
                signature_type(b, i, f) : declared_type(b, i, file);
            if (type == RawArray && ((f.mut_args & (1u << f.argc)) ||
                (f.attributes & PackedArgs))) return fail(b, i, 3);
            if ((f.attributes & PackedArgs) && (t[i].kind != ')' ||
                (type >= 32*ArrayUnit && type != Opaque)))
                return fail(b, i, 3);
        }
        if (!type) return fail(b, i, 3);
        if (f.external && float_type(type)) {
            if (f.kind != Plain && f.kind != FloatBinding) return fail(b, i, 3);
            f.kind = FloatBinding;
        }
        if (f.kind == FloatBinding && f.argc >= 8) return fail(b, i, 3);
        f.argc++;
        if (t[i].kind == ')') break;
        if (t[i].kind != ',') return fail(b, i, 3);
        i++;
    }
    i++;
    if (!f.external && (t[i].kind == '!' || t[i].kind == '?')) {
        f.modifiers |= t[i++].kind;
    }
    if (!f.external && t[i].kind == '(') {
        if (f.specialization) return fail(b, i, 3);
        i++;
        f.result = read_type(b, i, false, file);
        if (!f.result || t[i++].kind != ',') return fail(b, i-1, 3);
        if (i - f.name > 255) return fail(b, i, 11);
        f.second = uchar(i - f.name);
        uint count = 1;
        for (;;) {
            if (++count > 8 || !read_type(b, i, false, file)) return fail(b, i, 3);
            if (t[i].kind == ')') break;
            if (t[i].kind != ',') return fail(b, i, 3);
            i++;
        }
        i++;
    } else f.result = signature_type(b, i, f);
    if (overload) {
        uint owner = scope - MethodScope;
        Function receiver = b.functions[owner];
        uint op = t[f.name].kind;
        bool valid_result = arithmetic_method(op) ? f.result == receiver.result : f.result == Bool;
        // Subtraction may also yield an integer difference such as time.Duration.
        if (op == '-' && (signed_type(f.result) || unsigned_type(f.result))) valid_result = true;
        bool sum_eq = receiver.kind == SumDecl && t[f.name].kind == Eq && t[f.name-3].kind != '&';
        if ((!sum_eq && receiver.kind != StructDecl) || f.argc != 2 || f.mut_args ||
            f.specialization || f.attributes || f.second || error_kind(f) || !valid_result ||
            param_type(b, f, 1) != receiver.result) return fail(b, f.name, 3);
    }
    if ((f.attributes & NoReturn) && f.result) return fail(b, i, 3);
    if (f.attributes & Disabled) {
        bool plain = f.kind == Plain && !f.external && !f.mut_args && !word(b, f.name, "main");
        bool method = f.kind == Method && f.argc == 1 && !f.mut_args;
        if ((!plain && !method) || f.result || error_kind(f) ||
            f.specialization || f.attributes != Disabled) return fail(b, f.name, 3);
    }
}

// Classify a C function by its name.
GPU_NOINLINE void external_declaration(Input b, LOCAL Declaring &d) {
    LOCAL Function &f = d.f;
    LOCAL uint &file = d.file;
    LOCAL uint &id = d.id;
    LOCAL uint &previous = d.previous;
    LOCAL uint &signal_id = d.signal_id;
    LOCAL uint &rusage_id = d.rusage_id;
    LOCAL uint &worker_id = d.worker_id;
    LOCAL uint &free_id = d.free_id;
    LOCAL uint &next_symbol = d.next_symbol;
    LOCAL bool &signal_binding = d.signal_binding;
    LOCAL bool &cache_binding = d.cache_binding;
    LOCAL bool &cmdexec_poll = d.cmdexec_poll;
    LOCAL bool &poll_binding = d.poll_binding;
    if (word(b, f.name, "v_pthread_zero") &&
        (f.argc || f.result != Pthread)) return fail(b, f.name, 3);
    if (word(b, f.name, "v_pthread_is_current") &&
        (f.argc != 1 || param_type(b, f, 0) != Pthread ||
         c_slot_type(f.result) != I32)) return fail(b, f.name, 3);
    if (f.kind == WorkerCreate) {
        if (f.attributes || f.argc != 4 || c_slot_type(f.result) != I32 ||
            param_type(b, f, 0) != PthreadPointer || param_type(b, f, 1) != U64 ||
            param_type(b, f, 3) != Opaque) return fail(b, f.name, 3);
        uint callback = param_type(b, f, 2);
        if (!callback_type(callback)) return fail(b, f.name, 3);
        Function sig = b.functions[callback - CallbackBase];
        if (sig.argc != 1 || sig.result != Opaque || error_kind(sig) ||
            param_type(b, sig, 0) != Opaque) return fail(b, f.name, 3);
        if (!previous) worker_id = id+1;
    }
    if (!previous && word(b, f.name, "free")) free_id = id+1;
    if (f.kind == ProcRusage) {
        if (f.attributes || c_slot_type(f.result) != I32 ||
            c_slot_type(param_type(b, f, 0)) != I32 || c_slot_type(param_type(b, f, 1)) != I32)
            return fail(b, f.name, 3);
        if (!previous) rusage_id = id+1;
    }
    if (signal_binding && (f.kind != SignalBinding || f.argc != 2 || f.result != Opaque ||
        param_type(b, f, 0) != I32 || !callback_type(param_type(b, f, 1))))
        return fail(b, f.name, 3);
    if (signal_binding && !previous) signal_id = id+1;
    if (cache_binding) {
        if (f.kind != Plain || f.argc != 2 || f.result != I32 ||
            param_type(b, f, 0) != CStr || param_type(b, f, 1) != CStr)
            return fail(b, f.name, 3);
        f.kind = CachePublish;
    }
    if (poll_binding) {
        if (f.kind != Plain || f.argc != 2 || f.result != I16 ||
            param_type(b, f, 0) != (cmdexec_poll ? Int : I32) || param_type(b, f, 1) != I16)
            return fail(b, f.name, 3);
        f.kind = PollRevents;
    }
    if (uint code = intrinsic(b, f.name)) {
        if (!intrinsic_signature(b, f, code)) return fail(b, f.name, 3);
        f.kind = IntrinsicOp;
    }
    if (word(b, f.name, "atexit")) {
        uint type = param_type(b, f, 0);
        if (f.kind != Plain || f.attributes || f.argc != 1 || c_slot_type(f.result) != I32 ||
            (type != Opaque && !callback_type(type))) return fail(b, f.name, 3);
        f.kind = ExitBinding;
    }
    if (previous) {
        if (!same_c_signature(b, b.functions[previous-1], f)) {
            // The program can declare C functions of the builtin sources differently.
            if (!library_file(b, file)) return fail(b, f.name, 4);
            next_symbol--;
            { d.done = true; return; }
        }
        b.functions[previous-1].attributes |= f.attributes & NoReturn;
        // Prefer the explicit width regardless of declaration order.
        if (f.result == I32) b.functions[previous-1].result = I32;
        next_symbol--;
        { d.done = true; return; }
    }
    // Intrinsics lower to instructions and need no external symbol.
    if (f.kind == IntrinsicOp) next_symbol--;
    if (word(b, f.name, "main")) return fail(b, f.name, 4);
    if (word(b, f.name, "__error") && (f.argc || f.result != I32Pointer))
        return fail(b, f.name, 3);
    for (uint j = 1; j < BuiltinSymbols; j++) {
        if (word(b, f.name, runtime_symbol(j))) {
            f.external = ushort(j);
            next_symbol--;
            break;
        }
    }
    b.functions[id] = f;
    { d.done = true; return; }
}

// Read a function, constant, global or struct, or the implicit main of a script.
GPU_NOINLINE void declaration(Input b, LOCAL Declaring &d) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    LOCAL Function &f = d.f;
    LOCAL uint &i = d.i;
    LOCAL uint &file = d.file;
    LOCAL uint &mod = d.mod;
    LOCAL uint &id = d.id;
    LOCAL uint &initializers = d.initializers;
    LOCAL bool &globals = d.globals;
    LOCAL bool &storage = d.storage;
    LOCAL bool &overlay = d.overlay;
    LOCAL bool &typed_global = d.typed_global;
    id = st.count;
    storage = globals && word(b, i, "__global");
    overlay = word(b, i, "union");
    if (storage || word(b, i, "fn") || word(b, i, "const") || word(b, i, "struct") || overlay) {
        declaration_header(b, d);
        if (st.error || d.done) return;
        i = f.specialization ? parameter_start(b, f) : i + (typed_global ? 1 : 2);
        if (f.kind == ConstantDecl) return constant_declaration(b, d);
        declaration_signature(b, d);
        if (st.error) return;
        if (f.external) return external_declaration(b, d);
        if (f.kind == Plain && word(b, f.name, "init")) {
            if (f.argc || f.result || error_kind(f) || f.attributes) return fail(b, f.name, 3);
            if (initializers == MaxStartup) return fail(b, f.name, 11);
            f.kind = ModuleInit;
            f.second = ushort(initializers++);
        }
        if (!mod && f.kind == Plain && word(b, f.name, "main")) {
            if (f.argc || f.result || (f.attributes & RequiresUnsafe)) return fail(b, f.name, 3);
            st.entry = id;
        }
        if (t[i].kind != '{') return fail(b, i, 3);
        f.body = ++i;
        uint depth = 1;
        while (depth) {
            if (!t[i].kind) return fail(b, i, 6);
            if (t[i].kind == Bad) return fail(b, i, 1);
            if (t[i].kind == '{') depth++;
            if (t[i].kind == '}') depth--;
            i++;
        }
        f.end = i - 1;
        if (f.attributes & Disabled) f.body = f.end;
    } else if (!file && !st.count && (st.file_count == 1 || (file_tag(b, 1) & EmbedTag))) {
        // A single script has an implicit main.
        st.entry = 0;
        st.count = 1;
        f.name = f.body = i;
        while (t[i].kind) i++;
        f.end = i;
    } else return fail(b, i, 2);
    f.limit = t[f.end].end * 8;
    if (!f.specialization) index_literals(b, f, initializers);
    if (st.error) return;
    b.functions[id] = f;
}

// Resolve signatures before launching body workers, including forward calls.
GPU void index_program(Input b) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    st.entry = st.capacity;
    bool selections = false;
    index_imports(b, selections);
    if (st.error) return;
    Declaring d = {};
    LOCAL Function &f = d.f;
    LOCAL uint &i = d.i;
    LOCAL uint &mod = d.mod;
    LOCAL uint &initializers = d.initializers;
    LOCAL uint &templates = d.templates;
    LOCAL uint &embeddings = d.embeddings;
    LOCAL uint &interfaces = d.interfaces;
    LOCAL uint &signal_id = d.signal_id;
    LOCAL uint &rusage_id = d.rusage_id;
    LOCAL uint &worker_id = d.worker_id;
    LOCAL uint &free_id = d.free_id;
    LOCAL uint &next_symbol = d.next_symbol;
    LOCAL bool &globals = d.globals;
    LOCAL bool &signal_binding = d.signal_binding;
    LOCAL bool &cache_binding = d.cache_binding;
    LOCAL bool &cmdexec_poll = d.cmdexec_poll;
    LOCAL bool &poll_binding = d.poll_binding;
    LOCAL bool &cinit = d.cinit;
    LOCAL bool &params = d.params;
    LOCAL bool &noinit = d.noinit;
    next_symbol = BuiltinSymbols; // fixed symbols in layout_macho
    for (uint slot = 0; slot < table_size(b); slot++) b.object[slot] = 0;
    declare_types(b);
    if (st.error) return;
    for (uint file = 0; file < st.file_count; file++) {
        // Give the payload its own worker and code range. The first word
        // maps the input to its callable literal for all body workers.
        if (file_tag(b, file) & EmbedTag) {
            Function data = {};
            data.kind = EmbeddedText;
            data.file = file;
            data.body = file_tag(b, file) & ~EmbedTag;
            if (st.count == st.capacity) return fail(b, data.body, 11);
            data.base = b.files[file]*8 + 1;
            data.limit = b.files[file+1]*8;
            data.result = Str;
            b.code[data.base-1] = st.count;
            b.functions[st.count++] = data;
            continue;
        }
        i = imports_begin(b, file);
        globals = has_globals(b, b.files[file]);
        mod = file_module(b, file);
        d.file = file;
        while (word(b, i, "import")) i = import_info(b, i)[ImportNext];
        while (t[i].kind) {
            if (t[i].kind == Bad) return fail(b, i, 1);
            signal_binding = t[i].kind == '#' && word(b, i+1, "define") &&
                directive(b, i, "#define v_signal_with_handler_cast(sig, handler) signal((sig), (void (*)(int))(handler))");
            if (signal_binding && (!word(b, i, "fn") || !word(b, i+1, "C") || t[i+2].kind != '.' ||
                !word(b, i+3, "v_signal_with_handler_cast"))) return fail(b, i, 3);
            if (t[i].kind == '#' && word(b, i+1, "flag")) {
                // Darwin provides pthreads and libm in libSystem. Include directories
                // are unnecessary for prebuilt native objects.
                if (directive(b, i, "#flag -lpthread") || directive(b, i, "#flag -lm") ||
                    directive(b, i, "#flag -I @VEXEROOT/thirdparty/stdatomic/nix") ||
                    directive(b, i, "#flag darwin -I @VEXEROOT/thirdparty/tcc/include") ||
                    directive(b, i, "#flag darwin -I@VEXEROOT/thirdparty/legacy/include/LegacySupport")) continue;
                uint err = object_flag(b, i);
                if (err) return fail(b, i, err);
                continue;
            }
            // The Linux timerfd declarations are inert on Darwin.
            if (t[i].kind == '#' && directive(b, i, "#include linux <sys/timerfd.h>")) continue;
            // The headers of the system accompany explicit V declarations.
            // No preprocessing or header lookup is needed.
            if (t[i].kind == '#' && word(b, i+1, "include") && t[i+2].kind == '<') {
                uint end = i+3;
                while (t[end].kind && t[end].kind != '>' && !starts_line(b, end)) end++;
                if (t[end].kind != '>') return fail(b, i, 3);
                i = end+1;
                continue;
            }
            // This particular V binding has a native Darwin implementation.
            // Match the directive and its declaration without opening the header.
            cache_binding = t[i].kind == '#' && word(b, i+1, "insert") &&
                word(b, i+2, "\"@VEXEROOT/vlib/v/driver/native_object_cache.h\"");
            if (!cache_binding && t[i].kind == '#' && word(b, i+1, "insert")) {
                uint err = object_flag(b, i);
                if (err) return fail(b, i, err);
                continue;
            }
            if (cache_binding) {
                i += 3;
                if (!word(b, i, "fn") || !word(b, i+1, "C") || t[i+2].kind != '.' ||
                    !word(b, i+3, "v_native_object_cache_publish")) return fail(b, i, 3);
            }
            bool include = t[i].kind == '#' && word(b, i+1, "include");
            if (include && directive(b, i, "#include \"@VMODROOT/vlib/v/pthread_helper.h\"")) continue;
            cmdexec_poll = include &&
                (word(b, i+2, "\"@VMODROOT/vlib/v/cmdexec/cmdexec_poll.h\"") ||
                 word(b, i+2, "\"@VEXEROOT/vlib/v/cmdexec/cmdexec_poll.h\""));
            poll_binding = cmdexec_poll || (include && word(b, i+2, "\"@DIR/fd_poll.h\""));
            if (poll_binding) {
                i += 3;
                // cmdexec declares the separate child wait object between the
                // poll directive and its V binding. Keep it in the link inputs.
                if (cmdexec_poll && t[i].kind == '#' && word(b, i+1, "flag")) {
                    uint err = object_flag(b, i);
                    if (err) return fail(b, i, err);
                }
                if (!word(b, i, "fn") || !word(b, i+1, "C") || t[i+2].kind != '.' ||
                    !word(b, i+3, cmdexec_poll ? "v_cmdexec_poll_revents" : "v_os_fd_poll_revents"))
                    return fail(b, i, 3);
            }
            f = Function{};
            d.done = false;
            f.base = t[i].start * 8;
            f.file = file;
            bool flags = false, trusted = false;
            cinit = globals && t[i].kind == '@' && t[i+1].kind == '[' &&
                         word(b, i+2, "cinit") && t[i+3].kind == ']';
            if (cinit) {
                i += 4;
                if (!word(b, i, "__global") || t[i+1].kind != Name || !word(b, i+2, "C") ||
                    t[i+3].kind != '.' || !word(b, i+4, "pthread_mutex_t") || t[i+5].kind != '=' ||
                    !word(b, i+6, "C") || t[i+7].kind != '.' || !word(b, i+8, "PTHREAD_MUTEX_INITIALIZER"))
                    return fail(b, i, 3);
            }
            while (t[i].kind == '@' && t[i+1].kind == '[') {
                uint attr = i+2;
                if (word(b, attr, "aligned")) {
                    if (t[attr+1].kind != ':' || t[attr+3].kind != ']') return fail(b, attr, 3);
                    uint alignment = decimal_size(b, t[attr+2]);
                    i = attr+4;
                    uint decl = i + uint(word(b, i, "pub"));
                    if (!alignment || alignment > 4096 || (alignment & (alignment-1)) ||
                        !word(b, decl, "struct") || word(b, decl+1, "C")) return fail(b, attr, 3);
                    // Constructors have no second result. Store log2(alignment).
                    while (alignment > 1) { f.second++; alignment >>= 1; }
                    break;
                }
                if (word(b, attr, "flag") && t[attr+1].kind == ']' &&
                    word(b, attr+2+uint(word(b, attr+2, "pub")), "enum")) {
                    i = attr+2;
                    flags = true;
                    break;
                }
                if (word(b, attr, "heap") || word(b, attr, "params") || word(b, attr, "c_extern") ||
                    word(b, attr, "typedef") || word(b, attr, "noinit"))
                    break;
                for (;;) {
                    if (word(b, attr, "trusted")) trusted = true;
                    else if (word(b, attr, "unsafe")) f.attributes |= RequiresUnsafe;
                    else if (word(b, attr, "noreturn")) f.attributes |= NoReturn;
                    else if (word(b, attr, "if") && t[attr+1].kind == Name && t[attr+2].kind == '?') {
                        // With no optional defines, every term in this list is false.
                        f.attributes |= Disabled;
                        attr += 2;
                        while (t[attr+1].kind == Or || t[attr+1].kind == And) {
                            if (t[attr+2].kind != Name || t[attr+3].kind != '?') return fail(b, attr+2, 3);
                            attr += 3;
                        }
                    }
                    else if ((word(b, attr, "deprecated") || word(b, attr, "deprecated_after") ||
                              word(b, attr, "noescape")) && t[attr+1].kind == ':' &&
                             t[attr+2].kind == StringLit) attr += 2;
                    // Optimization hints do not change the subset's checked accesses.
                    else if (!word(b, attr, "direct_array_access") && !word(b, attr, "manualfree") && !word(b, attr, "noalloc") &&
                             !word(b, attr, "inline") && !word(b, attr, "noinline") &&
                             !word(b, attr, "no_profile") && !word(b, attr, "no_trace") && !word(b, attr, "nosuspend") &&
                             !word(b, attr, "ignore_overflow") && !word(b, attr, "markused")) return fail(b, attr, 2);
                    attr++;
                    if (t[attr].kind == ']') break;
                    if (t[attr++].kind != ';') return fail(b, attr-1, 2);
                }
                i = attr+1;
            }
            params = false;
            // Struct constructors already allocate process-lifetime heap storage.
            if (t[i].kind == '@' && t[i+1].kind == '[' && t[i+3].kind == ']' &&
                (word(b, i+2, "params") || word(b, i+2, "heap")) &&
                word(b, i+4+uint(word(b, i+4, "pub")), "struct")) {
                params = word(b, i+2, "params");
                i += 4;
            }
            if (t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "c_extern")) {
                uint end = i+3;
                if (t[end].kind == ';' && word(b, end+1, "markused")) end += 2;
                if (t[end].kind == ']' && word(b, end+1, "fn") && word(b, end+2, "C")) i = end+1;
            }
            noinit = t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "noinit") &&
                          t[i+3].kind == ']' && word(b, i+4+uint(word(b, i+4, "pub")), "struct");
            if (noinit) i += 4;
            bool is_typedef = t[i].kind == '@' && t[i+1].kind == '[' &&
                              word(b, i+2, "typedef") && t[i+3].kind == ']';
            if (is_typedef) i += 4;
            if (word(b, i, "pub")) { f.modifiers |= Exported; i++; }
            // A trusted C declaration still uses the normal ABI and argument checks.
            if (trusted && !(word(b, i, "fn") && word(b, i+1, "C") && t[i+2].kind == '.'))
                return fail(b, i, 3);
            if (f.attributes && !word(b, i, "fn")) return fail(b, i, 3);
            if (word(b, i, "struct") && word(b, i+1, "C") && t[i+2].kind == '.') {
                // C records remain opaque unless the target defines a layout.
                i += 3;
                if (t[i].kind != Name || t[i+1].kind != '{') return fail(b, i, 3);
                if ((mach_port_type(b, i) || word(b, i, "pthread_t")) &&
                    (!is_typedef || t[i+2].kind != '}')) return fail(b, i, 3);
                uint record = native_record_type(b, i);
                i += 2;
                if (record) {
                    uint last = native_declaration(b, record, i);
                    if (!last) return fail(b, i, 3);
                    i = last;
                    i++;
                    continue;
                }
                while (t[i].kind != '}') {
                    field_section(b, i, false);
                    if (t[i].kind != Name) return fail(b, i, 3);
                    i++;
                    if (t[i].kind == '[' && t[i+2].kind == ']') {
                        ulong count = 0;
                        if (t[i+1].kind == Name) count = fixed_dimension(b, i, file);
                        else if (t[i+1].kind != Number || parse_integer(b, i+1, U32, false, count))
                            return fail(b, i, 3);
                        uint name = i+3;
                        uint elem = fixed_element(b, name, file);
                        if (name != i+3 || !count || !(word(b, i+3, "char") || signed_type(elem) || unsigned_type(elem)))
                            return fail(b, i, 3);
                        i += 4;
                    } else if (!read_type(b, i, true, file)) {
                        if (t[i].kind != Name) return fail(b, i, 3);
                        uint field = read_type(b, i, false, file);
                        if (!callback_type(field) && !native_record(field) && !integer_alias(field))
                            return fail(b, i, 3);
                    }
                }
                i++;
                continue;
            }
            if (is_typedef) return fail(b, i, 3);
            if (word(b, i, "interface")) {
                index_interface(b, i, file, mod, interfaces);
                if (st.error) return;
                continue;
            }
            if (word(b, i, "type")) {
                // Check the explicit V binding against the Darwin arm64 ABI.
                if (word(b, i+1, "C") && t[i+2].kind == '.' && word(b, i+3, "time_t") &&
                    t[i+4].kind == '=' && word(b, i+5, "i64")) {
                    i += 6;
                    continue;
                }
                if (t[i+1].kind != Name || t[i+2].kind != '=') return fail(b, i, 3);
                if (sum_definition(b, i+3)) {
                    uint slot = function_slot(b, i+1, mod, false);
                    if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
                    GLOBAL Function &decl = b.functions[b.object[slot]-1];
                    decl.base = f.base;
                    i += 3;
                    // Variant ordinals are local to this sum. Keep the type table
                    // in its unused instruction range, as for enum values.
                    for (;;) {
                        uint at = i;
                        uint type = read_type(b, i, false, file);
                        if (!signed_type(type) && !unsigned_type(type) && !float_type(type) &&
                            type != Bool && type != Str && !string_alias(type) && !enum_type(type) && !array_type(type) &&
                            !(type >= Record && type < Reference)) return fail(b, at, 18);
                        if (decl.argc == 32) return fail(b, at, 11);
                        for (uint j = 0; j < decl.argc; j++)
                            if (b.code[decl.base+j] == type) return fail(b, at, 4);
                        b.code[decl.base + decl.argc++] = type;
                        if (t[i].kind != '|') break;
                        i++;
                    }
                } else if (word(b, i+3, "fn") && t[i+4].kind == '(') {
                    uint slot = function_slot(b, i+1, mod, false);
                    if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
                    i += 3;
                    if (!declared_type(b, i, file, b.object[slot])) return fail(b, i, 3);
                } else if (t[i+3].kind == '&') {
                    uint slot = function_slot(b, i+1, mod, false);
                    if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
                    Function alias = b.functions[b.object[slot]-1];
                    if (alias.kind != ReferenceAlias || alias.name != i+1) return fail(b, i, 3);
                    i = alias.end;
                } else if (integer_type(b, i+3) || word(b, i+3, "string")) i += 4;
                else if (t[i+3].kind == Name) {
                    uint slot = function_slot(b, i+1, mod, false);
                    if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
                    GLOBAL Function &alias = b.functions[b.object[slot]-1];
                    if (alias.kind != RecordAlias || alias.name != i+1) return fail(b, i, 3);
                    uint name = i+3;
                    uint id = named_decl(b, name, file);
                    if (id == ~0u || b.functions[id].kind != StructDecl) return fail(b, i, 3);
                    alias.body = id;
                    i = name+1;
                }
                else if (t[i+3].kind == '[' && t[i+4].kind == ']' && word(b, i+5, "u8")) i += 6;
                else return fail(b, i, 3);
                continue;
            }
            if (word(b, i, "enum")) {
                bool byte_enum = word(b, i+2, "as") && word(b, i+3, "u8");
                uint open = i + (byte_enum ? 4 : 2);
                if (t[i+1].kind != Name || t[open].kind != '{') return fail(b, i, 3);
                uint slot = function_slot(b, i+1, mod, false);
                if (slot == table_size(b) || !b.object[slot]) return fail(b, i, 3);
                GLOBAL Function &decl = b.functions[b.object[slot]-1];
                decl.attributes = flags;
                i = open+1;
                decl.body = decl.end = i;
                decl.base = f.base;
                while (t[i].kind == Name) {
                    if (decl.end-decl.body >= 65536) return fail(b, i, 11);
                    for (uint j = decl.body; j < decl.end; j++)
                        if (same(b, i, b.code[decl.base + EnumHeader + 2*(j-decl.body)])) return fail(b, i, 4);
                    uint name = i++;
                    uint init = 0;
                    if (t[i].kind == '=') {
                        init = ++i;
                        if (t[i].kind == '-') i++;
                        if (i == init && word(b, i, "C") && t[i+1].kind == '.' && t[i+2].kind == Name)
                            i += 2;
                        else if (t[i].kind != Number && !(i == init && t[i].kind == Name))
                            return fail(b, i, 18);
                        i++;
                    }
                    uint member = decl.base + EnumHeader + 2*(decl.end - decl.body);
                    b.code[member] = name;
                    b.code[member+1] = init;
                    decl.end++;
                }
                if (decl.end == decl.body || t[i].kind != '}') return fail(b, i, 3);
                decl.limit = t[i].end * 8;
                i++;
                continue;
            }
            if (word(b, i, "const") && word(b, i+1, "C") && t[i+2].kind == '.') {
                if (memory_order_value(b, i+3) == ~0u || !word(b, i+4, "i32")) return fail(b, i, 3);
                i += 5;
                continue;
            }
            declaration(b, d);
            if (st.error) return;
        }
    }
    if (st.entry == st.capacity) return fail(b, 0, 5);
    if (selections) {
        validate_selections(b);
        if (st.error) return;
    }
    // The worker entry releases its argument block. Reuse C.free when
    // declared and otherwise reserve a linker symbol just for this program.
    if (worker_id) {
        if (!free_id) {
            if (st.count == st.capacity || next_symbol > 65535) return fail(b, 0, 11);
            Function release = {};
            release.kind = WorkerFree;
            release.external = ushort(next_symbol);
            b.functions[st.count++] = release;
            free_id = st.count;
        }
        b.functions[worker_id-1].body = free_id-1;
    }
    if (rusage_id && !rusage_layout(b, b.functions[rusage_id-1].body))
        return fail(b, b.functions[rusage_id-1].name, 3);
    // A named callback can be declared after the binding, in another file.
    if (signal_id) {
        GLOBAL Function &f = b.functions[signal_id-1];
        uint id = param_type(b, f, 1) - CallbackBase;
        Function sig = b.functions[id];
        if (sig.argc != 1 || sig.result || error_kind(sig)) return fail(b, f.name, 3);
        uint arg = param_type(b, sig, 0);
        if (!enum_type(arg) || arg == ChanState || !word(b, b.functions[arg-EnumBase].name, "Signal"))
            return fail(b, f.name, 3);
        f.result = HandlerBase + id;
    }
    // Forward declarations are now complete. Limit promotion to one level
    // and reject recursive embedding before constructors can call each other.
    for (uint j = embeddings; j; j = b.functions[j-1].pos) {
        Function f = b.functions[j-1];
        i = f.body;
        uint inner = read_type(b, i, false, f.file);
        Function embedded = b.functions[record_origin(b, record_id(inner))];
        if (embedded.attributes & EmbedsRecord) return fail(b, f.body, 3);
        if (record_ref(inner)) {
            // Promoted initializers construct the same empty payload as the default.
            uint slot = function_slot(b, i+1, file_module(b, f.file), false);
            if (slot == table_size(b) || !b.object[slot]) return fail(b, i+1, 9);
            Function value = b.functions[b.object[slot]-1];
            if (value.kind != StartupDecl || value.result != inner || t[value.body].kind != '&' ||
                embedded.mut_args || embedded.offset) return fail(b, i+1, 18);
        }
    }
    if (interfaces) {
        resolve_interfaces(b, interfaces);
        if (st.error) return;
    }
    if (templates) {
        specialize_calls(b, templates);
        if (st.error) return;
    }
    st.size = initializers;
}

// Workers read the completed declaration table. Publish results only
// after all lookups finish, preserving the first diagnostic in source order.
GPU uint startup_type(Input b, Function f, LOCAL uint &resolved, LOCAL uint &name) {
    GLOBAL Token *t = b.tokens;
    bool array = t[f.body].kind == '[';
    name = f.body + (array ? 1 : 0);
    uint mod = file_module(b, f.file);
    uint cast = array && t[name+1].kind == '(' ? numeric_type(b, name) : Void;
    if (cast) {
        resolved = ArrayUnit + cast;
        return 0;
    }
    bool external = t[name+1].kind == '.' && word(b, name, "C");
    uint imported = !external && t[name+1].kind == '.' ? qualifier_module(b, f.file, name) : 0;
    if (imported) mod = imported;
    if (external || imported) name += 2;
    uint slot = external ? function_slot(b, name, mod, true) :
                visible_slot(b, f.file, name, mod, imported != 0);
    if (slot == table_size(b) || !b.object[slot]) return 9;
    Function target = b.functions[b.object[slot]-1];
    if (imported && !is_exported(target)) return 9;
    if (array && t[name+1].kind == '{') {
        if (target.kind != StructDecl) return 18;
        resolved = ArrayUnit + target.result;
        if (t[f.end-1].kind == '!') {
            // Count top-level struct literals, skipping nested initializers.
            uint at = f.body+1, count = 0;
            while (at < f.end-2) {
                if (++count > 4095) return 11;
                if (t[at].kind != Name) return 18;
                at++;
                if (t[at].kind == '.' && t[at+1].kind == Name) at += 2;
                if (t[at].kind != '{') return 18;
                uint depth = 1;
                while (depth) {
                    if (++at >= f.end-2) return 18;
                    if (t[at].kind == '{') depth++;
                    if (t[at].kind == '}') depth--;
                }
                at++;
                if (at < f.end-2 && t[at++].kind != ',') return 18;
            }
            resolved = FixedRecordBase + ((count-1) << 16) + record_id(target.result);
        }
        return 0;
    }
    if (array && t[name+1].kind != '(') {
        if (target.kind != EnumDecl && target.kind != ConstantDecl && target.kind != StartupDecl)
            return 18;
        // The referenced constant may itself have a call initializer.
        b.code[f.base] = b.object[slot]-1;
        return 0;
    }
    if (target.kind != Plain || target.specialization || !target.result ||
        error_kind(target) || target.second || target.attributes ||
        (array && target.result >= 32*ArrayUnit)) return 18;
    uint op = t[f.end-2].kind;
    if (!array && (op == Eq || op == Ne)) {
        if (target.result != Str) return 18;
        resolved = Bool;
    } else resolved = target.result + (array ? ArrayUnit : 0);
    return 0;
}

GPU void resolve_startups(Input b, uint lane, uint lanes) {
    for (uint j = lane; j < b.state->count; j += lanes) {
        Function f = b.functions[j];
        if (f.kind != StartupDecl || f.result) continue;
        uint result = 0, name = 0;
        // The first word records an unresolved array dependency.
        uint err = startup_type(b, f, result, name);
        b.code[f.base+1] = err;
        b.code[f.base+2] = err ? name : result;
    }
}

GPU void finish_index(Input b) {
    GLOBAL State &st = *b.state;
    GLOBAL Token *t = b.tokens;
    for (uint j = 0; j < st.count; j++) {
        GLOBAL Function &f = b.functions[j];
        if (f.kind == ConstantDecl && t[f.body].kind == '&') {
            uint slot = function_slot(b, f.body+1, file_module(b, f.file), false);
            if (slot == table_size(b) || !b.object[slot]) return fail(b, f.body+1, 9);
            uint id = b.object[slot]-1;
            Function value = b.functions[id];
            if (!word(b, value.name-1, "const")) return fail(b, f.body+1, 18);
            if (value.kind == ConstantDecl) {
                // A named sum conversion gets its final type in resolve_constants.
                uint name = value.body;
                uint type = plain_type(b, name, false, value.file);
                if (!sum_value(type) || t[name].kind != '(') return fail(b, f.body+1, 18);
                f.result = SumRef + sum_id(type);
            } else {
                if (value.kind != StartupDecl || value.result < Record || value.result >= Reference ||
                    t[value.body+1].kind != '{') return fail(b, f.body+1, 18);
                f.result = Reference + (value.result - Record);
            }
            f.reloc_start = id; // free until object layout
            continue;
        }
        if (f.kind != StartupDecl || f.result) continue;
        uint err = b.code[f.base+1], value = b.code[f.base+2];
        if (err) return fail(b, value, err);
        f.result = value;
    }
    resolve_constants(b);
    if (st.error) return;
    for (uint j = 0; j < st.count; j++) {
        GLOBAL Function &f = b.functions[j];
        if (f.kind == ConstantDecl && t[f.body].kind == '[' && t[f.body+1].kind == Name) {
            uint first = f.body+1;
            uint id = named_decl(b, first, f.file);
            uint type = id == ~0u ? uint(Void) : uint(b.functions[id].result);
            if (signed_type(type) || unsigned_type(type) || float_type(type) || type == Bool || type == Rune) {
                uint length = fixed_length(f.result);
                uint array = length ? fixed_of(type, length) : ArrayUnit + type;
                if (array) f.result = array;
            }
        }
        if (f.kind == ConstantDecl && sum_ref(f.result) && t[f.body].kind == '&') {
            // Share the box across all references, even when the address
            // precedes its target or multiple constants take that address.
            GLOBAL Function &value = b.functions[f.reloc_start];
            if (value.result != SumBase + sum_id(f.result)) return fail(b, f.body, 18);
            if (!store_sum_constant(b, value)) return fail(b, f.body, 11);
            continue;
        }
        if (f.kind != StartupDecl) continue;
        if (f.result >= Record && f.result < Reference && t[f.body+1].kind == '{') {
            // A field can borrow a forward sum constant directly, without a
            // separate address declaration. Reserve its box before emission.
            for (uint i = f.body+2; i+2 < f.end; i++) {
                if (t[i].kind != ':' || t[i+1].kind != '&' || t[i+2].kind != Name) continue;
                uint slot = function_slot(b, i+2, file_module(b, f.file), false);
                if (slot == table_size(b) || !b.object[slot]) continue;
                GLOBAL Function &value = b.functions[b.object[slot]-1];
                if (value.kind == ConstantDecl && sum_value(value.result) && !store_sum_constant(b, value))
                    return fail(b, i+2, 11);
            }
        }
        if (f.result) continue;
        uint element = b.functions[b.code[f.base]].result;
        if (!element || element >= 32*ArrayUnit) return fail(b, f.body, 18);
        f.result = ArrayUnit + element;
    }
    resolve_enums(b);
}
