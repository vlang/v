// Shared device code. All indices are 32-bit and relative to the batch.
struct State {
    uint error, pos, size, count, file_count, capacity, object_bytes, entry;
};
struct Token {
    uint start, end, kind;
};
struct Function {
    uint name, file, body, end;
    uchar argc, mut_args, fallible, second;
    uchar is_struct, exported, noreturn, kind;
    uint base, limit, words, offset, error, pos, reloc_count, reloc_start;
    uint external, result;
};
static_assert(sizeof(Token) == 12 && sizeof(Function) <= 64 && sizeof(State) == 32,
              "device buffer layout changed");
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
    Eof = 0, Name = 256, Number, StringLit, RuneLit, Bad, Declare, Eq, Ne, Le, Ge,
    Inc, Dec, AddAssign, SubAssign, And, Or, Append
};

GPU bool digit(uint c) { return c >= '0' && c <= '9'; }
GPU bool letter(uint c) {
    return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
}

// A file of n bytes occupies at most n tokens. The host reserves four
// additional slots for EOF and lookahead, so files can be lexed independently.
GPU void lex(Input b, uint begin, uint end) {
    GLOBAL uchar *s = b.src;
    uint out = begin;
    for (uint p = begin; p < end;) {
        uint start = p, c = s[p++], k = c;
        if (c == ' ' || c == '\n' || c == '\t' || c == '\r') continue;
        if (c == '/' && s[p] == '/') {
            while (p < end && s[p] != '\n') p++;
            continue;
        }
        if (c == '/' && s[p] == '*') {
            p++;
            uint depth = 1;
            while (p < end && depth) {
                if (s[p] == '/' && s[p+1] == '*') { depth++; p += 2; }
                else if (s[p] == '*' && s[p+1] == '/') { depth--; p += 2; }
                else p++;
            }
            if (!depth) continue;
            k = Bad;
        } else if (letter(c)) {
            while (letter(s[p]) || digit(s[p])) p++;
            k = Name;
        } else if (digit(c)) {
            while (digit(s[p])) p++;
            k = Number;
        } else if (c == '\'' || c == '"' || c == '`') {
            while (p < end && s[p] != c) {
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
        else if (c == '<' && s[p] == '<') { p++; k = Append; }
        else if (s[p] == '=') {
            switch (c) {
                case ':': k = Declare; break;
                case '=': k = Eq; break;
                case '!': k = Ne; break;
                case '<': k = Le; break;
                case '>': k = Ge; break;
                case '+': k = AddAssign; break;
                case '-': k = SubAssign; break;
            }
            if (k != c) p++;
        }
        b.tokens[out++] = Token{start, p, k};
    }
    for (uint j = 0; j < 4; j++) b.tokens[out+j] = Token{end, end, Eof};
}

GPU bool word(Input b, uint i, LITERAL const char *s) {
    Token t = b.tokens[i];
    for (uint p = t.start; p < t.end; p++, s++)
        if (!*s || *s != b.src[p]) return false;
    return !*s;
}

GPU bool same(Input b, uint i, uint j) {
    Token a = b.tokens[i], z = b.tokens[j];
    if (a.end - a.start != z.end - z.start) return false;
    for (uint p = 0; p < a.end - a.start; p++)
        if (b.src[a.start + p] != b.src[z.start + p]) return false;
    return true;
}

GPU void fail(Input b, uint i, uint error) {
    b.state->error = error;
    b.state->pos = b.tokens[i].start;
}

// After the file offsets and sentinel, each file has a module ID. Zero
// denotes main. Other IDs are the first token of the import that requested
// the module. Appending files preserves token indices across dispatches.
GPU uint file_module(Input b, uint file) {
    return b.files[b.state->file_count + 1 + file];
}

GPU uint import_end(Input b, uint first) {
    while (b.tokens[first+1].kind == '.' && b.tokens[first+2].kind == Name) first += 2;
    return first;
}

GPU uint imported_module(Input b, uint first) {
    uint last = import_end(b, first);
    for (uint file = 0; file < b.state->file_count; file++) {
        uint id = file_module(b, file);
        if (!id || last-first != import_end(b, id)-id) continue;
        uint i = 0;
        while (i <= last-first && same(b, first+i, id+i)) i += 2;
        if (i > last-first) return id;
    }
    return 0;
}

GPU uint qualifier_module(Input b, uint file, uint qualifier) {
    uint i = b.files[file];
    if (word(b, i, "module")) i += 2;
    while (word(b, i, "import")) {
        uint last = import_end(b, i+1);
        if (same(b, qualifier, last)) return imported_module(b, i+1);
        i = last+1;
    }
    return 0;
}

// Values use one general-purpose register. C strings are distinct from
// V strings so a V argument cannot accidentally cross the C boundary.
// Array depth occupies the high byte. Struct identity is the declaration
// index, so equal spellings in different modules remain distinct.
enum Declaration { Plain, ConstantDecl, Method };
enum ValueType { Void, Int, Bool, Str, CStr, Wide, StringFlags, Record, ArrayUnit = 1 << 24 };

// Reuse the unfilled object buffer for an open-addressed name index.
// All body workers finish their lookups before layout overwrites it.
GPU uint table_size(Input b) {
    return min(b.state->capacity * 2, b.state->object_bytes / 4);
}

GPU uint function_slot(Input b, uint name, uint mod, bool external) {
    Token t = b.tokens[name];
    uint hash = external ? ~0u : mod;
    for (uint p = t.start; p < t.end; p++) hash = (hash ^ b.src[p]) * 16777619u;
    uint n = table_size(b), slot = hash % n;
    for (uint probes = 0; probes < n; probes++) {
        uint entry = b.object[slot];
        if (!entry) return slot;
        Function f = b.functions[entry-1];
        bool matches = external == bool(f.external);
        if (!external && matches) {
            if (mod >= ArrayUnit) {
                Function owner = b.functions[mod - ArrayUnit];
                matches = f.kind == Method && file_module(b, owner.file) == file_module(b, f.file)
                       && same(b, f.name-2, owner.name);
            } else matches = f.kind != Method && file_module(b, f.file) == mod;
        }
        if (matches && same(b, name, f.name)) return slot;
        if (++slot == n) slot = 0;
    }
    return n;
}

GPU_NOINLINE uint read_type(Input b, LOCAL uint &i, bool external, uint file) {
    uint start = i, rank = 0;
    while (!external && b.tokens[i].kind == '[' && b.tokens[i+1].kind == ']') {
        if (++rank > 32) return Void;
        i += 2;
    }
    uint type = Void;
    if (word(b, i, "int")) type = Int;
    else if (external) {
        if (b.tokens[i].kind == '&' && word(b, i+1, "char")) { i += 2; return CStr; }
        return Void;
    } else if (word(b, i, "bool")) type = Bool;
    else if (word(b, i, "string")) type = Str;
    else if (word(b, i, "i64")) type = Wide;
    else if (word(b, i, "map") && b.tokens[i+1].kind == '[' && word(b, i+2, "string") &&
             b.tokens[i+3].kind == ']' && word(b, i+4, "bool")) {
        i += 4;
        type = StringFlags;
    } else if (b.tokens[i].kind == Name) {
        uint mod = file_module(b, file);
        bool qualified = b.tokens[i+1].kind == '.' && b.tokens[i+2].kind == Name;
        if (qualified) {
            mod = qualifier_module(b, file, i);
            if (!mod) { i = start; return Void; }
            i += 2;
        }
        uint slot = function_slot(b, i, mod, false);
        if (slot < table_size(b) && b.object[slot]) {
            uint index = b.object[slot]-1;
            if (index < b.state->count && b.functions[index].is_struct &&
                (!qualified || b.functions[index].exported)) type = Record + index;
        }
    }
    if (!type) { i = start; return Void; }
    i++;
    return type + rank * ArrayUnit;
}

GPU uint second_type(Input b, Function f) {
    if (!f.second) return Void;
    uint i = f.name + f.second;
    return read_type(b, i, false, f.file);
}

GPU_NOINLINE uint param_type(Input b, Function f, uint index) {
    uint i = f.name + 2;
    for (uint j = f.kind == Method ? 1 : 0; j <= index; j++) {
        i += (f.mut_args & (1u << j)) ? 2 : 1;
        uint type = read_type(b, i, f.external != 0, f.file);
        if (j == index) return type;
        i++;
    }
    return Void;
}

GPU_NOINLINE uint field_type(Input b, uint type, uint name, LOCAL uint &offset) {
    if (type < Record || type >= ArrayUnit) return Void;
    Function f = b.functions[type - Record];
    uint i = f.body;
    for (offset = 0; i < f.end; offset++) {
        uint key = i++;
        uint value = read_type(b, i, false, f.file);
        if (same(b, key, name)) return value;
    }
    return Void;
}

// Imports append files after their callers. Reserve record identities before
// reading signatures, so file order never determines whether a type exists.
GPU_NOINLINE void declare_records(Input b) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    for (uint file = 0; file < st.file_count; file++) {
        uint first = b.files[file], depth = 0;
        for (uint i = first; t[i].kind; i++) {
            if (t[i].kind == '{') depth++;
            else if (t[i].kind == '}' && depth) depth--;
            if (depth || !word(b, i, "struct") || t[i+1].kind != Name || t[i+2].kind != '{') continue;
            uint slot = function_slot(b, i+1, file_module(b, file), false);
            if (st.count == st.capacity || slot == table_size(b)) return fail(b, i+1, 11);
            if (b.object[slot]) return fail(b, i+1, 4);
            Function f = {};
            f.is_struct = 1;
            f.name = i+1;
            f.file = file;
            f.exported = i > first && word(b, i-1, "pub");
            f.result = Record + st.count;
            b.functions[st.count++] = f;
            b.object[slot] = st.count;
        }
    }
}

// Resolve signatures before launching body workers, including forward calls.
GPU void index_program(Input b) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    st.entry = st.capacity;
    uint next_symbol = 6; // fixed symbols in layout_macho
    for (uint slot = 0; slot < table_size(b); slot++) b.object[slot] = 0;
    declare_records(b);
    if (st.error) return;
    for (uint file = 0; file < st.file_count; file++) {
        uint i = b.files[file];
        uint mod = file_module(b, file);
        if (!t[i].kind) continue;
        if (word(b, i, "module")) {
            if (mod ? !same(b, i+1, import_end(b, mod)) : !word(b, i+1, "main"))
                return fail(b, i+1, 2);
            i += 2;
        } else if (mod) return fail(b, i, 2);
        while (word(b, i, "import")) {
            uint first = ++i;
            if (t[first].kind != Name) return fail(b, first, 2);
            i = import_end(b, first) + 1;
            if (!imported_module(b, first)) {
                // Request only file I/O from the host. No object is returned
                // until all dependencies have been loaded and resolved.
                st.size = t[i-1].end - t[first].start;
                st.count = first;
                return fail(b, first, 16);
            }
        }
        while (t[i].kind) {
            if (t[i].kind == Bad) return fail(b, i, 1);
            Function f = {};
            f.base = t[i].start * 8;
            f.file = file;
            if (t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "noreturn") &&
                t[i+3].kind == ']') {
                f.noreturn = 1;
                i += 4;
            }
            if (t[i].kind == '@' && t[i+1].kind == '[' && word(b, i+2, "params") &&
                t[i+3].kind == ']' && word(b, i+4, "struct")) i += 4;
            if (word(b, i, "pub")) { f.exported = 1; i++; }
            if (word(b, i, "fn") || word(b, i, "const") || word(b, i, "struct")) {
                f.is_struct = word(b, i, "struct");
                f.kind = word(b, i, "const") ? ConstantDecl : Plain;
                i++;
                uint scope = mod;
                if (!f.is_struct && f.kind == Plain && t[i].kind == '(') {
                    // An immutable receiver occupies the first argument register.
                    if (t[i+1].kind != Name || t[i+2].kind != Name || t[i+3].kind != ')')
                        return fail(b, i, 3);
                    i += 2;
                    uint type = read_type(b, i, false, file);
                    if (type < Record || type >= ArrayUnit) return fail(b, i, 3);
                    scope = ArrayUnit + type - Record;
                    i++;
                    f.kind = Method;
                    f.argc = 1;
                }
                if (!f.is_struct && f.kind == Plain && word(b, i, "C") && t[i+1].kind == '.') {
                    f.external = next_symbol++;
                    i += 2;
                }
                if (t[i].kind != Name || t[i+1].kind != (f.kind == ConstantDecl ? '=' : f.is_struct ? '{' : '(')) return fail(b, i, 3);
                f.name = i;
                uint slot = function_slot(b, i, scope, f.external != 0);
                if (slot == table_size(b)) return fail(b, i, 11);
                if (f.is_struct) {
                    if (!b.object[slot]) return fail(b, i, 3);
                    uint index = b.object[slot]-1;
                    i += 2;
                    if (word(b, i, "pub") && t[i+1].kind == ':') i += 2;
                    f.body = i;
                    f.result = Record + index;
                    while (t[i].kind != '}') {
                        if (f.argc == 64 || t[i].kind != Name) return fail(b, i, 3);
                        i++;
                        if (!read_type(b, i, false, file)) return fail(b, i, 3);
                        f.argc++;
                    }
                    f.end = i++;
                    f.limit = t[f.end].end * 8;
                    b.functions[index] = f;
                    continue;
                }
                if (st.count == st.capacity) return fail(b, i, 11);
                if (b.object[slot]) return fail(b, i, 4);
                b.object[slot] = st.count + 1;
                i += 2;
                if (f.kind == ConstantDecl) {
                    f.body = i;
                    if (t[i].kind == '[') {
                        f.result = ArrayUnit + Str;
                        do {
                            if (t[++i].kind != StringLit) return fail(b, i, 18);
                            i++;
                        } while (t[i].kind == ',');
                        if (t[i].kind != ']') return fail(b, i, 18);
                    } else if (t[i].kind == StringLit) f.result = Str;
                    else if (t[i].kind == Number) f.result = Int;
                    else if (word(b, i, "true") || word(b, i, "false")) f.result = Bool;
                    else return fail(b, i, 18);
                    f.end = ++i;
                    f.limit = t[i-1].end * 8;
                    b.functions[st.count++] = f;
                    continue;
                }
                while (t[i].kind != ')') {
                    if (f.argc == 8) return fail(b, i, 3);
                    if (!f.external && word(b, i, "mut")) {
                        f.mut_args |= 1u << f.argc;
                        i++;
                    }
                    if (t[i].kind != Name) return fail(b, i, 3);
                    i++;
                    uint type = read_type(b, i, f.external != 0, file);
                    if (!type) return fail(b, i, 3);
                    f.argc++;
                    if (t[i].kind == ')') break;
                    if (t[i].kind != ',') return fail(b, i, 3);
                    i++;
                }
                i++;
                if (!f.external && (t[i].kind == '!' || t[i].kind == '?')) {
                    f.fallible = t[i++].kind;
                }
                if (!f.fallible && !f.external && t[i].kind == '(') {
                    i++;
                    f.result = read_type(b, i, false, file);
                    if (!f.result || t[i++].kind != ',') return fail(b, i-1, 3);
                    if (i - f.name > 255) return fail(b, i, 11);
                    f.second = uchar(i - f.name);
                    if (!read_type(b, i, false, file) || t[i++].kind != ')') return fail(b, i-1, 3);
                } else f.result = read_type(b, i, f.external != 0, file);
                if (f.result == CStr || (f.noreturn && f.result)) return fail(b, i, 3);
                if (f.external) {
                    if (word(b, f.name, "main") || word(b, f.name, "puts") ||
                        word(b, f.name, "printf")) return fail(b, f.name, 4);
                    if (word(b, f.name, "malloc")) return fail(b, f.name, 4);
                    if (word(b, f.name, "strcmp") || word(b, f.name, "strlen")) {
                        f.external = word(b, f.name, "strcmp") ? 4 : 5;
                        next_symbol--;
                    }
                    b.functions[st.count++] = f;
                    continue;
                }
                if (!mod && f.kind == Plain && word(b, f.name, "main")) {
                    if (f.argc || f.result) return fail(b, f.name, 3);
                    st.entry = st.count;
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
            } else if (st.file_count == 1 && !st.count) {
                // A single script has an implicit main.
                st.entry = 0;
                f.name = f.body = i;
                while (t[i].kind) i++;
                f.end = i;
            } else return fail(b, i, 2);
            f.limit = t[f.end].end * 8;
            b.functions[st.count++] = f;
        }
    }
    if (st.entry == st.capacity) return fail(b, 0, 5);
}
