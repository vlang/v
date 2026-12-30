// Shared device code. All indices are 32-bit and relative to the batch.
struct State {
    uint error, pos, size, count, file_count, capacity, object_bytes, entry;
};
struct Token {
    uint start, end, kind;
};
struct Function {
    uint name, args, argc, body, end, returns_int;
    uint base, limit, words, offset, error, pos, reloc_count, reloc_start;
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
    Eof = 0, Name = 256, Number, StringLit, Bad, Declare, Eq, Ne, Le, Ge,
    Inc, Dec, AddAssign, SubAssign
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
        } else if (c == '\'' || c == '"') {
            while (p < end && s[p] != c) {
                if (s[p] == '\\' && p + 1 < end) p++;
                p++;
            }
            k = p < end ? StringLit : Bad;
            if (p < end) p++;
        } else if (c == 0) k = Bad;
        else if (c == '+' && s[p] == '+') { p++; k = Inc; }
        else if (c == '-' && s[p] == '-') { p++; k = Dec; }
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

// Resolve signatures before launching body workers, including forward calls.
GPU void index_program(Input b) {
    GLOBAL Token *t = b.tokens;
    GLOBAL State &st = *b.state;
    st.entry = st.capacity;
    for (uint file = 0; file < st.file_count; file++) {
        uint i = b.files[file];
        if (word(b, i, "module")) {
            if (!word(b, i+1, "main")) return fail(b, i+1, 2);
            i += 2;
        }
        while (t[i].kind) {
            if (t[i].kind == Bad) return fail(b, i, 1);
            if (word(b, i, "import")) return fail(b, i, 16);
            if (st.count == st.capacity) return fail(b, i, 11);
            Function f = {};
            f.base = t[i].start * 8;
            if (word(b, i, "pub")) i++;
            if (word(b, i, "fn")) {
                i++;
                if (t[i].kind != Name || t[i+1].kind != '(') return fail(b, i, 3);
                f.name = i;
                for (uint j = 0; j < st.count; j++)
                    if (same(b, i, b.functions[j].name)) return fail(b, i, 4);
                i += 2;
                f.args = i;
                while (t[i].kind != ')') {
                    if (f.argc == 8 || t[i].kind != Name || !word(b, i+1, "int"))
                        return fail(b, i, 3);
                    f.argc++;
                    i += 2;
                    if (t[i].kind == ')') break;
                    if (t[i].kind != ',') return fail(b, i, 3);
                    i++;
                }
                i++;
                if (word(b, i, "int")) { i++; f.returns_int = 1; }
                if (word(b, f.name, "main")) {
                    if (f.argc || f.returns_int) return fail(b, f.name, 3);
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
