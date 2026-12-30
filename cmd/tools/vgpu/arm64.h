// Each function has a private instruction range and a separate error slot.
// x29 points at 64 four-byte locals. Expression temporaries use 16-byte
// pushes so calls always observe Apple's required stack alignment.
enum Insn : uint {
    Push = 0xf81f0fe0, Pop = 0xf84107e0, Load = 0xb94003a0, Store = 0xb90003a0,
    Call = 0x94000000, Branch = 0x14000000, Literal = 0x10000040,
    CallPuts = 0xff000001, CallPrintf = 0xff000002
};

struct Builder {
    Input b;
    uint i, pc, limit, error, locals, reloc_count, file;
    uint names[64];
    bool writable[64];
};

GPU void emit(LOCAL Builder &c, uint insn) {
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
    emit(c, 0x910403ff); // add sp, sp, #256
    emit(c, 0xa8c17bfd); // ldp x29, x30, [sp], #16
    emit(c, 0xd65f03c0); // ret
}

GPU int lookup(LOCAL Builder &c, uint name) {
    for (uint j = 0; j < c.locals; j++)
        if (same(c.b, name, c.names[j])) return int(j);
    return -1;
}

GPU uint precedence(uint op) {
    switch (op) {
        case Eq: case Ne: case '<': case '>': case Le: case Ge: return 1;
        case '+': case '-': return 2;
        case '*': case '/': case '%': return 3;
        default: return 0;
    }
}

enum { Negate = 512, Group, Invoke };
struct Operator {
    uint kind, target, commas;
};

GPU void reduce_op(LOCAL Builder &c, uint op) {
    if (op == Negate) {
        pop_value(c, 0);
        emit(c, 0x4b0003e0);
    } else {
        pop_value(c, 1);
        pop_value(c, 0);
        switch (op) {
            case '+': emit(c, 0x0b010000); break;
            case '-': emit(c, 0x4b010000); break;
            case '*': emit(c, 0x1b017c00); break;
            case '/': emit(c, 0x1ac10c00); break;
            case '%':
                emit(c, 0x1ac10c02); // sdiv w2, w0, w1
                emit(c, 0x1b018040); // msub w0, w2, w1, w0
                break;
            default: {
                // CSET uses the inverse condition in the CSINC encoding.
                uint cond = op == Eq ? 1 : op == Ne ? 0 : op == '<' ? 10 :
                            op == '>' ? 13 : op == Le ? 12 : 11;
                emit(c, 0x6b01001f);
                emit(c, 0x1a9f07e0 | (cond << 12));
            }
        }
    }
    emit(c, Push);
}

// ADR x0, .+8, followed by a branch over a padded NUL-terminated literal.
// The object pass recognizes this pair and skips data when resolving BLs.
GPU_NOINLINE uint string_literal(LOCAL Builder &c, Token s) {
    uint words = (s.end - s.start + 2) / 4;
    emit(c, Literal);
    emit(c, Branch | (words + 1));
    uint data = 0, shift = 0;
    for (uint p = s.start+1; p < s.end-1; p++) {
        uint ch = c.b.src[p];
        if (!ch || ch == '$' || ch == '\\') return 15;
        data |= ch << shift;
        shift += 8;
        if (shift == 32) { emit(c, data); data = shift = 0; }
    }
    emit(c, data);
    return c.error;
}

GPU bool qualified_name(Input b, uint i) {
    return b.tokens[i+1].kind == '.' && b.tokens[i+2].kind == Name;
}

GPU void emit_call(LOCAL Builder &c, uint fn) {
    if (c.b.functions[fn].external) c.reloc_count++;
    emit(c, Call | fn);
}

// Iterative operator precedence parser. GPU kernels cannot recurse, but
// generated functions can, including mutually recursive forward references.
GPU_NOINLINE uint expression(LOCAL Builder &c, bool condition, bool call_statement = false) {
    GLOBAL Token *t = c.b.tokens;
    Operator ops[64];
    uint depth = 0, comparison_depth = 0;
    bool operand = true, compared = false;
    while (!c.error) {
        uint k = t[c.i].kind;
        if (operand) {
            if (depth == 64) return 11;
            // Only a complete C string literal can supply an &char argument.
            if (depth && ops[depth-1].kind == Invoke) {
                Operator call = ops[depth-1];
                if (call.commas >= c.b.functions[call.target].argc) return 10;
                if (c.b.functions[call.target].string_args & (1u << call.commas)) {
                    if (!word(c.b, c.i, "c") || t[c.i+1].kind != StringLit ||
                        (t[c.i+2].kind != ',' && t[c.i+2].kind != ')')) return 10;
                    uint err = string_literal(c, t[c.i+1]);
                    if (err) return err;
                    c.i += 2;
                    emit(c, Push);
                    operand = false;
                    continue;
                }
            }
            if (k == '-' || k == '(') {
                ops[depth++] = Operator{uint(k == '-' ? Negate : Group), 0, 0};
                c.i++;
                continue;
            }
            bool qualified = k == Name && qualified_name(c.b, c.i);
            bool external = qualified && word(c.b, c.i, "C");
            uint mod = file_module(c.b, c.file);
            if (qualified) {
                if (!external) {
                    mod = qualifier_module(c.b, c.file, c.i);
                    if (!mod) return 9;
                }
                c.i += 2;
                if (t[c.i+1].kind != '(') return 9;
            }
            if (k == Number) {
                bool negative = depth && ops[depth-1].kind == Negate;
                uint limit = negative ? 2147483648u : 2147483647u;
                uint v = 0;
                for (uint p = t[c.i].start; p < t[c.i].end; p++) {
                    uint d = c.b.src[p] - '0';
                    if (v > (limit - d) / 10) return 17;
                    v = v * 10 + d;
                }
                if (negative) {
                    depth--;
                    v = 0u - v; // Fold the sign in unsigned arithmetic, including INT_MIN.
                }
                emit(c, 0x52800000 | ((v & 65535) << 5));
                if (v >> 16) emit(c, 0x72a00000 | ((v >> 16) << 5));
            } else if (k == Name && t[c.i+1].kind == '(') {
                uint fn = 0;
                for (; fn < c.b.state->count; fn++) {
                    Function target = c.b.functions[fn];
                    if (bool(target.external) != external || !same(c.b, c.i, target.name)) continue;
                    if (external || (file_module(c.b, target.file) == mod &&
                                     (!qualified || target.exported))) break;
                }
                if (fn == c.b.state->count) return 9;
                if (!c.b.functions[fn].returns_int && !(call_statement && !depth)) return 9;
                c.i += 2;
                if (t[c.i].kind != ')') {
                    ops[depth++] = Operator{Invoke, fn, 0};
                    continue;
                }
                if (c.b.functions[fn].argc) return 10;
                emit_call(c, fn);
                if (call_statement && !depth) { c.i++; return c.error; }
            } else if (k == Name) {
                int slot = lookup(c, c.i);
                if (slot < 0) return 9;
                emit(c, Load | (uint(slot) << 10));
            } else return 8;
            c.i++;
            emit(c, Push);
            operand = false;
            continue;
        }
        uint prec = precedence(k);
        while (depth && ops[depth-1].kind != Group && ops[depth-1].kind != Invoke &&
               (ops[depth-1].kind == Negate || precedence(ops[depth-1].kind) >= prec))
            reduce_op(c, ops[--depth].kind);
        if (prec) {
            // Once the comparison has reduced, only enclosing groups can close.
            if (compared && depth <= comparison_depth) return 14;
            if (prec == 1) {
                if (!condition || compared) return 14;
                for (uint j = 0; j < depth; j++)
                    if (ops[j].kind != Group) return 14;
                comparison_depth = depth;
                compared = true;
            }
            if (depth == 64) return 11;
            ops[depth++] = Operator{k, 0, 0};
            operand = true;
        } else if (k == ',' && depth && ops[depth-1].kind == Invoke) {
            ops[depth-1].commas++;
            operand = true;
        } else if (k == ')' && depth) {
            Operator op = ops[--depth];
            if (op.kind == Invoke) {
                uint n = op.commas + 1;
                if (n != c.b.functions[op.target].argc) return 10;
                while (n) pop_value(c, --n);
                emit_call(c, op.target);
                if (call_statement && !depth) { c.i++; return c.error; }
                emit(c, Push);
            }
        } else {
            if (depth) return 8;
            if (condition != compared) return 14;
            pop_value(c, 0);
            break;
        }
        c.i++;
    }
    return c.error;
}

GPU uint println_call(LOCAL Builder &c) {
    GLOBAL Token *t = c.b.tokens;
    if (t[++c.i].kind != '(') return 7;
    if (t[++c.i].kind == StringLit) {
        Token s = t[c.i++];
        uint err = string_literal(c, s);
        if (err) return err;
        emit(c, CallPuts);
    } else {
        uint err = expression(c, false);
        if (err) return err;
        emit(c, Push); // Darwin varargs are passed on the stack.
        emit(c, Literal);
        emit(c, Branch | 2);
        emit(c, 0x000a6425); // "%d\n"
        emit(c, CallPrintf);
        emit(c, Pop);
    }
    c.reloc_count++;
    if (t[c.i].kind != ')') return 7;
    c.i++;
    return c.error;
}

// Both arms leave their integer result in w0 at the join.
GPU uint value_expression(LOCAL Builder &c) {
    if (!word(c.b, c.i, "if")) return expression(c, false);
    GLOBAL Token *t = c.b.tokens;
    c.i++;
    uint err = expression(c, true);
    if (err) return err;
    if (t[c.i].kind != '{') return 7;
    c.i++;
    uint cond = c.pc;
    emit(c, 0x34000000);
    err = expression(c, false);
    if (err) return err;
    if (t[c.i].kind != '}' || !word(c.b, c.i+1, "else") || t[c.i+2].kind != '{') return 7;
    c.i += 3;
    uint done = c.pc;
    emit(c, Branch);
    if (c.error || c.pc - cond >= (1u << 18)) return 11;
    c.b.code[cond] |= (c.pc - cond) << 5;
    err = expression(c, false);
    if (err) return err;
    if (t[c.i].kind != '}') return 7;
    c.i++;
    c.b.code[done] |= c.pc - done;
    return c.error;
}

struct Block {
    uint start, patch, locals;
    bool loop, alternative;
};

GPU uint statements(LOCAL Builder &c, uint end, bool returns_int) {
    GLOBAL Token *t = c.b.tokens;
    Block blocks[32];
    uint depth = 0;
    bool returned = false;
    while (c.i < end && !c.error) {
        if (t[c.i].kind == ';') { c.i++; continue; }
        if (t[c.i].kind == '}') {
            if (!depth) return 6;
            Block block = blocks[--depth];
            c.locals = block.locals;
            c.i++;
            if (block.loop) emit(c, Branch | ((block.start - c.pc) & 0x3ffffff));
            bool alt = !block.loop && !block.alternative && word(c.b, c.i, "else");
            if (alt) {
                c.i++;
                if (t[c.i].kind != '{') return 7;
                c.i++;
                blocks[depth++] = Block{0, c.pc, c.locals, false, true};
                emit(c, Branch);
            }
            uint delta = c.pc - block.patch;
            if (delta >= (1u << 18)) return 11;
            c.b.code[block.patch] |= block.alternative ? delta : delta << 5;
            continue;
        }
        if (word(c.b, c.i, "if") || word(c.b, c.i, "for")) {
            if (depth == 32) return 11;
            bool loop = word(c.b, c.i, "for");
            uint start = c.pc;
            c.i++;
            uint err = expression(c, true);
            if (err) return err;
            if (t[c.i].kind != '{') return 7;
            c.i++;
            blocks[depth++] = Block{start, c.pc, c.locals, loop, false};
            emit(c, 0x34000000); // cbz w0, end
            continue;
        }
        if (word(c.b, c.i, "return")) {
            c.i++;
            if (returns_int) {
                uint err = value_expression(c);
                if (err) return err;
            } else {
                if (c.i != end && t[c.i].kind != '}' && t[c.i].kind != ';') return 7;
                emit(c, 0x52800000);
            }
            epilogue(c);
            if (!depth) returned = true;
            continue;
        }
        if (word(c.b, c.i, "println")) {
            uint err = println_call(c);
            if (err) return err;
            continue;
        }
        if (t[c.i].kind == Name && (t[c.i+1].kind == '(' || qualified_name(c.b, c.i))) {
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
        if (op == Declare) {
            if (slot >= 0) return 13;
            if (c.locals == 64) return 11;
            c.i++;
            uint err = value_expression(c);
            if (err) return err;
            slot = int(c.locals++);
            c.names[slot] = name;
            c.writable[slot] = writable;
        } else {
            if (slot < 0 || writable || !c.writable[slot]) return 13;
            c.i++;
            if (op == Inc || op == Dec) emit(c, 0x52800020);
            else if (op == '=' || op == AddAssign || op == SubAssign) {
                uint err = value_expression(c);
                if (err) return err;
            } else return 7;
            if (op != '=') {
                emit(c, Load | (uint(slot) << 10) | 1);
                emit(c, op == Inc || op == AddAssign ? 0x0b000020 : 0x4b000020);
            }
        }
        emit(c, Store | (uint(slot) << 10));
    }
    if (c.error) return c.error;
    if (depth) return 6;
    if (returns_int && !returned) return 12;
    if (!returned) {
        emit(c, 0x52800000);
        epilogue(c);
    }
    return c.error;
}

GPU void compile_body(Input b, uint id) {
    GLOBAL Function &f = b.functions[id];
    Builder c = {b, f.body, f.base, f.limit, 0, 0, 0, f.file, {}, {}};
    emit(c, 0xa9bf7bfd); // stp x29, x30, [sp, #-16]!
    emit(c, 0xd10403ff); // sub sp, sp, #256
    emit(c, 0x910003fd); // mov x29, sp
    for (uint j = 0; j < f.argc; j++) {
        uint name = f.name + 2 + j * 3;
        if (lookup(c, name) >= 0) { f.error = 3; f.pos = b.tokens[name].start; return; }
        c.names[c.locals++] = name;
        emit(c, Store | (j << 10) | j);
    }
    f.error = statements(c, f.end, f.returns_int);
    f.pos = b.tokens[c.i].start;
    f.words = c.pc - f.base;
    f.reloc_count = c.reloc_count;
}
