#define ARGS device uchar *src [[buffer(0)]], device uint *files [[buffer(1)]], \
    device State *state [[buffer(2)]], device Token *tokens [[buffer(3)]], \
    device Function *functions [[buffer(4)]], device uint *code [[buffer(5)]], \
    device uint *object [[buffer(6)]], uint id [[thread_position_in_grid]]
#define INPUT Input{src, files, state, tokens, functions, code, object}

kernel void lex_files(ARGS) {
    uint begin = files[id], end = files[id+1]-4;
    uint tag = file_tag(INPUT, id);
    if (tag & builtin_scope) {
        tokenize(src, tokens, begin, end);
        if (!builtin_declarations(src, tokens, begin, end, tag ^ builtin_scope))
            tokens[begin].kind = Bad;
        code[begin] = 0;
        return;
    }
    lex(INPUT, begin, end);
    uint features = file_features(src, tokens, begin);
    code[begin] = features & template_flag;
    code[begin+1] = features & ~template_flag;
}

kernel void index_functions(ARGS) {
    uint missing = missing_builtins(files, code, state->file_count);
    if (missing) {
        state->error = 16;
        state->count = builtin_scope;
        state->size = missing;
        return;
    }
    Generics g = {src, files, tokens, code, files[state->file_count], state->file_count};
    specialize_templates(g);
    if (g.err) { state->error = g.err; state->pos = g.pos; return; }
    index_program(INPUT);
}

kernel void compile_functions(ARGS) {
    if (!state->error && id < state->count && !functions[id].external) compile_body(INPUT, id);
}

kernel void layout_object(ARGS) {
    if (!state->error) layout_macho(INPUT);
}

kernel void write_object(ARGS) {
    if (state->error) return;
    if (id < state->count) write_function(INPUT, id);
    write_embeds(files, state->file_count, object, HeaderWords + object[36]/4, id, state->capacity);
}
