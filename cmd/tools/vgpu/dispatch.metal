#define ARGS device uchar *src [[buffer(0)]], device uint *files [[buffer(1)]], \
    device State *state [[buffer(2)]], device Token *tokens [[buffer(3)]], \
    device Function *functions [[buffer(4)]], device uint *code [[buffer(5)]], \
    device uint *object [[buffer(6)]], uint id [[thread_position_in_grid]]
#define INPUT Input{src, files, state, tokens, functions, code, object}

kernel void lex_files(ARGS) {
    uint begin = files[id];
    // Embedded data has an empty token stream, even if it looks like V.
    lex(INPUT, begin, file_tag(INPUT, id) & EmbedTag ? begin : files[id+1]-4);
}

kernel void index_functions(ARGS) {
    index_program(INPUT);
}

kernel void compile_functions(ARGS) {
    if (!state->error && id < state->count && !functions[id].external) compile_body(INPUT, id);
}

kernel void layout_object(ARGS) {
    if (!state->error) layout_macho(INPUT);
}

kernel void write_object(ARGS) {
    if (!state->error && id < state->count) write_function(INPUT, id);
}
