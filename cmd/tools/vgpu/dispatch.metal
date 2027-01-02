#define ARGS device uchar *src [[buffer(0)]], device uint *files [[buffer(1)]], \
    device State *state [[buffer(2)]], device Token *tokens [[buffer(3)]], \
    device Function *functions [[buffer(4)]], device uint *code [[buffer(5)]], \
    device uint *object [[buffer(6)]], uint id [[thread_position_in_grid]]
#define INPUT Input{src, files, state, tokens, functions, code, object}

kernel void lex_files(ARGS) {
    uint begin = files[id];
    // Embedded data has an empty token stream, even if it looks like V.
    lex(INPUT, begin, file_tag(INPUT, id) & EmbedTag ? begin : files[id+1]-4);
    scan_types(INPUT, id);
}

kernel void index_functions(ARGS, uint group [[threads_per_threadgroup]]) {
    if (!id) index_program(INPUT);
    threadgroup_barrier(mem_flags::mem_device);
    if (state->error) return;
    if (state->size) resolve_startups(INPUT, id, group);
    threadgroup_barrier(mem_flags::mem_device);
    if (!id) finish_index(INPUT);
    for (uint pass = 0; pass <= LayoutPasses; pass++) {
        threadgroup_barrier(mem_flags::mem_device);
        layout_structs(INPUT, id, group, pass);
    }
}

kernel void compile_functions(ARGS) {
    if (!state->error && id < state->count && !functions[id].external) compile_body(INPUT, id);
}

// This pass runs in one group. Only the small prefix scan, dependency
// ordering and Mach-O metadata require a single writer.
kernel void layout_object(ARGS, uint group [[threads_per_threadgroup]]) {
    threadgroup Layout chunks[32];
    if (!id && !state->error && state->count &&
        (state->file_count > 1 || functions[state->count-1].specialization))
        select_functions(INPUT);
    threadgroup_barrier(mem_flags::mem_device);
    if (state->error) return;
    uint begin = state->count * id / group, end = state->count * (id+1) / group;
    chunks[id] = measure_macho(INPUT, begin, end);
    threadgroup_barrier(mem_flags::mem_threadgroup | mem_flags::mem_device);
    Layout total = {};
    if (!id) {
        total.words = startup_words(state->size);
        for (uint j = 0; j < group; j++) {
            Layout part = chunks[j];
            if (part.failed) {
                Function f = functions[part.failed-1];
                // Load the builtin module first, so that the order of the failing
                // bodies cannot hide its request.
                for (uint i = 0; i < state->count && f.error != NeedEmbed && f.error != NeedLibrary; i++)
                    if (functions[i].error == NeedLibrary) f = functions[i];
                if (f.error == NeedEmbed) request_embed(INPUT, f.pos);
                else if (f.error == NeedLibrary) {
                    // A zero-length import requests the sources of the builtin module.
                    // The first file will start with 'module builtin'.
                    object[0] = f.pos;
                    object[1] = 0;
                    object[2] = files[state->file_count] + 1;
                    state->entry = 1;
                    state->error = 16;
                } else {
                    state->error = f.error;
                    state->pos = f.pos;
                }
                break;
            }
            chunks[j] = total;
            total.words += part.words;
            total.relocs += part.relocs;
            total.symbols += part.symbols;
            total.strings += part.strings;
            total.inputs += part.inputs;
        }
    }
    threadgroup_barrier(mem_flags::mem_threadgroup | mem_flags::mem_device);
    if (state->error) return;
    relocate_range(INPUT, begin, end, chunks[id]);
    threadgroup_barrier(mem_flags::mem_device);
    if (!id) layout_macho(INPUT, total);
}

kernel void write_object(ARGS) {
    if (!state->error && id < state->count) write_function(INPUT, id);
}
