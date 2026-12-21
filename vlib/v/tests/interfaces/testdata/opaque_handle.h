typedef struct OpaqueHandle OpaqueHandle;

// The same V field spelling can describe a complete C value.
typedef struct { int _; } CompleteHandle;
static int handle_calls;

static inline CompleteHandle make_complete_handle(void) {
    ++handle_calls;
    CompleteHandle result = {42};
    return result;
}

static inline int complete_handle_calls(void) {
    return handle_calls;
}
