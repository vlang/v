#include <metal_stdlib>
using namespace metal;
// Only address spaces and kernel entry points depend on the compute API.
#define GLOBAL device
#define LOCAL thread
#define LITERAL constant
#define GPU inline
// Avoid cloning the expression parser into every statement and literal site.
#define GPU_NOINLINE __attribute__((noinline))

struct KernelText {
    LITERAL const char *data;
    uint len;
    char operator[](uint i) const thread { return data[i]; }
};
