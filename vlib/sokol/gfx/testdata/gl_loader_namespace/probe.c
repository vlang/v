#include <assert.h>
#include <stdio.h>
#include <string.h>
#include "windows.h"

// These signatures are also declared by Khronos GL/glcorearb.h when
// GL_GLEXT_PROTOTYPES is enabled, before Sokol's embedded loader is included.
void APIENTRY glBindVertexArray(unsigned int array);
void APIENTRY glUseProgram(unsigned int program);
void APIENTRY glDeleteVertexArrays(int count, const unsigned int* arrays);

#define SOKOL_IMPL
#define SOKOL_GLCORE
#ifndef _WIN32
#define _WIN32
#endif
#include "sokol_gfx.h"
#include "../../../c/sokol_v_post.c"

#ifdef glReadPixels
#error "the readback shim leaked its private loader alias"
#endif

static unsigned int public_vao;
static unsigned int public_program;
static unsigned int loaded_program = 123;
static unsigned int deleted_vao;
static int lookups;
static int unloaded;

void APIENTRY glBindVertexArray(unsigned int array) {
    public_vao = array;
}

void APIENTRY glUseProgram(unsigned int program) {
    public_program = program;
}

void APIENTRY glDeleteVertexArrays(int count, const unsigned int* arrays) {
    (void)count;
    (void)arrays;
    assert(0 && "Sokol called the public GL function instead of its loader");
}

static void APIENTRY loaded_use_program(unsigned int program) {
    loaded_program = program;
}

static void APIENTRY loaded_delete_vertex_arrays(int count, const unsigned int* arrays) {
    assert(count == 1);
    deleted_vao = arrays[0];
}

static void APIENTRY loaded_read_pixels(GLint x, GLint y, GLsizei width, GLsizei height,
                                       GLenum format, GLenum type, void* pixels) {
    assert(width == 1 && height == 1 && format == GL_RGBA && type == GL_UNSIGNED_BYTE);
    ((unsigned char*)pixels)[0] = 42;
}

static void unused_proc(void) {
    assert(0 && "the test called an unexpected GL function");
}

static PROC WINAPI lookup_gl(LPCSTR name) {
    // The DLL entry point retains its public name, even though the pointer
    // which stores it belongs to Sokol's private namespace.
    assert(strncmp(name, "gl", 2) == 0);
    lookups++;
    if (strcmp(name, "glUseProgram") == 0) {
        return (PROC)loaded_use_program;
    }
    if (strcmp(name, "glDeleteVertexArrays") == 0) {
        return (PROC)loaded_delete_vertex_arrays;
    }
    if (strcmp(name, "glReadPixels") == 0) {
        return (PROC)loaded_read_pixels;
    }
    return unused_proc;
}

HINSTANCE LoadLibraryA(LPCSTR name) {
    assert(strcmp(name, "opengl32.dll") == 0);
    return (HINSTANCE)1;
}

PROC GetProcAddress(HINSTANCE module, LPCSTR name) {
    assert(module == (HINSTANCE)1);
    assert(strcmp(name, "wglGetProcAddress") == 0);
    return (PROC)lookup_gl;
}

int FreeLibrary(HINSTANCE module) {
    assert(module == (HINSTANCE)1);
    unloaded++;
    return 1;
}

int main(void) {
    _sg_gl_load_opengl();
    assert(lookups > 0);
    unsigned char pixel[4] = {0};
    assert(v_sapp_read_rgba_pixels(0, 0, 1, 1, pixel) == 0);
    assert(pixel[0] == 42);
    _sg.gl.cache.prog = 11;
    _sg_gl_cache_invalidate_program(11);
    assert(loaded_program == 0);
    assert(public_program == 0);
    _sg.gl.valid = true;
    _sg.gl.vao = 42;
    _sg_gl_discard_backend();
    assert(deleted_vao == 42);
    assert(unloaded == 1);

    // The public names still identify the other module's functions after
    // including the entire Sokol implementation.
    glBindVertexArray(17);
    glUseProgram(19);
    assert(public_vao == 17);
    assert(public_program == 19);
    return 0;
}
