module f

import sokol.c as _
import sokol.sgl as _

// This module used to compile util/sokol_fontstash.h, the sokol-gl renderer
// for the C fontstash library. sokol.sfons is now implemented in V on top of
// vlib/text and sokol.gfx/sokol.gl, so the C fontstash renderer is no longer
// part of the build.
//
// What remains is the sokol C backend itself, which sokol.c owns. The module
// stays as an empty compatibility shim for code that still does
// `import sokol.f`.
