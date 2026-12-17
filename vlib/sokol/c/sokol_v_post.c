// This implementation belongs to the native owner in a cached build.
// The Win32 loader keeps its GL entry points private to sokol_gfx.
#if defined(_SOKOL_USE_WIN32_GL_LOADER)
#define glReadPixels _SG_GL(glReadPixels)
#endif
#include "sokol_v.post.h"
#if defined(_SOKOL_USE_WIN32_GL_LOADER)
#undef glReadPixels
#endif

#if defined(SOKOL_APP_INCLUDED) && defined(SOKOL_APP_IMPL)
SOKOL_APP_API_DECL void* v_sapp_win32_get_hwnd(void) {
	return (void*) sapp_win32_get_hwnd();
}
#endif
