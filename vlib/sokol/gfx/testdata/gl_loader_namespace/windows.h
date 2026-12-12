#ifndef SOKOL_TEST_WINDOWS_H
#define SOKOL_TEST_WINDOWS_H

// Only the Win32 DLL API used by sokol_gfx.h. The test exercises C symbol
// ownership on every host; it does not create a window or a GL context.
#ifndef WINAPI
#define WINAPI
#endif
#ifndef APIENTRY
#define APIENTRY
#endif
typedef void* HINSTANCE;
typedef const char* LPCSTR;
typedef void (*PROC)(void);
HINSTANCE LoadLibraryA(LPCSTR name);
PROC GetProcAddress(HINSTANCE module, LPCSTR name);
int FreeLibrary(HINSTANCE module);

#endif
