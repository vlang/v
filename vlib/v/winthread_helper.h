#ifndef V3_WINTHREAD_HELPER_H
#define V3_WINTHREAD_HELPER_H

#include <windows.h>
#include <stddef.h>

#ifndef V3_WINTHREAD_SCOPE
#define V3_WINTHREAD_SCOPE static inline
#endif

/* The pool callback has the default C calling convention, while CreateThread
 * needs a WINAPI (stdcall on x86) routine returning DWORD. Casting between the
 * two corrupts the stack on 32-bit Windows, so the callback runs behind a real
 * WINAPI thunk, like the __v_windows_thread_start thunk the C generator emits
 * for `spawn`. The context comes from the process heap, not malloc, so the
 * -prealloc arena of the creating thread never has to outlive the worker. */
typedef struct {
	void *(*start_routine)(void *);
	void *arg;
} v_win_thread_context;

/* Boehm only scans threads it created or registered. This TU does not include
 * gc.h, so gc.h's CreateThread -> GC_CreateThread redirect never applies here.
 * A plain CreateThread worker that allocates then aborts the next collection with
 * "Collecting from unknown thread". GC_CreateThread registers the worker itself.
 * The cached native object is built with V_GCBOEHM_NATIVE only, not with the
 * CUSTOM_DEFINE_gcboehm that the generated C sets, so both must select it. */
#if defined(_VGCBOEHM) || defined(CUSTOM_DEFINE_gcboehm) || defined(V_GCBOEHM_NATIVE)
#ifndef GC_H
/* gc.h renames GC_CreateThread under GC_UNDERSCORE_STDCALL. Mirror that rename so the
 * declaration matches the libgc export. */
#if defined(GC_UNDERSCORE_STDCALL)
#define GC_CreateThread _GC_CreateThread
#endif
HANDLE WINAPI GC_CreateThread(LPSECURITY_ATTRIBUTES, SIZE_T, LPTHREAD_START_ROUTINE,
	LPVOID, DWORD, LPDWORD);
#endif
#define v_win_create_thread GC_CreateThread
#elif defined(CUSTOM_DEFINE_vgc) || defined(V_VGC_NATIVE)
/* vgc registers the thread before it runs, and scans the context, which holds the callback
 * argument. Defined in vlib/builtin/vgc_d_vgc.c.v. */
void *vgc_create_thread(void *, void *, void *, void *, void *, void *);
void *vgc_root_alloc(void *);
void vgc_root_free(void *);
#define v_win_create_thread(security, stack_size, start, arg, flags, id) \
	((HANDLE)vgc_create_thread((void *)(security), (void *)(size_t)(stack_size), (void *)(start), \
		(void *)(arg), (void *)(size_t)(flags), (void *)(id)))
#define v_win_alloc_context(size) vgc_root_alloc((void *)(size_t)(size))
#define v_win_free_context(context) vgc_root_free(context)
#else
#define v_win_create_thread CreateThread
#endif
#ifndef v_win_alloc_context
#define v_win_alloc_context(size) HeapAlloc(GetProcessHeap(), 0, size)
#define v_win_free_context(context) HeapFree(GetProcessHeap(), 0, context)
#endif

static DWORD WINAPI v_win_thread_thunk(LPVOID raw_context) {
	v_win_thread_context *context = (v_win_thread_context *)raw_context;
	void *(*start_routine)(void *) = context->start_routine;
	void *arg = context->arg;
	v_win_free_context(context);
	start_routine(arg);
	return 0;
}

/* Compiler workers run deeply recursive phases, so the requested stack size
 * is a reservation (like pthread_attr_setstacksize), not just the initial
 * commit; without STACK_SIZE_PARAM_IS_A_RESERVATION the reserve would stay at
 * the PE default and the workers would overflow on the same inputs the POSIX
 * pool handles. Stores the new thread's id in *thread_id. Returns NULL when
 * the context or the thread cannot be created; the pool then counts a launch
 * failure. */
V3_WINTHREAD_SCOPE void *v_win_thread_create(size_t stack_size,
	void *(*start_routine)(void *), void *arg, unsigned int *thread_id) {
	v_win_thread_context *context = (v_win_thread_context *)v_win_alloc_context(
		sizeof(v_win_thread_context));
	if (context == NULL) {
		return NULL;
	}
	context->start_routine = start_routine;
	context->arg = arg;
	DWORD id = 0;
	HANDLE handle = v_win_create_thread(NULL, stack_size, v_win_thread_thunk, context,
		STACK_SIZE_PARAM_IS_A_RESERVATION, &id);
	if (handle == NULL) {
		v_win_free_context(context);
	} else {
		*thread_id = (unsigned int)id;
	}
	return (void *)handle;
}

V3_WINTHREAD_SCOPE int v_win_thread_join(void *handle) {
	if (WaitForSingleObject((HANDLE)handle, INFINITE) != WAIT_OBJECT_0) {
		return 1;
	}
	if (!CloseHandle((HANDLE)handle)) {
		return 2;
	}
	return 0;
}

/* Compares against the id CreateThread reported, not GetThreadId(handle):
 * the kernel32 import list bundled with tcc has no GetThreadId, so using it
 * makes every tcc link of the compiler fail on Windows. */
V3_WINTHREAD_SCOPE int v_win_thread_is_current(unsigned int thread_id) {
	return thread_id == (unsigned int)GetCurrentThreadId();
}

#endif
