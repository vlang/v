#ifndef V_SYNC_THREAD_HELPER_H
#define V_SYNC_THREAD_HELPER_H

#ifndef V_FASTC_NO_HEADERS
#include <stddef.h>
#endif

#ifndef V_SYNC_THREAD_SCOPE
#define V_SYNC_THREAD_SCOPE static inline
#endif

#ifndef V_THREAD_STACK_SIZE
#define V_THREAD_STACK_SIZE 0
#endif

#if defined(CUSTOM_DEFINE_freestanding) && (defined(__linux__) || (defined(__APPLE__) && defined(__x86_64__))) && !defined(CUSTOM_DEFINE_v_bare_no_startup)
/* Both V spawn and detached sync timers use the canonical bare runtime. */
void *v_bare_thread_create(void *(*)(void *), void *, size_t, int, int *);
V_SYNC_THREAD_SCOPE int v_sync_thread_create_detached_with_stack(void *start, void *arg, size_t stack_size) {
	int error = 0;
	v_bare_thread_create((void *(*)(void *))start, arg, stack_size, 1, &error);
	return error;
}
#elif defined(_WIN32)
#include <windows.h>

/* Boehm only scans threads it created or registered. gc.h redirects CreateThread to
 * GC_CreateThread only when it precedes this header, so declare GC_CreateThread here
 * for Boehm builds. A plain CreateThread thread aborts the next collection it triggers. */
#if defined(_VGCBOEHM) || defined(CUSTOM_DEFINE_gcboehm) || defined(V_GCBOEHM_NATIVE)
#ifndef GC_H
/* gc.h renames GC_CreateThread under GC_UNDERSCORE_STDCALL. Mirror that rename so the
 * declaration matches the libgc export. */
#if defined(GC_UNDERSCORE_STDCALL)
#define GC_CreateThread _GC_CreateThread
#endif
HANDLE WINAPI GC_CreateThread(LPSECURITY_ATTRIBUTES, SIZE_T, LPTHREAD_START_ROUTINE,
	LPVOID, DWORD, LPDWORD);
void *GC_malloc_uncollectable(size_t);
void GC_free(void *);
#endif
#define v_sync_create_thread GC_CreateThread
/* GC_CreateThread keeps its argument alive, but cannot trace pointers inside a
 * process-heap block. Keep the callback argument rooted until the worker starts. */
#define v_sync_alloc_thread_context(size) GC_malloc_uncollectable(size)
#define v_sync_free_thread_context(context) GC_free(context)
#elif defined(CUSTOM_DEFINE_vgc) || defined(V_VGC_NATIVE)
/* vgc registers the thread before it runs, and scans the context, which holds the callback
 * argument. Both are defined in vlib/builtin/vgc_d_vgc.c.v. */
void *vgc_create_thread(void *, void *, void *, void *, void *, void *);
void *vgc_root_alloc(void *);
void vgc_root_free(void *);
#define v_sync_create_thread(security, stack_size, start, arg, flags, id) \
	((HANDLE)vgc_create_thread((void *)(security), (void *)(size_t)(stack_size), (void *)(start), \
		(void *)(arg), (void *)(size_t)(flags), (void *)(id)))
#define v_sync_alloc_thread_context(size) vgc_root_alloc((void *)(size_t)(size))
#define v_sync_free_thread_context(context) vgc_root_free(context)
#else
#define v_sync_create_thread CreateThread
#define v_sync_alloc_thread_context(size) HeapAlloc(GetProcessHeap(), 0, size)
#define v_sync_free_thread_context(context) HeapFree(GetProcessHeap(), 0, context)
#endif

typedef struct {
	unsigned int (*start)(void *);
	void *arg;
} v_sync_windows_thread_context;

static DWORD WINAPI v_sync_windows_thread_start(void *raw_context) {
	v_sync_windows_thread_context *context = (v_sync_windows_thread_context *)raw_context;
	unsigned int (*start)(void *) = context->start;
	void *arg = context->arg;
	v_sync_free_thread_context(context);
	return (DWORD)start(arg);
}

V_SYNC_THREAD_SCOPE int v_sync_thread_create_detached_with_stack(void *start, void *arg, size_t stack_size) {
	v_sync_windows_thread_context *context = (v_sync_windows_thread_context *)v_sync_alloc_thread_context(
		sizeof(v_sync_windows_thread_context));
	if (context == NULL) {
		return ERROR_NOT_ENOUGH_MEMORY;
	}
	context->start = (unsigned int (*)(void *))start;
	context->arg = arg;
	HANDLE handle = v_sync_create_thread(NULL, stack_size, v_sync_windows_thread_start, context, 0, NULL);
	if (handle == NULL) {
		DWORD error = GetLastError();
		v_sync_free_thread_context(context);
		return (int)error;
	}
	CloseHandle(handle);
	return 0;
}
#else
#ifndef V_FASTC_NO_HEADERS
#include <pthread.h>
#include <stdlib.h>
#endif

#if defined(CUSTOM_DEFINE_vgc) || defined(V_VGC_NATIVE)
/* vgc registers the thread before it runs, and keeps arg reachable until then. Defined in
 * vlib/builtin/vgc_d_vgc.c.v. */
int vgc_pthread_create(void *, void *, void *, void *);
#define v_sync_create_pthread(thread, attr, start, arg) \
	vgc_pthread_create((void *)(thread), (void *)(attr), (void *)(start), (void *)(arg))
#else
#define v_sync_create_pthread pthread_create
#endif

V_SYNC_THREAD_SCOPE int v_sync_thread_create_detached_with_stack(void *start, void *arg, size_t stack_size) {
	pthread_attr_t attr;
	int rc = pthread_attr_init(&attr);
	if (rc != 0) {
		return rc;
	}
	if (stack_size != 0) {
		rc = pthread_attr_setstacksize(&attr, stack_size);
	}
	if (rc == 0) {
		rc = pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
	}
	if (rc == 0) {
		pthread_t thread;
		rc = v_sync_create_pthread(&thread, &attr, (void *(*)(void *))start, arg);
	}
	if (pthread_attr_destroy(&attr) != 0) {
		abort();
	}
	return rc;
}
#endif

V_SYNC_THREAD_SCOPE int v_sync_thread_create_detached(void *start, void *arg) {
	return v_sync_thread_create_detached_with_stack(start, arg, V_THREAD_STACK_SIZE);
}

#endif
