#ifndef V3_PTHREAD_HELPER_H
#define V3_PTHREAD_HELPER_H

#ifndef V_PTHREAD_SCOPE
#define V_PTHREAD_SCOPE static inline
#endif

#include <pthread.h>
#include <stddef.h>
#include <stdlib.h>

#ifdef __cplusplus
extern "C" {
#endif

/* V3 can inline this header into its headerless C output. Keep the one POSIX
 * declaration used only by the helper available after includes are flattened. */
extern int pthread_attr_setstacksize(pthread_attr_t *attr, size_t stack_size);

#if defined(CUSTOM_DEFINE_vgc) || defined(V_VGC_NATIVE)
/* vgc registers the thread before it runs, and keeps arg reachable until then. Defined in
 * vlib/builtin/vgc_d_vgc.c.v. */
int vgc_pthread_create(void *, void *, void *, void *);
#define v_helper_create_pthread(thread, attr, start, arg) \
	vgc_pthread_create((void *)(thread), (void *)(attr), (void *)(start), (void *)(arg))
#else
#define v_helper_create_pthread pthread_create
#endif

V_PTHREAD_SCOPE pthread_t v_pthread_zero(void) {
	return (pthread_t)0;
}

V_PTHREAD_SCOPE int v_pthread_create_with_stack(pthread_t *thread, size_t stack_size,
	void *(*start_routine)(void *), void *arg) {
	pthread_attr_t attr;
	int rc = pthread_attr_init(&attr);
	if (rc != 0) {
		return rc;
	}
#ifdef __APPLE__
	/* Compiler workers are latency-sensitive foreground work. An explicit
	 * user-initiated QoS keeps custom pthreads on the same scheduling tier as
	 * the invoking compiler instead of leaving them at the default tier. */
	rc = pthread_attr_set_qos_class_np(&attr, QOS_CLASS_USER_INITIATED, 0);
#endif
	rc = pthread_attr_setstacksize(&attr, stack_size);
	if (rc == 0) {
		rc = v_helper_create_pthread(thread, &attr, start_routine, arg);
	}
	if (pthread_attr_destroy(&attr) != 0) {
		abort();
	}
	return rc;
}

V_PTHREAD_SCOPE int v_pthread_is_current(pthread_t thread) {
	return pthread_equal(pthread_self(), thread);
}

#ifdef __cplusplus
}
#endif

#endif
