// checked_unsafe_lock.h - process-wide lock for the checked-unsafe allocator.
//
// The allocator metadata (quarantine ring, live-range registry) is shared by all
// threads, so it needs a real lock. It is a static object in the generated C
// translation unit; V calls the acquire/release helpers declared below.
#ifndef V_CHECKED_UNSAFE_LOCK_H
#define V_CHECKED_UNSAFE_LOCK_H

#if defined(_WIN32)
#include <windows.h>
// A spinlock built on Interlocked*, which every supported Windows and compiler
// (including TinyCC targeting XP) provides, unlike the SRWLock declarations.
static volatile LONG checked_unsafe_lock_word = 0;
static void checked_unsafe_lock_acquire(void) {
	while (InterlockedCompareExchange(&checked_unsafe_lock_word, 1, 0) != 0) {
		Sleep(0);
	}
}
static void checked_unsafe_lock_release(void) {
	InterlockedExchange(&checked_unsafe_lock_word, 0);
}
#elif defined(__unix__) || defined(__APPLE__) || defined(__linux__)
#include <pthread.h>
static pthread_mutex_t checked_unsafe_lock_object = PTHREAD_MUTEX_INITIALIZER;
static void checked_unsafe_lock_acquire(void) {
	pthread_mutex_lock(&checked_unsafe_lock_object);
}
static void checked_unsafe_lock_release(void) {
	pthread_mutex_unlock(&checked_unsafe_lock_object);
}
#else
// No threading runtime on this target: checked-unsafe builds are single-threaded.
static void checked_unsafe_lock_acquire(void) {}
static void checked_unsafe_lock_release(void) {}
#endif

#endif
