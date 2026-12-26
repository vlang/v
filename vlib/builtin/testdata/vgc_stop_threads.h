// Helpers for vlib/builtin/gc_stop_threads_internal_vgc_test.c.v: what V code cannot do by itself.
#include <stdint.h>

// Like a C library that starts a worker when it is loaded, a constructor starts a thread before
// vgc_init has run. vgc_test_ctor_thread_result returns 1 when that thread ran, or when this C
// compiler has no constructors.
static volatile int vgc_test_ctor_thread_ran;
#if defined(__GNUC__) || defined(__clang__) || defined(__TINYC__)
#define VGC_TEST_HAS_CTOR 1
#if defined(_WIN32)
static DWORD WINAPI vgc_test_ctor_thread(void* arg) { (void)arg; vgc_test_ctor_thread_ran = 1; return 0; }
__attribute__((constructor)) static void vgc_test_start_thread_in_ctor(void) {
	HANDLE thread = CreateThread(NULL, 0, vgc_test_ctor_thread, NULL, 0, NULL);
	if (thread != NULL) {
		WaitForSingleObject(thread, INFINITE);
		CloseHandle(thread);
	}
}
#else
#include <pthread.h>
static void* vgc_test_ctor_thread(void* arg) { vgc_test_ctor_thread_ran = 1; return arg; }
__attribute__((constructor)) static void vgc_test_start_thread_in_ctor(void) {
	pthread_t thread;
	if (pthread_create(&thread, NULL, vgc_test_ctor_thread, NULL) == 0) pthread_join(thread, NULL);
}
#endif
#else
#define VGC_TEST_HAS_CTOR 0
#endif
static int vgc_test_ctor_thread_result(void) { return VGC_TEST_HAS_CTOR ? vgc_test_ctor_thread_ran : 1; }

#if (defined(__GNUC__) || defined(__clang__)) && !defined(__TINYC__) && (defined(__x86_64__) || defined(__aarch64__))
#define VGC_TEST_HAS_REGISTERS 1
#else
#define VGC_TEST_HAS_REGISTERS 0
#endif

// vgc_test_register_kinds returns how many kinds of registers vgc_test_hold_in_register knows
// here: general ones, vector registers, and the upper halves of the vector registers.
static int vgc_test_register_kinds(void) {
#if !VGC_TEST_HAS_REGISTERS
	return 0;
#elif defined(__x86_64__)
	return __builtin_cpu_supports("avx2") ? 3 : 2;
#else
	return 2;
#endif
}

// vgc_test_hold_in_register holds the address ~inverted in one register and nowhere else. It sets
// *held and waits until *go is set.
static void vgc_test_hold_in_register(int kind, uintptr_t inverted, uint32_t* held, uint32_t* go) {
#if VGC_TEST_HAS_REGISTERS && defined(__x86_64__)
	uintptr_t x = inverted;
	if (kind == 0) {
		__asm__ __volatile__("notq %0\n\tmovl $1, (%1)\n1:\tpause\n\tcmpl $0, (%2)\n\tje 1b\n\tnotq %0"
			: "+r"(x) : "r"(held), "r"(go) : "memory", "cc");
	} else if (kind == 1) {
		__asm__ __volatile__("notq %0\n\tmovq %0, %%xmm7\n\txorq %0, %0\n\tmovl $1, (%1)\n"
			"1:\tpause\n\tcmpl $0, (%2)\n\tje 1b\n\tpxor %%xmm7, %%xmm7"
			: "+r"(x) : "r"(held), "r"(go) : "memory", "cc", "xmm7");
	} else {
		__asm__ __volatile__("notq %0\n\tmovq %0, %%xmm7\n\txorq %0, %0\n\tvperm2i128 $8, %%ymm7, %%ymm7, %%ymm7\n"
			"\tmovl $1, (%1)\n1:\tpause\n\tcmpl $0, (%2)\n\tje 1b\n\tvpxor %%ymm7, %%ymm7, %%ymm7\n\tvzeroupper"
			: "+r"(x) : "r"(held), "r"(go) : "memory", "cc", "xmm7");
	}
#elif VGC_TEST_HAS_REGISTERS
	uintptr_t x = inverted;
	uint32_t t = 1;
	if (kind == 0) {
		__asm__ __volatile__("mvn %0, %0\n\tstr %w1, [%2]\n1:\tyield\n\tldr %w1, [%3]\n\tcbz %w1, 1b\n\tmvn %0, %0"
			: "+r"(x), "+r"(t) : "r"(held), "r"(go) : "memory", "cc");
	} else {
		__asm__ __volatile__("mvn %0, %0\n\tfmov d16, %0\n\tmov %0, #0\n\tstr %w1, [%2]\n1:\tyield\n"
			"\tldr %w1, [%3]\n\tcbz %w1, 1b\n\tmovi v16.2d, #0"
			: "+r"(x), "+r"(t) : "r"(held), "r"(go) : "memory", "cc", "v16");
	}
#else
	(void)kind;
	(void)inverted;
	(void)held;
	(void)go;
#endif
}

// vgc_test_forget_xstate makes vgc read the registers as on a Windows that does not have the
// functions for the upper halves. Returns whether there is such a way.
static int vgc_test_forget_xstate(void) {
#if VGC_TEST_HAS_REGISTERS && defined(_WIN32) && defined(__x86_64__)
	vgc_set_xstate_mask = NULL;
	return 1;
#else
	return 0;
#endif
}

#if defined(__linux__)
#include <sys/resource.h>
#include <sys/stat.h>
#include <sys/wait.h>
#endif
// vgc_test_end_stop ends what vgc_begin_stop started outside a collection.
static void vgc_test_end_stop(void) {
	uint32_t lock = 1, phase = 1;
	vgc_end_stop();
	vgc_end_collection(&lock, &phase);
}

// vgc_test_stop_lock_is_private returns whether only the user of the process can open the file
// whose lock vgc_begin_stop takes.
static int vgc_test_stop_lock_is_private(void) {
#if defined(__linux__)
	struct stat info;
	vgc_begin_stop();
	int rc = fstat(vgc_stop_file, &info);
	vgc_test_end_stop();
	return rc == 0 && (info.st_mode & 077) == 0;
#else
	return 1;
#endif
}

// vgc_test_child_keeps_no_lock returns whether the lock of vgc_begin_stop is free after
// vgc_end_stop, also when a child that was forked in between still runs.
static int vgc_test_child_keeps_no_lock(void) {
#if defined(__linux__)
	vgc_begin_stop();
	pid_t child = fork();
	if (child < 0) {
		vgc_test_end_stop();
		return 0;
	}
	if (child == 0) {
		for (;;) pause();
	}
	vgc_test_end_stop();
	int file = open("/proc/self/environ", O_RDONLY | O_CLOEXEC);
	int free = file >= 0 && flock(file, LOCK_EX | LOCK_NB) == 0;
	close(file);
	kill(child, SIGKILL);
	waitpid(child, NULL, 0);
	return free;
#else
	return 1;
#endif
}

// vgc_test_stop_keeps_errno returns whether errno stays the same when there is no file left for
// the lock.
static int vgc_test_stop_keeps_errno(void) {
#if defined(__linux__)
	struct rlimit before, none;
	getrlimit(RLIMIT_NOFILE, &before);
	none = before;
	none.rlim_cur = 0;
	setrlimit(RLIMIT_NOFILE, &none);
	errno = EDOM;
	vgc_begin_stop();
	int no_file = vgc_stop_file < 0;
	vgc_test_end_stop();
	int kept = errno == EDOM;
	setrlimit(RLIMIT_NOFILE, &before);
	return no_file && kept;
#else
	return 1;
#endif
}

// vgc_test_fail_to_start starts a thread with a stack that does not fit into the address space.
// Returns the error that the caller gets, 0 for a success.
#if defined(_WIN32)
static DWORD WINAPI vgc_test_never_runs(void* arg) { (void)arg; return 0; }
static int vgc_test_fail_to_start(void) {
	SetLastError(0);
	HANDLE thread = CreateThread(NULL, UINTPTR_MAX / 2, vgc_test_never_runs, NULL, STACK_SIZE_PARAM_IS_A_RESERVATION, NULL);
	return thread == NULL ? (int)GetLastError() : 0;
}
#else
static void* vgc_test_never_runs(void* arg) { return arg; }
static int vgc_test_fail_to_start(void) {
	pthread_t thread;
	pthread_attr_t attr;
	pthread_attr_init(&attr);
	if (pthread_attr_setstacksize(&attr, (UINTPTR_MAX / 4) & ~(uintptr_t)0xFFFFF) != 0) return 0;
	int rc = pthread_create(&thread, &attr, vgc_test_never_runs, NULL);
	pthread_attr_destroy(&attr);
	return rc;
}
#endif

#if defined(_WIN32)
static int vgc_test_open_handles(void) {
	DWORD n = 0;
	// TinyCC's kernel32.def does not have this function.
	BOOL (WINAPI *get_count)(HANDLE, DWORD*) =
		(BOOL (WINAPI *)(HANDLE, DWORD*))(void*)GetProcAddress(GetModuleHandleA("kernel32.dll"), "GetProcessHandleCount");
	if (get_count != NULL) get_count(GetCurrentProcess(), &n);
	return (int)n;
}
#elif defined(__APPLE__)
#include <mach/mach.h>
// The send rights that this task holds for the ports of its threads and other tasks' services.
static int vgc_test_open_handles(void) {
	mach_port_name_array_t names;
	mach_port_type_array_t types;
	mach_msg_type_number_t nnames = 0, ntypes = 0;
	if (mach_port_names(mach_task_self(), &names, &nnames, &types, &ntypes) != KERN_SUCCESS) return 0;
	int sum = 0;
	for (mach_msg_type_number_t i = 0; i < nnames; i++) {
		mach_port_urefs_t refs = 0;
		if (mach_port_get_refs(mach_task_self(), names[i], MACH_PORT_RIGHT_SEND, &refs) == KERN_SUCCESS) sum += (int)refs;
		refs = 0;
		if (mach_port_get_refs(mach_task_self(), names[i], MACH_PORT_RIGHT_DEAD_NAME, &refs) == KERN_SUCCESS) sum += (int)refs;
	}
	vm_deallocate(mach_task_self(), (vm_address_t)names, nnames * sizeof(*names));
	vm_deallocate(mach_task_self(), (vm_address_t)types, ntypes * sizeof(*types));
	return sum;
}
#else
static int vgc_test_open_handles(void) { return 0; }
#endif

#if defined(_WIN32)
static int vgc_test_read_byte(int fd, uint32_t* started) { (void)fd; (void)started; return 0; }
#else
#include <unistd.h>
// vgc_test_read_byte sets *started and waits for a byte from fd, without a second attempt.
static int vgc_test_read_byte(int fd, uint32_t* started) {
	char c = 0;
	vgc_atomic_store_u32(started, 1);
	return (int)read(fd, &c, 1);
}
#endif

#if defined(_WIN32)
static void vgc_test_block_stop_signal(int block) { (void)block; }
static int vgc_test_collector_blocks_signals(void) { return 1; }
static int vgc_test_blocks_signals(void) { return 0; }
static int vgc_test_signals_wait_for_the_end(void) { return 1; }
static void vgc_test_send_signals(void (*f)(void), uint32_t* done) { (void)f; (void)done; }
static void vgc_test_watch_exit(void) {}
static void vgc_test_count_signals(void) {}
static int vgc_test_signal_counted_thread(void) { return 0; }
static int vgc_test_blocked_at_exit(void) { return 1; }
static int vgc_test_run_on_signal_stack(void (*f)(void)) { (void)f; return 0; }
static int vgc_test_cancel_and_spin(uint32_t* started, uint32_t* go) {
	vgc_atomic_store_u32(started, 1);
	while (vgc_atomic_load_u32(go) == 0) {}
	return 1;
}
#else
#include <signal.h>
#include <stdlib.h>
#include <string.h>
// vgc_test_cancel_and_spin asks for the calling thread to be cancelled, sets *started and spins
// until *go is set. The request is deferred, and the loop has no point where a cancel acts, so
// the thread reaches the end and returns 1 unless something it did not call acted on it. It then
// disables cancelling, so that the request cannot end the thread inside vgc later.
static int vgc_test_cancel_and_spin(uint32_t* started, uint32_t* go) {
	pthread_cancel(pthread_self());
	vgc_atomic_store_u32(started, 1);
	while (vgc_atomic_load_u32(go) == 0) {}
	pthread_setcancelstate(PTHREAD_CANCEL_DISABLE, NULL);
	return 1;
}

// vgc_test_block_stop_signal blocks or unblocks the signal that vgc stops threads with.
static void vgc_test_block_stop_signal(int block) {
#if defined(__APPLE__)
	// No signal stops threads there.
	(void)block;
#else
	sigset_t set;
	sigemptyset(&set);
	sigaddset(&set, vgc_stop_signal);
	pthread_sigmask(block ? SIG_BLOCK : SIG_UNBLOCK, &set, NULL);
#endif
}

// vgc_test_blocks_signals returns whether the calling thread blocks the signals of a program, and
// not the ones of a fault.
static int vgc_test_blocks_signals(void) {
	sigset_t set;
	pthread_sigmask(SIG_BLOCK, NULL, &set);
	return sigismember(&set, SIGUSR1) && sigismember(&set, SIGINT) && !sigismember(&set, SIGSEGV);
}

static uint32_t vgc_test_worker_answer;
static void vgc_test_worker(void) {
	vgc_atomic_store_u32(&vgc_test_worker_answer, vgc_test_blocks_signals() ? 2 : 1);
}

// vgc_test_collector_blocks_signals returns whether no signal handler of the program can run on the
// threads that collect, and whether the calling thread takes signals again afterwards.
static int vgc_test_collector_blocks_signals(void) {
	vgc_begin_stop();
	int during = vgc_test_blocks_signals();
	vgc_test_end_stop();
	int after = vgc_test_blocks_signals();
	vgc_atomic_store_u32(&vgc_test_worker_answer, 0);
	if (!vgc_start_thread(vgc_test_worker)) return 0;
	int after_start = vgc_test_blocks_signals();
	for (int i = 0; vgc_atomic_load_u32(&vgc_test_worker_answer) == 0; i++) vgc_backoff(i);
	return during && !after && !after_start && vgc_atomic_load_u32(&vgc_test_worker_answer) == 2;
}

// vgc_test_signals_wait_for_the_end returns whether a handler whose signal arrives during a
// collection finds cache_lock free and the collection over.
static uint32_t vgc_test_end_lock, vgc_test_end_phase, vgc_test_end_answer;
static void vgc_test_on_end(int sig) {
	(void)sig;
	vgc_test_end_answer = vgc_test_end_lock == 0 && vgc_test_end_phase == 0 ? 2 : 1;
}
static int vgc_test_signals_wait_for_the_end(void) {
	struct sigaction action, old_action;
	memset(&action, 0, sizeof(action));
	action.sa_handler = vgc_test_on_end;
	sigaction(SIGUSR1, &action, &old_action);
	vgc_test_end_lock = vgc_test_end_phase = 1;
	vgc_test_end_answer = 0;
	vgc_begin_stop();
	pthread_kill(pthread_self(), SIGUSR1);
	vgc_end_stop();
	int early = vgc_test_end_answer != 0;
	vgc_end_collection(&vgc_test_end_lock, &vgc_test_end_phase);
	sigaction(SIGUSR1, &old_action, NULL);
	return !early && vgc_test_end_answer == 2;
}

static void (*vgc_test_signal_fn)(void);
static void vgc_test_on_signal(int sig) {
	(void)sig;
	vgc_test_signal_fn();
}

// vgc_test_watch_exit makes the calling thread note, while it exits, whether it takes signals once
// vgc has released its slot. The system runs the callbacks of an exiting thread in rounds: in the
// second one, vgc's callback has run.
static pthread_key_t vgc_test_exit_key;
static int vgc_test_exit_answer;
static void vgc_test_on_exit(void* round) {
	if ((intptr_t)round == 1) {
		pthread_setspecific(vgc_test_exit_key, (void*)2);
	} else {
		vgc_test_exit_answer = vgc_get_cache_idx() < 0 && vgc_test_blocks_signals();
	}
}
static void vgc_test_watch_exit(void) {
	pthread_key_create(&vgc_test_exit_key, vgc_test_on_exit);
	pthread_setspecific(vgc_test_exit_key, (void*)1);
}
static int vgc_test_blocked_at_exit(void) { return vgc_test_exit_answer; }

// vgc_test_count_signals makes the calling thread count the signals that it handles, and
// vgc_test_signal_counted_thread sends it one while it runs, and returns the number so far.
static pthread_t vgc_test_counted_thread;
static uint32_t vgc_test_counted, vgc_test_counting;
static void vgc_test_on_counted(int sig) {
	(void)sig;
	vgc_atomic_store_u32(&vgc_test_counted, vgc_atomic_load_u32(&vgc_test_counted) + 1);
}
static void vgc_test_count_signals(void) {
	struct sigaction action;
	memset(&action, 0, sizeof(action));
	action.sa_handler = vgc_test_on_counted;
	action.sa_flags = SA_RESTART;
	sigaction(SIGUSR2, &action, NULL);
	vgc_test_counted_thread = pthread_self();
	vgc_atomic_store_u32(&vgc_test_counting, 2);
}
static int vgc_test_signal_counted_thread(void) {
	int so_far = (int)vgc_atomic_load_u32(&vgc_test_counted);
	uint32_t left = vgc_atomic_load_u32(&vgc_test_counting);
	if (left > 0) {
		vgc_atomic_store_u32(&vgc_test_counting, left - 1);
		pthread_kill(vgc_test_counted_thread, SIGUSR2);
	}
	return so_far;
}

// vgc_test_send_signals sends signals whose handler runs f to the other threads for half a second,
// and sets *done.
static void vgc_test_send_signals(void (*f)(void), uint32_t* done) {
	struct sigaction action;
	sigset_t set;
	vgc_test_signal_fn = f;
	memset(&action, 0, sizeof(action));
	action.sa_handler = vgc_test_on_signal;
	action.sa_flags = SA_RESTART;
	sigaction(SIGUSR1, &action, NULL);
	sigemptyset(&set);
	sigaddset(&set, SIGUSR1);
	pthread_sigmask(SIG_BLOCK, &set, NULL);
	for (int i = 0; i < 250; i++) {
		kill(getpid(), SIGUSR1);
		struct timespec wait = {0, 2000000};
		nanosleep(&wait, NULL);
	}
	vgc_atomic_store_u32(done, 1);
	// The handler stays: a signal can still be on its way.
	pthread_sigmask(SIG_UNBLOCK, &set, NULL);
}

// vgc_test_run_on_signal_stack runs f in a signal handler with a stack of its own.
static int vgc_test_run_on_signal_stack(void (*f)(void)) {
	stack_t stack, old_stack;
	memset(&stack, 0, sizeof(stack));
	stack.ss_size = 256 * 1024;
	stack.ss_sp = malloc(stack.ss_size);
	struct sigaction action, old_action;
	memset(&action, 0, sizeof(action));
	sigemptyset(&action.sa_mask);
	action.sa_handler = vgc_test_on_signal;
	action.sa_flags = SA_ONSTACK;
	vgc_test_signal_fn = f;
	int ok = stack.ss_sp != NULL && sigaltstack(&stack, &old_stack) == 0
		&& sigaction(SIGUSR1, &action, &old_action) == 0 && raise(SIGUSR1) == 0;
	if (ok) {
		sigaction(SIGUSR1, &old_action, NULL);
		sigaltstack(&old_stack, NULL);
	}
	free(stack.ss_sp);
	return ok;
}
#endif

// musl has no ucontext functions.
#if defined(__linux__) && defined(__GLIBC__)
#define VGC_TEST_HAS_CONTEXTS 1
#include <stdlib.h>
#include <ucontext.h>
// vgc_test_run_on_own_context runs f on a stack of its own, as a coroutine library does, and
// returns when f returns.
static void vgc_test_run_on_own_context(void (*f)(void*), void* arg) {
	ucontext_t back, ctx;
	getcontext(&ctx);
	size_t size = 256 * 1024;
	ctx.uc_stack.ss_sp = malloc(size);
	ctx.uc_stack.ss_size = size;
	ctx.uc_link = &back;
	makecontext(&ctx, (void (*)(void))f, 1, arg);
	swapcontext(&back, &ctx);
	free(ctx.uc_stack.ss_sp);
}
#else
#define VGC_TEST_HAS_CONTEXTS 0
static void vgc_test_run_on_own_context(void (*f)(void*), void* arg) {
	f(arg);
}
#endif
