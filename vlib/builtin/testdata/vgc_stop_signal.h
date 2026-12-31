// Helpers for vlib/builtin/gc_stop_signal_vgc_test.c.v.
#if defined(__linux__) && (defined(__GNUC__) || defined(__clang__) || defined(__TINYC__))
#include <signal.h>
static void vgc_test_ignore(int sig) { (void)sig; }
// The program handles both signals that vgc tries first before vgc_init runs.
__attribute__((constructor)) static void vgc_test_take_signals(void) {
	signal(SIGPWR, vgc_test_ignore);
	signal(SIGXCPU, vgc_test_ignore);
}
// vgc_test_stop_signal_from_top returns how far below SIGRTMAX the signal with vgc's handler is,
// or -1 when none of the real-time signals has it.
static int vgc_test_stop_signal_from_top(void) {
	for (int i = 0; SIGRTMAX - i >= SIGRTMIN; i++) {
		struct sigaction action;
		if (sigaction(SIGRTMAX - i, NULL, &action) == 0 && (action.sa_flags & SA_SIGINFO) != 0) return i;
	}
	return -1;
}
#else
static int vgc_test_stop_signal_from_top(void) { return 0; }
#endif

#if defined(__linux__) && defined(V_VGC_NATIVE) && (defined(__GNUC__) || defined(__clang__) || defined(__TINYC__))
// Leave the active collector signal alone. Temporarily claim all remaining
// candidates in this single-threaded test, restoring their original handlers.
static int vgc_test_no_free_stop_signal(void) {
	struct sigaction saved[NSIG], action;
	int claimed[NSIG], count = 0;
	memset(&action, 0, sizeof(action));
	action.sa_handler = vgc_test_ignore;
	sigemptyset(&action.sa_mask);
	for (int i = 0; vgc_stop_signal_choice(i) != 0; i++) {
		int sig = vgc_stop_signal_choice(i);
		struct sigaction old;
		if (sigaction(sig, NULL, &old) == 0 && (old.sa_flags & SA_SIGINFO) == 0
		    && (old.sa_handler == SIG_DFL || old.sa_handler == SIG_IGN)
		    && sigaction(sig, &action, &saved[count]) == 0) claimed[count++] = sig;
	}
	int choice = vgc_choose_stop_signal();
	while (count > 0) {
		count--;
		sigaction(claimed[count], &saved[count], NULL);
	}
	return choice == 0 && vgc_install_stop_signal(0) == 0 && vgc_install_stop_signal(-1) == 0;
}
#else
static int vgc_test_no_free_stop_signal(void) { return 1; }
#endif
