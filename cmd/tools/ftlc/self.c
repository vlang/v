// The portable V bootstrap declares Darwin layouts. FTLC supplies a different
// libc, including different directory entries, mutexes and condition variables.
// Give these imports private names so FTLC does not bind its own implementations.
#define open vmac_open
#define openat vmac_openat
#define fcntl vmac_fcntl
#define pthread_attr_set_qos_class_np vmac_qos
#define __error vmac___error
#define _dyld_image_count vmac__dyld_image_count
#define _dyld_get_image_header vmac__dyld_get_image_header
#define _dyld_get_image_name vmac__dyld_get_image_name
#define clonefile vmac_clonefile
#define localtime_r vmac_localtime_r
#define gmtime_r vmac_gmtime_r
#define pthread_cond_init vmac_pthread_cond_init
#define pthread_cond_wait vmac_pthread_cond_wait
#define pthread_cond_timedwait vmac_pthread_cond_timedwait
#define pthread_cond_signal vmac_pthread_cond_signal
#define pthread_cond_destroy vmac_pthread_cond_destroy
#define pthread_condattr_init vmac_pthread_condattr_init
#define pthread_condattr_destroy vmac_pthread_condattr_destroy
#define pthread_condattr_setpshared vmac_pthread_condattr_setpshared
#define pthread_mutex_init vmac_pthread_mutex_init
#define pthread_mutex_destroy vmac_pthread_mutex_destroy
#define pthread_mutex_lock vmac_pthread_mutex_lock
#define pthread_mutex_unlock vmac_pthread_mutex_unlock
#define opendir vmac_opendir
#define readdir vmac_readdir
#define closedir vmac_closedir
#define fdopendir vmac_fdopendir
#define stat vmac_stat
#define lstat vmac_lstat
#define fstat vmac_fstat
#define posix_spawn vmac_posix_spawn
#define posix_spawnp vmac_posix_spawnp
#define posix_spawnattr_init vmac_posix_spawnattr_init
#define posix_spawnattr_setflags vmac_posix_spawnattr_setflags
#define posix_spawnattr_destroy vmac_posix_spawnattr_destroy
#define close vmac_close
#define posix_spawn_file_actions_init vmac_posix_spawn_file_actions_init
#define posix_spawn_file_actions_addclose vmac_posix_spawn_file_actions_addclose
#define posix_spawn_file_actions_adddup2 vmac_posix_spawn_file_actions_adddup2
#define posix_spawn_file_actions_destroy vmac_posix_spawn_file_actions_destroy
#define waitpid vmac_waitpid
#define execvp vmac_execvp
#define fork vmac_fork
#define read vmac_read
#define write vmac_write
#define pipe vmac_pipe
#define dup vmac_dup
#define dup2 vmac_dup2
#define kill vmac_kill
#define mmap vmac_mmap
#define munmap vmac_munmap
#define madvise vmac_madvise
#define getrusage vmac_getrusage
#define proc_pid_rusage vmac_proc_pid_rusage
#define mach_host_self vmac_mach_host_self
#define host_statistics64 vmac_host_statistics64
#define host_page_size vmac_host_page_size
#define mach_port_deallocate vmac_mach_port_deallocate
#define renameat vmac_renameat
#define fchmodat vmac_fchmodat
#define v_run_open open
#define v_run_fcntl fcntl

#include "vself.c"

// Reuse the snapshot's declarations. Stringification preserves the original
// libSystem name while the other uses of name expand to the private alias.
#define DARWIN(name) extern __typeof__(name) name __attribute__((import_name(#name)))
DARWIN(__error);
DARWIN(_dyld_image_count);
DARWIN(_dyld_get_image_header);
DARWIN(_dyld_get_image_name);
DARWIN(clonefile);
DARWIN(localtime_r);
DARWIN(gmtime_r);
DARWIN(pthread_cond_init);
DARWIN(pthread_cond_wait);
DARWIN(pthread_cond_timedwait);
DARWIN(pthread_cond_signal);
DARWIN(pthread_cond_destroy);
DARWIN(pthread_condattr_init);
DARWIN(pthread_condattr_destroy);
DARWIN(pthread_condattr_setpshared);
DARWIN(pthread_mutex_init);
DARWIN(pthread_mutex_destroy);
DARWIN(pthread_mutex_lock);
DARWIN(pthread_mutex_unlock);
DARWIN(opendir);
DARWIN(readdir);
DARWIN(closedir);
DARWIN(fdopendir);
DARWIN(stat);
DARWIN(lstat);
DARWIN(fstat);
DARWIN(posix_spawn);
DARWIN(posix_spawnp);
DARWIN(posix_spawnattr_init);
DARWIN(posix_spawnattr_setflags);
DARWIN(posix_spawnattr_destroy);
DARWIN(close);
DARWIN(posix_spawn_file_actions_init);
DARWIN(posix_spawn_file_actions_addclose);
DARWIN(posix_spawn_file_actions_adddup2);
DARWIN(posix_spawn_file_actions_destroy);
DARWIN(waitpid);
DARWIN(execvp);
DARWIN(fork);
DARWIN(read);
DARWIN(write);
DARWIN(pipe);
DARWIN(dup);
DARWIN(dup2);
DARWIN(kill);
DARWIN(mmap);
DARWIN(munmap);
DARWIN(madvise);
DARWIN(getrusage);
DARWIN(proc_pid_rusage);
DARWIN(mach_host_self);
DARWIN(host_statistics64);
DARWIN(host_page_size);
DARWIN(mach_port_deallocate);
DARWIN(renameat);
DARWIN(fchmodat);

// FTLC ignores the assembler labels on the bootstrap's signal and poll helpers.
#define RUN_LIBC(name) extern __typeof__(v_run_##name) v_run_##name __attribute__((import_name(#name)))
RUN_LIBC(siginterrupt);
RUN_LIBC(setpgid);
RUN_LIBC(getpgid);
RUN_LIBC(getpgrp);
RUN_LIBC(tcgetpgrp);
RUN_LIBC(tcsetpgrp);
RUN_LIBC(close);
RUN_LIBC(waitpid);
RUN_LIBC(fork);
RUN_LIBC(pipe);
RUN_LIBC(read);
RUN_LIBC(write);
RUN_LIBC(sigaction);
RUN_LIBC(sigprocmask);
RUN_LIBC(sigemptyset);
RUN_LIBC(sigaddset);
RUN_LIBC(usleep);
extern __typeof__(v_cmdexec_poll_sys) v_cmdexec_poll_sys __attribute__((import_name("poll")));
