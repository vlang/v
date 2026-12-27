module builtin

$if windows && !msvc {
	// On Windows GCC/TCC, Boehm's WRAP_MARK_SOME path calls signal() while the
	// world is stopped, which can deadlock with the C heap (#31518).
	#flag -DNO_WRAP_MARK_SOME=1
}

$if musl ?|| (linux && no_system_libc ?) {
	// Save registers through the collector's portable backend on these runtimes.
	#flag -DNO_GETCONTEXT=1
}

$if gc_proportional_growth ? {
	// Opt-in mitigation for #32272: grow the Boehm heap in proportion to its
	// size when free space runs low, instead of one full collection per 8 MiB
	// increment. Costs up to ~2x the live heap.
	#flag -DV_GC_PROPORTIONAL_GROWTH=1
}

$if macos || linux {
	// The bundled amalgamation otherwise enables unmapping only with HAVE_CONFIG_H.
	// Unmapping requires the mmap-based heap. libgc selects it on its own only on
	// macOS and on glibc x86_64 Linux; elsewhere (e.g. arm64/riscv64 Linux, or
	// musl) gc.c stops with `USE_MUNMAP requires USE_MMAP`. libgc's configure
	// defines both together too.
	#flag -DUSE_MMAP=1
	#flag -DUSE_MUNMAP=1
	// The same applies to HANDLE_FORK, which libgc's configure also records in that
	// part of the amalgamation. Without it the collector installs no pthread_atfork
	// handlers, so a child that forks from a program with other threads and keeps
	// running (no exec) still has the parent's threads in its thread table. Its first
	// collection then tries to stop them and aborts with `pthread_kill failed at
	// suspend`. With it, the handlers lock the allocator around the fork and rebuild
	// the thread table in the child. The prebuilt libgc of default TCC builds on
	// Linux amd64 and macOS has fork handling too; this makes the collector that V
	// compiles from source agree with it.
	$if !no_gc_threads ? {
		// Only multi-threaded collectors need it. Without GC threads it only makes
		// macOS refuse `-gc boehm_incr` (gc.c's GC_dirty_init, MPROTECT_VDB).
		$if !(arm32 && tinyc) {
			// TinyCC on 32-bit ARM cannot call glibc's Thumb-2 `pthread_atfork`; see
			// thirdparty/build_scripts/thirdparty-linux-armv7_bdwgc.sh.
			#flag -DHANDLE_FORK=1
		}
	}
}

$if !no_gc_threads ? {
	#flag -DGC_THREADS=1
	$if !no_gc_thread_local_alloc ? {
		// Enable Boehm's thread-local allocation: each registered thread gets
		// its own small-object free lists, so concurrent `GC_malloc` on the fast
		// path no longer serializes on the global allocator lock. Without it,
		// allocation does not scale across cores. V's spawned threads are
		// registered via the `pthread_create` -> `GC_pthread_create` redirect,
		// so their free lists are set up automatically. TLA requires GC_THREADS.
		//
		// This flag only matters for the bundled `gc.c` that V compiles from
		// source: its amalgamation was generated with
		// `--enable-thread-local-alloc=no` (see thirdparty/libgc/amalgamation.txt),
		// so the flag turns TLA back on. The prebuilt
		// `thirdparty/tcc/lib/libgc.a`/`.dylib` archives of Linux and macOS are
		// already built with TLA; the Windows one, linked only with
		// `-d dynamic_boehm`, is built without it. `-d no_gc_thread_local_alloc`
		// keeps GC_THREADS but omits this flag and makes the compiler prefer the
		// source-built bundled libgc path.
		// See issues #27486, #27488 and #27553.
		#flag -DTHREAD_LOCAL_ALLOC=1
	}
	$if linux || macos {
		$if gc_parallel_mark ? {
			// `-d gc_parallel_mark` enables Boehm's parallel marking in the bundled
			// `gc.c` that V compiles from source (e.g. `-prod` with gcc/clang). The
			// amalgamation was generated with `--enable-parallel-mark`, but that
			// setting lives in its `config.h` part, which is only used with
			// HAVE_CONFIG_H, so without this flag the marker code is compiled out.
			// With it, up to `nproc - 1` helper threads (at most 15, `GC_MARKERS=n`
			// overrides) are started at startup and mark with the collecting thread.
			// That shortens pauses and total GC time for large live heaps, but the
			// extra wakeups and lock traffic slow down programs with small live heaps
			// that allocate a lot, and programs with many allocating threads, so it
			// is opt-in. The prebuilt `thirdparty/tcc/lib/libgc.a` always has
			// parallel marking; `GC_MARKERS=1` turns it off at run time.
			#flag -DPARALLEL_MARK=1
		}
	}
}

// A reloaded Linux library must allocate through the executable's collector.
// Its own code and globals remain local, including updated function bodies.
$if linux && livemain ? {
	#flag -rdynamic
}

// Windows TinyCC compiles the collector from source. The prebuilt
// `thirdparty/tcc/lib/libgc.a` was built without NO_WRAP_MARK_SOME, and no `#flag` can
// change an archive: a thread's first collection hung in `signal()` when a stopped thread
// held the C heap lock (#31518). `-d dynamic_boehm` alone still links that archive.
$if (use_bundled_libgc ?&& !(linux && sharedlive ?)) || (windows && tinyc && !dynamic_boehm ?) {
	#flag -I @VEXEROOT/thirdparty/libgc/include
	#flag -DALL_INTERIOR_POINTERS=1
	$if windows && tinyc {
		#flag -I @VEXEROOT/thirdparty/libatomic_ops
		#flag @VEXEROOT/vlib/builtin/gc_tinyc_windows.o
	} $else {
		$if !msvc {
			// MSVC uses libatomic_ops from the Windows branch below.
			#flag -DGC_BUILTIN_ATOMIC=1
		}
		#flag @VEXEROOT/thirdparty/libgc/gc.o
	}
}

$if linux && sharedlive ? {
	#flag -I @VEXEROOT/thirdparty/libgc/include
	#flag -DGC_BUILTIN_ATOMIC=1
	#flag -Wl,-Bsymbolic
} $else $if dynamic_boehm ? {
	$if windows {
		$if tinyc {
			#flag -I @VEXEROOT/thirdparty/libgc/include
			#flag -L @VEXEROOT/thirdparty/tcc/lib
			#flag -lgc
			#flag -luser32
		} $else $if msvc {
			#flag -DGC_BUILTIN_ATOMIC=1
			#flag -I @VEXEROOT/thirdparty/libgc/include
		} $else {
			#flag -DGC_WIN32_THREADS=1
			#flag -DNO_MSGBOX_ON_ERROR=1
			#flag -DCONSOLE_LOG=1
			#flag -DGC_BUILTIN_ATOMIC=1
			#flag -I @VEXEROOT/thirdparty/libgc/include
			#flag -DALL_INTERIOR_POINTERS=1
			#flag @VEXEROOT/thirdparty/libgc/gc.o
		}
	} $else {
		$if $pkgconfig('bdw-gc-threaded') {
			#pkgconfig bdw-gc-threaded
		} $else $if $pkgconfig('bdw-gc') {
			#pkgconfig bdw-gc
		} $else {
			$if openbsd || freebsd {
				#flag -I/usr/local/include
				#flag -L/usr/local/lib
			}
			$if freebsd {
				#flag -lgc-threaded
			} $else {
				#flag -lgc
			}
		}
	}
} $else {
	$if macos || linux {
		#flag -DGC_BUILTIN_ATOMIC=1
		#flag -I @VEXEROOT/thirdparty/libgc/include
		$if (linux && no_system_libc ?) || (prod && !tinyc && !debug) || !(amd64 || arm64 || i386 || arm32 || rv64) {
			// TODO: replace the architecture check with a `!$exists("@VEXEROOT/thirdparty/tcc/lib/libgc.a")` comptime call
			#flag -DALL_INTERIOR_POINTERS=1
			#flag @VEXEROOT/thirdparty/libgc/gc.o
		} $else {
			$if !use_bundled_libgc ? {
				$if macos {
					$if tinyc {
						$if arm64 || amd64 {
							// tcc can leave bundled static GC archive symbols unresolved on macOS 64-bit.
							#flag @VEXEROOT/thirdparty/tcc/lib/libgc.dylib
							#flag -Wl,-rpath,"@VEXEROOT/thirdparty/tcc/lib"
						} $else {
							// Retain the bundled static archive fallback on other architectures.
							#flag @VEXEROOT/thirdparty/tcc/lib/libgc.a
						}
					} $else {
						#flag @VEXEROOT/thirdparty/tcc/lib/libgc.a
					}
				} $else {
					$if musl ? {
						// The bundled tcc libgc archive is built for glibc and
						// references __data_start/data_start, which musl does
						// not provide. Alpine installs musl-compatible libgc.
						$if tinyc {
							// Prefer the shared library when present: Alpine's
							// static libgc archive can leave weak data segment
							// probes unresolved under tcc.
							#flag $when_first_existing("/usr/lib/libgc.so", "/usr/local/lib/libgc.so", "/lib/libgc.so")
						}
						#flag -lgc
					} $else {
						#flag @VEXEROOT/thirdparty/tcc/lib/libgc.a
					}
				}
			}
		}
		$if macos {
			#flag -DMPROTECT_VDB=1
			// AppKit/Metal apps map 1000+ dyld images; libgc registers each
			// image's __DATA sections as static roots, which overflows the
			// default MAX_ROOT_SETS (2048) of the source-built gc.o used by
			// -prod ("Too many root sets"). The prebuilt macOS libgc.a is
			// already configured with --enable-large-config (8192), as is
			// Homebrew's bdw-gc; match that. See #25446.
			#flag -DLARGE_CONFIG=1
		}
		$if !no_system_libc ? {
			#flag -ldl
			#flag -lpthread
		}
	} $else $if freebsd {
		// Tested on FreeBSD 13.0-RELEASE-p3, with clang, gcc and tcc
		#flag -DGC_BUILTIN_ATOMIC=1
		#flag -DBUS_PAGE_FAULT=T_PAGEFLT
		#flag -DALL_INTERIOR_POINTERS=1
		$if !tinyc {
			#flag -DUSE_MMAP
			#flag -I @VEXEROOT/thirdparty/libgc/include
			#flag @VEXEROOT/thirdparty/libgc/gc.o
		}
		$if tinyc {
			// Prefer the bundled header: older FreeBSD libgc headers still use the
			// unsupported `"X"` asm constraint in `GC_reachable_here` under tcc.
			#flag -I @VEXEROOT/thirdparty/libgc/include
			#flag -I/usr/local/include
			#flag $first_existing("@VEXEROOT/thirdparty/tcc/lib/libgc.a", "/usr/local/lib/libgc-threaded.a", "/usr/lib/libgc-threaded.a")
			#flag -lgc-threaded
		}
		#flag -lpthread
	} $else $if openbsd {
		// Tested on OpenBSD 7.5, with clang, gcc and tcc
		#flag -DGC_BUILTIN_ATOMIC=1
		$if !tinyc {
			#flag -I @VEXEROOT/thirdparty/libgc/include
			#flag -DALL_INTERIOR_POINTERS=1
			#flag @VEXEROOT/thirdparty/libgc/gc.o
		}
		$if tinyc {
			// Prefer the bundled header: older OpenBSD libgc headers still use the
			// unsupported `"X"` asm constraint in `GC_reachable_here` under tcc.
			#flag -I @VEXEROOT/thirdparty/libgc/include
			#flag -L/usr/local/lib
			#flag -I/usr/local/include
			#flag $first_existing("/usr/local/lib/libgc.a", "/usr/lib/libgc.a")
			#flag -lgc
		}
		#flag -lpthread
	} $else $if windows {
		#flag -DGC_NOT_DLL=1
		#flag -DGC_WIN32_THREADS=1
		// TinyCC's `-municode` only selects the `wmain` entry point and, unlike
		// MinGW GCC, does not define `UNICODE`, so the collector built from
		// source would call the ANSI Win32 API. Define it explicitly to keep
		// `GetModuleFileName`, `CreateFile` and friends on their wide variants.
		#flag -DUNICODE=1
		#flag -D_UNICODE=1
		// For the libgc built from source: report like on other platforms, on
		// stderr, instead of in a modal message box and an `<exe>.gc.log` file.
		#flag -DNO_MSGBOX_ON_ERROR=1
		#flag -DCONSOLE_LOG=1
		#flag -luser32
		$if tinyc {
			// The collector itself is compiled from source, by the block above.
			#flag -I @VEXEROOT/thirdparty/libgc/include
		} $else $if msvc {
			// Build libatomic_ops
			#flag @VEXEROOT/thirdparty/libatomic_ops/atomic_ops.o
			#flag -I  @VEXEROOT/thirdparty/libatomic_ops

			#flag -I @VEXEROOT/thirdparty/libgc/include
			#flag -DALL_INTERIOR_POINTERS=1
			#flag @VEXEROOT/thirdparty/libgc/gc.o
		} $else {
			#flag -DGC_BUILTIN_ATOMIC=1
			#flag -I @VEXEROOT/thirdparty/libgc/include
			#flag -DALL_INTERIOR_POINTERS=1
			#flag @VEXEROOT/thirdparty/libgc/gc.o
		}
	} $else $if $pkgconfig('bdw-gc') {
		#flag -DGC_BUILTIN_ATOMIC=1
		#pkgconfig bdw-gc
	} $else {
		#flag -DGC_BUILTIN_ATOMIC=1
		#flag -lgc
	}
}

$if gcboehm_leak ? {
	#flag -DGC_DEBUG=1
}

#flag @VEXEROOT/vlib/builtin/gc_boehm_helpers.o
#flag -DV_GCBOEHM_NATIVE

// replacements for `malloc()/calloc()`, `realloc()` and `free()`
// for use with Boehm-GC
// Do not use them manually. They are automatically chosen when
// compiled with `-gc boehm` or `-gc boehm_leak`.
@[c: 'v_gc_malloc']
fn C.GC_MALLOC(n uint) voidptr

@[c: 'v_gc_malloc_atomic']
fn C.GC_MALLOC_ATOMIC(n uint) voidptr

@[c: 'v_gc_malloc_uncollectable']
@[markused]
fn C.GC_MALLOC_UNCOLLECTABLE(n uint) voidptr

@[c: 'v_gc_realloc']
fn C.GC_REALLOC(ptr voidptr, n uint) voidptr

@[c: 'v_gc_free']
@[markused]
fn C.GC_FREE(ptr voidptr)

$if !windows {
	// pthread_t is a C typedef; v.workers declares it the same way.
	@[typedef]
	struct C.pthread_t {}

	@[markused]
	fn C.v_gc_pthread_create(thread voidptr, attr voidptr, start_routine voidptr, arg voidptr) i32
	@[markused]
	fn C.v_gc_pthread_join(thread C.pthread_t, retval voidptr) i32
	@[markused]
	fn C.v_gc_pthread_detach(thread C.pthread_t) i32
	@[markused]
	fn C.v_gc_pthread_sigmask(how i32, const_set voidptr, oldset voidptr) i32
	@[markused]
	fn C.v_gc_pthread_cancel(thread C.pthread_t) i32
	@[markused]
	fn C.v_gc_pthread_exit(result voidptr)
	@[markused]
	fn C.v_gc_dlopen(const_path &char, mode i32) voidptr
}

fn C.GC_memalign(align uint, size uint) voidptr

// explicitly perform garbage collection now! Garbage collections
// are done automatically when needed, so this function is hardly needed
fn C.GC_gcollect()

// functions to temporarily suspend/resume garbage collection
fn C.GC_disable()

fn C.GC_enable()

// returns non-zero if GC is disabled
fn C.GC_is_disabled() i32

@[c_extern]
fn C.GC_set_no_dls(i32)

// protect memory block from being freed before this call
@[c: 'GC_noop1_ptr']
fn C.GC_reachable_here(voidptr)

// gc_is_enabled returns true, if the GC is enabled at runtime.
// See also gc_disable() and gc_enable().
pub fn gc_is_enabled() bool {
	return 0 == C.GC_is_disabled()
}

// gc_collect explicitly performs a single garbage collection run.
// Note, that garbage collections, are done automatically, when needed in most cases,
// so usually you should NOT need to call gc_collect() often.
// Note that gc_collect() is a NOP with `-gc none`.
pub fn gc_collect() {
	C.GC_gcollect()
}

// gc_set_percent sets the allowed growth of the heap as a percentage of the live
// heap, for the vgc collector (`-gc vgc`). See builtin_notd_gcboehm.c.v.
// Note that gc_set_percent() is a NOP with the Boehm collector.
pub fn gc_set_percent(percent int) {}

// gc_set_min_heap sets the minimum collection threshold in bytes, for the vgc
// collector (`-gc vgc`). See builtin_notd_gcboehm.c.v.
// Note that gc_set_min_heap() is a NOP with the Boehm collector.
pub fn gc_set_min_heap(min_heap u64) {}

// gc_enable explicitly enables the GC.
// Note, that garbage collections are done automatically, when needed in most cases,
// and also that by default the GC is on, so you do not need to enable it.
// See also gc_disable() and gc_collect().
// Note that gc_enable() is a NOP with `-gc none`.
pub fn gc_enable() {
	C.GC_enable()
}

// gc_disable explicitly disables the GC. Do not forget to enable it again by calling gc_enable(), when your program is otherwise idle, and can afford it.
// See also gc_enable() and gc_collect().
// Note that gc_disable() is a NOP with `-gc none`.
pub fn gc_disable() {
	C.GC_disable()
}

// gc_check_leaks is useful for leak detection (it does an explicit garbage collections, but only when a program is compiled with `-gc boehm_leak`).
pub fn gc_check_leaks() {
	$if gcboehm_leak ? {
		C.GC_gcollect()
	}
}

fn C.GC_get_heap_usage_safe(pheap_size &uint, pfree_bytes &uint, punmapped_bytes &uint, pbytes_since_gc &uint,
	ptotal_bytes &uint)
fn C.GC_get_memory_use() uint

// Heap statistics and growth, used by servers that tune the collector (viltrum).
// Declared here, next to the linked collector, so that they get prototypes also
// where the program uses system headers (always on Windows).
fn C.GC_get_heap_size() uint
fn C.GC_get_free_bytes() uint
fn C.GC_get_unmapped_bytes() uint
fn C.GC_get_gc_no() uint
fn C.GC_expand_hp(n uint) int

pub struct C.GC_stack_base {
	mem_base voidptr
	// reg_base voidptr
}

fn C.GC_get_stack_base(voidptr) i32
fn C.GC_register_my_thread(voidptr) i32
fn C.GC_unregister_my_thread() i32

// fn C.GC_get_my_stackbottom(voidptr) voidptr
fn C.GC_set_stackbottom(voidptr, voidptr)

// fn C.GC_push_all_stacks()

fn C.GC_add_roots(voidptr, voidptr)
fn C.GC_remove_roots(voidptr, voidptr)

// Defined in gc_boehm_helpers.o; keep their prototypes explicit for backends without its header.
@[c_extern]
fn C.v__gc_can_register_main_data_roots_linux() i32

@[c_extern]
fn C.v__gc_debugger_present_linux() i32

@[c_extern]
fn C.v__gc_register_main_data_roots_linux()

// fn C.GC_get_push_other_roots() fn()
// fn C.GC_set_push_other_roots(fn())

fn C.GC_get_sp_corrector() fn (voidptr, voidptr)
fn C.GC_set_sp_corrector(fn (voidptr, voidptr))

// FnGC_WarnCB is the type of the callback, that you have to define, if you want to redirect GC warnings and handle them.
// Note: GC warnings are silenced by default. Use gc_set_warn_proc/1 to set your own handler for them.
pub type FnGC_WarnCB = fn (const_msg &char, arg uint)

fn C.v_gc_get_warn_proc() voidptr
fn C.v_gc_set_warn_proc(cb FnGC_WarnCB)

// GC_REGISTER_DISPLACEMENT is `GC_debug_register_displacement` when `GC_DEBUG` is set
// (`-gc boehm_leak`), and `GC_register_displacement` otherwise.
@[c: 'v_gc_register_displacement']
fn C.GC_REGISTER_DISPLACEMENT(offset uint)

// FnGC_AbortCB is the type of Boehm's fatal error handler (`GC_abort_func`).
// `const_msg` is nil when Boehm calls it right before `exit(1)`.
type FnGC_AbortCB = fn (const_msg &char)

// The abort handler functions go through casting macros: V function types drop
// the `const` of Boehm's `const char *` parameter, which gcc rejects.
fn C.v_gc_get_abort_func() voidptr
fn C.v_gc_set_abort_func(cb FnGC_AbortCB)
fn C.v_gc_call_abort_func(cb voidptr, msg &char)

// Boehm's own abort handler, kept for the non-display part of its work.
__global gc_boehm_default_abort_func voidptr

// gc_get_warn_proc returns the current callback fn, that will be used for printing GC warnings.
pub fn gc_get_warn_proc() FnGC_WarnCB {
	return FnGC_WarnCB(C.v_gc_get_warn_proc())
}

// gc_set_warn_proc sets the callback fn, that will be used for printing GC warnings.
pub fn gc_set_warn_proc(cb FnGC_WarnCB) {
	C.v_gc_set_warn_proc(cb)
}

// used by builtin_init:
fn internal_gc_warn_proc_none(const_msg &char, arg uint) {}

// gc_report_fatal_errors_on_stderr replaces Boehm's abort handler. On Windows the
// default one shows a modal message box and waits for someone to dismiss it, so a
// console program or a test run hangs instead of failing.
fn gc_report_fatal_errors_on_stderr() {
	gc_boehm_default_abort_func = C.v_gc_get_abort_func()
	C.v_gc_set_abort_func(internal_gc_abort_to_stderr)
}

// internal_gc_abort_to_stderr prints a fatal Boehm error on stderr, as Boehm does
// on Linux and macOS. Windows reporting avoids allocating or locking CRT stdio.
fn internal_gc_abort_to_stderr(const_msg &char) {
	// Print before chaining: with GC_LOOP_ON_ABORT set the default handler never
	// returns. Boehm's own handler also prints first and loops last.
	if const_msg != unsafe { nil } {
		$if windows {
			// The heap may be corrupted, and stopped threads may hold heap or stdio locks.
			newline := '\n'
			write_buf_to_std_handle_kernel32(2, &u8(const_msg), vstrlen_char(const_msg))
			write_buf_to_std_handle_kernel32(2, newline.str, newline.len)
		} $else {
			C.fprintf(C.stderr, c'%s\n', const_msg)
			C.fflush(C.stderr)
		}
	}
	// With a nil message the default handler only disables the at-exit leak
	// collection (and honours GC_LOOP_ON_ABORT); it shows no message box.
	C.v_gc_call_abort_func(gc_boehm_default_abort_func, unsafe { nil })
	$if windows {
		if const_msg == unsafe { nil } || C.IsDebuggerPresent() {
			// Let Boehm finish its exit path or stop in the attached debugger.
			return
		}
		$if tinyc {
			print_backtrace()
		}
		// Skip at-exit handlers after a fatal collector error.
		C._exit(1)
	}
}

@[markused]
fn gc_prepare_for_debugger_init() bool {
	$if linux {
		if C.v__gc_debugger_present_linux() != 0
			&& C.v__gc_can_register_main_data_roots_linux() != 0 {
			C.GC_set_no_dls(1)
			return true
		}
	}
	return false
}

@[markused]
fn gc_restore_roots_after_debugger_init(use_manual_roots bool) {
	if !use_manual_roots {
		return
	}
	$if linux {
		C.v__gc_register_main_data_roots_linux()
		C.GC_set_no_dls(0)
	}
}

$if gc_proportional_growth ? {
	fn C.v_gc_expansion_count() u64

	// v_gc_expansion_count_report returns how many proportional heap
	// expansions the Boehm helper has performed. Only present with
	// `-d gc_proportional_growth`; used by the regression test.
	fn v_gc_expansion_count_report() u64 {
		return C.v_gc_expansion_count()
	}
}
