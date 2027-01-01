module c

// StartupTemplate is one process entry point that the C backend generates for
// freestanding executables. `_start` is the real ELF entry: it hands the
// initial stack to the V bare runtime and then calls the generated `main`.
struct StartupTemplate {
	os     string
	arch   string
	guard  string
	c_text string
}

// startup_templates lists the targets whose freestanding entry point the C
// backend owns. A target keeps its builtin startup until its row is added here
// and the corresponding asm block is removed from vlib/builtin.
fn startup_templates() []StartupTemplate {
	return [
		StartupTemplate{
			os:     'linux'
			arch:   'amd64'
			guard:  'defined(__linux__) && defined(__x86_64__)'
			c_text: startup_linux_amd64()
		},
		StartupTemplate{
			os:     'linux'
			arch:   'arm64'
			guard:  'defined(__linux__) && defined(__aarch64__)'
			c_text: startup_linux_arm64()
		},
		StartupTemplate{
			os:     'linux'
			arch:   'x86'
			guard:  'defined(__linux__) && defined(__i386__)'
			c_text: startup_linux_i386()
		},
		StartupTemplate{
			os:     'freebsd'
			arch:   'amd64'
			guard:  'defined(__FreeBSD__) && defined(__x86_64__)'
			c_text: startup_freebsd_amd64()
		},
		StartupTemplate{
			os:     'freebsd'
			arch:   'arm64'
			guard:  'defined(__FreeBSD__) && defined(__aarch64__)'
			c_text: startup_freebsd_arm64()
		},
		StartupTemplate{
			os:     'netbsd'
			arch:   'amd64'
			guard:  'defined(__NetBSD__) && defined(__x86_64__)'
			c_text: startup_netbsd_amd64()
		},
		StartupTemplate{
			os:     'netbsd'
			arch:   'arm64'
			guard:  'defined(__NetBSD__) && defined(__aarch64__)'
			c_text: startup_netbsd_arm64()
		},
		StartupTemplate{
			os:     'dragonfly'
			arch:   'amd64'
			guard:  'defined(__DragonFly__) && defined(__x86_64__)'
			c_text: startup_dragonfly_amd64()
		},
		StartupTemplate{
			os:     'solaris'
			arch:   'amd64'
			guard:  'defined(__sun) && defined(__x86_64__)'
			c_text: startup_solaris_amd64()
		},
		StartupTemplate{
			os:     'macos'
			arch:   'amd64'
			guard:  'defined(__APPLE__) && defined(__x86_64__)'
			c_text: startup_macos_amd64()
		},
		StartupTemplate{
			os:     'windows'
			arch:   'amd64'
			guard:  'defined(_WIN32) && defined(__x86_64__)'
			c_text: startup_windows_entry()
		},
		StartupTemplate{
			os:     'windows'
			arch:   'arm64'
			guard:  'defined(_WIN32) && defined(__aarch64__)'
			c_text: startup_windows_entry()
		},
		StartupTemplate{
			os:     'windows'
			arch:   'x86'
			guard:  'defined(_WIN32) && defined(__i386__)'
			c_text: startup_windows_entry()
		},
	]
}

// startup_linux_amd64 returns the ELF entry for Linux amd64. It mirrors what
// vlib/builtin/linux_bare emitted as V inline asm. The initial stack holds argc
// and argv, and rdx carries the loader finalizer. The exit code is main's result.
fn startup_linux_amd64() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"xor %rbp, %rbp\n\t"
	"mov %rsp, %r12\n\t"
	"mov %rdx, %r13\n\t"
	"mov %rsp, %rdi\n\t"
	"call v_bare_tls_init\n\t"
	"mov (%r12), %rdi\n\t"
	"lea 8(%r12), %rsi\n\t"
	"mov %r13, %rdx\n\t"
	"call v_bare_run_initializers\n\t"
	"mov (%r12), %rdi\n\t"
	"lea 8(%r12), %rsi\n\t"
	"call main\n\t"
	"mov %rax, %r12\n\t"
	"call v_bare_run_finalizers\n\t"
	"mov %r12, %rdi\n\t"
	"mov $231, %rax\n\t"
	"syscall\n\t"
	".popsection\n\t"
);'
}

// startup_linux_arm64 returns the ELF entry for Linux arm64, mirroring the
// builtin arm64 asm. The initial stack holds argc and argv, and x0 carries
// the loader finalizer.
fn startup_linux_arm64() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"mov x29, #0\n\t"
	"mov x30, #0\n\t"
	"mov x19, sp\n\t"
	"mov x20, x0\n\t"
	"mov x0, sp\n\t"
	"bl v_bare_tls_init\n\t"
	"ldr x0, [x19]\n\t"
	"add x1, x19, #8\n\t"
	"mov x2, x20\n\t"
	"bl v_bare_run_initializers\n\t"
	"ldr x0, [x19]\n\t"
	"add x1, x19, #8\n\t"
	"bl main\n\t"
	"mov x19, x0\n\t"
	"bl v_bare_run_finalizers\n\t"
	"mov x0, x19\n\t"
	"mov x8, #94\n\t"
	"svc #0\n\t"
	".popsection\n\t"
);'
}

// startup_linux_i386 returns the 32-bit ELF entry for Linux i386: the initial
// stack pointer goes to the TLS setup, then argc (at the stack pointer) and
// argv (just above it) are passed to main with the cdecl convention.
fn startup_linux_i386() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"xor %ebp, %ebp\n\t"
	"mov %esp, %esi\n\t"
	"and $-16, %esp\n\t"
	"sub $16, %esp\n\t"
	"mov %esi, (%esp)\n\t"
	"call v_bare_tls_init\n\t"
	"mov (%esi), %eax\n\t"
	"lea 4(%esi), %edx\n\t"
	"and $-16, %esp\n\t"
	"sub $8, %esp\n\t"
	"push %edx\n\t"
	"push %eax\n\t"
	"call main\n\t"
	"mov %eax, %ebx\n\t"
	"mov $1, %eax\n\t"
	"int $0x80\n\t"
	".popsection\n\t"
);'
}

// startup_freebsd_amd64 returns the ELF entry for FreeBSD amd64. exec_setregs
// passes the address of argc in rdi, and the stack is realigned before main.
fn startup_freebsd_amd64() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"xor %rbp, %rbp\n\t"
	"mov %rdi, %rsi\n\t"
	"mov (%rsi), %rdi\n\t"
	"add $8, %rsi\n\t"
	"and $-16, %rsp\n\t"
	"call main\n\t"
	"mov %rax, %rdi\n\t"
	"mov $1, %rax\n\t"
	"syscall\n\t"
	".popsection\n\t"
);'
}

// startup_freebsd_arm64 returns the ELF entry for FreeBSD arm64, where x0
// carries the address of argc.
fn startup_freebsd_arm64() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"mov x29, #0\n\t"
	"mov x30, #0\n\t"
	"mov x9, x0\n\t"
	"ldr x0, [x9]\n\t"
	"add x1, x9, #8\n\t"
	"bl main\n\t"
	"mov x8, #1\n\t"
	"svc #0\n\t"
	".popsection\n\t"
);'
}

// startup_netbsd_amd64 returns the ELF entry for NetBSD amd64: argc is at the
// initial stack pointer and the exit syscall is 1.
fn startup_netbsd_amd64() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"xor %rbp, %rbp\n\t"
	"mov (%rsp), %rdi\n\t"
	"lea 8(%rsp), %rsi\n\t"
	"and $-16, %rsp\n\t"
	"call main\n\t"
	"mov %rax, %rdi\n\t"
	"mov $1, %rax\n\t"
	"syscall\n\t"
	".popsection\n\t"
);'
}

// startup_netbsd_arm64 returns the ELF entry for NetBSD arm64, whose exit
// syscall number goes in x17.
fn startup_netbsd_arm64() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"mov x29, #0\n\t"
	"mov x30, #0\n\t"
	"ldr x0, [sp]\n\t"
	"add x1, sp, #8\n\t"
	"bl main\n\t"
	"mov x17, #1\n\t"
	"svc #0\n\t"
	".popsection\n\t"
);'
}

// startup_dragonfly_amd64 returns the ELF entry for DragonFly amd64, which
// passes argc in rdi like FreeBSD.
fn startup_dragonfly_amd64() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"xor %rbp, %rbp\n\t"
	"mov %rdi, %rsi\n\t"
	"mov (%rsi), %rdi\n\t"
	"add $8, %rsi\n\t"
	"and $-16, %rsp\n\t"
	"call main\n\t"
	"mov %rax, %rdi\n\t"
	"mov $1, %rax\n\t"
	"syscall\n\t"
	".popsection\n\t"
);'
}

// startup_solaris_amd64 returns the ELF entry for Solaris amd64: argc is at
// the initial stack pointer and the exit syscall is 1.
fn startup_solaris_amd64() string {
	return r'__asm__ (
	".pushsection .text\n\t"
	".globl _start\n\t"
	"_start:\n\t"
	"xor %rbp, %rbp\n\t"
	"mov (%rsp), %rdi\n\t"
	"lea 8(%rsp), %rsi\n\t"
	"and $-16, %rsp\n\t"
	"call main\n\t"
	"mov %rax, %rdi\n\t"
	"mov $1, %rax\n\t"
	"syscall\n\t"
	".popsection\n\t"
);'
}

// startup_macos_amd64 returns the Mach-O entry for macOS amd64. It also defines
// the TLV bootstrap thunk, which preserves every register except RAX.
fn startup_macos_amd64() string {
	return r'__asm__ (
	".section __TEXT,__text,regular,pure_instructions\n"
	".globl _start\n"
	".p2align 4\n"
	"_start:\n"
	"xorq %rbp, %rbp\n"
	"movq %rsp, %rdi\n"
	"andq $-16, %rsp\n"
	"callq _v_macos_bare_prepare_start\n"
	"movq %rax, %rcx\n"
	"movl _NXArgc(%rip), %edi\n"
	"movq _NXArgv(%rip), %rsi\n"
	"movq _environ(%rip), %rdx\n"
	"callq _main\n"
	"movl %eax, %edi\n"
	"callq _v_macos_bare_exit\n"
	"ud2\n"
	".globl __tlv_bootstrap\n"
	".private_extern __tlv_bootstrap\n"
	".p2align 4\n"
	"__tlv_bootstrap:\n"
	"movq %gs:0, %rax\n"
	"addq 16(%rdi), %rax\n"
	"retq\n"
	".subsections_via_symbols\n"
);'
}

// startup_windows_entry returns the PE entry for Windows bare programs. The
// loader enters it without CRT startup, so it derives the wide argv from the
// process parameters itself, runs the generated wmain and terminates the
// process with wmain's result. wmain is declared without a prototype because
// cgen may give it a void or an (argc, argv) parameter list.
fn startup_windows_entry() string {
	return r'#ifdef _WIN32
__declspec(dllimport) void __stdcall ExitProcess(unsigned int);
int wmain();
void v_windows_entry(void) {
	int v_argc = 0;
	void** v_argv = 0;
	v_bare_windows_args(&v_argc, &v_argv);
	ExitProcess((unsigned int)wmain(v_argc, v_argv));
}
#endif
'
}

// startup_target_matches follows the bare runtime selected by the driver.
fn startup_target_matches(t StartupTemplate, target_os string, target_arch string) bool {
	runtime_os := match target_os {
		'darwin' { 'macos' }
		'android', 'termux', 'vinix' { 'linux' }
		else { target_os }
	}
	return t.os == runtime_os && t.arch == target_arch
}

// needs_generated_startup reports whether the C backend emits the process
// entry point itself. It mirrors the builtin guard
// `$if freestanding && !v_bare_no_startup ?`, and requires an executable
// output whose target has a row in startup_templates(). A custom bare
// implementation owns its entry point, so none is generated beside it.
fn (g &FlatGen) needs_generated_startup() bool {
	if 'freestanding' !in g.compile_defines || 'v_bare_no_startup' in g.compile_defines
		|| 'v_bare_custom_startup' in g.compile_defines {
		return false
	}
	// The standalone vlibc shim supplies _start but calls the application's main.
	if g.is_shared || g.object_file_mode || (g.suppress_main && 'vlibc_shim_object' !in g.compile_defines) {
		return false
	}
	if g.output_cross_c {
		// Portable C carries every target's row under its own guard.
		return startup_templates().len > 0
	}
	for t in startup_templates() {
		if startup_target_matches(t, g.target.os, g.target.arch) {
			return true
		}
	}
	return false
}

// gen_startup_entry writes the process entry point after the function bodies.
// Portable C output keeps every row under its target guard, so the C compiler
// on the final target selects exactly one `_start`.
fn (mut g FlatGen) gen_startup_entry() {
	if !g.needs_generated_startup() {
		return
	}
	g.writeln('')
	g.writeln('// process entry point, generated by the V compiler')
	for t in startup_templates() {
		if g.output_cross_c {
			g.writeln('#if ${t.guard}')
			g.writeln(t.c_text)
			g.writeln('#endif')
		} else if startup_target_matches(t, g.target.os, g.target.arch) {
			g.writeln(t.c_text)
		}
	}
}
