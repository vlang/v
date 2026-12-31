module builtin

// Windows bare process startup. The PE loader enters v_windows_entry (emitted
// by the C backend, see vlib/v/gen/c/startup.v) without any CRT startup. This
// file reads the process parameters from the PEB, splits the wide command line
// into a wide argv for the generated wmain, and exposes the environment block.

$if freestanding && windows {
	// TEB -> PEB, the first pointer of the process environment block. The
	// offsets are the documented x64/arm64 layout (gs:0x60, [x18 + 0x60] on arm64) and
	// the x86 layout (fs:0x30).
	@[_naked; no_profile; no_trace]
	fn v_bare_windows_peb() voidptr {
		$if amd64 {
			asm amd64 raw {
				"movq %gs:0x60, %rax\n"
				"retq\n"
			}
		} $else $if arm64 {
			asm arm64 raw {
				"ldr x0, [x18, #0x60]\n"
				"ret\n"
			}
		} $else {
			asm i386 raw {
				"movl %fs:0x30, %eax\n"
				"retl\n"
			}
		}
	}

	// v_bare_windows_process_parameters returns RTL_USER_PROCESS_PARAMETERS.
	fn v_bare_windows_process_parameters() voidptr {
		peb := v_bare_windows_peb()
		if peb == unsafe { nil } {
			return unsafe { nil }
		}
		$if amd64 || arm64 {
			return unsafe { *&voidptr(peb + 0x20) }
		} $else {
			return unsafe { *&voidptr(peb + 0x10) }
		}
	}

	// v_bare_windows_command_line returns the inline UNICODE_STRING CommandLine
	// buffer: UTF-16, NUL terminated, owned by the process parameters.
	fn v_bare_windows_command_line() &u16 {
		params := v_bare_windows_process_parameters()
		if params == unsafe { nil } {
			return unsafe { nil }
		}
		$if amd64 || arm64 {
			return unsafe { &u16(*&voidptr(params + 0x78)) }
		} $else {
			return unsafe { &u16(*&voidptr(params + 0x44)) }
		}
	}

	// v_bare_windows_environment_block returns the UTF-16 environment block
	// (KEY=VALUE entries, terminated by an empty entry), owned by the process.
	fn v_bare_windows_environment_block() &u16 {
		params := v_bare_windows_process_parameters()
		if params == unsafe { nil } {
			return unsafe { nil }
		}
		$if amd64 || arm64 {
			return unsafe { &u16(*&voidptr(params + 0x80)) }
		} $else {
			return unsafe { &u16(*&voidptr(params + 0x48)) }
		}
	}

	const v_bare_space = u16(0x20)
	const v_bare_tab = u16(0x09)
	const v_bare_quote = u16(0x22)
	const v_bare_backslash = u16(0x5c)

	fn v_bare_is_blank(c u16) bool {
		return c == v_bare_space || c == v_bare_tab
	}

	// v_bare_windows_args fills argc/argv from the PEB command line, following
	// the CommandLineToArgvW rules: argv[0] is delimited by blanks or quotes
	// without backslash escapes, later arguments honour quoted runs and the
	// backslash-before-quote rule. The wide strings are copied into one
	// allocation that lives for the process lifetime, like the CRT's argv.
	@[markused]
	fn v_bare_windows_args(argc &i32, argv &voidptr) {
		cmd := v_bare_windows_command_line()
		if cmd == unsafe { nil } {
			unsafe {
				*argc = 0
				*argv = voidptr(0)
			}
			return
		}
		mut cmd_len := 0
		for unsafe { cmd[cmd_len] } != u16(0) {
			cmd_len++
		}
		// Each argument needs at least two command-line units, so this bound
		// leaves room for every pointer plus the terminating null slot.
		slots := cmd_len / 2 + 2
		arg_ptrs := unsafe { &&u16(__malloc(uint(slots) * uint(sizeof(voidptr)))) }
		arg_chars := unsafe { &u16(__malloc(uint(cmd_len + 2) * uint(sizeof(u16)))) }
		if arg_ptrs == unsafe { nil } || arg_chars == unsafe { nil } {
			unsafe {
				*argc = 0
				*argv = voidptr(0)
			}
			return
		}
		mut n := 0
		mut out := 0
		mut i := 0
		unsafe {
			// argv[0]: a quoted name or the run up to the first blank.
			for v_bare_is_blank(cmd[i]) {
				i++
			}
			arg_ptrs[n] = arg_chars + out
			if cmd[i] == v_bare_quote {
				i++
				for cmd[i] != u16(0) && cmd[i] != v_bare_quote {
					arg_chars[out] = cmd[i]
					out++
					i++
				}
				if cmd[i] == v_bare_quote {
					i++
				}
			} else {
				for cmd[i] != u16(0) && !v_bare_is_blank(cmd[i]) {
					arg_chars[out] = cmd[i]
					out++
					i++
				}
			}
			arg_chars[out] = u16(0)
			out++
			n++
			for {
				for v_bare_is_blank(cmd[i]) {
					i++
				}
				if cmd[i] == u16(0) {
					break
				}
				arg_ptrs[n] = arg_chars + out
				mut quoted := false
				for {
					mut backslashes := 0
					for cmd[i] == v_bare_backslash {
						backslashes++
						i++
					}
					if cmd[i] == v_bare_quote {
						for _ in 0 .. backslashes / 2 {
							arg_chars[out] = v_bare_backslash
							out++
						}
						if backslashes % 2 != 0 {
							arg_chars[out] = v_bare_quote
							out++
							i++
						} else {
							quoted = !quoted
							i++
						}
					} else {
						for _ in 0 .. backslashes {
							arg_chars[out] = v_bare_backslash
							out++
						}
						if cmd[i] == u16(0) {
							break
						}
						if !quoted && v_bare_is_blank(cmd[i]) {
							break
						}
						arg_chars[out] = cmd[i]
						out++
						i++
					}
				}
				arg_chars[out] = u16(0)
				out++
				n++
			}
			arg_ptrs[n] = nil
			*argc = i32(n)
			*argv = voidptr(arg_ptrs)
		}
	}
}
