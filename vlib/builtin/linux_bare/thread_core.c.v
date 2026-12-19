module builtin

// Shared by hosted vlibc and freestanding builds. Only the latter owns ELF TLS.
$if amd64 || arm64 || i386 {
	// bare_cas_u32 compares and exchanges a word with acquire/release ordering.
	@[inline]
	fn bare_cas_u32(ptr &u32, old u32, new u32) bool {
		mut swapped := u8(0)
		$if arm64 {
			// Named operands use X registers; copy word values into explicit W aliases.
			old_word := u64(old)
			new_word := u64(new)
			asm volatile arm64 {
				mov x6, old_word
				mov x7, new_word
				1:
				ldaxr w4, [ptr]
				cmp w4, w6
				b.ne '2f'
				stlxr w5, w7, [ptr]
				cbnz w5, '1b'
				mov swapped, #1
				b '3f'
				2:
				clrex
				mov swapped, #0
				3:
				; =r (swapped)
				; r (ptr)
				  r (old_word)
				  r (new_word)
				; x4
				  x5
				  x6
				  x7
				  cc
				  memory
			}
		} $else $if i386 {
			asm volatile i386 {
				mov eax, old
				lock cmpxchg [ptr], new
				sete swapped
				; =r (swapped)
				; r (old)
				  r (ptr)
				  r (new)
				; eax
				  cc
				  memory
			}
		} $else {
			asm volatile amd64 {
				mov eax, old
				lock cmpxchg [ptr], new
				sete swapped
				; =r (swapped)
				; r (old)
				  r (ptr)
				  r (new)
				; eax
				  cc
				  memory
			}
		}
		return swapped != 0
	}

	// bare_load_u32 loads a word with acquire ordering.
	@[inline]
	fn bare_load_u32(ptr &u32) u32 {
		mut value := u32(0)
		$if arm64 {
			mut loaded_word := u64(0)
			asm volatile arm64 {
				ldar w4, [ptr]
				mov loaded_word, x4
				; =r (loaded_word)
				; r (ptr)
				; x4
				  memory
			}
			value = u32(loaded_word)
		} $else $if i386 {
			// x86 loads are acquire operations; the memory clobber keeps the
			// compiler from moving them across this point.
			asm volatile i386 {
				mov value, [ptr]
				; =r (value)
				; r (ptr)
				; memory
			}
		} $else {
			asm volatile amd64 {
				mov value, [ptr]
				; =r (value)
				; r (ptr)
				; memory
			}
		}
		return value
	}

	// bare_store_u32 stores a word with release ordering.
	@[inline]
	fn bare_store_u32(ptr &u32, val u32) {
		$if arm64 {
			stored_word := u64(val)
			asm volatile arm64 {
				mov x4, stored_word
				stlr w4, [ptr]
				; ; r (ptr)
				    r (stored_word)
				; x4
				  memory
			}
		} $else $if i386 {
			// x86 stores are release operations; the memory clobber keeps the
			// compiler from moving them across this point.
			asm volatile i386 {
				mov [ptr], val
				; ; r (ptr)
				    r (val)
				; memory
			}
		} $else {
			asm volatile amd64 {
				mov [ptr], val
				; ; r (ptr)
				    r (val)
				; memory
			}
		}
	}
}

$if amd64 || arm64 || i386 {
	// VlibcThreadFn is the entry point of a freestanding thread.
	pub type VlibcThreadFn = fn (u64)

	// VlibcThread owns a native pthread or a raw thread's stack and TLS until join.
	pub struct VlibcThread {
	pub:
		fn_ptr           VlibcThreadFn
		arg              u64
		stack            voidptr
		stack_size       u64
		done             u32
		tid              i64
		tid_addr         &u32 = unsafe { nil }
		tls_mapping      voidptr
		tls_mapping_size u64
		host_handle      uint
	}

	// The child never returns through the parent's frame. Its entry function and
	// argument live at its own stack top, and the kernel clears tid_addr on exit.
	fn bare_clone_raw(newsp voidptr, tid_addr &u32, tls_pointer voidptr) i64 {
		mut result := i64(0)
		flags := if tls_pointer == unsafe { nil } { u64(0x00350f00) } else { u64(0x003d0f00) }
		$if arm64 {
			asm volatile arm64 {
				mov x1, newsp
				mov x2, tid_addr
				mov x4, tid_addr
				mov x3, tls_pointer
				mov x0, flags
				mov x8, #220
				svc #0
				cbnz x0, '1f'
				ldr x0, [sp]
				ldr x9, [sp, #8]
				blr x9
				mov x0, #0
				mov x8, #93
				svc #0
				1:
				mov result, x0
				; =r (result)
				; r (newsp)
				  r (tid_addr)
				  r (tls_pointer)
				  r (flags)
				; x0
				  x1
				  x2
				  x3
				  x4
				  x8
				  x9
				  x30
				  cc
				  memory
			}
		} $else $if i386 {
			// i386 clone (120) takes flags, stack, parent_tid, tls, child_tid in
			// ebx, ecx, edx, esi, edi. With CLONE_SETTLS the tls argument is a
			// user_desc pointer, not a thread pointer. Every register is an
			// operand, so no register is both an input and a clobber.
			flags32 := u32(flags)
			newsp32 := uint(newsp)
			tid32 := uint(tid_addr)
			tid32b := tid32
			tls32 := uint(tls_pointer)
			mut result32 := u32(0)
			asm volatile i386 {
				mov eax, 120
				int 0x80
				test eax, eax
				jnz '1f'
				mov eax, [esp + 8]
				mov ebx, [esp]
				mov ecx, [esp + 4]
				sub esp, 16
				mov [esp], ebx
				mov [esp + 4], ecx
				call eax
				mov eax, 1
				xor ebx, ebx
				int 0x80
				1:
				; =a (result32)
				; b (flags32)
				  c (newsp32)
				  d (tid32)
				  S (tls32)
				  D (tid32b)
				; cc
				  memory
			}
			result = i64(i32(result32))
		} $else {
			asm volatile amd64 {
				mov rsi, newsp
				mov rdx, tid_addr
				mov r10, tid_addr
				mov r8, tls_pointer
				mov rdi, flags
				mov rax, 56
				syscall
				test rax, rax
				jnz '1f'
				mov rax, [rsp + 8]
				mov rdi, [rsp]
				call rax
				mov rax, 60
				xor rdi, rdi
				syscall
				1:
				; =a (result)
				; r (newsp)
				  r (tid_addr)
				  r (tls_pointer)
				  r (flags)
				; rdi
				  rsi
				  rdx
				  r10
				  r8
				  rcx
				  r11
				  cc
				  memory
			}
		}
		return result
	}

	// Startup preserves AT_PAGESZ before running native constructors. An embedded
	// runtime can ask the host libc for its page size instead.
	fn bare_thread_page_size() u64 {
		$if i386 {
			// The i386 startup keeps no auxv copy; Linux i386 mappings are 4 KiB.
			return u64(4096)
		} $else $if linux && freestanding && !native && !v_bare_no_startup ?&& !v_bare_libc ? {
			return u64(bare_native_getauxval(6))
		} $else {
			return u64(C.sysconf(C._SC_PAGESIZE))
		}
	}

	// The clone trampoline reads the argument and entry words from the initial
	// stack pointer. `argument` stays first so the u64 occupies offsets 0..8 on
	// every architecture; `entry` (an address-sized pointer) follows at 8.
	// The kernel TID cell and mapping metadata stay above the child's active stack.
	struct BareThreadStackHeader {
		argument   u64
		entry      uint
		guard_size u64
		tid        u32
	}

	// The header lives in the stack mapping. Pass the handle by value so the
	// temporary handle used during thread creation can stay on the stack.
	fn (t VlibcThread) bare_stack_header() &BareThreadStackHeader {
		return unsafe { &BareThreadStackHeader(u64(t.stack) + t.stack_size - sizeof(BareThreadStackHeader)) }
	}

	fn (t &VlibcThread) bare_stack_mapping() (voidptr, u64) {
		guard := t.bare_stack_header().guard_size
		return voidptr(u64(t.stack) - guard), t.stack_size + guard
	}

	// Rounding this positive request reserves exactly one native page.
	const bare_thread_default_guard = 1

	// The guard is below the downward-growing stack. The kernel TID cell and
	// clone entry arguments belong to the writable portion of the mapping.
	fn bare_thread_mapping_spawn(fn_ptr VlibcThreadFn, arg u64, requested_stack u64, requested_guard u64) (VlibcThread, Errno) {
		mut t := VlibcThread{ fn_ptr: fn_ptr, arg: arg }
		page := bare_thread_page_size()
		if page == 0 || (page & (page - 1)) != 0 { return t, .einval }
		mask := page - 1
		if requested_stack < 16384 || requested_stack > u64(max_int) - mask
			|| requested_guard > ~u64(0) - mask {
			return t, .einval
		}
		t.stack_size = (requested_stack + mask) & ~mask
		guard_size := (requested_guard + mask) & ~mask
		if guard_size > ~u64(0) - t.stack_size { return t, .einval }
		total := guard_size + t.stack_size
		mem, e := sys_mmap(unsafe { nil }, total, unsafe { MemProt(3) }, unsafe { MapFlags(0x22) }, -1, 0)
		if e != .enoerror { return t, e }
		if guard_size != 0 {
			result := i64(sys_call3(sys_nr_mprotect, u64(mem), guard_size, u64(MemProt.prot_none)))
			if result < 0 {
				sys_munmap(mem, total)
				return t, unsafe { Errno(-result) }
			}
		}
		t.stack = voidptr(u64(mem) + guard_size)
		header := t.bare_stack_header()
		// The new mapping is private and writable until clone publishes it.
		unsafe { *header = BareThreadStackHeader{ entry: uint(fn_ptr), argument: arg, guard_size: guard_size } }
		t.tid_addr = &header.tid
		mut tls_pointer := voidptr(unsafe { nil })
		$if freestanding && !native && !v_bare_libc ? {
			tls, tls_error := bare_tls_allocate()
			if tls_error != .enoerror {
				sys_munmap(mem, total)
				t.stack = unsafe { nil }
				t.tid_addr = unsafe { nil }
				return t, unsafe { Errno(tls_error) }
			}
			t.tls_mapping = tls.mapping
			t.tls_mapping_size = u64(tls.mapping_size)
			tls_pointer = tls.pointer
			$if i386 {
				tls_pointer = tls.desc
			}
		}
		t.tid = bare_clone_raw(header, t.tid_addr, tls_pointer)
		if t.tid < 0 {
			sys_munmap(mem, total)
			if t.tls_mapping != unsafe { nil } {
				sys_munmap(t.tls_mapping, t.tls_mapping_size)
				t.tls_mapping = unsafe { nil }
				t.tls_mapping_size = 0
			}
			t.stack = unsafe { nil }
			t.tid_addr = unsafe { nil }
			return t, unsafe { Errno(-t.tid) }
		}
		return t, Errno.enoerror
	}

	// bare_thread_mapping_join waits for kernel-confirmed exit before releasing stack and TLS storage.
	fn bare_thread_mapping_join(mut t VlibcThread) Errno {
		if t.stack == unsafe { nil } {
			return .enoerror
		}
		for {
			tid := bare_load_u32(t.tid_addr)
			if tid == 0 {
				break
			}
			// CLONE_CHILD_CLEARTID wakes shared FUTEX_WAIT, not FUTEX_WAIT_PRIVATE.
			bf_futex_raw(t.tid_addr, 0, tid, unsafe { nil }, unsafe { nil }, 0)
		}
		base, total := t.bare_stack_mapping()
		sys_munmap(base, total)
		if t.tls_mapping != unsafe { nil } {
			sys_munmap(t.tls_mapping, t.tls_mapping_size)
			t.tls_mapping = unsafe { nil }
			t.tls_mapping_size = 0
		}
		t.stack = unsafe { nil }
		t.tid_addr = unsafe { nil }
		t.done = 1
		return .enoerror
	}
}
