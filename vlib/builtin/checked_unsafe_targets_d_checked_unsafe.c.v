@[has_globals]
module builtin

// Indirect-call target table for checked-unsafe builds.
//
// The native SSA builder registers the address of every emitted V function and
// the range of the program's V globals at the start of main, then seals the
// table. Sealing enables the checks. An indirect call must land in an
// executable segment of a loaded module, in a closure thunk page, or on an
// exact registered V function; it must not land in a V function body, a V
// global, or a V allocation.
//
// `dladdr` identifies the module containing a target; its ELF/Mach-O program
// headers say whether that address is executable. Closure thunks live in
// anonymous executable pages, which the closure allocator registers here.
// The static page table needs no allocation during startup. Registration
// fails before a thunk is published if the table has no space left.

const cu_call_targets_max = 1 << 16
const cu_closure_pages_max = 1 << 10
// No supported system maps code this low, so these are integers, not addresses.
const cu_call_target_min_addr = u64(1 << 16)

// The states of the target table.
const cu_call_targets_open = 0
const cu_call_targets_sealed = 1
const cu_call_targets_overflow = 2

// Declared without initializers on purpose: V initializes globals in _vinit,
// and _vinit runs after main has registered the targets. C zero-initializes
// the table before any code.
__global (
	cu_call_targets       [cu_call_targets_max]u64
	cu_call_targets_len   u32
	cu_call_targets_state u8
	cu_call_data_lower    u64
	cu_call_data_upper    u64
	cu_closure_page_lo    [cu_closure_pages_max]u64
	cu_closure_page_hi    [cu_closure_pages_max]u64
	cu_closure_pages_len  u32
)

// cu_call_target_register adds `target` to the table. Called once per V
// function from main, before any indirect call runs.
@[markused]
pub fn cu_call_target_register(target voidptr) {
	if cu_call_targets_state != cu_call_targets_open {
		return
	}
	if cu_call_targets_len >= cu_call_targets_max {
		cu_call_targets_state = cu_call_targets_overflow
		return
	}
	cu_call_targets[int(cu_call_targets_len)] = u64(target)
	cu_call_targets_len++
}

fn cu_call_targets_sift_down(root int, end int) {
	mut r := root
	for {
		mut child := 2 * r + 1
		if child > end {
			break
		}
		if child + 1 <= end && cu_call_targets[child] < cu_call_targets[child + 1] {
			child++
		}
		if cu_call_targets[r] >= cu_call_targets[child] {
			break
		}
		tmp := cu_call_targets[r]
		cu_call_targets[r] = cu_call_targets[child]
		cu_call_targets[child] = tmp
		r = child
	}
}

// cu_call_targets_sort sorts the registered targets in place, so the binary
// search sees them in order.
fn cu_call_targets_sort() {
	n := int(cu_call_targets_len)
	mut start := n / 2 - 1
	for start >= 0 {
		cu_call_targets_sift_down(start, n - 1)
		start--
	}
	mut end := n - 1
	for end > 0 {
		tmp := cu_call_targets[0]
		cu_call_targets[0] = cu_call_targets[end]
		cu_call_targets[end] = tmp
		end--
		cu_call_targets_sift_down(0, end)
	}
}

// cu_call_target_register_page allows indirect calls into the executable page
// [start, start + size), where the closure allocator writes its thunks. It is
// called before any thunk in the page is handed out, and pages are append-only.
@[markused]
pub fn cu_call_target_register_page(start voidptr, size int) {
	if size <= 0 {
		return
	}
	// Other threads may already be calling closures on older pages.
	cu_lock()
	idx := cu_closure_pages_len
	if idx >= cu_closure_pages_max {
		cu_unlock()
		cu_panic('closure page registry is full')
	}
	lo := u64(start)
	cu_closure_page_lo[int(idx)] = lo
	cu_closure_page_hi[int(idx)] = lo + u64(size)
	cu_closure_pages_len = idx + 1
	cu_unlock()
}

// cu_call_targets_set_data records the range of the program's V globals, from
// `first` to the end of `last`, which is `last_size` bytes long. The native
// backends emit them contiguously, so nothing callable lies in between.
@[markused]
pub fn cu_call_targets_set_data(first voidptr, last voidptr, last_size int) {
	cu_call_data_lower = u64(first)
	cu_call_data_upper = u64(last) + u64(last_size)
}

// cu_call_targets_seal sorts the registered targets and enables the checks.
// It runs after the last registration.
@[markused]
pub fn cu_call_targets_seal() {
	if cu_call_targets_state != cu_call_targets_open {
		return
	}
	if cu_call_targets_len >= 2 {
		cu_call_targets_sort()
	}
	cu_call_targets_state = cu_call_targets_sealed
}

// cu_in_closure_page reports whether `addr` is in a registered closure page.
fn cu_in_closure_page(addr u64) bool {
	cu_lock()
	defer { cu_unlock() }
	for i in 0 .. int(cu_closure_pages_len) {
		if addr >= cu_closure_page_lo[i] && addr < cu_closure_page_hi[i] {
			return true
		}
	}
	return false
}

// cu_in_executable_module reports whether `addr` lies in an executable segment
// of the loaded module whose header is at `base`, as returned by dladdr.
fn cu_in_executable_module(addr u64, base voidptr) bool {
	$if native && linux {
		return cu_in_elf_exec_segment(addr, base)
	} $else $if native && macos {
		return cu_in_macho_exec_segment(addr, base)
	} $else {
		return false
	}
}

$if native && linux {
	const cu_pt_load = 1
	const cu_pf_x = 1

	@[typedef]
	struct C.Dl_info {
		dli_fname &u8
		dli_fbase voidptr
		dli_sname &u8
		dli_saddr voidptr
	}

	@[typedef]
	struct C.Elf64_Ehdr {
		e_ident     [16]u8
		e_type      u16
		e_machine   u16
		e_version   u32
		e_entry     u64
		e_phoff     u64
		e_shoff     u64
		e_flags     u32
		e_ehsize    u16
		e_phentsize u16
		e_phnum     u16
		e_shentsize u16
		e_shnum     u16
		e_shstrndx  u16
	}

	@[typedef]
	struct C.Elf64_Phdr {
		p_type   u32
		p_flags  u32
		p_offset u64
		p_vaddr  u64
		p_paddr  u64
		p_filesz u64
		p_memsz  u64
		p_align  u64
	}

	fn C.dladdr(address voidptr, info &C.Dl_info) int

	fn cu_in_elf_exec_segment(addr u64, base voidptr) bool {
		eh := unsafe { &C.Elf64_Ehdr(base) }
		if eh.e_ident[0] != 0x7f || eh.e_ident[1] != 0x45 || eh.e_ident[2] != 0x4c
			|| eh.e_ident[3] != 0x46 {
			return false
		}
		if eh.e_phentsize < u16(sizeof(C.Elf64_Phdr)) || eh.e_phnum == 0 {
			return false
		}
		ph_base := u64(base) + eh.e_phoff
		// The segment containing the ELF header gives the load bias. In a
		// fixed-address executable p_vaddr is already an absolute address.
		mut bias := u64(0)
		mut got_bias := false
		for i in 0 .. int(eh.e_phnum) {
			ph := unsafe { &C.Elf64_Phdr(voidptr(ph_base + u64(i) * u64(eh.e_phentsize))) }
			if ph.p_type == cu_pt_load && ph.p_offset == 0 && ph.p_filesz > 0 {
				bias = u64(base) - ph.p_vaddr
				got_bias = true
				break
			}
		}
		if !got_bias {
			return false
		}
		for i in 0 .. int(eh.e_phnum) {
			ph := unsafe { &C.Elf64_Phdr(voidptr(ph_base + u64(i) * u64(eh.e_phentsize))) }
			if ph.p_type == cu_pt_load && (ph.p_flags & cu_pf_x) != 0 {
				lo := bias + ph.p_vaddr
				if addr >= lo && addr < lo + ph.p_memsz {
					return true
				}
			}
		}
		return false
	}
}

$if native && macos {
	const cu_mh_magic_64 = 0xfeed_facf
	const cu_lc_segment_64 = 0x19
	const cu_vm_prot_execute = 4

	@[typedef]
	struct C.Dl_info {
		dli_fname &u8
		dli_fbase voidptr
		dli_sname &u8
		dli_saddr voidptr
	}

	@[typedef]
	struct C.mach_header_64 {
		magic      u32
		cputype    i32
		cpusubtype i32
		filetype   u32
		ncmds      u32
		sizeofcmds u32
		flags      u32
		reserved   u32
	}

	@[typedef]
	struct C.load_command {
		cmd     u32
		cmdsize u32
	}

	@[typedef]
	struct C.segment_command_64 {
		cmd      u32
		cmdsize  u32
		segname  [16]u8
		vmaddr   u64
		vmsize   u64
		fileoff  u64
		filesize u64
		maxprot  i32
		initprot i32
		nsects   u32
		flags    u32
	}

	fn C.dladdr(address voidptr, info &C.Dl_info) int

	fn cu_in_macho_exec_segment(addr u64, base voidptr) bool {
		mh := unsafe { &C.mach_header_64(base) }
		if mh.magic != cu_mh_magic_64 {
			return false
		}
		mut cmd_ptr := unsafe { voidptr(u64(base) + u64(sizeof(C.mach_header_64))) }
		mut slide := u64(0)
		mut got_slide := false
		for i in 0 .. int(mh.ncmds) {
			lc := unsafe { &C.load_command(cmd_ptr) }
			if lc.cmdsize < u32(sizeof(C.load_command)) {
				break
			}
			if lc.cmd == cu_lc_segment_64 && lc.cmdsize >= u32(sizeof(C.segment_command_64)) {
				seg := unsafe { &C.segment_command_64(cmd_ptr) }
				// `__TEXT` maps the Mach-O header. Its file offset is 0 in a file, but in
				// the dyld shared cache it is an offset in the cache, so compare the name.
				if seg.segname[0] == `_` && seg.segname[1] == `_` && seg.segname[2] == `T`
					&& seg.segname[3] == `E` && seg.segname[4] == `X` && seg.segname[5] == `T`
					&& seg.segname[6] == 0 {
					slide = u64(base) - seg.vmaddr
					got_slide = true
					break
				}
			}
			cmd_ptr = unsafe { voidptr(u64(cmd_ptr) + u64(lc.cmdsize)) }
		}
		if !got_slide {
			return false
		}
		cmd_ptr = unsafe { voidptr(u64(base) + u64(sizeof(C.mach_header_64))) }
		for i in 0 .. int(mh.ncmds) {
			lc := unsafe { &C.load_command(cmd_ptr) }
			if lc.cmdsize < u32(sizeof(C.load_command)) {
				break
			}
			if lc.cmd == cu_lc_segment_64 && lc.cmdsize >= u32(sizeof(C.segment_command_64)) {
				seg := unsafe { &C.segment_command_64(cmd_ptr) }
				if (seg.initprot & cu_vm_prot_execute) != 0 {
					lo := seg.vmaddr + slide
					if addr >= lo && addr < lo + seg.vmsize {
						return true
					}
				}
			}
			cmd_ptr = unsafe { voidptr(u64(cmd_ptr) + u64(lc.cmdsize)) }
		}
		return false
	}
}

// cu_check_call_target panics when `target` cannot be the address of a
// function. It is called before every indirect call in checked code.
@[markused]
pub fn cu_check_call_target(target voidptr) {
	if cu_call_targets_state != cu_call_targets_sealed {
		return
	}
	addr := u64(target)
	mut lo := u32(0)
	mut hi := cu_call_targets_len
	for lo < hi {
		mid := lo + (hi - lo) / 2
		entry := cu_call_targets[int(mid)]
		if entry == addr {
			return
		}
		if entry < addr {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	if cu_in_closure_page(addr) {
		return
	}
	mut bad := addr < cu_call_target_min_addr
		|| (addr >= cu_call_data_lower && addr < cu_call_data_upper)
	if cu_call_targets_len > 0 {
		// The native backends emit all V functions contiguously, so an address
		// between the first and the last one is inside a function body.
		bad = bad || (addr > cu_call_targets[0]
			&& addr < cu_call_targets[int(cu_call_targets_len) - 1])
	}
	if !bad {
		cu_lock()
		bad = cu_registry_find(addr).kind != .none
		cu_unlock()
	}
	if !bad {
		$if native && (linux || macos) {
			mut info := C.Dl_info{}
			if C.dladdr(target, &info) == 0 || info.dli_fbase == unsafe { nil } {
				bad = true
			} else {
				bad = !cu_in_executable_module(addr, info.dli_fbase)
			}
		} $else {
			bad = true
		}
	}
	if bad {
		cu_panic('invalid indirect call target')
	}
}
