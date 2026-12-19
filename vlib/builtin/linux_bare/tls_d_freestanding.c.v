@[has_globals]
module builtin

// The C compiler/linker provide the ELF TLS image. Initialize its standard
// local-exec ABI before calling generated V code, without using the V heap or
// a per-thread lookup table. Dynamic-library hosts initialize their own TLS.
$if !native && (amd64 || arm64) {
	#include "@VEXEROOT/vlib/builtin/linux_bare/tls.h"
	__global C.__ehdr_start u8

	struct BareElf64Header {
		ident     [16]u8
		typ       u16
		machine   u16
		version   u32
		entry     u64
		phoff     u64
		shoff     u64
		flags     u32
		ehsize    u16
		phentsize u16
		phnum     u16
		shentsize u16
		shnum     u16
		shstrndx  u16
	}

	struct BareElf64ProgramHeader {
		typ       u32
		flags     u32
		offset    u64
		vaddr     u64
		paddr     u64
		filesz    u64
		memsz     u64
		alignment u64
	}

	struct BareTlsImage {
		data      voidptr
		filesz    uint
		memsz     uint
		alignment uint
		// x86-64 places the image before TP; AArch64 places it after TP.
		offset       uint
		mapping_size uint
	}

	struct BareTlsAllocation {
		mapping      voidptr
		mapping_size uint
		pointer      voidptr
	}

	__global g_bare_tls_image BareTlsImage
	__global g_bare_tls_ready bool
	__global g_bare_tls_dynamic bool

	fn C.v_bare_loader_tls_allocate(&voidptr, &uint) voidptr

	// bare_tls_layout validates arithmetic before mapping or copying an ELF image.
	fn bare_tls_layout(data voidptr, filesz uint, memsz uint, requested_align uint) (BareTlsImage, bool) {
		alignment := if requested_align == 0 { uint(1) } else { requested_align }
		if filesz > memsz || alignment & (alignment - 1) != 0 {
			return BareTlsImage{}, false
		}
		mask := alignment - 1
		image_mod := uint(data) & mask
		mut offset := uint(0)
		mut size := uint(0)
		$if amd64 {
			// Preserve PT_TLS's first-byte alignment, including a nonzero
			// p_vaddr modulo p_align. TP itself is aligned to p_align.
			padding := (alignment - ((image_mod + (memsz & mask)) & mask)) & mask
			if memsz > ~uint(0) - padding { return BareTlsImage{}, false }
			offset = memsz + padding
			if offset > ~uint(0) - 16 { return BareTlsImage{}, false }
			size = offset + 16
		} $else {
			// AArch64 reserves two pointer words at TP (ELF TLS variant I).
			padding := (image_mod + alignment - (uint(16) & mask)) & mask
			if padding > ~uint(0) - 16 { return BareTlsImage{}, false }
			offset = 16 + padding
			if memsz > ~uint(0) - offset { return BareTlsImage{}, false }
			size = offset + memsz
		}
		fixed_align := if alignment < 16 { uint(16) } else { alignment }
		if size > uint(max_int) - (fixed_align - 1) { return BareTlsImage{}, false }
		return BareTlsImage{
			data:         data
			filesz:       filesz
			memsz:        memsz
			alignment:    fixed_align
			offset:       offset
			mapping_size: size + fixed_align - 1
		}, true
	}

	fn bare_tls_allocate() (BareTlsAllocation, Errno) {
		if !g_bare_tls_ready { return BareTlsAllocation{}, .einval }
		if g_bare_tls_dynamic {
			$if !v_bare_no_startup ? {
				mut pointer := voidptr(unsafe { nil })
				mut size := uint(0)
				// These output addresses are used only during the call.
				mapping := unsafe { C.v_bare_loader_tls_allocate(__addr(pointer), __addr(size)) }
				if mapping == unsafe { nil } {
					return BareTlsAllocation{}, unsafe { Errno(bf_native_errno_cell) }
				}
				return BareTlsAllocation{ mapping: mapping, mapping_size: size, pointer: pointer }, .enoerror
			}
		}
		image := g_bare_tls_image
		mapping, err := sys_mmap(unsafe { nil }, u64(image.mapping_size),
			unsafe { MemProt(3) }, unsafe { MapFlags(0x22) }, -1, 0)
		if err != .enoerror { return BareTlsAllocation{}, err }
		base := uint(mapping)
		if base > ~uint(0) - image.mapping_size {
			unsafe { sys_munmap(mapping, u64(image.mapping_size)) }
			return BareTlsAllocation{}, .einval
		}
		mut tp := uint(0)
		$if amd64 {
			tp = (base + image.offset + image.alignment - 1) & ~(image.alignment - 1)
		} $else {
			tp = (base + image.alignment - 1) & ~(image.alignment - 1)
		}
		mut destination := tp + image.offset
		$if amd64 {
			destination = tp - image.offset
		}
		// Anonymous mappings supply the zero-filled .tbss tail. Copy only .tdata.
		unsafe {
			if image.filesz != 0 {
				source := &u8(image.data)
				output := &u8(destination)
				for i in 0 .. int(image.filesz) { output[i] = source[i] }
			}
			$if amd64 {
				// The local-exec x86-64 ABI reads its thread pointer from FS:0.
				*&uint(tp) = tp
			}
		}
		return BareTlsAllocation{
			mapping:      mapping
			mapping_size: image.mapping_size
			pointer:      voidptr(tp)
		}, .enoerror
	}

	@[noreturn]
	fn bare_tls_startup_failure() {
		message := 'V: unable to initialize freestanding TLS\n'
		$if amd64 {
			sys_call3(1, 2, u64(message.str), u64(message.len))
			sys_call1(231, 127)
		} $else {
			sys_call3(64, 2, u64(message.str), u64(message.len))
			sys_call1(94, 127)
		}
		for {}
	}

	// bare_tls_init is called only by the standalone Linux _start. A host's
	// loader owns TLS for a shared library and for every thread it creates.
	@[export: 'v_bare_tls_init'; markused]
	fn bare_tls_init(initial_stack voidptr) {
		mut phdr := uint(0)
		mut phent := uint(0)
		mut phnum := uint(0)
		unsafe {
			stack := &uint(initial_stack)
			argc := stack[0]
			if argc > uint(max_int) / sizeof(uint) - 2 { bare_tls_startup_failure() }
			mut cursor := stack + argc + 2
			for *cursor != 0 { cursor++ }
			cursor++
			for cursor[0] != 0 {
				match cursor[0] {
					3 { phdr = cursor[1] } // AT_PHDR
					4 { phent = cursor[1] } // AT_PHENT
					5 { phnum = cursor[1] } // AT_PHNUM
					else {}
				}
				cursor += 2
			}
		}
		if phdr == 0 || phent != sizeof(BareElf64ProgramHeader) || phnum == 0
			|| phnum > uint(max_int) / phent {
			bare_tls_startup_failure()
		}
		header := unsafe { &BareElf64Header(&C.__ehdr_start) }
		if header.ident[0] != 0x7f || header.ident[1] != `E` || header.ident[2] != `L`
			|| header.ident[3] != `F` || header.ident[4] != 2 || header.ident[5] != 1
			|| header.phnum != phnum || header.phentsize != phent
			|| uint(header) > ~uint(0) - uint(header.phoff)
			|| uint(header) + uint(header.phoff) != phdr {
			bare_tls_startup_failure()
		}
		for i in 0 .. int(phnum) {
			entry := unsafe { &BareElf64ProgramHeader(phdr + uint(i) * phent) }
			if entry.typ == 3 { // PT_INTERP: preserve the loader's existing TLS.
				g_bare_tls_dynamic = true
				g_bare_tls_ready = true
				return
			}
		}
		mut bias := uint(0)
		mut found_bias := false
		mut tls := unsafe { &BareElf64ProgramHeader(nil) }
		for i in 0 .. int(phnum) {
			entry := unsafe { &BareElf64ProgramHeader(phdr + uint(i) * phent) }
			if entry.typ == 1 && entry.offset == 0 { // PT_LOAD containing ELF header
				if uint(header) < entry.vaddr { bare_tls_startup_failure() }
				bias = uint(header) - uint(entry.vaddr)
				found_bias = true
			}
			if entry.typ == 7 { tls = entry } // PT_TLS
		}
		if !found_bias { bare_tls_startup_failure() }
		mut image := BareTlsImage{}
		mut valid := false
		if tls == unsafe { nil } {
			image, valid = bare_tls_layout(unsafe { nil }, 0, 0, 1)
		} else {
			if tls.vaddr > ~uint(0) - bias { bare_tls_startup_failure() }
			image, valid = bare_tls_layout(voidptr(bias + uint(tls.vaddr)),
				uint(tls.filesz), uint(tls.memsz), uint(tls.alignment))
		}
		if !valid { bare_tls_startup_failure() }
		g_bare_tls_image = image
		g_bare_tls_ready = true
		allocation, err := bare_tls_allocate()
		if err != .enoerror { bare_tls_startup_failure() }
		$if amd64 {
			// Linux ARCH_SET_FS installs the local-exec thread pointer.
			if i64(sys_call2(158, 0x1002, u64(allocation.pointer))) < 0 {
				bare_tls_startup_failure()
			}
		} $else {
			pointer := allocation.pointer
			asm volatile arm64 {
				msr tpidr_el0, pointer
				isb
				; ; r (pointer)
				; memory
			}
		}
	}
}

// i386 uses ELF32 program headers and the variant II thread pointer: %gs:0
// names the TCB and the static TLS image sits below it, so every variable's
// offset from the thread pointer is negative. set_thread_area installs the
// segment base and the kernel allocates the GDT entry.
$if !native && i386 && !v_bare_no_startup ? {
	#include "@VEXEROOT/vlib/builtin/linux_bare/tls.h"

	__global C.__ehdr_start u8

	struct BareElf32Header {
		ident     [16]u8
		typ       u16
		machine   u16
		version   u32
		entry     u32
		phoff     u32
		shoff     u32
		flags     u32
		ehsize    u16
		phentsize u16
		phnum     u16
		shentsize u16
		shnum     u16
		shstrndx  u16
	}

	struct BareElf32ProgramHeader {
		typ       u32
		offset    u32
		vaddr     u32
		paddr     u32
		filesz    u32
		memsz     u32
		flags     u32
		alignment u32
	}

	// set_thread_area reads a user_desc: four words, the last holding the
	// seg_32bit, contents, read_exec_only, limit_in_pages, seg_not_present and
	// useable bits.
	struct BareI386UserDesc {
	mut:
		entry_number u32
		base_addr    u32
		limit        u32
		flags        u32
	}

	// The thread pointer is the TCB, whose first word is its own address (the
	// pthread self pointer). The TLS block (image plus linker padding) ends
	// where the TCB begins.
	const bare_i386_tcb_size = u32(16)
	const bare_i386_user_desc_flags = u32(0x51) // seg_32bit | limit_in_pages | useable

	@[noreturn]
	fn bare_tls_startup_failure_i386() {
		message := 'V: unable to initialize freestanding TLS\n'
		sys_call3(4, 2, u64(message.str), u64(message.len))
		sys_call1(1, 127)
		for {}
	}

	// bare_i386_tls_layout returns the distance from the thread pointer down to
	// the image start and the thread pointer alignment. Like the linkers (lld's
	// getTlsTpOffset, GNU ld's tls_size rounding), it rounds memsz up so that TP
	// is aligned to p_align while the image keeps its address modulo p_align;
	// placing TP right after memsz bytes misplaces mixed-alignment variables.
	fn bare_i386_tls_layout(image_mod uint, memsz uint, alignment uint) (uint, uint, bool) {
		if alignment == 0 || alignment & (alignment - 1) != 0 {
			return 0, 0, false
		}
		mask := alignment - 1
		padding := (alignment - (((image_mod & mask) + (memsz & mask)) & mask)) & mask
		if memsz > ~uint(0) - padding {
			return 0, 0, false
		}
		offset := memsz + padding
		tp_align := if alignment < 16 { uint(16) } else { alignment }
		if offset > uint(max_int) - bare_i386_tcb_size - tp_align {
			return 0, 0, false
		}
		return offset, tp_align, true
	}

	struct BareI386TlsImage {
		data      voidptr
		filesz    uint
		memsz     uint
		alignment uint
	}

	struct BareI386TlsAllocation {
		mapping      voidptr
		mapping_size u64
		pointer      voidptr // thread pointer, the TCB address
		desc         voidptr // user_desc that clone installs for the thread
	}

	struct BareI386TlsResult {
		mapping      voidptr
		mapping_size u64
		pointer      voidptr
		desc         voidptr
		error        Errno
	}

	__global g_bare_i386_tls_image BareI386TlsImage
	__global g_bare_i386_tls_ready bool

	// bare_i386_tls_build maps one thread's TLS block: a user_desc at the
	// mapping start, then the image and its linker padding below the thread
	// pointer, then the TCB at the pointer. Variant II matches the negative
	// %gs offsets the linker assigns.
	fn bare_i386_tls_build(data voidptr, filesz uint, memsz uint, alignment uint) (BareI386TlsAllocation, Errno) {
		desc_size := uint(sizeof(BareI386UserDesc))
		offset, tp_align, valid := bare_i386_tls_layout(uint(data), memsz, alignment)
		if !valid {
			return BareI386TlsAllocation{}, .enomem
		}
		mapping_size := desc_size + tp_align - 1 + offset + bare_i386_tcb_size
		mapping, err := sys_mmap(unsafe { nil }, u64(mapping_size), unsafe { MemProt(3) },
			unsafe { MapFlags(0x22) }, -1, 0)
		if err != .enoerror {
			return BareI386TlsAllocation{}, err
		}
		base := uint(mapping)
		if base > ~uint(0) - mapping_size {
			sys_munmap(mapping, u64(mapping_size))
			return BareI386TlsAllocation{}, .enomem
		}
		// TP is aligned to p_align; the image starts `offset` bytes below it.
		tp := (base + desc_size + offset + tp_align - 1) & ~(tp_align - 1)
		image_start := tp - offset
		unsafe {
			// Anonymous mappings supply the zero-filled .tbss tail.
			if filesz != 0 {
				source := &u8(data)
				output := &u8(image_start)
				for i in 0 .. int(filesz) {
					output[i] = source[i]
				}
			}
			*&u32(tp) = u32(tp)
			mut desc := &BareI386UserDesc(base)
			desc.entry_number = 0xffffffff // let the kernel pick a GDT slot
			desc.base_addr = u32(tp)
			desc.limit = 0xfffff
			desc.flags = bare_i386_user_desc_flags
		}
		return BareI386TlsAllocation{
			mapping:      mapping
			mapping_size: u64(mapping_size)
			pointer:      voidptr(tp)
			desc:         voidptr(base)
		}, .enoerror
	}

	fn bare_tls_allocate_i386() (BareI386TlsAllocation, Errno) {
		if !g_bare_i386_tls_ready {
			return BareI386TlsAllocation{}, .einval
		}
		image := g_bare_i386_tls_image
		return bare_i386_tls_build(image.data, image.filesz, image.memsz, image.alignment)
	}

	// bare_tls_allocate_i386_result packages the allocation and its error in one
	// value, so portable C generation never decomposes a multi-return call
	// inside a nested architecture branch.
	fn bare_tls_allocate_i386_result() BareI386TlsResult {
		tls, err := bare_tls_allocate_i386()
		return BareI386TlsResult{
			mapping:      tls.mapping
			mapping_size: tls.mapping_size
			pointer:      tls.pointer
			desc:         tls.desc
			error:        err
		}
	}

	@[export: 'v_bare_tls_init'; markused]
	fn bare_tls_init(initial_stack voidptr) {
		mut phdr := uint(0)
		mut phent := uint(0)
		mut phnum := uint(0)
		unsafe {
			stack := &uint(initial_stack)
			argc := stack[0]
			if argc > uint(max_int) / sizeof(uint) - 2 { bare_tls_startup_failure_i386() }
			mut cursor := stack + argc + 2
			for *cursor != 0 { cursor++ }
			cursor++
			for cursor[0] != 0 {
				match cursor[0] {
					3 { phdr = cursor[1] } // AT_PHDR
					4 { phent = cursor[1] } // AT_PHENT
					5 { phnum = cursor[1] } // AT_PHNUM
					else {}
				}
				cursor += 2
			}
		}
		if phdr == 0 || phent != sizeof(BareElf32ProgramHeader) || phnum == 0
			|| phnum > uint(max_int) / phent {
			bare_tls_startup_failure_i386()
		}
		header := unsafe { &BareElf32Header(&C.__ehdr_start) }
		if header.ident[0] != 0x7f || header.ident[1] != `E` || header.ident[2] != `L`
			|| header.ident[3] != `F` || header.ident[4] != 1 || header.ident[5] != 1
			|| header.phnum != phnum || header.phentsize != phent
			|| uint(header) > ~uint(0) - uint(header.phoff)
			|| uint(header) + uint(header.phoff) != phdr {
			bare_tls_startup_failure_i386()
		}
		mut bias := uint(0)
		mut found_bias := false
		mut tls := unsafe { &BareElf32ProgramHeader(nil) }
		for i in 0 .. int(phnum) {
			entry := unsafe { &BareElf32ProgramHeader(phdr + uint(i) * phent) }
			if entry.typ == 1 && entry.offset == 0 { // PT_LOAD containing the ELF header
				if uint(header) < entry.vaddr { bare_tls_startup_failure_i386() }
				bias = uint(header) - uint(entry.vaddr)
				found_bias = true
			}
			if entry.typ == 7 { tls = entry } // PT_TLS
		}
		if !found_bias { bare_tls_startup_failure_i386() }
		mut image := unsafe { &u8(nil) }
		mut filesz := uint(0)
		mut memsz := uint(0)
		mut alignment := uint(1)
		if tls != unsafe { nil } {
			if tls.vaddr > ~uint(0) - bias { bare_tls_startup_failure_i386() }
			image = unsafe { &u8(bias + uint(tls.vaddr)) }
			filesz = uint(tls.filesz)
			memsz = uint(tls.memsz)
			if tls.alignment != 0 { alignment = uint(tls.alignment) }
			if filesz > memsz { bare_tls_startup_failure_i386() }
		}
		offset, tp_align, valid := bare_i386_tls_layout(uint(image), memsz, alignment)
		if !valid { bare_tls_startup_failure_i386() }
		mapping_size := tp_align - 1 + offset + bare_i386_tcb_size
		mapping, err := sys_mmap(unsafe { nil }, u64(mapping_size), unsafe { MemProt(3) },
			unsafe { MapFlags(0x22) }, -1, 0)
		if err != .enoerror { bare_tls_startup_failure_i386() }
		base := uint(mapping)
		if base > ~uint(0) - mapping_size { bare_tls_startup_failure_i386() }
		// TP is aligned to p_align; the image starts `offset` bytes below it.
		tp := (base + offset + tp_align - 1) & ~(tp_align - 1)
		image_start := tp - offset
		unsafe {
			// Anonymous mappings supply the zero-filled .tbss tail.
			if filesz != 0 {
				source := image
				output := &u8(image_start)
				for i in 0 .. int(filesz) { output[i] = source[i] }
			}
			*&u32(tp) = u32(tp)
		}
		mut desc := BareI386UserDesc{
			entry_number: 0xffffffff
			base_addr:    u32(tp)
			limit:        0xfffff
			flags:        bare_i386_user_desc_flags
		}
		result := sys_call1(243, u64(&desc)) // set_thread_area
		if int(result) != 0 { bare_tls_startup_failure_i386() }
		selector := u16((desc.entry_number << 3) | 3)
		// The plain architecture guard lets portable C output parse the
		// instruction under `-os cross`, where the enclosing condition is
		// deferred to the C preprocessor.
		$if i386 {
			asm volatile i386 {
				mov gs, selector
				; ; r (selector)
			}
		}
		// Threads allocated later copy the same image and install their own desc.
		g_bare_i386_tls_image = BareI386TlsImage{
			data:      voidptr(image)
			filesz:    filesz
			memsz:     memsz
			alignment: alignment
		}
		g_bare_i386_tls_ready = true
	}
}
