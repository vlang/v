@[has_globals]
module closure

// Inspired from Chris Wellons's work
// https://nullprogram.com/blog/2017/01/08/

const assumed_page_size = int(0x4000)
const ppc64_architecture = int(11)

type ClosureGetDataFn = fn () voidptr

type ClosureDataDropFn = fn (voidptr)

struct ClosurePage {
mut:
	next            &ClosurePage = unsafe { nil }
	exec_page_start voidptr
}

struct ClosureLiveInfo {
mut:
	ctx       voidptr
	drop_data voidptr
	// A full-width flag prevents stale pointer bytes in padding from reaching the GC-scanned map.
	owns_data  u64
	generation u64
}

struct ClosureLifetimeRecord {
mut:
	exec_ptr   voidptr
	generation u64
}

struct ClosureLifetimeFrame {
mut:
	start int
	end   int
}

@[heap]
struct ClosureLifetimeState {
mut:
	owner_thread     u64
	active           bool
	disposed         bool
	suspended        int
	frame_start      int
	frame_gen        u64
	generation       u64
	frame_generation u64
	records          []ClosureLifetimeRecord
	frames           []ClosureLifetimeFrame
	next_free        &ClosureLifetimeState = unsafe { nil }
}

// Lifetime owns a set of tracked closure callbacks that can be reclaimed together.
pub struct Lifetime {
mut:
	state      &ClosureLifetimeState = unsafe { nil }
	generation u64
	disposed   bool
}

struct FrameToken {
mut:
	state            &ClosureLifetimeState = unsafe { nil }
	thread_id        u64
	state_generation u64
	generation       u64
}

@[heap]
struct Closure {
	ClosureMutex
mut:
	closure_ptr              voidptr
	closure_get_data         ClosureGetDataFn = unsafe { nil }
	closure_cap              int
	free_closure_ptr         voidptr
	pages                    &ClosurePage = unsafe { nil }
	v_page_size              int          = int(0x4000)
	live                     map[voidptr]ClosureLiveInfo
	active_lifetimes         map[u64]&ClosureLifetimeState
	next_generation          u64
	free_lifetime_states     &ClosureLifetimeState = unsafe { nil }
	next_lifetime_generation u64
	lifetime_state_allocs    u64
}

__global g_closure = closure_runtime_state()

fn closure_runtime_state() Closure {
	// Empty maps already own headers. Construct them under the same allocation
	// policy used for every later growth, including before closure_init runs.
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	return Closure{}
}

enum MemoryProtectAtrr {
	read_exec
	read_write
}

// Keep this runtime check bootstrap-compatible. Older compilers can not parse `$if ppc64` yet.
@[inline]
fn is_ppc64() bool {
	$if big_endian {
		return C.__V_architecture == ppc64_architecture
	} $else {
		return false
	}
}

// refer to https://godbolt.org/z/r7P3EYv6c for a complete assembly
//
// NOTE: Keep the first branch as the longest byte sequence. In translated/bootstrap C mode
// (`vc/v.c`), V emits a fixed C array whose size is inferred from the first branch.
// The final `big_endian` branch maps to ppc64 here, since the supported big-endian
// closure targets handled above are s390x and sparc64.
// vfmt off
pub const closure_thunk = $if cross ? {
    portable_closure_thunk()
} $else $if ppc64le {
    [
    u8(0xa6), 0x02, 0x08, 0x7c,	// mflr   %r0
        0x05, 0x00, 0x00, 0x48,	// bl     here
        0xa6, 0x02, 0xc8, 0x7d,	// here:  mflr %r14
        0xf8, 0xbf, 0xce, 0x39,	// addi   %r14, %r14, -16392
        0x00, 0x00, 0xce, 0xc9,	// lfd    %f14, 0(%r14)
        0x08, 0x00, 0xce, 0xe9,	// ld     %r14, 8(%r14)
        0x78, 0x73, 0xcc, 0x7d,	// mr     %r12, %r14
        0xa6, 0x03, 0x08, 0x7c,	// mtlr   %r0
        0xa6, 0x03, 0xc9, 0x7d,	// mtctr  %r14
        0x20, 0x04, 0x80, 0x4e,	// bctr
    ]!
} $else $if !ppc64le && !amd64 && !i386 && !arm64 && !arm32 && !rv64 && !rv32 && !s390x && !loongarch64 {
    // ppc (32-bit PowerPC) - expressed as negation of all other arches for bootstrap compat
    [
    u8(0x7c), 0x08, 0x02, 0xa6,	// mflr   %r0
        0x48, 0x00, 0x00, 0x05,	// bl     here
        0x7d, 0x88, 0x02, 0xa6,	// here:  mflr %r12
        0x39, 0x8c, 0xbf, 0xf8,	// addi   %r12, %r12, -16392
        0xc9, 0xcc, 0x00, 0x00,	// lfd    %f14, 0(%r12)
        0x81, 0x8c, 0x00, 0x04,	// lwz    %r12, 4(%r12)
        0x7c, 0x08, 0x03, 0xa6,	// mtlr   %r0
        0x7d, 0x89, 0x03, 0xa6,	// mtctr  %r12
        0x4e, 0x80, 0x04, 0x20,	// bctr
    ]!
} $else $if amd64 && windows {
    // Windows x64: xmm6-xmm15 are callee-saved, so the thunk must not touch xmm15.
    // Use the volatile xmm5 (not an argument register there). The empty REX prefix 0x40
    // keeps the instruction length the same as in the xmm15 variant below.
    [
    u8(0xF3), 0x40, 0x0F, 0x7E, 0x2D, 0xF7, 0xBF, 0xFF, 0xFF,  // movq  xmm5, QWORD PTR [rip - userdata]
        0xFF, 0x25, 0xF9, 0xBF, 0xFF, 0xFF                     // jmp  QWORD PTR [rip - fn]
    ]!
} $else $if amd64 {
    [
    u8(0xF3), 0x44, 0x0F, 0x7E, 0x3D, 0xF7, 0xBF, 0xFF, 0xFF,  // movq  xmm15, QWORD PTR [rip - userdata]
        0xFF, 0x25, 0xF9, 0xBF, 0xFF, 0xFF                     // jmp  QWORD PTR [rip - fn]
    ]!
} $else $if i386 {
    [
    u8(0xe8), 0x00, 0x00, 0x00, 0x00,        // call here
        // here:
        0x59,                                // pop  ecx
        0x66, 0x0F, 0x6E, 0xF9,              // movd xmm7, ecx
        0xff, 0xA1, 0xff, 0xbf, 0xff, 0xff,  // jmp  DWORD PTR [ecx - 0x4001] # <fn>
    ]!
} $else $if arm64 {
    [
    u8(0x11), 0x00, 0xFE, 0x5C,  // ldr d17, userdata
        0x30, 0x00, 0xFE, 0x58,  // ldr x16, fn
        0x00, 0x02, 0x1F, 0xD6   // br  x16
    ]!
} $else $if arm32 {
    [
    u8(0x04), 0xC0, 0x4F, 0xE2,  // adr ip, here
        // here:
        0x01, 0xC9, 0x4C, 0xE2,  // sub  ip, ip, #0x4000
        0x90, 0xCA, 0x07, 0xEE,  // vmov s15, ip
        0x00, 0xC0, 0x9C, 0xE5,  // ldr  ip, [ip, 0]
        0x1C, 0xFF, 0x2F, 0xE1   // bx   ip
    ]!
} $else $if rv64 {
    [
    u8(0x97), 0xCF, 0xFF, 0xFF,  // auipc t6, 0xffffc
        0x03, 0xBF, 0x8F, 0x00,  // ld    t5, 8(t6)
        0x07, 0xB3, 0x0F, 0x00,  // fld   ft6, 0(t6)
        0x67, 0x00, 0x0F, 0x00,  // jr    t5
    ]!
} $else $if rv32 {
    [
    u8(0x97), 0xCF, 0xFF, 0xFF,  // auipc t6, 0xffffc
        0x03, 0xAF, 0x4F, 0x00,  // lw    t5, 4(t6)
        0x07, 0xAB, 0x0F, 0x00,  // flw   fs6, 0(t6)
        0x67, 0x00, 0x0F, 0x00   // jr    t5
    ]!
} $else $if s390x {
    [
    u8(0xC0), 0x10, 0xFF, 0xFF, 0xE0, 0x00,  // larl %r1, -16384
        0x68, 0xF0, 0x10, 0x00,              // ld   %f15, 0(%r1)
        0xE3, 0x10, 0x10, 0x08, 0x00, 0x04,  // lg   %r1, 8(%r1)
        0x07, 0xF1,                          // br   %r1
    ]!
} $else $if loongarch64 {
    [
    u8(0x92), 0xFF, 0xFF, 0x1D,  // pcaddu12i t6, -4
        0x48, 0x02, 0x80, 0x2B,  // fld.d     f8, t6, 0
        0x51, 0x22, 0xC0, 0x28,  // ld.d      t5, t6, 8
        0x20, 0x02, 0x00, 0x4C,  // jr        t5
    ]!
} $else $if sparc64 {
    [
    u8(0x83), 0x41, 0x40, 0x00,  // rd  %pc, %g1
        0x05, 0x00, 0x00, 0x10,  // sethi  %hi(0x4000), %g2
        0x84, 0x10, 0xa0, 0x00,  // mov  %g2, %g2   ! 4000 <main>
        0x82, 0x20, 0x40, 0x02,  // sub  %g1, %g2, %g1
        0xff, 0x18, 0x60, 0x00,  // ldd  [ %l1 ], %d62
        0xc2, 0x58, 0x60, 0x08,  // ldx  [ %g1 + 8 ], %g1
        0x81, 0xc0, 0x40, 0x00,  // jmp  %g1
        0x01, 0x00, 0x00, 0x00   // nop
    ]!
} $else $if big_endian {
    [
    u8(0x7C), 0x08, 0x02, 0xA6,  // mflr   %r0
        0x48, 0x00, 0x00, 0x05,  // bl     here
        0x7D, 0xC8, 0x02, 0xA6,  // here:  mflr %r14
        0x39, 0xCE, 0xC0, 0x08,  // addi   %r14, %r14, -16376
        0xC9, 0xCE, 0x00, 0x00,  // lfd    %f14, 0(%r14)      // userdata
        0xE9, 0xCE, 0x00, 0x08,  // ld     %r14, 8(%r14)      // func descriptor ptr
        0xE9, 0x8E, 0x00, 0x00,  // ld     %r12, 0(%r14)      // code addr from descriptor
        0xE8, 0x4E, 0x00, 0x08,  // ld     %r2,  8(%r14)      // TOC from descriptor
        0x7C, 0x08, 0x03, 0xA6,  // mtlr   %r0
        0x7D, 0x89, 0x03, 0xA6,  // mtctr  %r12
        0x4E, 0x80, 0x04, 0x20,  // bctr
    ]!
} $else {
    [u8(0)]!
}

// NOTE: Keep the first branch as the longest byte sequence. In translated/bootstrap C mode
// (`vc/v.c`), V emits a fixed C array whose size is inferred from the first branch.
const closure_get_data_bytes = $if cross ? {
    portable_closure_get_data_bytes()
} $else $if !ppc64le && !amd64 && !i386 && !arm64 && !arm32 && !rv64 && !rv32 && !s390x && !loongarch64 {
    // ppc (32-bit PowerPC) - expressed as negation of all other arches for bootstrap compat
    [
    u8(0x94), 0x21, 0xff, 0xf0,	// stwu   %r1, -16(%r1)
        0xd9, 0xc1, 0x00, 0x08,	// stfd   %f14, 8(%r1)
        0x80, 0x61, 0x00, 0x08,	// lwz    %r3, 8(%r1)
        0x38, 0x21, 0x00, 0x10,	// addi   %r1, %r1, 16
        0x4e, 0x80, 0x00, 0x20,	// blr
    ]!
} $else $if arm32 {
    [
    u8(0x90), 0x0A, 0x17, 0xEE,  // vmov r0, s15
        0x04, 0x00, 0x10, 0xE5,  // ldr r0, [r0, #-4]
        0x1E, 0xFF, 0x2F, 0xE1   // bx lr
    ]!
} $else $if amd64 && windows {
    [
    u8(0x66), 0x48, 0x0F, 0x7E, 0xE8,  // movq rax, xmm5
        0xC3                           // ret
    ]!
} $else $if amd64 {
    [
    u8(0x66), 0x4C, 0x0F, 0x7E, 0xF8,  // movq rax, xmm15
        0xC3                           // ret
    ]!
} $else $if i386 {
    [
    u8(0x66), 0x0F, 0x7E, 0xF8,              // movd eax, xmm7
        0x8B, 0x80, 0xFB, 0xBF, 0xFF, 0xFF,  // mov eax, DWORD PTR [eax - 0x4005]
        0xc3                                 // ret
    ]!
} $else $if arm64 {
    [
    u8(0x20), 0x02, 0x66, 0x9E,  // fmov x0, d17
        0xC0, 0x03, 0x5F, 0xD6   // ret
    ]!
} $else $if rv64 {
    [
    u8(0x53), 0x05, 0x03, 0xE2,  // fmv.x.d a0, ft6
        0x67, 0x80, 0x00, 0x00,  // ret
    ]!
} $else $if rv32 {
    [
    u8(0x53), 0x05, 0x0B, 0xE0,  // fmv.x.w a0, fs6
        0x67, 0x80, 0x00, 0x00   // ret
    ]!
} $else $if s390x {
	[
    u8(0xB3), 0xCD, 0x00, 0x2F,	 // lgdr %r2, %f15
        0x07, 0xFE,			     // br   %r14
    ]!
} $else $if ppc64le {
    [
    u8(0x66), 0x00, 0xc3, 0x7d,	// mfvsrd %r3, %f14
        0x20, 0x00, 0x80, 0x4e,	// blr
    ]!
} $else $if loongarch64 {
    [
    u8(0x04), 0xB9, 0x14, 0x01,  // movfr2gr.d a0, f8
        0x20, 0x00, 0x00, 0x4C,  // ret
    ]!
} $else $if sparc64 {
    [
    u8(0x91), 0xb0, 0x22, 0x1f,  // movdtox %f62, %o0
        0x81, 0xc3, 0xe0, 0x08,  // retl
        0x01, 0x00, 0x00, 0x00   // nop
    ]!
} $else $if big_endian {
    [
    u8(0x7d), 0xc3, 0x00, 0x66,  // mfvsrd %r3, %f14
        0x4e, 0x80, 0x00, 0x20   // blr
    ]!
} $else {
    [u8(0)]!
}

// vfmt on

// equal to `max(2*sizeof(void*), sizeof(__closure_thunk))`, rounded up to the next multiple of `sizeof(void*)`
// NOTE: This is a workaround for `-usecache` bug, as it can't include `fn get_closure_size()` needed by `const closure_size` in `build-module` mode.
const closure_size_1 = if 2 * u32(sizeof(voidptr)) > u32(closure_thunk.len) {
	2 * u32(sizeof(voidptr))
} else {
	u32(closure_thunk.len) + u32(sizeof(voidptr)) - 1
}
const closure_size = int(closure_size_1 & ~(u32(sizeof(voidptr)) - 1))

@[inline]
fn closure_exec_ptr(closure voidptr) voidptr {
	if is_ppc64() {
		return unsafe { &u8(closure) + assumed_page_size }
	}
	return closure
}

@[inline]
fn closure_return_ptr(exec_ptr voidptr) voidptr {
	if is_ppc64() {
		return unsafe { &u8(exec_ptr) - assumed_page_size }
	}
	return exec_ptr
}

@[inline]
fn closure_slot_meta(exec_ptr voidptr) &voidptr {
	$if freestanding && linux && !native && arm64 {
		return unsafe { &voidptr(&u8(exec_ptr) - g_closure.v_page_size) }
	}
	return unsafe { &voidptr(&u8(exec_ptr) - assumed_page_size) }
}

@[inline]
fn closure_has_static_templates() bool {
	$if freestanding && macos && (amd64 || arm64) {
		return true
	}
	return false
}

@[inline]
fn closure_arm64_template_word(page_size int, instruction int) u32 {
	// PC-relative loads address metadata before the current executable page.
	// The second instruction is four bytes later and loads the second pointer.
	offset := u32(-page_size / 4 + instruction) & 0x7ffff
	opcode := if instruction == 0 { u32(0x5c000011) } else { u32(0x58000010) }
	return opcode | (offset << 5)
}

// Only unpublished pages are written; existing callbacks keep executing RX code.
fn closure_write_template(destination &u8) {
	unsafe {
		vmemcpy(destination, &closure_thunk[0], closure_thunk.len)
		$if freestanding && linux && !native && arm64 {
			// LDR literal has a signed 19-bit displacement in instruction words.
			// ARM64 Linux also supports 64 KiB pages, unlike the fixed 16 KiB ABI.
			mut words := &u32(destination)
			words[0] = closure_arm64_template_word(g_closure.v_page_size, 0)
			words[1] = closure_arm64_template_word(g_closure.v_page_size, 1)
		}
	}
}

fn closure_register_page(exec_page_start voidptr) {
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	unsafe {
		node := &ClosurePage(malloc(int(sizeof(ClosurePage))))
		*node = ClosurePage{
			next:            g_closure.pages
			exec_page_start: exec_page_start
		}
		g_closure.pages = node
	}
}

fn closure_is_managed(exec_ptr voidptr) bool {
	if isnil(exec_ptr) {
		return false
	}
	exec_addr := unsafe { uint(exec_ptr) }
	mut page := g_closure.pages
	for page != unsafe { nil } {
		page_addr := unsafe { uint(page.exec_page_start) }
		if exec_addr >= page_addr && exec_addr < page_addr + uint(g_closure.v_page_size) {
			slot_offset := exec_addr - page_addr
			return slot_offset >= uint(closure_size) && slot_offset % uint(closure_size) == 0
		}
		page = page.next
	}
	return false
}

fn closure_live_set(exec_ptr voidptr, data voidptr, owns_data bool, drop_data voidptr) {
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	g_closure.next_generation++
	g_closure.live[exec_ptr] = ClosureLiveInfo{
		ctx:        data
		owns_data:  if owns_data { u64(1) } else { u64(0) }
		drop_data:  drop_data
		generation: g_closure.next_generation
	}
}

fn closure_live_delete(exec_ptr voidptr) ClosureLiveInfo {
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	if info := g_closure.live[exec_ptr] {
		g_closure.live[exec_ptr] = ClosureLiveInfo{}
		g_closure.live.delete(exec_ptr)
		return info
	}
	return ClosureLiveInfo{}
}

fn new_closure_lifetime_state_no_lock() &ClosureLifetimeState {
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	mut state := g_closure.free_lifetime_states
	if !isnil(state) {
		g_closure.free_lifetime_states = state.next_free
	} else {
		unsafe {
			state = &ClosureLifetimeState(malloc(int(sizeof(ClosureLifetimeState))))
		}
		g_closure.lifetime_state_allocs++
	}
	g_closure.next_lifetime_generation++
	unsafe {
		*state = ClosureLifetimeState{
			owner_thread: closure_current_thread_id_platform()
			generation:   g_closure.next_lifetime_generation
		}
	}
	return state
}

fn new_closure_lifetime_state() &ClosureLifetimeState {
	closure_mtx_lock_platform()
	state := new_closure_lifetime_state_no_lock()
	closure_mtx_unlock_platform()
	return state
}

fn closure_lifetime_recycle_state_no_lock(mut state &ClosureLifetimeState) {
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	state.disposed = true
	state.active = false
	state.suspended = 0
	state.frame_start = 0
	state.frame_gen = 0
	state.frame_generation = 0
	unsafe {
		state.records.free()
		state.frames.free()
	}
	state.records = []ClosureLifetimeRecord{}
	state.frames = []ClosureLifetimeFrame{}
	state.next_free = g_closure.free_lifetime_states
	g_closure.free_lifetime_states = state
}

fn closure_lifetime_error(state &ClosureLifetimeState, generation u64, thread_id u64) string {
	if state.disposed || state.generation != generation {
		return 'closure lifetime used after dispose'
	}
	if state.owner_thread != thread_id {
		return 'closure lifetime used from a different thread'
	}
	return ''
}

fn (mut lifetime Lifetime) ensure_state() !&ClosureLifetimeState {
	closure_ensure_initialized()
	if isnil(lifetime.state) {
		if lifetime.disposed {
			return error('closure lifetime used after dispose')
		}
		lifetime.state = new_closure_lifetime_state()
		lifetime.generation = lifetime.state.generation
		return lifetime.state
	}
	closure_mtx_lock_platform()
	state := lifetime.state
	if lifetime.disposed || state.disposed || state.generation != lifetime.generation {
		closure_mtx_unlock_platform()
		return error('closure lifetime used after dispose')
	}
	closure_mtx_unlock_platform()
	return state
}

@[inline]
fn active_closure_lifetime_no_lock(thread_id u64) &ClosureLifetimeState {
	$if is_coroutine ? {
		slot := coroutine_closure_lifetime_slot()
		if slot != unsafe { nil } {
			// A suspended frame stays attached to its own coroutine.
			return unsafe { &ClosureLifetimeState(*slot) }
		}
	}
	return g_closure.active_lifetimes[thread_id] or { unsafe { nil } }
}

@[inline]
fn set_active_closure_lifetime_no_lock(thread_id u64, state &ClosureLifetimeState) {
	$if is_coroutine ? {
		slot := coroutine_closure_lifetime_slot()
		if slot != unsafe { nil } {
			// Only the running coroutine can update its slot.
			unsafe { *slot = voidptr(state) }
			return
		}
	}
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	g_closure.active_lifetimes[thread_id] = state
	if isnil(state) {
		g_closure.active_lifetimes.delete(thread_id)
	}
}

fn closure_lifetime_track_no_lock(exec_ptr voidptr) {
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	thread_id := closure_current_thread_id_platform()
	mut state := active_closure_lifetime_no_lock(thread_id)
	if isnil(state) {
		return
	}
	if state.suspended > 0 {
		return
	}
	info := g_closure.live[exec_ptr] or { return }
	state.records << ClosureLifetimeRecord{
		exec_ptr:   exec_ptr
		generation: info.generation
	}
}

@[direct_array_access]
fn closure_slot_data(exec_ptr voidptr) voidptr {
	unsafe {
		mut p := closure_slot_meta(exec_ptr)
		if is_ppc64() {
			return p[2]
		}
		return p[0]
	}
}

@[direct_array_access]
fn closure_release_no_lock(exec_ptr voidptr, generation u64) bool {
	if !closure_is_managed(exec_ptr) {
		return false
	}
	info := g_closure.live[exec_ptr] or { return false }
	if generation != 0 && info.generation != generation {
		return false
	}
	data := closure_slot_data(exec_ptr)
	_ := closure_live_delete(exec_ptr)
	if info.owns_data != 0 && !isnil(data) {
		if !isnil(info.drop_data) {
			drop_fn := ClosureDataDropFn(info.drop_data)
			// A user-defined drop can allocate another closure. Run it outside the
			// runtime mutex after removing this slot from the live map.
			closure_mtx_unlock_platform()
			drop_fn(data)
			closure_mtx_lock_platform()
		}
		unsafe { free(data) }
	}
	unsafe {
		mut p := closure_slot_meta(exec_ptr)
		// Rewind a released top slot so sequential capacity is reusable immediately.
		if &u8(exec_ptr) + closure_size == g_closure.closure_ptr {
			p[0] = nil
			g_closure.closure_ptr = exec_ptr
			g_closure.closure_cap++
		} else {
			p[0] = g_closure.free_closure_ptr
			g_closure.free_closure_ptr = exec_ptr
		}
		if is_ppc64() {
			p[1] = nil
			p[2] = nil
			p[3] = nil
		} else {
			p[1] = nil
		}
	}
	return true
}

fn closure_lifetime_release_records_no_lock(records []ClosureLifetimeRecord, start int, end int) {
	for i in start .. end {
		record := records[i]
		closure_release_no_lock(record.exec_ptr, record.generation)
	}
}

fn closure_lifetime_reclaim_no_lock(mut state ClosureLifetimeState, retain int) {
	keep := if retain < 0 { 0 } else { retain }
	if state.frames.len <= keep {
		return
	}
	reclaim_count := state.frames.len - keep
	mut cutoff := 0
	for i in 0 .. reclaim_count {
		frame := state.frames[i]
		closure_lifetime_release_records_no_lock(state.records, frame.start, frame.end)
		cutoff = frame.end
	}
	closure_lifetime_compact_no_lock(mut state, reclaim_count, cutoff)
}

fn closure_lifetime_compact_no_lock(mut state ClosureLifetimeState, reclaim_count int, cutoff int) {
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	state.frames.delete_many(0, reclaim_count)
	if cutoff > 0 {
		state.records.delete_many(0, cutoff)
		for mut frame in state.frames {
			frame.start -= cutoff
			frame.end -= cutoff
		}
	}
}

fn closure_ensure_initialized() {
	$if race ? {
		// The once-initialization locks a global mutex on every call; like the closure
		// allocator's mutex, it must not order the threads that create closures.
		racedisable()
		closure_init_once_platform()
		raceenable()
		return
	}
	closure_init_once_platform()
}

// new_lifetime creates a lifetime object for tracking closure callbacks created inside frames.
// Its bookkeeping is independent of the current arena. Callback data and captures
// retain their original allocation lifetimes; reclaim them before their arenas end.
pub fn new_lifetime() Lifetime {
	// The bookkeeping outlives any arena that's active (see closure_arena_pause).
	arena_h := closure_arena_pause()
	defer {
		closure_arena_resume(arena_h)
	}
	closure_ensure_initialized()
	state := new_closure_lifetime_state()
	return Lifetime{
		state:      state
		generation: state.generation
	}
}

// lifetime_state_allocs writes the number of allocated closure lifetime bookkeeping states to out.
@[if track_heap ?]
pub fn lifetime_state_allocs(out &u64) {
	closure_ensure_initialized()
	closure_mtx_lock_platform()
	unsafe {
		*out = g_closure.lifetime_state_allocs
	}
	closure_mtx_unlock_platform()
}

fn (mut lifetime Lifetime) begin_frame() !FrameToken {
	// The bookkeeping outlives any arena that's active (see closure_arena_pause).
	arena_h := closure_arena_pause()
	defer {
		closure_arena_resume(arena_h)
	}
	mut state := lifetime.ensure_state()!
	thread_id := closure_current_thread_id_platform()
	closure_mtx_lock_platform()
	err := closure_lifetime_error(state, lifetime.generation, thread_id)
	if err != '' {
		closure_mtx_unlock_platform()
		return error(err)
	}
	if state.active {
		closure_mtx_unlock_platform()
		return error('closure lifetime frames can not be nested')
	}
	if state.suspended > 0 {
		closure_mtx_unlock_platform()
		return error('closure lifetime frame while suspended')
	}
	if !isnil(active_closure_lifetime_no_lock(thread_id)) {
		closure_mtx_unlock_platform()
		return error('another closure lifetime is already active on this thread')
	}
	state.frame_generation++
	state.active = true
	state.frame_start = state.records.len
	state.frame_gen = state.frame_generation
	set_active_closure_lifetime_no_lock(thread_id, state)
	closure_mtx_unlock_platform()
	return FrameToken{
		state:            state
		thread_id:        thread_id
		state_generation: lifetime.generation
		generation:       state.frame_generation
	}
}

fn (mut lifetime Lifetime) end_frame(token FrameToken) ! {
	// The bookkeeping outlives any arena that's active (see closure_arena_pause).
	arena_h := closure_arena_pause()
	defer {
		closure_arena_resume(arena_h)
	}
	if isnil(token.state) {
		return error('invalid closure lifetime frame token')
	}
	mut state := token.state
	thread_id := closure_current_thread_id_platform()
	closure_mtx_lock_platform()
	err := closure_lifetime_error(state, token.state_generation, thread_id)
	if err != '' {
		closure_mtx_unlock_platform()
		return error(err)
	}
	if token.thread_id != thread_id || token.generation != state.frame_gen || !state.active {
		closure_mtx_unlock_platform()
		return error('invalid closure lifetime frame token')
	}
	previous_allocator := closure_allocator_begin()
	defer { closure_allocator_end(previous_allocator) }
	state.frames << ClosureLifetimeFrame{
		start: state.frame_start
		end:   state.records.len
	}
	state.active = false
	state.frame_start = 0
	state.frame_gen = 0
	set_active_closure_lifetime_no_lock(thread_id, unsafe { nil })
	closure_mtx_unlock_platform()
}

// frame runs work while tracking closure callbacks created by that work in this lifetime.
// The work callback itself is borrowed; only closures allocated while the frame is active
// are owned by the lifetime and later released by reclaim or dispose.
pub fn (mut lifetime Lifetime) frame(work fn ()) ! {
	token := lifetime.begin_frame()!
	mut ended := false
	defer {
		if !ended {
			lifetime.end_frame(token) or {}
		}
	}
	// Terminal panic can abort before scoped cleanup runs.
	work()
	lifetime.end_frame(token)!
	ended = true
}

// reclaim releases tracked closure callbacks from old frames while retaining the newest retain frames.
pub fn (mut lifetime Lifetime) reclaim(retain int) ! {
	// The bookkeeping outlives any arena that's active (see closure_arena_pause).
	arena_h := closure_arena_pause()
	defer {
		closure_arena_resume(arena_h)
	}
	mut state := lifetime.ensure_state()!
	thread_id := closure_current_thread_id_platform()
	closure_mtx_lock_platform()
	err := closure_lifetime_error(state, lifetime.generation, thread_id)
	if err != '' {
		closure_mtx_unlock_platform()
		return error(err)
	}
	if state.active {
		closure_mtx_unlock_platform()
		return error('closure lifetime reclaim while a frame is active')
	}
	closure_lifetime_reclaim_no_lock(mut state, retain)
	closure_mtx_unlock_platform()
}

// reclaim_all releases all tracked closure callbacks owned by this lifetime.
pub fn (mut lifetime Lifetime) reclaim_all() ! {
	lifetime.reclaim(0)!
}

// dispose releases all tracked closure callbacks and invalidates this lifetime.
pub fn (mut lifetime Lifetime) dispose() ! {
	// The bookkeeping outlives any arena that's active (see closure_arena_pause).
	arena_h := closure_arena_pause()
	defer {
		closure_arena_resume(arena_h)
	}
	mut state := lifetime.ensure_state()!
	thread_id := closure_current_thread_id_platform()
	closure_mtx_lock_platform()
	err := closure_lifetime_error(state, lifetime.generation, thread_id)
	if err != '' {
		closure_mtx_unlock_platform()
		return error(err)
	}
	if state.active {
		closure_mtx_unlock_platform()
		return error('closure lifetime dispose while a frame is active')
	}
	if state.suspended > 0 {
		closure_mtx_unlock_platform()
		return error('closure lifetime dispose while suspended')
	}
	closure_lifetime_reclaim_no_lock(mut state, 0)
	lifetime.state = unsafe { nil }
	lifetime.disposed = true
	closure_lifetime_recycle_state_no_lock(mut state)
	closure_mtx_unlock_platform()
}

// suspend runs work without tracking closure callbacks in the active frame of this lifetime.
// The work callback is borrowed and is not owned or released by the lifetime.
pub fn (mut lifetime Lifetime) suspend(work fn ()) ! {
	mut state := lifetime.ensure_state()!
	thread_id := closure_current_thread_id_platform()
	closure_mtx_lock_platform()
	err := closure_lifetime_error(state, lifetime.generation, thread_id)
	if err != '' {
		closure_mtx_unlock_platform()
		return error(err)
	}
	active := active_closure_lifetime_no_lock(thread_id)
	if !isnil(active) && active != state {
		closure_mtx_unlock_platform()
		return error('another closure lifetime is already active on this thread')
	}
	state.suspended++
	closure_mtx_unlock_platform()
	defer {
		closure_mtx_lock_platform()
		state.suspended--
		closure_mtx_unlock_platform()
	}
	work()
}

// untracked runs work without tracking closure callbacks in this lifetime.
// The work callback is borrowed and is not owned or released by the lifetime.
pub fn (mut lifetime Lifetime) untracked(work fn ()) ! {
	lifetime.suspend(work)!
}

// closure_alloc allocates executable memory pages for closures(INTERNAL COMPILER USE ONLY).
fn closure_alloc() {
	p := closure_alloc_platform()
	if isnil(p) {
		return
	}
	// Setup executable and guard pages
	x := unsafe { p + g_closure.v_page_size } // End of guard page
	mut remaining := g_closure.v_page_size / closure_size // Calculate slot count
	closure_register_page(x)
	g_closure.closure_ptr = x // Current allocation pointer
	g_closure.closure_cap = remaining // Remaining slot count

	if closure_has_static_templates() {
		// Every signed table reserves its first slot for the data accessor.
		g_closure.closure_ptr = unsafe { x + closure_size }
		g_closure.closure_cap--
	} else {
		for remaining > 0 {
			closure_write_template(x)
			remaining--
			unsafe { x += closure_size }
		}
		closure_memory_protect_platform(g_closure.closure_ptr, g_closure.v_page_size, .read_exec)
		$if freestanding && (linux || macos) && !native && (amd64 || arm64) {
			// Managed-slot validation reserves slot zero on every page. Keep later
			// pages consistent so lifetime reclamation can reuse all published slots.
			if g_closure.pages.next != unsafe { nil } {
				g_closure.closure_ptr = unsafe { &u8(g_closure.closure_ptr) + closure_size }
				g_closure.closure_cap--
			}
		}
	}
}

// closure_init initializes global closure subsystem(INTERNAL COMPILER USE ONLY).
fn closure_init() {
	$if freestanding && (freebsd || netbsd || dragonfly || solaris) {
		// These targets have no trampoline mapping. Defer initialization until a closure is used.
		return
	}
	closure_ensure_initialized()
}

fn closure_init_body() {
	// Determine system page size
	mut page_size := get_page_size_platform()
	g_closure.v_page_size = page_size // Store calculated size
	g_closure.next_generation = 0
	g_closure.free_lifetime_states = unsafe { nil }
	g_closure.next_lifetime_generation = 0
	g_closure.lifetime_state_allocs = 0

	// Initialize thread-safety lock
	closure_mtx_lock_init_platform()

	// Initial memory allocation
	closure_alloc()

	// The signed table already contains the accessor; writable pages install it
	// before global initialization publishes any executable callback.
	mut accessor := g_closure.closure_ptr
	if closure_has_static_templates() {
		accessor = unsafe { &u8(accessor) - closure_size }
	} else {
		unsafe {
			// Temporarily enable write access to executable memory
			closure_memory_protect_platform(g_closure.closure_ptr, page_size, .read_write)
			// Copy closure entry stub code
			vmemcpy(g_closure.closure_ptr, &closure_get_data_bytes[0], closure_get_data_bytes.len)
			// Re-normalize execution protection
			closure_memory_protect_platform(g_closure.closure_ptr, page_size, .read_exec)
		}
	}
	// Setup global closure handler pointer
	if is_ppc64() {
		mut desc := unsafe { &voidptr(&u8(g_closure.closure_ptr) - assumed_page_size) }
		unsafe {
			desc[0] = g_closure.closure_ptr
			desc[1] = nil
		}
		g_closure.closure_get_data = unsafe { ClosureGetDataFn(desc) }
	} else {
		g_closure.closure_get_data = unsafe { ClosureGetDataFn(accessor) }
	}

	if !closure_has_static_templates() {
		unsafe { g_closure.closure_ptr = &u8(g_closure.closure_ptr) + closure_size }
		g_closure.closure_cap--
	}
}

// closure_create creates closure objects at compile-time(INTERNAL COMPILER USE ONLY).
fn closure_create(func voidptr, data voidptr) voidptr {
	return closure_create_with_data(func, data, true)
}

// closure_create_with_data creates closure objects with explicit context ownership(INTERNAL COMPILER USE ONLY).
@[direct_array_access]
fn closure_create_with_data(func voidptr, data voidptr, owns_data bool) voidptr {
	return closure_create_with_data_and_drop(func, data, owns_data, unsafe { nil })
}

// closure_create_with_data_and_drop creates an owned closure context with type-aware cleanup(INTERNAL COMPILER USE ONLY).
@[direct_array_access]
fn closure_create_with_data_and_drop(func voidptr, data voidptr, owns_data bool, drop_data voidptr) voidptr {
	// The bookkeeping outlives any arena that's active (see closure_arena_pause).
	arena_h := closure_arena_pause()
	defer {
		closure_arena_resume(arena_h)
	}
	closure_ensure_initialized()
	closure_mtx_lock_platform()

	mut curr_closure := g_closure.free_closure_ptr
	if !isnil(curr_closure) {
		unsafe {
			mut p := closure_slot_meta(curr_closure)
			g_closure.free_closure_ptr = p[0]
		}
	} else {
		// Handle memory exhaustion
		if g_closure.closure_cap == 0 {
			closure_alloc() // Allocate new memory page
		}
		g_closure.closure_cap-- // Decrement slot counter

		// Claim current closure slot
		curr_closure = g_closure.closure_ptr
		unsafe {
			// Move to next available slot
			g_closure.closure_ptr = &u8(g_closure.closure_ptr) + closure_size
		}
	}
	unsafe {
		// Write closure metadata (data + function pointer)
		mut p := closure_slot_meta(curr_closure)
		if is_ppc64() {
			// ELFv1: guard page layout per slot:
			//   [0] desc[0] = thunk code address  <- returned as ELFv1 function pointer
			//   [1] desc[1] = nil (TOC unused; thunk loads real TOC from func descriptor)
			//   [2] userdata
			//   [3] func (V function descriptor pointer into .opd)
			p[0] = curr_closure
			p[1] = nil
			p[2] = data
			p[3] = func
		} else {
			p[0] = data // Stored closure context
			p[1] = func // Target function to execute
		}
	}
	closure_live_set(curr_closure, data, owns_data, drop_data)
	closure_lifetime_track_no_lock(curr_closure)
	closure_mtx_unlock_platform()

	// Return executable closure object
	return closure_return_ptr(curr_closure)
}

// closure_data returns the userdata pointer associated with a closure object.
@[direct_array_access]
fn closure_data(closure voidptr) voidptr {
	unsafe {
		mut p := closure_slot_meta(closure_exec_ptr(closure))
		$if ppc64 {
			return p[2]
		} $else {
			return p[0]
		}
	}
}

// Legacy compiler hook for one-shot local cleanup. Scoped lifetime reclaim uses generation checks.
@[direct_array_access]
fn closure_try_destroy(closure voidptr) {
	// The bookkeeping outlives any arena that's active (see closure_arena_pause).
	arena_h := closure_arena_pause()
	defer {
		closure_arena_resume(arena_h)
	}
	if isnil(closure) {
		return
	}
	closure_ensure_initialized()
	exec_ptr := closure_exec_ptr(closure)
	closure_mtx_lock_platform()
	closure_release_no_lock(exec_ptr, 0)
	closure_mtx_unlock_platform()
}

// ClosureArenaPause holds the arenas that closure_arena_pause popped,
// innermost first. Arenas nest without a limit, so the list grows as needed.
struct ClosureArenaPause {
mut:
	handles &voidptr = unsafe { nil }
	len     int
	cap     int
}

// closure_arena_pause pops every arena that's pushed on the thread (if any),
// so that the closure bookkeeping (which outlives them) isn't allocated in
// any of them. Popping only the innermost one would allocate in the one under
// it. The list is allocated with C.calloc and C.realloc, which no arena
// serves.
fn closure_arena_pause() voidptr {
	$if builtin_arena ? {
		if isnil(v_arena_current()) {
			return unsafe { nil }
		}
		mut paused := unsafe { &ClosureArenaPause(C.calloc(1, sizeof(ClosureArenaPause))) }
		for {
			h := v_arena_current()
			if isnil(h) {
				break
			}
			if paused.len == paused.cap {
				paused.cap = if paused.cap == 0 { 8 } else { paused.cap * 2 }
				paused.handles = unsafe { &voidptr(C.realloc(paused.handles, u64(paused.cap) * sizeof(voidptr))) }
				if isnil(paused.handles) {
					panic('closure: out of memory pausing arenas')
				}
			}
			unsafe { v_arena_pop(h) }
			unsafe {
				paused.handles[paused.len] = h
			}
			paused.len++
		}
		return paused
	}
	return unsafe { nil }
}

// closure_arena_resume pushes the arenas that closure_arena_pause popped.
fn closure_arena_resume(h voidptr) {
	$if builtin_arena ? {
		if !isnil(h) {
			mut paused := unsafe { &ClosureArenaPause(h) }
			for i := paused.len - 1; i >= 0; i-- {
				unsafe { v_arena_push(paused.handles[i]) }
			}
			unsafe {
				C.free(paused.handles)
				C.free(paused)
			}
		}
	}
}
