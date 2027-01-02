#include <mach/mach.h>
#include <mach/mach_vm.h>

@[typedef]
struct C.task_t {}

fn C.mach_task_self() C.task_t
fn C.mach_vm_allocate(target C.task_t, address &u64, size u64, flags int) int
fn C.mach_vm_deallocate(target C.task_t, address u64, size u64) int
fn C.mach_vm_remap(target C.task_t, address &u64, size u64, mask u64, flags int, source C.task_t, source_address u64, copy int, current_protection &int, max_protection &int, inheritance u32) int

const count = 1024
const word = sizeof(u64)
const words = 4 * sizeof(u32)
const bits = 8 * int(sizeof(u32))

fn take(n uint) int {
	return int(n)
}

fn take32(n u32) int {
	return int(n)
}

fn take64(n u64) int {
	return int(n)
}

fn buffer(n int) &u8 {
	return if n > 0 { vcalloc_noscan(n) } else { &u8(nil) }
}

// Copy-on-write memory. The call has arguments on the stack.
fn snapshot(source u64, bytes u64) u64 {
	task := C.mach_task_self()
	mut address := u64(0)
	if C.mach_vm_allocate(task, &address, bytes, C.VM_FLAGS_ANYWHERE) != 0 {
		return 1
	}
	mut current := 0
	mut max := 0
	if C.mach_vm_remap(task, &address, bytes, 0, C.VM_FLAGS_FIXED | C.VM_FLAGS_OVERWRITE, task,
		source, 1, &current, &max, u32(C.VM_INHERIT_NONE)) != 0 {
		return 2
	}
	println('${current} ${max}')
	return address
}

fn main() {
	println(take(sizeof(u64)))
	println(take(4 * sizeof(voidptr)))
	println(take(count * sizeof(voidptr)))
	println(take32(sizeof(u16)) + take64(sizeof(u32)))
	println(take32(word) + take(words) + bits)
	n := 3
	println(take(uint(n) * sizeof(u32)))
	println(int(sizeof(f64)) - 20)
	println(isnil(buffer(0)))
	println(unsafe { buffer(5)[4] })
	mut a := u64(0)
	println(C.mach_vm_allocate(C.mach_task_self(), &a, 65536, C.VM_FLAGS_ANYWHERE))
	mut p := unsafe { &u64(voidptr(a)) }
	unsafe {
		p[5] = 77
	}
	b := snapshot(a, 65536)
	q := unsafe { &u64(voidptr(b)) }
	unsafe {
		p[5] = 78
	}
	println(unsafe { q[5] })
	println(C.mach_vm_deallocate(C.mach_task_self(), b, 65536))
}
