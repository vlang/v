// A minimal freestanding program for Linux amd64: no C library, no garbage
// collector, and V's bare runtime provides the process entry point, the
// syscalls and the allocator. Build and run it with the commands in README.md.
fn main() {
	println('hello from freestanding V')
}
