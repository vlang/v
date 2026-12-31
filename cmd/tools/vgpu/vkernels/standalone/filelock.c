// Export the V filelock bindings from a separate object. Only the C
// toolchain processes the implementation included by lib_nix.c.v.
#include <stdint.h>
#include <fcntl.h>
#include <sys/file.h>
#include <unistd.h>

#define v_filelock_lock vgpu_native_lock
#define v_filelock_unlock vgpu_native_unlock
#include "vlib/os/filelock/filelock_helpers.h"
#undef v_filelock_lock
#undef v_filelock_unlock

int v_filelock_lock(int fd, int exclusive, int immediate, uint64_t start, uint64_t length) {
    return vgpu_native_lock(fd, exclusive, immediate, start, length);
}

int v_filelock_unlock(int fd, uint64_t start, uint64_t length) {
    return vgpu_native_unlock(fd, start, length);
}
