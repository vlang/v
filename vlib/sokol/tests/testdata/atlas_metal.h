#pragma once
#import <Metal/Metal.h>

static inline void *atlas_test_device(void) {
    return (__bridge_retained void *)MTLCreateSystemDefaultDevice();
}

static inline void atlas_test_release_device(void *device) {
    CFRelease(device);
}
