#import <Foundation/Foundation.h>
#import <Metal/Metal.h>

#include <stdlib.h>
#include <string.h>

// The bridge owns Metal resources only. Host buffers are copied into
// MTLResourceStorageModeShared buffers, the state buffer is bound at
// index n (after all data buffers), and its contents are copied back
// into the caller's state array on success.
int compute_job_launch(const char *shader, const char *entry, int n,
                       const unsigned char **data, const unsigned *sizes,
                       const unsigned *threads, unsigned *state, char *message) {
    @autoreleasepool {
        if (!shader || !entry || !data || !sizes || !threads || !state || !message) {
            snprintf(message, 4096, "compute_job_launch: null argument");
            return 0;
        }
        if (n <= 0) {
            snprintf(message, 4096, "compute_job_launch: no buffers");
            return 0;
        }
        for (int i = 0; i < n; i++) {
            if (sizes[i] == 0) {
                snprintf(message, 4096, "compute_job buffer %d has zero size", i);
                return 0;
            }
            if (!data[i]) {
                snprintf(message, 4096, "compute_job buffer %d has no data", i);
                return 0;
            }
        }
        for (int i = 0; i < 3; i++) {
            if (threads[i] < 1) {
                snprintf(message, 4096, "compute_job threads must be at least 1");
                return 0;
            }
        }
        id<MTLDevice> gpu = MTLCreateSystemDefaultDevice();
        if (!gpu) {
            snprintf(message, 4096, "no Metal device");
            return 0;
        }
        NSError *error = nil;
        id<MTLLibrary> lib = [gpu newLibraryWithSource:@(shader) options:nil error:&error];
        if (!lib) {
            snprintf(message, 4096, "Metal shader: %s",
                     error ? error.localizedDescription.UTF8String : "unavailable");
            return 0;
        }
        id<MTLBuffer> *buffers = calloc((size_t)n, sizeof(id<MTLBuffer>));
        if (!buffers) {
            snprintf(message, 4096, "cannot allocate Metal buffer array");
            return 0;
        }
        for (int i = 0; i < n; i++) {
            buffers[i] = [gpu newBufferWithLength:sizes[i]
                                          options:MTLResourceStorageModeShared];
            if (!buffers[i]) {
                snprintf(message, 4096, "cannot allocate Metal buffer %d", i);
                free(buffers);
                return 0;
            }
            memcpy(buffers[i].contents, data[i], sizes[i]);
        }
        id<MTLBuffer> state_buffer = [gpu newBufferWithLength:4096
                                                       options:MTLResourceStorageModeShared];
        if (!state_buffer) {
            snprintf(message, 4096, "cannot allocate Metal state buffer");
            free(buffers);
            return 0;
        }
        memset(state_buffer.contents, 0, 4096);
        id<MTLFunction> fn = [lib newFunctionWithName:@(entry)];
        if (!fn) {
            snprintf(message, 4096, "Metal function %s unavailable", entry);
            free(buffers);
            return 0;
        }
        id<MTLComputePipelineState> pipeline =
            [gpu newComputePipelineStateWithFunction:fn error:&error];
        if (!pipeline) {
            snprintf(message, 4096, "Metal pipeline %s: %s", entry,
                     error ? error.localizedDescription.UTF8String : "unavailable");
            free(buffers);
            return 0;
        }
        id<MTLCommandQueue> queue = [gpu newCommandQueue];
        id<MTLCommandBuffer> cmd = queue ? [queue commandBuffer] : nil;
        id<MTLComputeCommandEncoder> encoder = cmd ? [cmd computeCommandEncoder] : nil;
        if (!queue || !cmd || !encoder) {
            snprintf(message, 4096, "Metal command encoder unavailable");
            free(buffers);
            return 0;
        }
        [encoder setComputePipelineState:pipeline];
        for (int i = 0; i < n; i++) {
            [encoder setBuffer:buffers[i] offset:0 atIndex:(NSUInteger)i];
        }
        [encoder setBuffer:state_buffer offset:0 atIndex:(NSUInteger)n];
        NSUInteger width = MIN(pipeline.threadExecutionWidth, threads[0]);
        [encoder dispatchThreads:MTLSizeMake(threads[0], threads[1], threads[2])
           threadsPerThreadgroup:MTLSizeMake(width, 1, 1)];
        [encoder endEncoding];
        [cmd commit];
        [cmd waitUntilCompleted];
        if (cmd.status != MTLCommandBufferStatusCompleted) {
            snprintf(message, 4096, "Metal dispatch failed: %s",
                     cmd.error ? cmd.error.localizedDescription.UTF8String : "unavailable");
            free(buffers);
            return 0;
        }
        memcpy(state, state_buffer.contents, 4096);
        free(buffers);
        return 1;
    }
}
