#import <Foundation/Foundation.h>
#import <Metal/Metal.h>

// The bridge owns Metal resources only. All compiler state stays in GPU buffers
// across dispatches, including the object layout and the first error location.
typedef struct {
    id<MTLCommandQueue> queue;
    id<MTLComputePipelineState> pipelines[5];
    id<MTLBuffer> buffers[7];
} VGPUContext;

static int vgpu_prepare(VGPUContext *ctx, NSString *shader, const char *const *names, char *message) {
    @autoreleasepool {
        id<MTLDevice> gpu = MTLCreateSystemDefaultDevice();
        if (!gpu) {
            snprintf(message, 4096, "no Metal device");
            return 0;
        }
        NSError *error = nil;
        id<MTLLibrary> lib = [gpu newLibraryWithSource:shader options:nil error:&error];
        if (!lib) {
            snprintf(message, 4096, "Metal shader: %s", error.localizedDescription.UTF8String);
            return 0;
        }
        for (unsigned i = 0; i < 5; i++) {
            id<MTLFunction> fn = [lib newFunctionWithName:@(names[i])];
            id<MTLComputePipelineState> pipeline =
                fn ? [gpu newComputePipelineStateWithFunction:fn error:&error] : nil;
            if (!pipeline) {
                snprintf(message, 4096, "Metal pipeline %s: %s", names[i],
                         error ? error.localizedDescription.UTF8String : "unavailable");
                return 0;
            }
            ctx->pipelines[i] = pipeline;
        }
        ctx->queue = [gpu newCommandQueue];
        if (!ctx->queue) {
            snprintf(message, 4096, "cannot create Metal command queue");
            return 0;
        }
        return 1;
    }
}

static int vgpu_submit(VGPUContext *ctx, const char *root, const unsigned char *source,
                       const unsigned *files, const unsigned *sizes,
                       const unsigned *threads, unsigned *result,
                       char *message) {
    @autoreleasepool {
        id<MTLDevice> gpu = ctx->queue.device;
        // Append the NUL-terminated compiler root after the last file sentinel.
        // It is input metadata, outside all lexed spans and source diagnostics.
        size_t root_size = strlen(root) + 1;
        // Each submission waits for completion. The next import pass can
        // overwrite the inputs and reuse scratch without an in-flight reader.
        id<MTLBuffer> __strong *buffers = ctx->buffers;
        for (int i = 0; i < 7; i++) {
            NSUInteger required = sizes[i] + (i == 0 ? root_size : 0);
            NSUInteger previous = buffers[i].length;
            if (previous >= required) continue;
            // Round to whole pages. On growth allow some space for
            // further imports, bounded to one MiB per buffer.
            NSUInteger capacity = MAX(required, previous + MIN(previous / 4, 1u << 20));
            capacity = NSRoundUpToMultipleOfPageSize(capacity);
            buffers[i] = nil;
            buffers[i] = [gpu newBufferWithLength:capacity options:MTLResourceStorageModeShared];
            if (!buffers[i] && capacity > required)
                buffers[i] = [gpu newBufferWithLength:required options:MTLResourceStorageModeShared];
            if (!buffers[i]) {
                snprintf(message, 4096, "cannot allocate Metal buffer %d", i);
                return 0;
            }
        }
        memcpy(buffers[0].contents, source, sizes[0]);
        memcpy((unsigned char *)buffers[0].contents + sizes[0], root, root_size);
        memcpy(buffers[1].contents, files, sizes[1]);
        unsigned *state = buffers[2].contents;
        memcpy(state, result, sizes[2]);
        id<MTLCommandBuffer> cmd = [ctx->queue commandBuffer];
        for (unsigned i = 0; i < 5; i++) {
            id<MTLComputePipelineState> pipeline = ctx->pipelines[i];
            id<MTLComputeCommandEncoder> encoder = [cmd computeCommandEncoder];
            if (!encoder) {
                snprintf(message, 4096, "cannot create Metal encoder for pass %u", i);
                return 0;
            }
            [encoder setComputePipelineState:pipeline];
            for (int j = 0; j < 7; j++) [encoder setBuffer:buffers[j] offset:0 atIndex:j];
            NSUInteger width = MIN(threads[i], pipeline.threadExecutionWidth);
            [encoder dispatchThreads:MTLSizeMake(threads[i], 1, 1)
               threadsPerThreadgroup:MTLSizeMake(width, 1, 1)];
            [encoder endEncoding];
        }
        [cmd commit];
        [cmd waitUntilCompleted];
        if (cmd.status != MTLCommandBufferStatusCompleted) {
            snprintf(message, 4096, "Metal dispatch failed: %s", cmd.error.localizedDescription.UTF8String);
            return 0;
        }
        memcpy(result, state, sizes[2]);
        if (!result[0]) {
            size_t length = result[2] + (size_t)result[1] * 8;
            if (length > sizes[6]) {
                snprintf(message, 4096, "invalid object and link input size");
                return 0;
            }
        }
        return 1;
    }
}

// The bootstrap driver owns one context per compilation, including all
// import retries. Clear its strong references before releasing the storage.
static void vgpu_close(VGPUContext *ctx) {
    *ctx = (VGPUContext){};
    free(ctx);
}

static VGPUContext *vgpu_start(const char *shader, char *message) {
    const char *names[] = {"lex_files", "index_functions", "compile_functions",
                           "layout_object", "write_object"};
    @autoreleasepool {
        VGPUContext *ctx = calloc(1, sizeof *ctx);
        if (!ctx) {
            snprintf(message, 4096, "cannot allocate Metal context");
            return NULL;
        }
        if (vgpu_prepare(ctx, @(shader), names, message)) return ctx;
        vgpu_close(ctx);
        return NULL;
    }
}

static const unsigned char *vgpu_output(const VGPUContext *ctx) {
    return ctx->buffers[6].contents;
}
