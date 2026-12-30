#import <Foundation/Foundation.h>
#import <Metal/Metal.h>

// Each synchronous caller owns its queue and scratch buffers. Keep one
// shader per thread so unrelated builds never race on shared storage.
@interface VGPUContext : NSObject {
@public
    NSString *source, *passes[5];
    id<MTLCommandQueue> queue;
    id<MTLComputePipelineState> pipelines[5];
    id<MTLBuffer> buffers[7];
}
@end
@implementation VGPUContext
@end

static VGPUContext *vgpu_context(NSString *shader, NSData *library, const char *const *names,
                                 char *message) {
    NSMutableDictionary *cache = NSThread.currentThread.threadDictionary;
    NSString *key = @"vlang.vgpu.context";
    VGPUContext *ctx = cache[key];
    if (ctx && [ctx->source isEqualToString:shader]) {
        BOOL same = YES;
        for (unsigned i = 0; i < 5; i++)
            if (![ctx->passes[i] isEqualToString:@(names[i])]) same = NO;
        if (same) return ctx;
    }
    id<MTLDevice> gpu = MTLCreateSystemDefaultDevice();
    if (!gpu) {
        snprintf(message, 4096, "no Metal device");
        return nil;
    }
    NSError *error = nil;
    id<MTLLibrary> lib = nil;
    if (library.length) {
        dispatch_data_t data = dispatch_data_create(library.bytes, library.length, NULL,
                                                    DISPATCH_DATA_DESTRUCTOR_DEFAULT);
        lib = [gpu newLibraryWithData:data error:&error];
    }
    // Older SDKs and Command Line Tools installations may lack the offline compiler.
    if (!lib) lib = [gpu newLibraryWithSource:shader options:nil error:&error];
    if (!lib) {
        snprintf(message, 4096, "Metal shader: %s", error.localizedDescription.UTF8String);
        return nil;
    }
    ctx = [VGPUContext new];
    ctx->source = shader;
    ctx->queue = [gpu newCommandQueue];
    if (!ctx->queue) {
        snprintf(message, 4096, "cannot allocate Metal queue");
        return nil;
    }
    for (unsigned i = 0; i < 5; i++) {
        ctx->passes[i] = @(names[i]);
        id<MTLFunction> fn = [lib newFunctionWithName:ctx->passes[i]];
        ctx->pipelines[i] = fn ? [gpu newComputePipelineStateWithFunction:fn error:&error] : nil;
        if (!ctx->pipelines[i]) {
            snprintf(message, 4096, "Metal pipeline %s: %s", names[i],
                     error ? error.localizedDescription.UTF8String : "unavailable");
            return nil;
        }
    }
    cache[key] = ctx;
    return ctx;
}

// The bridge owns Metal resources only. All compiler state stays in GPU buffers
// across dispatches, including the object layout and the first error location.
static int vgpu_submit(NSString *shader, NSData *library, const char *const *names, const char *root,
                         const unsigned char *source,
                         const unsigned *files, const unsigned *sizes,
                         const unsigned *threads, unsigned *result,
                         unsigned char *object, char *message) {
    @autoreleasepool {
        VGPUContext *ctx = vgpu_context(shader, library, names, message);
        if (!ctx) return 0;
        id<MTLDevice> gpu = ctx->queue.device;
        // Append the NUL-terminated compiler root after the last file sentinel.
        // It is input metadata, outside all lexed spans and source diagnostics.
        size_t root_size = strlen(root) + 1;
        id<MTLBuffer> buffers[7];
        for (int i = 0; i < 7; i++) {
            NSUInteger needed = sizes[i] + (i == 0 ? root_size : 0);
            // Grow small buffers in pages. Don't retain large one-off allocations.
            if (ctx->buffers[i].length < needed) {
                NSUInteger length = (needed + 4095) & ~(NSUInteger)4095;
                buffers[i] = [gpu newBufferWithLength:length options:MTLResourceStorageModeShared];
                if (length <= 16 * 1024 * 1024) ctx->buffers[i] = buffers[i];
            } else buffers[i] = ctx->buffers[i];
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
                snprintf(message, 4096, "cannot encode Metal pass %s", names[i]);
                return 0;
            }
            [encoder setComputePipelineState:pipeline];
            for (int j = 0; j < 7; j++) [encoder setBuffer:buffers[j] offset:0 atIndex:j];
            // Indexing and layout share scratch data within a single group.
            NSUInteger count = threads[i];
            if (i == 1 || i == 3) count = MIN(count, MIN(32u, pipeline.maxTotalThreadsPerThreadgroup));
            NSUInteger width = (i == 1 || i == 3) ? count : MIN(count, pipeline.threadExecutionWidth);
            [encoder dispatchThreads:MTLSizeMake(count, 1, 1)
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
        if (!result[0] || result[0] == 16) {
            size_t length = result[0] == 16 ? (size_t)result[7] * 12 :
                            result[2] + (size_t)result[1] * 8;
            if (length > sizes[6]) {
                snprintf(message, 4096, "invalid object and link input size");
                return 0;
            }
            memcpy(object, buffers[6].contents, length);
        }
        return 1;
    }
}

static int vgpu_dispatch(const char *shader, const char *root, const unsigned char *source,
                         const unsigned *files, const unsigned *sizes,
                         const unsigned *threads, unsigned *result,
                         unsigned char *object, char *message) {
    const char *names[] = {"lex_files", "index_functions", "compile_functions",
                           "layout_object", "write_object"};
    @autoreleasepool {
        return vgpu_submit(@(shader), nil, names, root, source, files, sizes, threads, result, object, message);
    }
}
