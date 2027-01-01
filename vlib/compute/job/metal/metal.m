#import <Foundation/Foundation.h>
#import <Metal/Metal.h>

#include <stdlib.h>
#include <string.h>

// The bridge owns Metal resources only. Host buffers are copied into
// MTLResourceStorageModeShared buffers, the state buffer is bound at
// index n, staged textures at n+1..n+tex_count, and sampler states at
// n+1+tex_count.. . Their contents are copied back into the caller's
// state array on success.
int compute_job_launch(const char *shader, const char *entry, int n,
                       const unsigned char **data, const unsigned *sizes,
                       const unsigned *threads, unsigned *state, char *message,
                       int tex_count, const unsigned char **tex_data,
                       const unsigned *tex_sizes, const unsigned *tex_meta,
                       int sampler_count, const unsigned *sampler_meta) {
    @autoreleasepool {
        id<MTLBuffer> *buffers = NULL;
        id<MTLTexture> *textures = NULL;
        id<MTLSamplerState> *samplers = NULL;
        id<MTLBuffer> state_buffer = nil;
        id<MTLDevice> gpu = nil;

        if (!shader || !entry || !data || !sizes || !threads || !state || !message) {
            snprintf(message, 4096, "compute_job_launch: null argument");
            return 0;
        }
        if (n <= 0) {
            snprintf(message, 4096, "compute_job_launch: no buffers");
            return 0;
        }
        for (int i = 0; i < n; i++) {
            if (sizes[i] == 0 || !data[i]) {
                snprintf(message, 4096, "compute_job buffer %d is empty", i);
                return 0;
            }
        }
        for (int i = 0; i < 3; i++) {
            if (threads[i] < 1) {
                snprintf(message, 4096, "compute_job threads must be at least 1");
                return 0;
            }
        }
        if (tex_count < 0 || sampler_count < 0 ||
            (tex_count > 0 && (!tex_data || !tex_sizes || !tex_meta)) ||
            (sampler_count > 0 && !sampler_meta)) {
            snprintf(message, 4096, "compute_job_launch: invalid resource arrays");
            return 0;
        }

        gpu = MTLCreateSystemDefaultDevice();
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
        buffers = calloc((size_t)n, sizeof(id<MTLBuffer>));
        textures = calloc((size_t)(tex_count > 0 ? tex_count : 1), sizeof(id<MTLTexture>));
        samplers = calloc((size_t)(sampler_count > 0 ? sampler_count : 1), sizeof(id<MTLSamplerState>));
        if (!buffers || !textures || !samplers) {
            snprintf(message, 4096, "cannot allocate Metal resource arrays");
            goto fail;
        }
        for (int i = 0; i < n; i++) {
            buffers[i] = [gpu newBufferWithLength:sizes[i]
                                          options:MTLResourceStorageModeShared];
            if (!buffers[i]) {
                snprintf(message, 4096, "cannot allocate Metal buffer %d", i);
                goto fail;
            }
            memcpy(buffers[i].contents, data[i], sizes[i]);
        }
        state_buffer = [gpu newBufferWithLength:4096
                                        options:MTLResourceStorageModeShared];
        if (!state_buffer) {
            snprintf(message, 4096, "cannot allocate Metal state buffer");
            goto fail;
        }
        memset(state_buffer.contents, 0, 4096);

        for (int t = 0; t < tex_count; t++) {
            unsigned w = tex_meta[t * 4];
            unsigned h = tex_meta[t * 4 + 1];
            unsigned format = tex_meta[t * 4 + 2];
            MTLPixelFormat pixel_format;
            unsigned bytes_per_texel;
            if (format == 1) {
                pixel_format = MTLPixelFormatRGBA32Float;
                bytes_per_texel = 16;
            } else if (format == 2) {
                pixel_format = MTLPixelFormatR32Uint;
                bytes_per_texel = 4;
            } else {
                pixel_format = MTLPixelFormatRGBA8Unorm;
                bytes_per_texel = 4;
            }
            if (w == 0 || h == 0 || !tex_data[t] ||
                tex_sizes[t] != w * h * bytes_per_texel) {
                snprintf(message, 4096, "Metal texture %d has invalid data or size", t);
                goto fail;
            }
            MTLTextureDescriptor *desc =
                [MTLTextureDescriptor texture2DDescriptorWithPixelFormat:pixel_format
                                                                   width:w
                                                                  height:h
                                                               mipmapped:NO];
            desc.usage = MTLTextureUsageShaderRead | MTLTextureUsageShaderWrite;
            textures[t] = [gpu newTextureWithDescriptor:desc];
            if (!textures[t]) {
                snprintf(message, 4096, "cannot allocate Metal texture %d", t);
                goto fail;
            }
            [textures[t] replaceRegion:MTLRegionMake2D(0, 0, w, h)
                           mipmapLevel:0
                             withBytes:tex_data[t]
                           bytesPerRow:(NSUInteger)(w * bytes_per_texel)];
        }
        for (int s = 0; s < sampler_count; s++) {
            unsigned filter = sampler_meta[s * 2];
            unsigned address = sampler_meta[s * 2 + 1];
            MTLSamplerDescriptor *desc = [[MTLSamplerDescriptor alloc] init];
            MTLSamplerMinMagFilter mf = filter == 0 ? MTLSamplerMinMagFilterNearest
                                                    : MTLSamplerMinMagFilterLinear;
            desc.minFilter = mf;
            desc.magFilter = mf;
            MTLSamplerAddressMode am = MTLSamplerAddressModeClampToEdge;
            if (address == 1) am = MTLSamplerAddressModeRepeat;
            else if (address == 2) am = MTLSamplerAddressModeMirrorRepeat;
            desc.sAddressMode = am;
            desc.tAddressMode = am;
            samplers[s] = [gpu newSamplerStateWithDescriptor:desc];
            if (!samplers[s]) {
                snprintf(message, 4096, "cannot allocate Metal sampler %d", s);
                goto fail;
            }
        }

        id<MTLFunction> fn = [lib newFunctionWithName:@(entry)];
        if (!fn) {
            snprintf(message, 4096, "Metal function %s unavailable", entry);
            goto fail;
        }
        id<MTLComputePipelineState> pipeline =
            [gpu newComputePipelineStateWithFunction:fn error:&error];
        if (!pipeline) {
            snprintf(message, 4096, "Metal pipeline %s: %s", entry,
                     error ? error.localizedDescription.UTF8String : "unavailable");
            goto fail;
        }
        id<MTLCommandQueue> queue = [gpu newCommandQueue];
        id<MTLCommandBuffer> cmd = queue ? [queue commandBuffer] : nil;
        id<MTLComputeCommandEncoder> encoder = cmd ? [cmd computeCommandEncoder] : nil;
        if (!queue || !cmd || !encoder) {
            snprintf(message, 4096, "Metal command encoder unavailable");
            goto fail;
        }
        [encoder setComputePipelineState:pipeline];
        for (int i = 0; i < n; i++) {
            [encoder setBuffer:buffers[i] offset:0 atIndex:(NSUInteger)i];
        }
        [encoder setBuffer:state_buffer offset:0 atIndex:(NSUInteger)n];
        for (int t = 0; t < tex_count; t++) {
            [encoder setTexture:textures[t] atIndex:(NSUInteger)(n + 1 + t)];
        }
        for (int s = 0; s < sampler_count; s++) {
            [encoder setSamplerState:samplers[s]
                             atIndex:(NSUInteger)(n + 1 + tex_count + s)];
        }
        NSUInteger width = MIN(pipeline.threadExecutionWidth, threads[0]);
        [encoder dispatchThreads:MTLSizeMake(threads[0], threads[1], threads[2])
           threadsPerThreadgroup:MTLSizeMake(width, 1, 1)];
        [encoder endEncoding];
        [cmd commit];
        [cmd waitUntilCompleted];
        if (cmd.status != MTLCommandBufferStatusCompleted) {
            snprintf(message, 4096, "Metal dispatch failed: %s",
                     cmd.error ? cmd.error.localizedDescription.UTF8String : "unavailable");
            goto fail;
        }
        memcpy(state, state_buffer.contents, 4096);
        free(buffers);
        free(textures);
        free(samplers);
        return 1;
fail:
        free(buffers);
        free(textures);
        free(samplers);
        return 0;
    }
}
