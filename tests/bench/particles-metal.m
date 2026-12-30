/* Standalone macOS timing probe. All columns are already in shared Metal buffers. */
#import <Foundation/Foundation.h>
#import <Metal/Metal.h>
#include <time.h>

static double now(void)
{
    return clock_gettime_nsec_np(CLOCK_MONOTONIC_RAW) * 1e-9;
}

int main(void)
{
    @autoreleasepool {
        id<MTLDevice> device = MTLCreateSystemDefaultDevice();
        if (!device) {
            fprintf(stderr, "No Metal device available\n");
            return 1;
        }
        printf("%s\n", device.name.UTF8String);
        NSError *error = nil;
        NSString *source =
            @"#include <metal_stdlib>\n"
             "kernel void update(device float *x [[buffer(0)]],"
             "device const float *v [[buffer(1)]], uint i [[thread_position_in_grid]])"
             "{ x[i] += 0.5f * v[i]; }";
        id<MTLLibrary> lib = [device newLibraryWithSource:source options:nil error:&error];
        if (!lib) {
            NSLog(@"%@", error);
            return 1;
        }
        id<MTLComputePipelineState> pipeline =
            [device newComputePipelineStateWithFunction:[lib newFunctionWithName:@"update"]
                                                  error:&error];
        id<MTLCommandQueue> queue = [device newCommandQueue];
        if (!pipeline || !queue) {
            NSLog(@"%@", error);
            return 1;
        }
        enum { n = 131072, passes = 1024, warmup = 32 };
        id<MTLBuffer> buffers[3];
        for (int i = 0; i < 3; i++) {
            buffers[i] = [device newBufferWithLength:n * sizeof(float)
                                             options:MTLResourceStorageModeShared];
            if (!buffers[i]) {
                return 1;
            }
        }
        float *x = buffers[0].contents, *v = buffers[1].contents, *w = buffers[2].contents;
        for (int group = 1; group <= passes; group *= 32) {
            for (size_t i = 0; i < n; i++) {
                x[i] = ((int)((37 * i) % 65521) - 32760) / 127.0f;
                v[i] = ((int)((48271ULL * i) % 65521) - 32760) / 4093.0f;
                w[i] = v[i] + 0.375f;
            }
            double gpu = 0, start = 0;
            for (int r = 0; r < passes + warmup; r += (r < warmup && group > warmup ? warmup : group)) {
                @autoreleasepool {
                    if (r == warmup) {
                        start = now();
                    }
                    id<MTLCommandBuffer> cmd = [queue commandBuffer];
                    id<MTLComputeCommandEncoder> enc = [cmd computeCommandEncoder];
                    [enc setComputePipelineState:pipeline];
                    [enc setBuffer:buffers[0] offset:0 atIndex:0];
                    int count = r < warmup && group > warmup ? warmup : group;
                    for (int j = 0; j < count; j++) {
                        if (j % warmup == 0) {
                            [enc setBuffer:buffers[1 + ((r + j) / warmup) % 2] offset:0 atIndex:1];
                        }
                        [enc dispatchThreads:MTLSizeMake(n, 1, 1)
                       threadsPerThreadgroup:MTLSizeMake(256, 1, 1)];
                    }
                    [enc endEncoding];
                    [cmd commit];
                    [cmd waitUntilCompleted];
                    if (cmd.status != MTLCommandBufferStatusCompleted) {
                        NSLog(@"%@", cmd.error);
                        return 1;
                    }
                    if (r >= warmup) {
                        gpu += cmd.GPUEndTime - cmd.GPUStartTime;
                    }
                }
            }
            double elapsed = now() - start, checksum = 0;
            for (size_t i = 0; i < n; i++) {
                float p = ((int)((37 * i) % 65521) - 32760) / 127.0f;
                for (int r = 0; r < passes + warmup; r++) {
                    p += 0.5f * ((r / warmup) % 2 ? w[i] : v[i]);
                }
                if (p != x[i]) {
                    fprintf(stderr, "Mismatch at %zu\n", i);
                    return 1;
                }
                checksum += x[i];
            }
            printf("%d dispatches per wait, %.3f us/pass wall, %.3f us/pass GPU, %.6f sum\n",
                   group, elapsed * 1e6 / passes, gpu * 1e6 / passes, checksum);
        }
    }
    return 0;
}
