#import <Foundation/Foundation.h>
#import <Metal/Metal.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

static NSString *const shader =
    @"#include <metal_stdlib>\n"
     "#include <metal_raytracing>\n"
     "using namespace metal;\n"
     "using namespace raytracing;\n"
     "kernel void trace(primitive_acceleration_structure scene [[buffer(0)]],\n"
     "                  device float *distances [[buffer(1)]],\n"
     "                  uint2 pixel [[thread_position_in_grid]],\n"
     "                  uint2 size [[threads_per_grid]]) {\n"
     "    // Stay inside the bounding box while straddling the diagonal x + y = 1.\n"
     "    bool inside = ((pixel.x ^ pixel.y) & 1u) == 0u;\n"
     "    float2 uv = float2(pixel) / float2(size);\n"
     "    ray r(float3(0.5f + uv.x * 0.125f,\n"
     "                 (inside ? 0.125f : 0.75f) + uv.y * 0.125f, 0.0f),\n"
     "          float3(0.0f, 0.0f, 1.0f), 0.001f, 2.0f);\n"
     "    intersector<triangle_data> isect;\n"
     "    isect.assume_geometry_type(geometry_type::triangle);\n"
     "    auto hit = isect.intersect(r, scene);\n"
     "    distances[pixel.y * size.x + pixel.x] =\n"
     "        hit.type == intersection_type::triangle ? hit.distance : -1.0f;\n"
     "}\n";

static void require(BOOL ok, NSString *message, NSError *error) {
    if (!ok) {
        fprintf(stderr, "%s%s%s\n", message.UTF8String, error ? ": " : "",
                error ? error.localizedDescription.UTF8String : "");
        exit(EXIT_FAILURE);
    }
}

static void submit(id<MTLCommandBuffer> command) {
    [command commit];
    [command waitUntilCompleted];
    require(command.status == MTLCommandBufferStatusCompleted, @"Metal submission failed", command.error);
}

static id<MTLAccelerationStructure> buildTriangle(id<MTLDevice> device, id<MTLCommandQueue> queue) {
    const float vertices[] = {0, 0, 1, 1, 0, 1, 0, 1, 1};
    id<MTLBuffer> vertexBuffer = [device newBufferWithBytes:vertices length:sizeof(vertices)
                                                  options:MTLResourceStorageModeShared];
    require(vertexBuffer != nil, @"Allocate vertex buffer", nil);
    MTLAccelerationStructureTriangleGeometryDescriptor *triangle =
        [MTLAccelerationStructureTriangleGeometryDescriptor descriptor];
    triangle.triangleCount = 1;
    triangle.vertexBuffer = vertexBuffer;
    triangle.vertexStride = 3 * sizeof(float);
    triangle.opaque = YES;
    MTLPrimitiveAccelerationStructureDescriptor *descriptor = [MTLPrimitiveAccelerationStructureDescriptor descriptor];
    descriptor.geometryDescriptors = @[triangle];
    MTLAccelerationStructureSizes sizes = [device accelerationStructureSizesWithDescriptor:descriptor];
    id<MTLAccelerationStructure> scene = [device newAccelerationStructureWithSize:sizes.accelerationStructureSize];
    id<MTLBuffer> scratch = [device newBufferWithLength:sizes.buildScratchBufferSize
                                               options:MTLResourceStorageModePrivate];
    require(scene && scratch, @"Allocate acceleration structure and scratch", nil);
    id<MTLCommandBuffer> command = [queue commandBuffer];
    id<MTLAccelerationStructureCommandEncoder> encoder = [command accelerationStructureCommandEncoder];
    require(encoder != nil, @"Create acceleration structure encoder", nil);
    [encoder buildAccelerationStructure:scene descriptor:descriptor scratchBuffer:scratch scratchBufferOffset:0];
    [encoder endEncoding];
    submit(command);
    printf("triangles=1 acceleration_bytes=%zu\n", (size_t)sizes.accelerationStructureSize);
    return scene;
}

static NSUInteger verify(const float *distances, MTLSize size) {
    NSUInteger hits = 0;
    for (NSUInteger y = 0; y < size.height; ++y) {
        for (NSUInteger x = 0; x < size.width; ++x) {
            float expected = ((x ^ y) & 1) == 0 ? 1.0f : -1.0f;
            float actual = distances[y * size.width + x];
            if (!(fabsf(actual - expected) < 1e-6f)) {
                fprintf(stderr, "Ray (%zu,%zu): expected %g, got %g\n", x, y, expected, actual);
                exit(EXIT_FAILURE);
            }
            hits += actual > 0.0f;
        }
    }
    return hits;
}

static int compareSeconds(const void *lhs, const void *rhs) {
    double a = *(const double *)lhs, b = *(const double *)rhs;
    return (a > b) - (a < b);
}

static void measure(id<MTLDevice> device, id<MTLCommandQueue> queue, id<MTLComputePipelineState> pipeline,
                    id<MTLAccelerationStructure> scene, MTLSize size) {
    enum { warmups = 3, samples = 101 };
    NSUInteger rays = size.width * size.height;
    id<MTLBuffer> output = [device newBufferWithLength:rays * sizeof(float) options:MTLResourceStorageModeShared];
    require(output != nil, @"Allocate distance buffer", nil);
    float *distances = output.contents;
    MTLSize group = MTLSizeMake(16, 8, 1);
    require(pipeline.maxTotalThreadsPerThreadgroup >= group.width * group.height, @"Unsupported threadgroup", nil);
    double durations[samples], total = 0;
    NSUInteger hits = 0;

    for (int i = -warmups; i <= samples; ++i) {
        @autoreleasepool {
            BOOL verifyThis = i == -warmups || i == samples;
            if (verifyThis) {
                for (NSUInteger ray = 0; ray < rays; ++ray) distances[ray] = NAN;
            }
            id<MTLCommandBuffer> command = [queue commandBuffer];
            id<MTLComputeCommandEncoder> encoder = [command computeCommandEncoder];
            require(encoder != nil, @"Create compute encoder", nil);
            [encoder setComputePipelineState:pipeline];
            [encoder setAccelerationStructure:scene atBufferIndex:0];
            [encoder setBuffer:output offset:0 atIndex:1];
            [encoder dispatchThreads:size threadsPerThreadgroup:group];
            [encoder endEncoding];
            submit(command);
            double seconds = command.GPUEndTime - command.GPUStartTime;
            require(command.GPUStartTime > 0 && seconds > 0 && isfinite(seconds), @"Invalid GPU timestamps", nil);
            if (verifyThis) hits = verify(distances, size);
            if (i >= 0 && i < samples) {
                durations[i] = seconds;
                total += seconds;
                printf("sample %zux%zu %d %.9f\n", size.width, size.height, i + 1, seconds);
            }
        }
    }
    qsort(durations, samples, sizeof(double), compareSeconds);
    printf("summary grid=%zux%zu group=%zux%zu warmups=%d samples=%d rays_per_dispatch=%zu "
           "hits_per_dispatch=%zu misses_per_dispatch=%zu rays_total=%zu gpu_total_s=%.6f "
           "gpu_min_ms=%.6f gpu_median_ms=%.6f gpu_max_ms=%.6f pooled_Mrays_s=%.3f median_Mrays_s=%.3f\n",
           size.width, size.height, group.width, group.height, warmups, samples, rays, hits, rays - hits,
           rays * samples, total, durations[0] * 1e3, durations[samples / 2] * 1e3,
           durations[samples - 1] * 1e3, rays * samples / (total * 1e6), rays / (durations[samples / 2] * 1e6));
}

int main(void) {
    @autoreleasepool {
        id<MTLDevice> device = MTLCreateSystemDefaultDevice();
        require(device.supportsRaytracing, @"Metal ray tracing is unavailable", nil);
        printf("device=%s os=%s\n", device.name.UTF8String, NSProcessInfo.processInfo.operatingSystemVersionString.UTF8String);
        id<MTLCommandQueue> queue = [device newCommandQueue];
        require(queue != nil, @"Create Metal queue", nil);
        NSError *error = nil;
        MTLCompileOptions *options = [MTLCompileOptions new];
        options.languageVersion = MTLLanguageVersion2_4;
        id<MTLLibrary> library = [device newLibraryWithSource:shader options:options error:&error];
        require(library != nil, @"Compile shader", error);
        id<MTLFunction> kernel = [library newFunctionWithName:@"trace"];
        require(kernel != nil, @"Load trace kernel", nil);
        error = nil;
        id<MTLComputePipelineState> pipeline = [device newComputePipelineStateWithFunction:kernel error:&error];
        require(pipeline != nil, @"Create compute pipeline", error);
        id<MTLAccelerationStructure> scene = buildTriangle(device, queue);
        measure(device, queue, pipeline, scene, MTLSizeMake(720, 1080, 1));
        measure(device, queue, pipeline, scene, MTLSizeMake(1920, 1080, 1));
    }
}
