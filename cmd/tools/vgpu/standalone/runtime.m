// Native support linked into standalone Metal compilers. This object has no
// V compiler or shader code. Each generation carries it for the next link.
#import "../metal.m"
#import <crt_externs.h>
#import <mach-o/getsect.h>
#import <mach-o/ldsyms.h>
#import <sys/stat.h>

static NSMutableData *source, *offsets, *modules;
static NSData *device_source, *device_library;
static NSString *shader_source;
static NSMutableArray<NSString *> *paths;
static unsigned sizes[7], threads[5], state[8];
static const char *passes[5];
// One invocation compiles one program, with repeated dispatches as imports arrive.
static VGPUContext *context;
static char revision[8] = "?";

static NSData *section(const char *name) {
    unsigned long length = 0;
    void *bytes = getsectiondata(&_mh_execute_header, "__DATA", name, &length);
    return bytes ? [NSData dataWithBytesNoCopy:bytes length:length freeWhenDone:NO] : nil;
}

int vg_argc(void) { return *_NSGetArgc(); }
int vg_arg_is(int i, const char *value) {
    return i >= 0 && i < vg_argc() && !strcmp((*_NSGetArgv())[i], value);
}
void vg_message(const char *s) { fprintf(stderr, "vgpu: %s\n", s); }

static BOOL append_file(NSString *path) {
    NSError *error = nil;
    NSData *bytes = [NSData dataWithContentsOfFile:path options:NSDataReadingMappedIfSafe error:&error];
    if (!bytes) {
        vg_message(error.localizedDescription.UTF8String);
        return NO;
    }
    if (source.length + bytes.length + 4 > 32*1024*1024) {
        vg_message("GPU input exceeds 32 MiB");
        return NO;
    }
    unsigned start = (unsigned)source.length;
    [paths addObject:path];
    [offsets appendBytes:&start length:4];
    [source appendData:bytes];
    [source increaseLengthBy:4];
    return YES;
}

// Mirror the macOS arm64 directory selection in v.pref for the standalone
// reader. Resolve defaults across .v and .c.v before grouping by extension.
static NSArray *source_files(NSString *path) {
    NSArray *names = [NSFileManager.defaultManager contentsOfDirectoryAtPath:path error:NULL];
    NSArray *excluded = @[@"_windows.", @"_linux.", @"_android.", @"_android_outside_termux.",
        @"_termux.", @"_ios.", @"_freebsd.", @"_openbsd.", @"_netbsd.", @"_dragonfly.",
        @"_solaris.", @"_qnx.", @"_haiku.", @"_serenity.", @"_vinix.", @"_wasm32_emscripten.",
        @"_amd64.", @"_x64.", @"_x86_64.", @"_i386.", @"_x86.", @"_arm32.", @"_riscv64."];
    NSMutableSet *specific = [NSMutableSet set];
    NSMutableArray *files = [NSMutableArray array];
    for (NSString *name in [names sortedArrayUsingSelector:@selector(compare:)]) {
        if (![name hasSuffix:@".v"] || [name containsString:@"_test."] ||
            [name hasSuffix:@".js.v"] || [name hasSuffix:@".ts.v"] ||
            [name hasSuffix:@".wasm.v"] || [name hasSuffix:@".amd64.v"] ||
            [name hasSuffix:@".arm64.v"] || [name hasSuffix:@".rv64.v"]) continue;
        if (![name containsString:@"_notd_"]) {
            if ([name containsString:@"_d_"]) continue;
            BOOL skip = NO;
            for (NSString *marker in excluded) {
                if ([name containsString:marker]) { skip = YES; break; }
            }
            if (skip) continue;
            NSUInteger ext = [name hasSuffix:@".c.v"] ? 4 : 2;
            NSString *base = [name substringToIndex:name.length - ext];
            for (NSString *suffix in @[@"_macos", @"_darwin", @"_nix"]) {
                if ([base hasSuffix:suffix])
                    [specific addObject:[base substringToIndex:base.length - suffix.length]];
            }
        }
        [files addObject:name];
    }
    NSMutableArray *selected = [NSMutableArray array];
    for (int group = 0; group < 2; group++) {
        for (NSString *name in files) {
            if ([name hasSuffix:@".c.v"] != group) continue;
            NSString *suffix = group ? @"_default.c.v" : @"_default.v";
            if ([name hasSuffix:suffix] &&
                [specific containsObject:[name substringToIndex:name.length - suffix.length]]) continue;
            [selected addObject:name];
        }
    }
    return selected;
}

static int load_sources(NSString *path, unsigned module_id) {
    BOOL directory = NO;
    [NSFileManager.defaultManager fileExistsAtPath:path isDirectory:&directory];
    NSUInteger before = paths.count;
    if (before) offsets.length -= 4; // replace the previous end sentinel
    if (directory) {
        for (NSString *file in source_files(path)) {
            if (!append_file([path stringByAppendingPathComponent:file])) return 0;
        }
    } else if (module_id || !append_file(path)) return 0;
    if (before == paths.count) return 0;
    // Match Batch.append_sources. Paired .c.v files refer to their plain
    // sibling, which also supplies the module ID.
    NSMutableDictionary *portable = [NSMutableDictionary dictionary];
    for (NSUInteger i = before; i < paths.count; i++) {
        NSString *file = paths[i];
        unsigned tag = module_id;
        if ([file hasSuffix:@".c.v"]) {
            NSString *stem = [file substringToIndex:file.length - 4];
            NSNumber *index = portable[[stem stringByAppendingString:@".v"]];
            tag = index ? 0xa0000000u | index.unsignedIntValue : 0x80000000u | module_id;
        } else {
            portable[file] = @(i);
        }
        [modules appendBytes:&tag length:4];
    }
    unsigned end = (unsigned)source.length;
    [offsets appendBytes:&end length:4];
    return (int)paths.count;
}

int vg_load_file(const char *input) {
    @autoreleasepool {
        source = [NSMutableData data];
        offsets = [NSMutableData data];
        modules = [NSMutableData data];
        paths = [NSMutableArray array];
        int count = load_sources(@(input), 0);
        if (!count) vg_message("no V sources");
        return count;
    }
}

int vg_import(unsigned index, unsigned field) {
    if (index >= state[7] || field >= 3 || !context || index >= context->buffers[6].length / 12) return 0;
    return ((const unsigned *)context->buffers[6].contents)[index*3 + field];
}

int vg_load_module(unsigned start, unsigned length, unsigned module_id) {
    @autoreleasepool {
        if (!module_id || start >= source.length || length > source.length-start) return 0;
        // Mirror the bootstrap reader's zero-length import of the builtin module.
        if (!length && module_id == source.length + 1) {
            offsets.length -= 4;
            for (NSString *file in @[@"vlib/builtin/rune_map.v",
                                     @"cmd/tools/vgpu/builtin/case.v",
                                     @"cmd/tools/vgpu/builtin/channel.v",
                                     @"cmd/tools/vgpu/builtin/equal.v",
                                     @"cmd/tools/vgpu/builtin/format.v",
                                     @"cmd/tools/vgpu/builtin/map.v",
                                     @"cmd/tools/vgpu/builtin/number.v",
                                     @"cmd/tools/vgpu/builtin/parts.v",
                                     @"cmd/tools/vgpu/builtin/string.v",
                                     @"cmd/tools/vgpu/builtin/support.v",
                                     @"cmd/tools/vgpu/builtin/text.v"]) {
                if (!append_file(file)) return 0;
                [modules appendBytes:&module_id length:4];
            }
            unsigned end = (unsigned)source.length;
            [offsets appendBytes:&end length:4];
            return (int)paths.count;
        }
        NSString *name = [[NSString alloc] initWithBytes:(const char *)source.bytes + start
                                                  length:length encoding:NSASCIIStringEncoding];
        NSCharacterSet *invalid = [[NSCharacterSet characterSetWithCharactersInString:
            @"abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_."] invertedSet];
        if (!name.length || [name rangeOfCharacterFromSet:invalid].location != NSNotFound) return 0;
        NSString *relative = [name stringByReplacingOccurrencesOfString:@"." withString:@"/"];
        NSString *path = [paths[0].stringByDeletingLastPathComponent stringByAppendingPathComponent:relative];
        BOOL directory = NO;
        if (![NSFileManager.defaultManager fileExistsAtPath:path isDirectory:&directory] || !directory)
            path = [@"vlib" stringByAppendingPathComponent:relative];
        return load_sources(path, module_id);
    }
}

int vg_load_embed(unsigned start, unsigned length, unsigned tag) {
    @autoreleasepool {
        if (start >= source.length || length > source.length-start) return 0;
        NSString *name = [[NSString alloc] initWithBytes:(const char *)source.bytes + start
                                                  length:length encoding:NSUTF8StringEncoding];
        if (!name.length || name.isAbsolutePath) return 0;
        const unsigned *starts = offsets.bytes;
        NSUInteger file = 0;
        while (file+1 < paths.count && starts[file+1] <= start) file++;
        if (start && ((const char *)source.bytes)[start-1] == '@') {
            // The path of the requesting file, its directory or its module root.
            char resolved[PATH_MAX];
            if (!realpath(paths[file].fileSystemRepresentation, resolved)) return 0;
            NSString *origin = @(resolved), *text = origin;
            if (![name isEqualToString:@"FILE"]) text = origin.stringByDeletingLastPathComponent;
            if ([name isEqualToString:@"VMODROOT"])
                for (NSString *parent = text; ; parent = parent.stringByDeletingLastPathComponent) {
                    if ([NSFileManager.defaultManager
                            fileExistsAtPath:[parent stringByAppendingPathComponent:@"v.mod"]]) {
                        text = parent;
                        break;
                    }
                    if (parent.length < 2) break;
                }
            offsets.length -= 4;
            unsigned begin = (unsigned)source.length, padding = 0;
            [offsets appendBytes:&begin length:4];
            [source appendBytes:text.UTF8String length:strlen(text.UTF8String)];
            [source appendBytes:&padding length:4];
            [paths addObject:origin];
            [modules appendBytes:&tag length:4];
            unsigned end = (unsigned)source.length;
            [offsets appendBytes:&end length:4];
            return (int)paths.count;
        }
        NSString *prefix = @"@VEXEROOT/";
        NSString *path = [name hasPrefix:prefix]
            ? [NSFileManager.defaultManager.currentDirectoryPath
                stringByAppendingPathComponent:[name substringFromIndex:prefix.length]]
            : [paths[file].stringByDeletingLastPathComponent stringByAppendingPathComponent:name];
        struct stat info;
        if (stat(path.fileSystemRepresentation, &info) || !S_ISREG(info.st_mode)) return 0;
        offsets.length -= 4;
        if (!append_file(path)) return 0;
        [modules appendBytes:&tag length:4];
        unsigned end = (unsigned)source.length;
        [offsets appendBytes:&end length:4];
        return (int)paths.count;
    }
}

int vg_load_arg(int i) { return i > 0 && i < vg_argc() ? vg_load_file((*_NSGetArgv())[i]) : 0; }
int vg_source_size(void) { return (int)source.length; }
void vg_buffer(unsigned i, unsigned bytes) { if (i < 7) sizes[i] = bytes; }
void vg_state(unsigned i, unsigned value) { if (i < 8) state[i] = value; }
int vg_result(unsigned i) { return i < 8 ? (int)state[i] : 0; }
void vg_pass(unsigned i, const char *name, unsigned count) {
    if (i >= 5) return;
    if (passes[i] != name) context = nil;
    passes[i] = name;
    threads[i] = count;
}

// Only consult Git when the GPU requests @VCURRENTHASH. Restrict lookup
// to this root so a source archive never inherits a parent repository's HEAD.
void vg_load_revision(void) {
    @autoreleasepool {
        revision[0] = 0;
        if (![NSFileManager.defaultManager fileExistsAtPath:@".git"]) return;
        NSTask *git = [NSTask new];
        git.executableURL = [NSURL fileURLWithPath:@"/usr/bin/git"];
        git.arguments = @[@"--git-dir=.git", @"rev-parse", @"--verify", @"HEAD"];
        NSPipe *output = [NSPipe pipe];
        git.standardOutput = output;
        git.standardError = NSFileHandle.fileHandleWithNullDevice;
        if (![git launchAndReturnError:nil]) return;
        NSData *data = [output.fileHandleForReading readDataToEndOfFile];
        [git waitUntilExit];
        if (!git.terminationStatus && data.length >= 7) memcpy(revision, data.bytes, 7);
    }
}

// A self build compiles with the same device sources it will embed. This
// checks kernel edits before replacing a working compiler.
static NSData *read_device_source(void) {
    NSMutableData *code = [NSMutableData data];
    for (NSString *file in @[@"bindings.metal", @"frontend.h", @"arm64.h", @"macho.h", @"dispatch.metal"]) {
        NSString *path = [@"cmd/tools/vgpu" stringByAppendingPathComponent:file];
        NSData *bytes = [NSData dataWithContentsOfFile:path];
        if (!bytes) {
            fprintf(stderr, "vgpu: cannot read %s\n", path.UTF8String);
            return nil;
        }
        [code appendData:bytes];
    }
    return code;
}

int vg_execute(int rebuild) {
    @autoreleasepool {
        if (!device_source) {
            NSData *embedded = section("__vgpu_source");
            device_source = rebuild ? read_device_source() : embedded;
            if (!device_source) return 0;
            // A self build must compile edited kernels and never carry stale IR.
            if ([device_source isEqualToData:embedded]) device_library = section("__vgpu_library");
            shader_source = [[NSString alloc] initWithData:device_source encoding:NSUTF8StringEncoding];
        }
        if (!shader_source || sizes[0] != source.length || sizes[1] != offsets.length + modules.length ||
            sizes[2] != sizeof state || sizes[6] != state[6]) {
            vg_message("invalid compiler image or buffer configuration");
            return 0;
        }
        for (unsigned i = 0; i < 5; i++) if (!passes[i] || !threads[i]) return 0;
        char message[4096];
        if (!context) {
            context = vgpu_context(shader_source, device_library, passes, message);
            if (!context) {
                vg_message(message);
                return 0;
            }
        }
        NSMutableData *files = [offsets mutableCopy];
        [files appendData:modules];
        memset(state, 0, 4 * sizeof(unsigned));
        // Standalone imports and linker inputs resolve from the working tree.
        NSString *root = NSFileManager.defaultManager.currentDirectoryPath;
        if (!vgpu_submit((__bridge void *)context, root.UTF8String, revision, source.bytes, files.bytes, sizes,
                         threads, state, message)) {
            vg_message(message);
            return 0;
        }
        return 1;
    }
}

void vg_report(unsigned pos, const char *message) {
    @autoreleasepool {
        const unsigned *starts = offsets.bytes;
        unsigned file = 0, line = 1, column = 1;
        while (file+1 < paths.count && starts[file+1] <= pos) file++;
        for (unsigned i = starts[file]; i < pos && i < source.length; i++) {
            if (((const char *)source.bytes)[i] == '\n') { line++; column = 1; }
            else column++;
        }
        fprintf(stderr, "vgpu: %s:%u:%u: %s\n", paths[file].UTF8String, line, column, message);
    }
}

// Compile the C support files that no toolchain has built yet. Returns the objects to link.
static NSArray *native_objects(NSString *dir, NSString *object, NSArray *inputs) {
    NSFileManager *fs = NSFileManager.defaultManager;
    BOOL missing = NO;
    for (NSString *input in inputs) missing |= [input hasSuffix:@".o"] && ![fs fileExistsAtPath:input];
    if (!missing) return inputs;
    NSString *root = fs.currentDirectoryPath;
    NSTask *task = [NSTask new];
    task.launchPath = @"/bin/sh";
    NSMutableArray *args = [@[[root stringByAppendingPathComponent:@"cmd/tools/vgpu/standalone/native.sh"],
                              root, dir, object] mutableCopy];
    [args addObjectsFromArray:inputs];
    task.arguments = args;
    NSPipe *pipe = [NSPipe pipe];
    task.standardOutput = pipe;
    // Without the script, the linker reports the missing objects.
    if (![fs fileExistsAtPath:args[0]]) return inputs;
    if (![task launchAndReturnError:NULL]) return nil;
    NSData *data = [pipe.fileHandleForReading readDataToEndOfFile];
    [task waitUntilExit];
    if (task.terminationStatus) return nil;
    NSString *text = [[NSString alloc] initWithData:data encoding:NSUTF8StringEncoding];
    return [[text stringByTrimmingCharactersInSet:NSCharacterSet.newlineCharacterSet]
            componentsSeparatedByString:@"\n"];
}

// Use the system linker directly. The compiler never needs a V executable
// or Clang to run another self build.
static BOOL link_object(NSString *dir, NSString *output, BOOL rebuild, NSArray *inputs, NSData *object) {
    NSString *obj = [dir stringByAppendingPathComponent:@"main.o"];
    if (![object writeToFile:obj atomically:NO]) return NO;
    NSTask *sdk = [NSTask new];
    sdk.launchPath = @"/usr/bin/xcrun";
    sdk.arguments = @[@"--sdk", @"macosx", @"--show-sdk-path"];
    NSPipe *pipe = [NSPipe pipe];
    sdk.standardOutput = pipe;
    if (![sdk launchAndReturnError:NULL]) return NO;
    NSData *data = [pipe.fileHandleForReading readDataToEndOfFile];
    [sdk waitUntilExit];
    if (sdk.terminationStatus) return NO;
    NSString *root = [[[NSString alloc] initWithData:data encoding:NSUTF8StringEncoding]
                      stringByTrimmingCharactersInSet:NSCharacterSet.whitespaceAndNewlineCharacterSet];
    NSMutableArray *args = [@[@"ld", @"-arch", @"arm64", @"-platform_version", @"macos",
                              @"11.0", @"11.0", @"-syslibroot", root, @"-o", output, obj, @"-lSystem"] mutableCopy];
    inputs = native_objects(dir, obj, inputs);
    if (!inputs) return NO;
    [args addObjectsFromArray:inputs];
    if (rebuild) {
        NSString *rt = [dir stringByAppendingPathComponent:@"runtime.o"];
        NSString *shader = [dir stringByAppendingPathComponent:@"compiler.metal"];
        if (![section("__vgpu_runtime") writeToFile:rt atomically:NO]) return NO;
        if (![device_source writeToFile:shader atomically:NO]) return NO;
        [args addObjectsFromArray:@[rt, @"-framework", @"Foundation", @"-framework", @"Metal",
            @"-sectcreate", @"__DATA", @"__vgpu_runtime", rt,
            @"-sectcreate", @"__DATA", @"__vgpu_source", shader]];
        if (device_library.length) {
            NSString *library = [dir stringByAppendingPathComponent:@"compiler.metallib"];
            if (![device_library writeToFile:library atomically:NO]) return NO;
            [args addObjectsFromArray:@[@"-sectcreate", @"__DATA", @"__vgpu_library", library]];
        }
    }
    NSTask *ld = [NSTask new];
    ld.launchPath = @"/usr/bin/xcrun";
    ld.arguments = args;
    if (![ld launchAndReturnError:NULL]) return NO;
    [ld waitUntilExit];
    return ld.terminationStatus == 0;
}

int vg_finish(int index, int rebuild) {
    @autoreleasepool {
        id<MTLBuffer> buffer = context->buffers[6];
        if (index < 0 || index >= vg_argc() || state[0] || !state[2] ||
            state[2] > sizes[6] || sizes[6] > buffer.length) return 1;
        NSString *path = index ? @((*_NSGetArgv())[index]) : @"v_gpu";
        NSString *output = path.stringByStandardizingPath;
        NSFileManager *fs = NSFileManager.defaultManager;
        if (!output.isAbsolutePath) output = [fs.currentDirectoryPath stringByAppendingPathComponent:output];
        // The device resolved target selectors and validated relative paths.
        // As with vlib imports, the standalone driver uses the current V tree.
        NSMutableOrderedSet *inputs = [NSMutableOrderedSet orderedSet];
        if (state[1] > (sizes[6] - state[2]) / 8) return 1;
        const unsigned *spans = (const unsigned *)((const char *)buffer.contents + state[2]);
        for (unsigned i = 0; i < state[1]; i++) {
            unsigned start = spans[2*i], end = spans[2*i+1];
            if (start >= end || end > source.length) return 1;
            NSString *name = [[NSString alloc] initWithBytes:(const char *)source.bytes + start
                                                      length:end-start encoding:NSASCIIStringEncoding];
            if (!name.length) return 1;
            // native_objects() builds missing objects from the source beside them.
            if ([name hasSuffix:@".c"] || [name hasSuffix:@".h"])
                name = [name.stringByDeletingPathExtension stringByAppendingPathExtension:@"o"];
            [inputs addObject:[fs.currentDirectoryPath stringByAppendingPathComponent:name]];
        }
        struct stat dst, src;
        if (stat(output.fileSystemRepresentation, &dst) == 0) {
            for (NSString *file in [paths arrayByAddingObjectsFromArray:inputs.array]) {
                if (!stat(file.fileSystemRepresentation, &src) && src.st_dev == dst.st_dev &&
                    src.st_ino == dst.st_ino) {
                    vg_message("input and output must be different");
                    return 1;
                }
            }
        }
        // The context owns the shared storage through this final synchronous
        // write. Exclude linker spans and any spare capacity from the file.
        NSData *object = [NSData dataWithBytesNoCopy:buffer.contents length:state[2] freeWhenDone:NO];
        if ([output hasSuffix:@".o"]) return [object writeToFile:output atomically:YES] ? 0 : 1;
        // Stage on the destination volume so even an in-place self rebuild
        // can atomically install the executable after a successful link.
        NSString *dir = [output.stringByDeletingLastPathComponent
                         stringByAppendingPathComponent:NSUUID.UUID.UUIDString];
        if (![fs createDirectoryAtPath:dir withIntermediateDirectories:NO attributes:nil error:NULL]) {
            vg_message("cannot create temporary link directory");
            return 1;
        }
        NSString *binary = [dir stringByAppendingPathComponent:@"program"];
        BOOL ok = link_object(dir, binary, rebuild, inputs.array, object) &&
                  rename(binary.fileSystemRepresentation, output.fileSystemRepresentation) == 0;
        [fs removeItemAtPath:dir error:NULL];
        if (!ok) vg_message("link failed");
        return ok ? 0 : 1;
    }
}
