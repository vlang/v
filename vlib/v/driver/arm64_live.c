// Compiled into the host only. The compiler supplies live_files, live_args,
// live_count, live_refs and the ABI fingerprint in this translation unit.
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <pthread.h>
#include <sys/stat.h>
#include <sys/mman.h>
#include <sys/wait.h>
#include <sys/event.h>
#include <spawn.h>
#include <errno.h>
#include <libkern/OSCacheControl.h>
#include <crt_externs.h>
#include <CommonCrypto/CommonDigest.h>

_Atomic(void **) v_arm64_live_table;
#define LIVE_FILES (sizeof live_files / sizeof *live_files)
static struct stat stamps[LIVE_FILES];
static unsigned char touched[LIVE_FILES];

// Keep exact digests for overlapping-save verification. History can also
// recognize equivalent edits to an unused local in a compiler-checked block.
static struct source_digest equivalent[LIVE_FILES];

static int decimal(int c) { return c >= '0' && c <= '9'; }

static void match_initializer(size_t file, FILE *f, const struct live_return_site *site, const unsigned char *digest) {
    if (!*site->expr) return;
    rewind(f);
    CC_SHA256_CTX ctx, raw;
    CC_SHA256_Init(&ctx);
    unsigned char buf[16384];
    for (size_t left = site->offset; left;) {
        size_t n = left < sizeof buf ? left : sizeof buf;
        if (fread(buf, 1, n, f) != n) return;
        CC_SHA256_Update(&ctx, buf, (CC_LONG)n);
        left -= n;
    }
    raw = ctx;
    CC_SHA256_Update(&ctx, site->expr, (CC_LONG)strlen(site->expr));
    // Nine decimal digits in total bound every intermediate sum/product
    // to a signed int. Preserve token boundaries and reject leading zeroes.
    int digits = 0, c = fgetc(f);
    for (const char *p = site->expr; *p;) {
        if (decimal(*p)) {
            if (!decimal(c)) return;
            while (decimal(*p)) ++p;
            int zero = c == '0';
            do {
                if (++digits > 9) return;
                unsigned char byte = c;
                CC_SHA256_Update(&raw, &byte, 1);
                c = fgetc(f);
                if (zero && decimal(c)) return;
            } while (decimal(c));
        } else {
            if (*p != c) return;
            CC_SHA256_Update(&raw, p++, 1);
            c = fgetc(f);
        }
    }
    if (ungetc(c, f) == EOF) return;
    size_t n;
    while ((n = fread(buf, 1, sizeof buf, f))) {
        CC_SHA256_Update(&ctx, buf, (CC_LONG)n);
        CC_SHA256_Update(&raw, buf, (CC_LONG)n);
    }
    unsigned char exact[32], key[32];
    CC_SHA256_Final(exact, &raw);
    CC_SHA256_Final(key, &ctx);
    if (ferror(f) || memcmp(exact, digest, 32)) return;
    if (!memcmp(key, site->enabled, 32) || !memcmp(key, site->disabled, 32)) {
        memcpy(equivalent[file].bytes, key, 32);
        equivalent[file].valid = 1;
    }
}

// Hash only files whose metadata changed since the last attempt.
// Return -1 while a save is incomplete. Keep the file marked for retry.
static int content_changed(void) {
    int dirty = 0;
    for (size_t i = 0; i < LIVE_FILES; ++i) {
        if (!touched[i]) continue;
        FILE *f = fopen(live_files[i], "rb");
        struct source_digest next = {0};
        if (f) {
            CC_SHA256_CTX ctx;
            CC_SHA256_Init(&ctx);
            unsigned char buf[16384];
            size_t n;
            while ((n = fread(buf, 1, sizeof buf, f))) {
                CC_SHA256_Update(&ctx, buf, (CC_LONG)n);
            }
            if (!ferror(f)) next.valid = CC_SHA256_Final(next.bytes, &ctx);
            if (next.valid) {
                equivalent[i].valid = 0;
                for (const struct live_return_site *site = live_returns; site->expr; ++site) {
                    if (site->file == i) match_initializer(i, f, site, next.bytes);
                }
            }
            fclose(f);
        }
        if (!next.valid) return -1;
        touched[i] = 0;
        if (!sources[i].valid ||
            memcmp(next.bytes, sources[i].bytes, sizeof next.bytes)) dirty = 1;
        sources[i] = next;
    }
    return dirty;
}

static int changed(void) {
    int dirty = 0;
    for (size_t i = 0; i < LIVE_FILES; ++i) {
        struct stat now;
        if (stat(live_files[i], &now)) {
            if (!stamps[i].st_ino) continue;
            memset(&now, 0, sizeof now);
        }
        struct stat *old = &stamps[i];
        if (now.st_ino != old->st_ino || now.st_size != old->st_size ||
            now.st_mtimespec.tv_sec != old->st_mtimespec.tv_sec ||
            now.st_mtimespec.tv_nsec != old->st_mtimespec.tv_nsec ||
            now.st_ctimespec.tv_sec != old->st_ctimespec.tv_sec ||
            now.st_ctimespec.tv_nsec != old->st_ctimespec.tv_nsec) {
            *old = now;
            touched[i] = 1;
            dirty = 1;
        }
    }
    return dirty;
}

// A session can revisit already installed code without invoking the
// compiler. The ordered list of watched files is fixed for this process.
struct live_version {
    unsigned char digest[CC_SHA256_DIGEST_LENGTH];
    void **entries;
};
// Slot zero always describes the executable. Only patches rotate.
#ifdef V_ARM64_LIVE_TEST_SMALL_HISTORY
enum { patch_history = 4 };
#else
enum { patch_history = 64 };
#endif
static struct live_version recent[1 + patch_history];
static size_t cursor;
static void *original[sizeof live_offsets / sizeof *live_offsets];

static const unsigned char *history_digest(size_t i) {
    return equivalent[i].valid ? equivalent[i].bytes : sources[i].bytes;
}

static int source_key(unsigned char *key, int history_key, const struct live_return_site *site) {
    CC_SHA256_CTX ctx;
    CC_SHA256_Init(&ctx);
    for (size_t i = 0; i < LIVE_FILES; ++i) {
        if (!sources[i].valid) return 0;
        const unsigned char *digest = history_key ? history_digest(i) : sources[i].bytes;
        if (site && site->file == i) digest = site->enabled;
        CC_SHA256_Update(&ctx, digest, sizeof sources[i].bytes);
    }
    return CC_SHA256_Final(key, &ctx);
}

static void remember(struct live_version *version, void **entries) {
    unsigned char key[CC_SHA256_DIGEST_LENGTH];
    if (!source_key(key, 1, NULL)) return;
    memcpy(version->digest, key, sizeof key);
    version->entries = entries;
}

// All eligible entries return void. Leave argument registers and the stack alone.
__attribute__((naked)) static void live_return(void) { __asm__("ret"); }

static void **lookup_version(const struct live_return_site *site) {
    unsigned char key[CC_SHA256_DIGEST_LENGTH];
    if (!source_key(key, 1, site)) return NULL;
    for (size_t i = 0; i < sizeof recent / sizeof *recent; ++i) {
        if (recent[i].entries && !memcmp(recent[i].digest, key, sizeof key))
            return recent[i].entries;
    }
    return NULL;
}

static int restore_version(void) {
    void **entries = lookup_version(NULL);
    // Substitute only the toggled file. All other files must match a
    // successful generation, whose patches must survive the toggle.
    for (struct live_return_site *site = live_returns; !entries && site->expr; ++site) {
        if (memcmp(history_digest(site->file), site->disabled, 32)) continue;
        void **parent = lookup_version(site);
        if (!parent) continue;
        if (site->parent != parent) {
            void **table = malloc(sizeof original);
            if (!table) return 0;
            memcpy(table, parent, sizeof original);
            table[site->slot] = (void *)live_return;
            site->parent = parent;
            site->table = table;
        }
        entries = site->table;
    }
    if (!entries) return 0;
    __atomic_store_n((void ***)&v_arm64_live_table, entries, __ATOMIC_RELEASE);
    return 1;
}

// Only the watcher traverses the history. Published tables and code are
// immutable because old callbacks and active frames can still use them.
struct live_generation {
    struct live_generation *next;
    unsigned char *code;
    uint32_t size;
    void *entries[];
};
static struct live_generation *history;

static int install(FILE *f) {
    char abi[64];
    uint32_t size;
    if (fread(abi, 1, sizeof abi, f) != sizeof abi || memcmp(abi, live_abi, sizeof abi)) {
        fprintf(stderr, "[live] incompatible program layout or imports, restart required\n");
        return 0;
    }
    if (fread(&size, 4, 1, f) != 1) return 0;
    // A checked build with no changed bodies can also undo a prior patch.
    if (size == 0) {
        if (fgetc(f) != EOF || ferror(f)) return 0;
        __atomic_store_n((void ***)&v_arm64_live_table, original, __ATOMIC_RELEASE);
        return 2;
    }
    const int sparse = size & 1;
    size &= ~1u;
    if (!size || size >= (1u<<27) || size % 16) return 0;
    uint32_t count = live_count;
    if (sparse && (fread(&count, 4, 1, f) != 1 || count > live_count)) return 0;
    size_t len = size + 16 * (sizeof live_refs / sizeof *live_refs);
    struct live_generation *gen = malloc(sizeof *gen + live_count * sizeof(void *));
    if (!gen) return 0;
    unsigned char *mem = mmap(NULL, len, PROT_READ|PROT_WRITE, MAP_PRIVATE|MAP_ANON, -1, 0);
    if (mem == MAP_FAILED) { free(gen); return 0; }
    // Every patch is relative to the executable, including partial reverts.
    if (sparse) memcpy(gen->entries, original, sizeof original);
    unsigned reused = live_count - count;
    uint32_t next = 0;
    for (uint32_t n = 0; n < count; ++n) {
        uint32_t i = n;
        if (sparse) {
            if (fread(&i, 4, 1, f) != 1 || i < next || i >= live_count) goto fail;
            next = i + 1;
        }
        uint32_t off;
        if (fread(&off, 4, 1, f) != 1) goto fail;
        if (!sparse && off == UINT32_MAX) {
            gen->entries[i] = original[i];
            ++reused;
            continue;
        }
        if (off >= size || off % 4) goto fail;
        gen->entries[i] = mem + off;
    }
    if (fread(mem, 1, size, f) != size || fgetc(f) != EOF) goto fail;
    // The ABI fixes the import veneers. Compare the image bytes and all
    // relative entry offsets before reusing a previous mapping on undo.
    for (struct live_generation *old = history; old; old = old->next) {
        if (old->size != size) continue;
        unsigned i = 0;
        while (i < live_count) {
            if (old->entries[i] == original[i] || gen->entries[i] == original[i]) {
                if (old->entries[i] != gen->entries[i]) break;
            } else if ((unsigned char *)old->entries[i] - old->code !=
                       (unsigned char *)gen->entries[i] - mem) break;
            ++i;
        }
        if (i != live_count || memcmp(old->code, mem, size)) continue;
        munmap(mem, len);
        free(gen);
        __atomic_store_n((void ***)&v_arm64_live_table, old->entries, __ATOMIC_RELEASE);
        return 2;
    }
    // Each import has a branch veneer and an address slot for data loads.
    for (size_t i = 0; i < sizeof live_refs / sizeof *live_refs; ++i) {
        uint32_t *p = (uint32_t *)(mem + size + 16*i);
        p[0] = 0x58000050; // ldr x16, +8
        p[1] = 0xd61f0200; // br x16
        memcpy(p + 2, &live_refs[i], 8);
    }
    sys_icache_invalidate(mem, len);
    if (mprotect(mem, len, PROT_READ|PROT_EXEC)) { perror("[live] mprotect"); goto fail; }
    fprintf(stderr, "[live] rebuilt %u of %u function bodies (%u bytes)\n",
            live_count - reused, live_count, size);
    gen->code = mem;
    gen->size = size;
    gen->next = history;
    history = gen;
    __atomic_store_n((void ***)&v_arm64_live_table, gen->entries, __ATOMIC_RELEASE);
    return 1;
fail:
    munmap(mem, len);
    free(gen);
    return 0;
}

enum { retry_verification = 2 };

// Wake immediately on compiler exit. While it runs, a later save can
// ask it to stop at a stage boundary without interrupting cache writes.
static int wait_for_build(pid_t pid, const char *path, int *status, const char *request, int verify) {
    int pending = 0;
    int parsed = 0;
    char cancel[160], marker[160], key_path[160];
    snprintf(key_path, sizeof key_path, "%s.key", path);
    snprintf(marker, sizeof marker, "%s.parsed", path);
    int queue = kqueue();
    if (queue >= 0) {
        struct kevent event;
        EV_SET(&event, pid, EVFILT_PROC, EV_ADD | EV_ONESHOT, NOTE_EXIT, 0, NULL);
        if (kevent(queue, &event, 1, NULL, 0, NULL) == 0) {
            const struct timespec timeout = {0, 200000000};
            while (kevent(queue, NULL, 0, &event, 1, &timeout) == 0) {
                // A transient edit during parsing could have been undone. Only
                // trust matching bytes after a clean scan following parsing.
                int ready = !parsed && access(marker, F_OK) == 0;
                if (!changed()) {
                    if (ready) {
                        parsed = 1;
                        rmdir(marker);
                    }
                    continue;
                }
                if (content_changed() == 0) {
                    // Parsing might have seen a transient edit. Ask the compiler
                    // for its actual input key before trusting this image.
                    if (!parsed && !verify) {
                        verify = 1;
                        mkdir(request, 0700);
                    }
                    continue;
                }
                pending = 1;
                snprintf(cancel, sizeof cancel, "%s.cancel", path);
                mkdir(cancel, 0700);
                break;
            }
        }
        close(queue);
    }
    pid_t done;
    do { done = waitpid(pid, status, 0); } while (done < 0 && errno == EINTR);
    if (pending) rmdir(cancel);
    if (done != pid) *status = -1;
    if (!parsed) rmdir(marker);
    int confirmed = parsed;
    if (verify) {
        unsigned char actual[CC_SHA256_DIGEST_LENGTH], expected[CC_SHA256_DIGEST_LENGTH];
        FILE *f = fopen(key_path, "rb");
        confirmed = f && fread(actual, sizeof actual, 1, f) == 1 &&
                      source_key(expected, 0, NULL) && !memcmp(actual, expected, sizeof actual);
        if (f) fclose(f);
        unlink(key_path);
    }
    if (pending) return 1;
    int saved = changed();
    if (saved && content_changed() != 0) return 1;
    // A late request can miss the compiler's check. Never publish an
    // uncertain image, even if the source has since returned to its old bytes.
    if (!confirmed && (saved || verify) && *status != -1 &&
        WIFEXITED(*status) && WEXITSTATUS(*status) == 0) {
        *status = -1;
        return retry_verification;
    }
    return 0;
}

static void *watch_sources(void *unused) {
    (void)unused;
    // Compare against the build before waiting for the first save. Reading
    // the files on this thread keeps startup independent of project size.
    memset(touched, 1, sizeof touched);
    int pending = content_changed() != 0;
    int installed = 1;
    for (;;) {
        if (!pending) {
            usleep(50000);
            if (!changed()) continue;
        }
        // Wait for stable contents, even if an editor keeps replacing files.
        int repeated = 0;
        int dirty = content_changed();
        // Only skip debounce after a fresh stat scan. A pending retry may
        // still have zero stamps for files removed during an editor save.
        if (!pending && dirty > 0 && restore_version()) {
            installed = 1;
            fprintf(stderr, "[live] installed cached image without rebuilding\n");
            continue;
        }
        while (dirty >= 0) {
            usleep(100000);
            if (!changed()) break;
            int more = content_changed();
            if (!more) {
                repeated = 1;
                break;
            }
            dirty = more;
        }
        if (dirty < 0) {
            if (pending >= 0) fprintf(stderr, "[live] waiting for readable sources\n");
            // Earlier files may already have new digests. Check the complete
            // version once every file is available, even after a partial scan.
            pending = -1;
            usleep(250000);
            continue;
        }
        if (!dirty && installed && !pending) {
            fprintf(stderr, "[live] sources unchanged, skipping build\n");
            continue;
        }
        int retrying = pending == retry_verification;
        pending = 0;
        if (restore_version()) {
            installed = 1;
            fprintf(stderr, "[live] installed cached image without rebuilding\n");
            continue;
        }
        installed = 0;
        char dir[] = "/tmp/v_arm64_live.XXXXXX";
        if (!mkdtemp(dir)) { perror("[live] mkdtemp"); continue; }
        char path[128];
        snprintf(path, sizeof path, "%s/image", dir);
        // Only names and body hashes cross the process boundary. The actual addresses stay
        // in the host and the ABI digest checks the complete ordered list.
        char imports[128];
        snprintf(imports, sizeof imports, "%s/image.imports", dir);
        FILE *manifest = fopen(imports, "wb");
        if (manifest) {
            size_t written = fwrite(live_imports, 1, sizeof live_imports - 1, manifest);
            if (fclose(manifest) || written != sizeof live_imports - 1) unlink(imports);
        }
        live_args[sizeof live_args / sizeof *live_args - 3] = path;
        char request[160];
        snprintf(request, sizeof request, "%s.verify", path);
        int verify = repeated || retrying;
        if (verify) mkdir(request, 0700);
        pid_t pid;
        int status, ok = 0;
        fprintf(stderr, "[live] rebuilding\n");
        if (!posix_spawn(&pid, live_args[0], NULL, NULL, live_args, *_NSGetEnviron())) {
            pending = wait_for_build(pid, path, &status, request, verify);
            // An edit during the retry delay gets its own verification retry.
            if (retrying && !dirty && pending == retry_verification) pending = 0;
            if (!pending && status != -1 && WIFEXITED(status) && WEXITSTATUS(status) == 0) {
                FILE *f = fopen(path, "rb");
                if (f) { ok = install(f); fclose(f); }
            }
        }
        rmdir(request);
        unlink(imports);
        unlink(path);
        rmdir(dir);
        if (pending) {
            fprintf(stderr, pending == retry_verification
                    ? "[live] source verification failed, retrying\n"
                    : "[live] sources changed during build, retrying\n");
            continue;
        }
        installed = ok;
        if (ok) {
            remember(&recent[1 + cursor++ % patch_history],
                     __atomic_load_n((void ***)&v_arm64_live_table, __ATOMIC_ACQUIRE));
        }
        if (ok == 2) fprintf(stderr, "[live] installed cached image\n");
        else fprintf(stderr, ok ? "[live] installed\n" : "[live] rebuild failed, keeping previous code\n");
    }
    return NULL;
}

__attribute__((constructor)) static void start_live(void) {
    // A null dispatch table would send callbacks saved from a patch back
    // into that patch. Explicit body addresses restore the host for all callers.
    for (unsigned i = 0; i < live_count; ++i)
        original[i] = v_arm64_live_text + live_offsets[i];
    remember(&recent[0], original);
    changed();
    pthread_t thread;
    if (pthread_create(&thread, NULL, watch_sources, NULL)) {
        fprintf(stderr, "[live] watcher creation failed\n");
        return;
    }
    pthread_detach(thread);
    fprintf(stderr, "[live] watching %zu files\n", LIVE_FILES);
}
