module parser

import v.token

fn C.mlock(addr voidptr, len uint) int

fn C.munlock(addr voidptr, len uint) int

// merge_prefault_piece is the memory that merge_prefault_thread maps per request.
const merge_prefault_piece = 1048576

// source_index_u8 returns the index of the first byte `c` of `src` at or after
// `start`, or -1 without one. The parser asks a few questions of a whole source
// before it parses it; this answers them at the speed of the C library's scan
// instead of a byte at a time.
@[inline]
fn source_index_u8(src string, c u8, start int) int {
	if start < 0 || start >= src.len {
		return -1
	}
	found := unsafe { &u8(C.memchr(src.str + start, c, uint(src.len - start))) }
	if isnil(found) {
		return -1
	}
	return int(unsafe { found - src.str })
}

// PrepassLineFile is the line table of the source that a const prepass reads,
// for the positions of pseudo variables in its comptime conditions.
struct PrepassLineFile {
	src  voidptr
	len  int
	path string
	file &token.File = unsafe { nil }
}

// BatchSources holds the sources of the files of one parallel parse batch, by
// the index of each file in the batch paths. The first pass of the batch reads
// them once for all of its passes, into memory of the C allocator, so the
// buffers outlive the disposable arenas of the pool tasks (see read_batch_source).
// Preloaded texts are borrowed from the caller instead and are not freed here.
@[heap]
struct BatchSources {
mut:
	sources  []string
	borrowed []bool
	// A scoped merge kept these C-owned sources; borrowed preloads stay separate.
	kept_owned []bool
	index      map[string]int
	// The const names of the batch and before it, once the first pass found them.
	const_names     map[string]bool
	has_const_names bool
	// The same for the files that the batch parses ahead of the next one: the
	// names before the batch and theirs (see Parser.speculate_next_batch).
	ahead_const_names map[string]bool
}

fn new_batch_sources(paths []string) &BatchSources {
	mut batch := &BatchSources{
		sources:    []string{len: paths.len}
		borrowed:   []bool{len: paths.len}
		kept_owned: []bool{len: paths.len}
	}
	for i, path in paths {
		if path !in batch.index {
			batch.index[path] = i
		}
	}
	return batch
}

// read reads the source of the file at `idx` of the batch, `path`. Tasks read
// distinct files, so each writes only its own slots.
fn (mut b BatchSources) read(idx int, path string) {
	b.sources[idx] = read_batch_source(path)
}

// preload borrows source text whose owner outlives every pass of this batch.
fn (mut b BatchSources) preload(idx int, source string) {
	b.sources[idx] = borrowed_source(source)
	b.borrowed[idx] = true
}

// adopt takes over source text that the caller read with read_batch_source for
// the file at `idx`: the batch releases it like the sources it reads itself.
fn (mut b BatchSources) adopt(idx int, source string) {
	b.sources[idx] = borrowed_source(source)
}

// has_source reports whether the batch holds the source of the file at `idx`.
@[inline]
fn (b &BatchSources) has_source(idx int) bool {
	return b.sources[idx].len > 0
}

// source_at returns the source read for the file at `idx`, or none when the
// batch has not read it.
fn (b &BatchSources) source_at(idx int) ?string {
	if idx < 0 || idx >= b.sources.len || b.sources[idx].len == 0 {
		return none
	}
	return b.sources[idx]
}

// source_of returns the source read for the batch file `path`, or none.
fn (b &BatchSources) source_of(path string) ?string {
	idx := b.index[path] or { return none }
	return b.source_at(idx)
}

// keep_text reports whether `text` is the whole source of one of the files at
// [start, end) of the batch. Such a buffer is not copied for the table of kept
// source texts: the batch hands it over and no longer frees it, like a text
// that it only borrowed. Tasks ask for the files of distinct chunks, so each
// writes only its own slots.
@[direct_array_access]
fn (mut b BatchSources) keep_text(text string, start int, end int) bool {
	if text.len == 0 || start < 0 || end > b.sources.len {
		return false
	}
	for i in start .. end {
		if b.sources[i].str == text.str && b.sources[i].len == text.len {
			if !b.borrowed[i] {
				b.kept_owned[i] = true
			}
			b.borrowed[i] = true
			return true
		}
	}
	return false
}

// release frees the sources of the files at [start, end) of the batch. Only
// call it once nothing refers to them any more.
fn (mut b BatchSources) release(start int, end int) {
	for i in start .. end {
		if b.sources[i].len > 0 {
			if !b.borrowed[i] {
				unsafe { C.free(b.sources[i].str) }
			}
			b.sources[i] = ''
		}
	}
}

// retain_batch_sources transfers C-allocated sources from unscoped chunks to
// the parser. Unlike scoped workers, their AST and line tables survive the
// merge, so the buffers cannot be freed until release_source_storage.
fn (mut p Parser) retain_batch_sources(batch &BatchSources, start int, end int) {
	for i in start .. end {
		if batch.sources[i].len > 0 && !batch.borrowed[i] {
			p.batch_source_buffers << borrowed_source(batch.sources[i])
		}
	}
}

// retain_kept_batch_sources records ownership of the C buffers that a scoped
// merge handed to source_texts before the batch forgets their identities.
fn (mut p Parser) retain_kept_batch_sources(mut batch BatchSources, start int, end int) {
	for i in start .. end {
		if batch.kept_owned[i] {
			p.retained_source_buffers << borrowed_source(batch.sources[i])
			batch.kept_owned[i] = false
		}
	}
}

// release_source_texts releases the C-owned sources retained by this parser.
// Call it only after all consumers of the parser and its AST have finished.
// Borrowed preloaded texts and texts allocated by V remain with their owners.
// Unlike release_source_storage, this also drops the kept source-text table.
// Calling it again is harmless.
pub fn (mut p Parser) release_source_texts() {
	p.discard_speculated_batch()
	p.drop_batch_preloads()
	p.a.source_texts.clear()
	// Index the arrays: a `for source in` loop clones string elements in
	// ownership builds, and freeing the clone instead of the C-allocated buffer
	// aborts.
	for i in 0 .. p.batch_source_buffers.len {
		unsafe { C.free(p.batch_source_buffers[i].str) }
	}
	p.batch_source_buffers = []string{}
	for i in 0 .. p.retained_source_buffers.len {
		unsafe { C.free(p.retained_source_buffers[i].str) }
	}
	p.retained_source_buffers = []string{}
	p.a.source_buffers = []string{}
}

// preload_batch_source hands the next parse batch the text of `path`, which the
// caller read with read_batch_source. The batch owns the text: a parallel batch
// releases it with the sources it reads itself, and any other parse drops it
// and reads the file.
pub fn (mut p Parser) preload_batch_source(path string, source string) {
	if source.len == 0 {
		return
	}
	if path in p.batch_preload_index {
		unsafe { C.free(source.str) }
		return
	}
	p.batch_preload_index[path] = p.batch_preloads.len
	// The text itself, not a copy of it: the batch frees this buffer.
	p.batch_preloads << borrowed_source(source)
}

// take_batch_preload returns the text preloaded for `path`, which the caller
// owns from then on, or '' without one.
fn (mut p Parser) take_batch_preload(path string) string {
	idx := p.batch_preload_index[path] or { return '' }
	source := borrowed_source(p.batch_preloads[idx])
	p.batch_preloads[idx] = ''
	return source
}

// drop_batch_preloads frees the texts that no parallel batch took.
fn (mut p Parser) drop_batch_preloads() {
	if p.batch_preloads.len == 0 {
		return
	}
	for i in 0 .. p.batch_preloads.len {
		if p.batch_preloads[i].len > 0 {
			unsafe { C.free(p.batch_preloads[i].str) }
			p.batch_preloads[i] = ''
		}
	}
	p.batch_preloads = []string{}
	p.batch_preload_index = map[string]int{}
}

// read_batch_source reads the regular file at `path` with plain system calls
// into memory of the C allocator, or returns '' when it cannot; the caller then
// reads the file the ordinary way, which reports the error. Every stream that
// fopen opens takes a process-wide lock, which the tasks of a parallel parse
// contended for.
pub fn read_batch_source(path string) string {
	$if windows {
		return ''
	} $else {
		fd := C.open(&char(path.str), C.O_RDONLY)
		if fd < 0 {
			return ''
		}
		mut st := C.stat{}
		if C.fstat(fd, &st) != 0 || u32(st.st_mode) & u32(C.S_IFMT) != u32(C.S_IFREG)
			|| i64(st.st_size) <= 0 {
			C.close(fd)
			return ''
		}
		size := i64(st.st_size)
		buf := unsafe { &u8(C.malloc(uint(size + 1))) }
		if isnil(buf) {
			C.close(fd)
			return ''
		}
		mut done := i64(0)
		for done < size {
			n := i64(C.read(fd, unsafe { buf + done }, uint(size - done)))
			if n <= 0 {
				break
			}
			done += n
		}
		C.close(fd)
		if done != size {
			unsafe { C.free(buf) }
			return ''
		}
		unsafe {
			buf[size] = 0
			return tos(buf, int(size))
		}
	}
}

// MergePrefaultArgs is the task of merge_prefault_thread: the memory
// [start, end) to make resident.
struct MergePrefaultArgs {
	start voidptr
	end   voidptr
}

// merge_prefault_thread makes the unused capacity [start, end) of the caller's
// node and children arrays resident before the merge of a parallel parse fills
// it. The merge copies the nodes of every chunk there side by side, and each
// first write to a page then waits for the kernel to map it: those faults of
// one mapping do not run side by side, so most of the copy was that wait. Here
// one pool thread takes them while the others still parse.
// The caller may append to the arrays meanwhile, so the task must not write to
// them: it asks the kernel to wire the whole pages inside the range and lets
// them go again at once, which maps them and leaves every byte as it is.
// A system that refuses (a locked-memory limit) only loses the head start.
fn merge_prefault_thread(arg voidptr) voidptr {
	task := unsafe { &MergePrefaultArgs(arg) }
	$if macos || linux {
		// sysconf only reads a constant of the system.
		page_bytes := unsafe { C.sysconf(C._SC_PAGESIZE) }
		if page_bytes <= 0 {
			return unsafe { nil }
		}
		page := u64(page_bytes)
		mut addr := (u64(task.start) + page - 1) / page * page
		end := u64(task.end) / page * page
		// A piece at a time: other threads map their own pages in between.
		for addr < end {
			piece := if end - addr > merge_prefault_piece {
				u64(merge_prefault_piece)
			} else {
				end - addr
			}
			if C.mlock(voidptr(addr), uint(piece)) != 0 {
				break
			}
			C.munlock(voidptr(addr), uint(piece))
			addr += piece
		}
	}
	return unsafe { nil }
}
