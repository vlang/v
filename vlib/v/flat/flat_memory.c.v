module flat

// discard_unused_capacity releases resident pages beyond the live AST after
// parallel workers have joined and their append regions have been compacted.
// The virtual reservation stays writable, so later appends retain their capacity.
// No surviving view may read or write beyond this AST's live array lengths.
@[unsafe]
pub fn (a &FlatAst) discard_unused_capacity() {
	$if prealloc {
		// Only full pages inside unused array capacity are discarded. Live nodes,
		// array headers, and neighboring arena allocations remain untouched.
		if a.nodes.cap > a.nodes.len {
			unsafe {
				prealloc_discard_pages(&u8(a.nodes.data) + uint(a.nodes.len) * sizeof(Node), uint(a.nodes.cap - a.nodes.len) * sizeof(Node))
			}
		}
		if a.children.cap > a.children.len {
			unsafe {
				prealloc_discard_pages(&u8(a.children.data) + uint(a.children.len) * sizeof(NodeId), uint(a.children.cap - a.children.len) * sizeof(NodeId))
			}
		}
	}
}

// discard_replaced_storage releases the resident pages of node and children
// buffers that were replaced by larger copies, for example when the transform
// stage reserves its append regions. Nothing reads a replaced buffer: every
// stage reaches the AST through `nodes`/`children`, which point to the copy.
// A buffer that is still current is left alone.
@[unsafe]
pub fn (a &FlatAst) discard_replaced_storage(old_nodes voidptr, old_nodes_cap int, old_children voidptr, old_children_cap int) {
	$if prealloc {
		if old_nodes != nil && old_nodes != a.nodes.data && old_nodes_cap > 0 {
			unsafe { prealloc_discard_pages(old_nodes, uint(old_nodes_cap) * sizeof(Node)) }
		}
		if old_children != nil && old_children != a.children.data && old_children_cap > 0 {
			unsafe { prealloc_discard_pages(old_children, uint(old_children_cap) * sizeof(NodeId)) }
		}
	}
}

// The parent index of a tree (FlatAst.parents, its snapshots and the pages and
// page table of a fork) bypasses V's allocator: the scoped arena of a worker
// would release it when the tree outlives the worker. With the Boehm GC it is
// collectable memory, so a tree that is dropped without free_parents releases
// its index like its nodes; C memory would stay allocated. Otherwise it comes
// from the C allocator, and free_parents releases it.

// parent_storage_alloc allocates `size` bytes of parent entries, which hold no
// pointers.
fn parent_storage_alloc(size uint) voidptr {
	$if gcboehm ? {
		return C.GC_MALLOC_ATOMIC(size)
	} $else {
		return unsafe { C.malloc(size) }
	}
}

// parent_page_table_alloc allocates a zeroed table of `count` page pointers.
fn parent_page_table_alloc(count int) &voidptr {
	$if gcboehm ? {
		// The collector finds the pages through the table, so it is scanned.
		return unsafe { &voidptr(C.GC_MALLOC(uint(count) * sizeof(voidptr))) }
	} $else {
		return unsafe { &voidptr(C.calloc(uint(count), sizeof(voidptr))) }
	}
}

// parent_storage_free releases memory of parent_storage_alloc or
// parent_page_table_alloc.
@[unsafe]
fn parent_storage_free(ptr voidptr) {
	$if gcboehm ? {
		C.GC_FREE(ptr)
	} $else {
		unsafe { C.free(ptr) }
	}
}
