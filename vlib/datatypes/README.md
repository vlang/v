# datatypes

This module provides implementations of less frequently used, but still common
data types.

V's `builtin` module is imported implicitly, and has implementations for arrays,
maps and strings. These are good for many applications, but there are a plethora
of other useful data structures/containers, like linked lists, priority queues,
trees, etc, that allow for algorithms with different time complexities, which may
be more suitable for your specific application.

It is implemented using generics, that you have to specialise for the type of
your actual elements. For example:
```v
import datatypes

mut stack := datatypes.Stack[int]{}
stack.push(1)
println(stack)
```

## Currently Implemented Datatypes:

- [x] Linked list
- [x] Doubly linked list
- [x] Stack (LIFO)
- [x] Queue (FIFO)
- [x] Min heap (priority queue)
- [x] Indexed priority queue
- [x] Set
- [x] Trie (prefix tree)
- [x] Union-find (disjoint set)
- [x] BTree ordered map and BTreeSet ordered set
- [x] Segment tree (range queries and point updates)
- [x] Fenwick tree (binary indexed tree)
- [x] Interval tree (overlapping interval queries)
- [x] Rope (balanced text buffer)
- [x] GapBuffer (cursor-local text buffer)
- [x] BiMap (bidirectional map)
- [x] MultiMap (ordered values per key)
- [x] SlotMap (generational arena)
- [x] Quadtree
- [x] Bloom filter
- [x] Cuckoo filter (probabilistic set with deletion)
- [x] CRDT Conflict-free replicated data types (`datatypes.crdt`)
- [ ] ...

`heapify(items)` builds a minimum heap from a copy of the input. `pushpop(item)` returns the
smallest of the item and heap contents; an empty heap returns the item unchanged.
`replace(item)` removes the existing minimum before inserting the item and errors on an empty
heap. `nlargest(n, items)` and `nsmallest(n, items)` return sorted copies with at most `n`
elements; nonpositive counts return an empty array.

## Indexed priority queue

`new_indexed_priority_queue[K, P]()` creates an empty minimum-priority queue with unique
keys. Keys must be valid V map keys, and priorities must support `<` with a consistent
total order; floating-point NaN priorities are unsupported. `push(key, priority)` inserts
a new key and errors if it already exists. `priority(key) ?P` returns the current priority,
and `update(key, priority)` changes it while restoring heap order and errors if the key is
missing. `peek() !K` and `pop() !K` return the key with the smallest priority; `remove(key)`
deletes a key and returns whether it was present. `contains(key)`, `len()`, `is_empty()`,
and `clear()` complete the container API.

## Directed graphs

`new_graph[T]()` creates a directed graph with V map keys as nodes.
`add_node` adds an isolated node; `add_edge(from, to)` adds both endpoints implicitly.
Parallel edges are accepted. `successors(node)` returns an independent array.
`topo_sort()` returns a result containing an ordering where each edge's source precedes its target.
`has_cycle()` detects cycles, including self-loops. An empty graph has an empty ordering.
Cycle errors list nodes that could not be ordered, including nodes downstream of a cycle.

## Trie

`new_trie[V]()` creates an empty prefix tree mapping string keys to values of type `V`.
`set(key, value)` inserts or replaces a key, `get(key)` returns an optional value, and
`contains(key)`/`len()`/`is_empty()` inspect the trie. `delete(key)` removes a key,
prunes nodes that no longer lead to any key, and reports whether the key was present.
`keys()` returns all keys in lexicographic byte order; `keys_with_prefix(prefix)` returns
matching keys in the same order, `has_prefix(prefix)` reports whether any key matches,
and `longest_prefix(key)` returns the longest stored key that prefixes `key`. Keys are
walked byte by byte, so prefix queries follow UTF-8 byte order. `clear()` resets the trie.

## Union-find

`new_union_find[T]()` creates an empty disjoint-set structure over V map keys.
`add(element)` inserts a singleton set, `contains(element)`, `len()`, and `is_empty()`
inspect membership, and `components()` returns the number of disjoint sets.
`union(a, b)` merges the sets containing `a` and `b`, inserting missing elements as
singletons first; it returns `true` only when two distinct sets were merged.
`connected(a, b)` reports whether both present elements share a set and does not add
missing elements. `find(element)` returns an optional representative and compresses
the path to it. `clear()` removes all elements while keeping the structure usable.

## Set

`Set[T]` is a hash set backed by V's built-in map. Elements must be valid V map
keys and are unique. `add(element)`, `add_all(elements)`, `remove(element)`,
`exists(element)`, `len()`/`size()`, `is_empty()`, `clear()`, and `array()` cover
basic membership and iteration; `array()` returns elements in insertion order.
`pick() !T` returns an arbitrary element, `pop() !T` removes and returns one,
and `rest() ![]T` returns all elements except the one returned by `pick()`; all
three return an error on an empty set. `copy()` returns an independent copy
(assigning a `Set` shares its backing map), and `==` compares membership.

`@union(other)`, `intersection(other)`, and `- other` return new sets without
mutating their operands. `is_subset_of(other)` reports whether the receiver is
a subset of `other`, and `is_superset_of(other)` reports whether `other` is a
subset of the receiver; both include equality. The legacy `subset(other)` method
is kept for compatibility and reports whether `other` is a subset of the
receiver (equivalent to `is_superset_of(other)`).

## BiMap

`new_bimap[K, V]()` creates an empty bidirectional map. Both keys and values must be valid
V map keys and must be unique. `set(key, value)` preserves the bijection: rebinding an
existing key to an unused value releases its old value, setting the same pair is a no-op,
and a value already mapped to another key returns an error and leaves the map unchanged.
`get(key) ?V` and `get_key(value) ?K` look up either direction, while `contains_key`,
`contains_value`, `len`, and `is_empty` inspect the map. `delete(key) bool` and
`delete_value(value) bool` remove both sides of the mapping, and `clear()` resets the map.
`keys()` returns keys in insertion order, `values()` returns values in the corresponding
key insertion order, `copy()` returns an independent copy, and `==` compares key-value pairs.

## MultiMap

`new_multimap[K, V]()` creates an empty map from keys to ordered lists of values.
Keys must be valid V map key types; duplicate values for one key are preserved in
insertion order and keys with no values are not stored. `add(key, value)` and
`add_all(key, values)` append values, `get(key)` returns an independent copy of
the values (or an empty array if absent), and `contains(key)`,
`contains_value(key, value)`, `value_count(key)`, `len()` (total values),
`key_count()`, `is_empty()`, and `keys()` (insertion order) inspect the map.
`remove_one(key, value)` removes the first matching value and deletes the key
when empty; `remove_all(key)` removes the key and returns its values. `clear()`
resets the map, and `copy()` returns an independent copy of the map and all value
lists.

## SlotMap

`new_slot_map[V]()` creates an empty generational arena storing values of type `V`.
`insert(value) SlotKey` returns a stable handle; `get(key) ?V`, `contains(key)`,
and `set(key, value) bool` access live entries. Removing an entry with
`remove(key) ?V` returns its value and invalidates the handle; freed slots are
reused by later inserts with an incremented generation, so stale handles never
resolve to new values. `clear()` invalidates every existing handle while keeping
the map reusable. `keys()` and `values()` return live entries in slot order, and
`len()`/`is_empty()` inspect the size.

## Cuckoo filter

`new_cuckoo_filter[T](hash_func, capacity)!` creates an empty probabilistic set
using `hash_func` to hash elements of type `T`, like `BloomFilter`. The bucket
count is rounded up to a power of two so that `capacity()` is at least
`capacity`; `capacity()` reports `bucket_count * 4` slots. Each stored element
uses a 16-bit fingerprint in one of two candidate buckets, allowing deletion
that a Bloom filter cannot support. `add(element)` returns `false` and leaves
the filter unchanged if no free slot is found after a bounded number of cuckoo
kicks; successful adds increment `len()` even for duplicate elements.
`contains(element)` may return false positives but never false negatives for
elements that were added and not removed. `remove(element)` deletes one
matching fingerprint and returns whether a match was found; a false-positive
lookup can also remove another element with the same fingerprint. `len()`,
`is_empty()`, `capacity()`, and `clear()` complete the API.

## Segment tree

`new_segment_tree[T](values, op)` builds a segment tree over `values` using an
associative binary operation `op`. The operation is called in left-to-right
order, so both commutative operations (`+`, min, max) and non-commutative ones
(string concatenation) work. `len()` and `is_empty()` inspect the tree;
`query(left, right)` returns the aggregate over the half-open range
`[left, right)` and errors on empty or out-of-range intervals; `update(index,
value)` replaces one element and recomputes ancestors, erroring on an invalid
index. Construction is O(n), queries and updates are O(log n).

## Fenwick tree

`new_fenwick_tree[T](values)` builds a binary indexed tree over `values` in O(n)
using O(n) storage; `T` must support `+`, `-`, and a zero value (signed integers
and floats work). `len()` and `is_empty()` inspect the tree. `prefix_sum(end)`
returns the sum of the half-open range `[0, end)`, `range_sum(left, right)`
returns the sum over `[left, right)` (an empty range returns zero), and
`point(index)` returns one element. `add(index, delta)` adds to an element and
`update(index, value)` replaces it; all queries and updates are O(log n) and
invalid bounds return errors.

## Interval tree

`new_interval_tree[T]()` creates an empty interval tree over closed intervals
`[start, end]` with values of type `T`. `insert(start, end, value)` adds an
interval and errors when `start > end`; point intervals are allowed and
intervals sharing a start are kept in insertion order.
`remove(start, end, value) bool` removes one matching interval.
`query(start, end) ![]T` returns the values of intervals overlapping the closed
range `[start, end]`, ordered by interval start and then insertion order, and
errors when `start > end`. `len()` and `is_empty()` inspect the tree. It is an
augmented AVL tree, so insertions, removals and queries take O(log n + k) for
`k` reported intervals.

## Rope

`new_rope(initial)` creates a mutable text buffer containing a copy of
`initial`. Positions and lengths are byte offsets, matching V string indexing;
`len()` and `is_empty()` inspect the buffer size. `insert(pos, text)` inserts at
`pos` and errors when `pos` is outside `[0, len()]`. `append(text)` adds text at
the end. `delete(pos, length)` removes bytes and errors when the range is
outside the buffer. `to_string()` returns the current contents as one string.
Edits take expected O(log n) time using a balanced tree of string chunks.

## Gap buffer

`new_gap_buffer(initial)` creates a cursor-based text buffer containing a copy
of `initial` with the cursor at the end. Positions are byte offsets matching V
string indexing; `len()`, `is_empty()`, and `cursor()` inspect the buffer and
the cursor position. `move_cursor(pos)` moves the cursor and errors when `pos`
is outside `[0, len()]`. `insert(text)` inserts at the cursor and advances it;
`delete(count)` removes bytes after the cursor, while `backspace(count)` removes
bytes before it and moves the cursor left; both error when the range is out of
bounds. `to_string()` returns the contents as a contiguous string. Inserting
k bytes takes amortized O(k) time (O(1) per byte). `delete` and `backspace`
take O(1) time, cursor moves take O(distance moved), and converting to a
string takes O(n). Construction and insertion panic if the resulting text
would exceed `max_int - 64` bytes.

## Ordered B-trees

`new_btree[K, V]()` creates an ordered map with logarithmic insert, lookup, and delete.
Keys must have consistent equality and a total order; floating-point NaN keys are unsupported.
`set(key, value)` inserts or replaces an entry, `get(key)` returns an optional value,
and `delete(key)` reports whether it removed an entry. `len()` and `is_empty()` describe its size.
`min_key()` and `max_key()` return optional bounds; `keys()` returns all keys in ascending order.

Pages have a fixed payload of 512 bytes by default, enlarged when necessary to fit
three entries and four child pointers. Use `new_btree_with_page_size[K, V](bytes)!`
to select a payload size. Sizes below this aligned minimum return an error.
Leaves store only entries. Internal pages reserve space for child pointers.
Each page uses the largest odd entry count that fits so it can split around a median.
The budget excludes node metadata and data referenced by entries, such as string contents.
The tree retains references according to normal V assignment rules. With `-gc none`,
nodes and page buffers are not reclaimed automatically.

`range_keys(lo, hi)` and `iterate(lo, hi)` include both bounds.
`iterate` returns `BTreeIter[BTreeEntry[K, V]]`, with `next()` returning an optional entry.
The iterator captures entries when it is created; subsequent insertion or removal does not
change that entry list. Values use ordinary V assignment semantics, without deep-cloning
references inside them. `next()` returns `none` when the captured entries are exhausted.

`new_btree_set[T]()` creates an ordered set with `add`, `contains`, `remove`, `len`,
`is_empty`, `min`, `max`, and inclusive `range(lo, hi)` methods.
`add` and `remove` report whether membership changed.
