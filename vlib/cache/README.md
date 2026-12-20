# cache

`new_lru[K, V](capacity)` creates a least-recently-used cache with a positive capacity.
`put` inserts or replaces a value; `get` returns an optional reference and promotes a hit.
`get_or_compute` returns a reference, calling its factory only on a miss.
`contains` does not change recency.
`delete` reports whether a key was present, and `len` counts stored entries.
Recency is maintained in O(1) with a map plus a doubly linked list, so lookup,
insertion, update, and deletion are constant time on average.

`new_ttl[K, V](ttl)` creates a cache whose entries expire after the given duration.
`set` restarts an entry's TTL; `get` returns an optional reference and removes an expired
entry.
`purge_expired` removes all expired entries and returns their count.
`len` includes expired entries until they are accessed or purged.
Expiry has millisecond resolution; a TTL below one millisecond expires immediately.
The default clock is monotonic. `new_ttl_with_clock[K, V](ttl, now)` accepts a callback
returning millisecond timestamps; custom clocks should be monotonic too.

Both caches are single-threaded. Synchronize access before sharing a cache between threads.
A returned reference is valid until the cache is mutated; clone the value for independent
storage. Keys must be supported V map keys.
