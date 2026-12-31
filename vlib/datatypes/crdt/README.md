# datatypes.crdt

`datatypes.crdt` provides Conflict-free Replicated Data Types (CRDTs) for distributed
and concurrent applications.

CRDTs are data structures that can be replicated across multiple nodes in a network,
where replicas can be updated independently and concurrently without coordination,
and always converge to the same state when merged.

## Available Types

### Dots

#### Dot
A dot uniquely identifies one event as `(actor, counter)`. `new_dot(actor, counter)`
creates a dot, `next()` returns the next counter for the same actor (or an error
when the counter is exhausted), and `==` compares actor and counter. Dots are the
building blocks for causal contexts and dotted version vectors.

```v nofmt
import datatypes.crdt

first := crdt.new_dot('node_a', 1)
second := first.next() or { panic(err) }
println(first == crdt.new_dot('node_a', 1)) // true
println(second.counter) // 2
```

### Clocks

#### VClock (Vector Clock)
A vector clock that maps each replica identity to a logical counter to track
causality between events. `increment` advances one replica's counter, `merge`
keeps the maximum counter for every replica, and `happens_before`,
`happens_after`, and `concurrent_with` compare two clocks. Setting a counter to
`0` removes that replica from the clock.

```v nofmt
import datatypes.crdt

mut a := crdt.new_vclock()
mut b := crdt.new_vclock()

a.increment('node_a')
a.increment('node_a')
b.merge(&a)
b.increment('node_b')

println(a.happens_before(&b)) // true
println(b.get('node_a')) // 2
println(a.get('node_b')) // 0
```

#### DottedVersionVector
A causal context stored as a set of dots. Each actor's contiguous observed
prefix is kept compactly in a version vector, while non-contiguous dots above the
prefix are stored explicitly. `add(dot)` records a dot (counter `0` and covered
dots are ignored), `contains(dot)` checks membership, and `version(actor)`
returns the contiguous prefix. `merge(other)` takes the union of both contexts
and compacts contiguous dots; it is commutative, associative, and idempotent.
`happens_before`, `happens_after`, and `concurrent_with` compare contexts, and
`==` checks causal-set equality. `len()`, `is_empty()`, `actors()`, and
`dot_count()` inspect the context.

```v nofmt
import datatypes.crdt

mut a := crdt.new_dotted_version_vector()
a.add(crdt.new_dot('node_a', 1))
a.add(crdt.new_dot('node_a', 3))
println(a.contains(crdt.new_dot('node_a', 2))) // false

other := crdt.from_dots([crdt.new_dot('node_a', 2)])
a.merge(&other)
println(a.version('node_a')) // 3
println(a.dot_count()) // 3
```

#### HLC (Hybrid Logical Clock)
A per-replica logical clock combining physical UTC milliseconds with a logical
counter. `tick()` advances the clock for a local event at the current wall time;
`receive(remote)` incorporates a remote `HLCTimestamp` and returns the new local
timestamp. The clock stays monotonic when wall time moves backwards, remote
timestamps are ahead, or the wall time jumps forward. `tick_at(wall_millis)` and
`receive_at(remote, wall_millis)` accept an explicit wall time for deterministic
clocks and tests; `new_hlc_with_state` restores a persisted state, `current()`
reads the timestamp without advancing, and `id()` returns the replica identity.
`HLCTimestamp.compare(other)` orders by physical time, logical counter, and then
replica id; `==` checks exact equality and `<` sorts in that total order.

```v nofmt
import datatypes.crdt

mut a := crdt.new_hlc_with_id('node_a')
mut b := crdt.new_hlc_with_id('node_b')
sent := a.tick_at(1000)
received := b.receive_at(&sent, 1000)
println(sent < received) // true
println(received.physical) // 1000
```

### Registers

#### LWWRegister[T] (Last-Write-Wins Register)
A register holding a single value. Each write is tagged with a timestamp and the
writing replica's identity. Merging keeps the write with the highest timestamp,
breaking ties by the lexicographically greater replica identity.
Local writes advance the timestamp strictly. If an explicit write or merge brings
it to `max_i64`, `set` panics and leaves the register unchanged.

```v nofmt
import datatypes.crdt

mut r1 := crdt.new_lwwregister_with_id[string]('node_a')
mut r2 := crdt.new_lwwregister_with_id[string]('node_b')

r1.set_with_timestamp('old', 10)
r2.set_with_timestamp('new', 20)

r1.merge(&r2)
println(r1.get() or { 'unset' }) // new
```

#### MVRegister[T] (Multi-Value Register)
A register that preserves all concurrent writes instead of resolving them with a
timestamp. A write discards values observed by that replica; concurrent values
remain available and are returned in writer identity order.

```v nofmt
import datatypes.crdt

mut r1 := crdt.new_mvregister_with_id[string]('node_a')
mut r2 := crdt.new_mvregister_with_id[string]('node_b')

r1.set('from_a')
r2.set('from_b')
r1.merge(&r2)
println(r1.values()) // ['from_a', 'from_b']

r1.set('resolved')
println(r1.values()) // ['resolved']
```

### Counters

#### GCounter (Grow-only Counter)
A state-based counter that only increases monotonically. Merging takes the maximum
counter value for each replica identity.

```v nofmt
import datatypes.crdt

mut c1 := crdt.new_gcounter_with_id('node_a')
mut c2 := crdt.new_gcounter_with_id('node_b')

c1.increment()
c1.increment_value(5)
c2.increment_value(3)

c1.merge(&c2)
println(c1.value()) // 9
```

#### DeltaGCounter (Delta-state Grow-only Counter)
A delta-state grow-only counter. `take_delta` returns the absolute per-replica
counters changed since the previous call, so replicas can synchronize only changes.
`merge_delta` applies such a delta idempotently, and full `merge` combines states.
Remote changes absorbed through either merge method are also buffered for forwarding.

```v nofmt
import datatypes.crdt

mut c1 := crdt.new_delta_gcounter_with_id('node_a')
mut c2 := crdt.new_delta_gcounter_with_id('node_b')

c1.increment_value(5)
c2.merge_delta(c1.take_delta())
c2.increment_value(3)
println(c2.value()) // 8
// take_delta() returns {'node_a': 5, 'node_b': 3}
```

#### PNCounter (Positive-Negative Counter)
A counter that supports both increments and decrements by pairing two G-Counters:
one for positive increments and one for negative decrements.

```v nofmt
import datatypes.crdt

mut pn := crdt.new_pncounter()
pn.increment_value(10)
pn.decrement_value(4)
println(pn.value()) // 6
```

#### DeltaPNCounter (Delta-state Positive-Negative Counter)
A delta-state counter that supports both increments and decrements by pairing
positive and negative grow-only maps. `take_delta` returns pending
`(positive, negative)` maps of absolute per-replica counters, so replicas can
synchronize only changes. `merge_delta` applies such deltas idempotently, and
full `merge` combines states. Remote changes absorbed through either merge method
are also buffered for forwarding.

```v nofmt
import datatypes.crdt

mut pn1 := crdt.new_delta_pncounter_with_id('node_a')
mut pn2 := crdt.new_delta_pncounter_with_id('node_b')

pn1.increment_value(5)
pn1.decrement_value(2)
positive, negative := pn1.take_delta()
pn2.merge_delta(positive, negative)

println(pn2.value()) // 3
```

### Sets

#### GSet[T] (Grow-only Set)
A set where elements can only be added, never removed. Merge is a set union.

```v nofmt
import datatypes.crdt

mut s := crdt.new_gset[string]()
s.add('apple')
println(s.lookup('apple')) // true
```

#### TwoPhaseSet[T] (2P-Set)
A two-phase set allowing additions and removals. An element once removed can never
be re-added.

```v nofmt
import datatypes.crdt

mut tps := crdt.new_two_phase_set[string]()
tps.add('item')
tps.remove('item')
println(tps.lookup('item')) // false
```

#### LWWESet[T] (Last-Write-Wins Element Set)
An element set where each addition and removal is associated with a timestamp.
Elements can be re-added and re-removed repeatedly. Timestamp ties are resolved
by configurable bias (`.add_wins` or `.remove_wins`).

```v nofmt
import datatypes.crdt

mut lww := crdt.new_lwweset[string]()
lww.add('doc')
lww.remove('doc')
lww.add('doc') // Re-added with a newer timestamp
println(lww.lookup('doc')) // true
```

#### ORSet[T] (Observed-Removed Set / Add-Wins Set)
An observed-removed set that uniquely tracks additions with internal tags.
Removing an element only removes the tags observed so far at that replica.
Concurrent additions and removals result in additions winning (Add-Wins).

```v nofmt
import datatypes.crdt

mut orset := crdt.new_orset[string]()
orset.add('doc')
orset.remove('doc')
orset.add('doc') // Re-added with a fresh unique tag
println(orset.lookup('doc')) // true
```

#### ORSWOT[T] (Observed-Remove Set Without Tombstones)
An add-wins observed-remove set backed by a `DottedVersionVector` causal
context and active dots per element. `add(elem)` creates a fresh dot for this
replica and returns it; `add_with_dot(elem, dot)` applies an explicit fresh dot
and ignores zero or already-observed dots; `remove(elem)` deletes active dots
while the context remembers that they were observed, so stale replicas cannot
resurrect removed elements. `lookup(elem)` / `contains(elem)` report membership,
`elements()`, `len()`, `is_empty()`, and `dots(elem)` inspect the active state.
`merge(other)` keeps dots active on both replicas plus unobserved concurrent
additions and is commutative, associative, and idempotent.

```v nofmt
import datatypes.crdt

mut a := crdt.new_orswot_with_id[string]('node_a')
mut b := crdt.new_orswot_with_id[string]('node_b')

a.add('doc')
b.add('doc') // concurrent add on another replica
a.merge(&b)
println(a.lookup('doc')) // true
println(a.dots('doc').len) // 2

a.remove('doc')
b.merge(&a)
println(b.lookup('doc')) // false
```

#### RWORSet[T] (Remove-Wins Observed-Remove Set)
A remove-wins observed-remove set. Each removal is recorded in a per-element
version clock, and every addition remembers the removal clock it observed. An
element is present while at least one addition has observed every removal for
it: a removal concurrent with an addition wins, while an addition made after
observing the removal revives the element. `add(elem)` returns a fresh unique
tag; `add_with_tag(elem, tag)` inserts an explicit tag and ignores empty or
duplicate tags; `remove(elem)` records a new removal; `lookup`/`contains`,
`elements`, `len`, `is_empty`, and `add_tags` inspect the state. `merge(other)`
is commutative, associative, and idempotent, and removal clocks are kept as
tombstones so stale replicas cannot resurrect removed elements.

```v nofmt
import datatypes.crdt

mut a := crdt.new_rwor_set_with_id[string]('node_a')
mut b := crdt.new_rwor_set_with_id[string]('node_b')

a.add('doc')
b.merge(&a)
b.remove('doc')
a.add('doc') // concurrent with b's removal
a.merge(&b)
println(a.lookup('doc')) // false: remove wins
a.add('doc') // causally after the removal
println(a.lookup('doc')) // true
```

#### ORMultiset[T] (Observed-Remove Multiset / Counter Set)
A state-based observed-remove multiset. Every added occurrence gets a unique dot
in a causal context, so an element can be added multiple times and `count(elem)`
returns its number of active occurrences. `remove(elem)` decrements the count by
removing one observed occurrence while keeping its dot in the context, so stale
merges cannot resurrect it; concurrent additions that the remover did not observe
survive. Concurrent removes on different replicas can pick the same occurrence, in
which case the count drops only once after merging. `len()` returns the total number
of occurrences, `is_empty()`, `dots()` and `elements()` inspect the state,
`merge(other)` is commutative, associative, and idempotent, and `==` compares the
causal context and active dots.

```v nofmt
import datatypes.crdt

mut a := crdt.new_or_multiset_with_id[string]('node_a')
mut b := crdt.new_or_multiset_with_id[string]('node_b')
a.add('apple')
a.add('apple')
b.merge(&a)
a.add('apple')
b.remove('apple')
a.merge(&b)
println(a.count('apple')) // 2
```

#### DeltaORSet[T] (Delta-state Observed-Remove Set)
A delta-state ORSWOT: the full state is an `ORSWOT[T]` and operations also
accumulate a compact pending delta. `add(elem)` and `add_with_dot(elem, dot)`
update the state and pending additions; `remove(elem)` records observed active
dots as removals in the delta context. `take_delta()` returns an independent
`ORSWOT[T]` delta and resets the pending buffer; `merge_delta(delta)` applies a
delta and buffers it for forwarding, while full `merge(other)` combines states
and forwards remote state. `lookup`/`contains`, `elements`, `len`, `is_empty`,
and `dots` inspect the full state; `==` compares full states and ignores local
pending buffers.

```v nofmt
import datatypes.crdt

mut a := crdt.new_delta_or_set_with_id[string]('node_a')
mut b := crdt.new_delta_or_set_with_id[string]('node_b')

a.add('doc')
delta := a.take_delta()
b.merge_delta(&delta)
println(b.lookup('doc')) // true

b.remove('doc')
removal := b.take_delta()
a.merge_delta(&removal)
println(a.lookup('doc')) // false
```

### Maps

#### LWWMap[K, V] (Last-Write-Wins Map)
A map where each key is a last-write-wins register. Reads and writes are per key;
deletions are stored as tombstones so stale replicas cannot resurrect removed keys.
Merging compares timestamps first and breaks ties by the greater writer identity.
If a key's timestamp reaches `max_i64`, `set` and `remove` panic for that key
without changing its value or tombstone. Other keys remain writable.

```v nofmt
import datatypes.crdt

mut m1 := crdt.new_lwwmap_with_id[string, int]('node_a')
mut m2 := crdt.new_lwwmap_with_id[string, int]('node_b')

m1.set_with_timestamp('count', 1, 10)
m2.set_with_timestamp('count', 2, 20)
m2.remove_with_timestamp('obsolete', 30)
m1.merge(&m2)

println(m1.get('count') or { -1 }) // 2
println(m1.contains('obsolete')) // false
```

#### ORMap[K, V] (Observed-Removed Map / Add-Wins Map)
A map where every write to a key gets a unique tag and removing a key removes
only the tags observed by that replica. Concurrent writes to the same key are all
preserved, and a concurrent write wins over a removal that did not observe it.
When calling `set_with_tag`, use a fresh tag for each distinct write across all replicas.
Replaying a tag already seen for that key has no effect, even after removal.

```v nofmt
import datatypes.crdt

mut m1 := crdt.new_ormap[string, string]()
mut m2 := crdt.new_ormap[string, string]()

m1.set_with_tag('doc', 'from_a', 'a')
m2.set_with_tag('doc', 'from_b', 'b')
m1.merge(&m2)

println(m1.values('doc')) // ['from_a', 'from_b']
m1.remove('doc')
println(m1.contains('doc')) // false
```

#### DeltaORMap[K, V] (Delta-state Observed-Removed Map)
A delta-state ORMap: the full state is an `ORMap[K, V]` and `set`,
`set_with_tag`, and `remove` also record changes in a pending ORMap delta.
`take_delta()` returns an independent delta of added tags and removal markers
and resets the pending buffer. `merge_delta(delta)` applies a delta and buffers
it for forwarding, while full `merge(other)` combines states and forwards remote
state. `values`, `contains`, `len`, `is_empty`, and `keys` inspect the full
state; `==` compares full states and ignores local pending buffers.

```v nofmt
import datatypes.crdt

mut a := crdt.new_delta_or_map[string, string]()
mut b := crdt.new_delta_or_map[string, string]()

a.set('doc', 'from_a')
delta := a.take_delta()
b.merge_delta(&delta)
println(b.values('doc')) // ['from_a']

b.remove('doc')
removal := b.take_delta()
a.merge_delta(&removal)
println(a.contains('doc')) // false
```

### Sequences

#### RGA[T] (Replicated Growable Array)
A sequence CRDT where every inserted element gets a unique `Dot` id and remembers
the predecessor it was inserted after. The sequence is the pre-order traversal of
the insertion tree, with sibling insertions ordered deterministically by descending
dot `(counter, actor)`. `insert(index, value)` inserts at a live position and
returns the new dot; `delete_at(index)` marks an element as a tombstone and returns
its value, so concurrent insertions anchored on deleted elements remain valid.
`values()`, `ids()`, `value_at(index)`, `len()`, and `is_empty()` inspect the live
sequence; `merge(other)` is commutative, associative, and idempotent, and `==`
compares ordered nodes, tombstones, and live values.

```v nofmt
import datatypes.crdt

mut a := crdt.new_rga_with_id[string]('node_a')
mut b := crdt.new_rga_with_id[string]('node_b')

a.insert(0, 'base') or { panic(err) }
b.merge(&a)
a.insert(1, 'from_a') or { panic(err) }
b.insert(1, 'from_b') or { panic(err) }

a.merge(&b)
println(a.values()) // ['base', 'from_b', 'from_a']
a.delete_at(0) or { panic(err) }
println(a.values()) // ['from_b', 'from_a']
```

#### TextCRDT (Collaborative Text)
A collaborative text CRDT built on `RGA[rune]`. Positions and lengths are rune
indices, so edits never split a UTF-8 code point. `insert(index, text)` inserts
text at a rune position and `delete(index, length)` removes a rune range; both
error when out of bounds. `to_string()`, `len()`, `is_empty()`, and `id()`
inspect the text. `merge(other)` is commutative, associative, and idempotent, and
`==` compares the internal RGA state. Concurrent insertions at the same position
are ordered deterministically, and deletions keep tombstones so concurrent
insertions anchored on deleted text remain in place.

```v nofmt
import datatypes.crdt

mut a := crdt.new_text_crdt_with_id('node_a')
mut b := crdt.new_text_crdt_with_id('node_b')

a.insert(0, 'hello') or { panic(err) }
b.merge(&a)
a.insert(5, '!') or { panic(err) }
b.delete(0, 1) or { panic(err) }

a.merge(&b)
println(a.to_string()) // 'ello!'
```
