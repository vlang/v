module datatypes

fn test_min_heap() {
	mut heap := MinHeap[int]{}
	heap.insert(2)
	heap.insert(0)
	heap.insert(8)
	heap.insert(4)
	heap.insert(1)

	assert heap.pop()! == 0
	assert heap.pop()! == 1
	assert heap.pop()! == 2
	assert heap.pop()! == 4
	assert heap.pop()! == 8
	if _ := heap.pop() {
		panic('expected none')
	}
}

fn test_min_heap_insert_many() {
	mut heap := MinHeap[int]{}
	elem := [2, 0, 8, 4, 1]
	heap.insert_many(elem)

	assert heap.pop()! == 0
	assert heap.peek()! == 1
	heap.pop()!
	assert heap.peek()! == 2
}

struct Item {
	data     string
	priority int
}

fn (lhs Item) < (rhs Item) bool {
	return rhs.priority < lhs.priority
}

fn test_min_heap_custom() {
	mut heap := MinHeap[Item]{}
	heap.insert(Item{'buz', 10})
	heap.insert(Item{'qux', 0})
	heap.insert(Item{'baz', 50})
	heap.insert(Item{'foo', 100})
	heap.insert(Item{'bar', 80})

	assert heap.pop()!.data == 'foo'
	assert heap.pop()!.data == 'bar'
	assert heap.pop()!.data == 'baz'
	assert heap.pop()!.data == 'buz'
	assert heap.pop()!.data == 'qux'
	if _ := heap.pop() {
		panic('expected none')
	}
}

fn test_heap_len() {
	mut heap := MinHeap[int]{}
	heap.insert(2)
	assert heap.len() == 1
	heap.insert(0)
	heap.insert(8)
	heap.insert(4)
	assert heap.len() == 4
	heap.insert(1)

	assert heap.len() == 5
	heap.pop()!
	heap.pop()!
	heap.pop()!
	assert heap.len() == 2
	heap.pop()!
	heap.pop()!
	assert heap.len() == 0
	heap.pop() or {}
	assert heap.len() == 0
}

fn test_heapify_matches_sorted() {
	mut h := heapify([5, 3, 8, 1, 9, 2, 7])
	assert h.len() == 7
	mut drained := []int{}
	for {
		drained << h.pop() or { break }
	}
	assert drained == [1, 2, 3, 5, 7, 8, 9]
	assert h.len() == 0
}

fn test_heapify_empty_and_single() {
	mut h := heapify([]int{})
	assert h.len() == 0
	if _ := h.pop() {
		assert false, 'empty heap pop must error'
	} else {
		assert err.msg() == 'Heap is empty'
	}
	single := heapify([42])
	assert single.peek()! == 42
}

fn test_pushpop_and_replace() {
	mut h := heapify([1, 3, 5])
	assert h.pushpop(0)! == 0, 'incoming smaller than root: returns it'
	assert h.pop()! == 1
	mut h2 := heapify([1, 3, 5])
	assert h2.replace(4)! == 1, 'replace pops first, then pushes'
	assert h2.pop()! == 3
	assert h2.pop()! == 4
	assert h2.pop()! == 5
}

fn test_nlargest() {
	assert nlargest(3, [5, 1, 9, 3, 7]) == [9, 7, 5]
	assert nlargest(1, [5, 1, 9, 3]) == [9]
	assert nlargest(0, [1, 2, 3]).len == 0
	assert nlargest(10, [4, 2, 8]) == [8, 4, 2], 'k > len returns all, sorted'
	assert nlargest(2, []int{}).len == 0
}

fn test_nsmallest() {
	assert nsmallest(3, [5, 1, 9, 3, 7]) == [1, 3, 5]
	assert nsmallest(2, [5, 1, 9, 3]) == [1, 3]
	assert nsmallest(10, [4, 2, 8]) == [2, 4, 8]
	assert nsmallest(0, [1, 2]).len == 0
	assert nsmallest(2, [1, 1, 1]) == [1, 1], 'duplicates are kept'
}

fn test_heapq_edges_and_input_ownership() {
	mut empty := heapify([]int{})
	assert empty.pushpop(7)! == 7
	assert empty.len() == 0
	if _ := empty.replace(4) {
		assert false, 'replace needs an existing element'
	} else {
		assert err.msg() == 'Heap is empty'
	}
	input := [3, 1, 2]
	mut heap := heapify(input)
	assert input == [3, 1, 2]
	assert heap.pushpop(1)! == 1
	assert heap.len() == 3
	assert heap.pop()! == 1
	assert heap.pushpop(4)! == 2
	assert heap.pop()! == 3
	assert heap.pop()! == 4
	assert nlargest(2, ['b', 'a', 'c']) == ['c', 'b']
	assert nsmallest(2, ['b', 'a', 'c']) == ['a', 'b']
	assert nlargest(-1, input) == []int{}
	assert nsmallest(-1, input) == []int{}
	assert input == [3, 1, 2]
}

fn test_is_empty() {
	mut stack := Stack[int]{}
	assert stack.is_empty() == true
	stack.push(1)
	assert stack.is_empty() == false
}

fn test_len() {
	mut stack := Stack[int]{}
	assert stack.len() == 0
	stack.push(1)
	assert stack.len() == 1
	stack.pop()!
	assert stack.len() == 0
}

fn test_peek() {
	mut stack := Stack[int]{}
	stack.push(1)
	assert stack.peek()! == 1
	stack.push(2)
	assert stack.peek()! == 2
	stack = Stack[int]{}
	stack.peek() or { return }
	assert false
}

fn test_push() {
	mut stack := Stack[int]{}
	stack.push(1)
	assert stack.peek()! == 1
	stack.push(2)
	assert stack.peek()! == 2
	stack.push(3)
	assert stack.peek()! == 3
}

fn test_pop() {
	mut stack := Stack[int]{}
	stack.push(1)
	stack.push(2)
	stack.push(3)
	assert stack.pop()! == 3
	stack.push(4)
	assert stack.pop()! == 4
	assert stack.pop()! == 2
	stack = Stack[int]{}
	stack.pop() or { return }
	assert false
}

fn test_array() {
	mut stack := Stack[int]{}
	stack.push(1)
	stack.push(2)
	assert stack.array() == [1, 2]
}
