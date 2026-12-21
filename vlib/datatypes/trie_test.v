module datatypes

fn test_trie_initial_state() {
	mut t := new_trie[int]()
	assert t.len() == 0
	assert t.is_empty() == true
	assert t.get('missing') == none
	assert t.contains('missing') == false
	assert t.keys().len == 0
	assert t.keys_with_prefix('').len == 0
	assert t.has_prefix('') == false
	assert t.has_prefix('a') == false
	assert t.longest_prefix('missing') == none
}

fn test_trie_set_get_overwrite_and_zero_values() {
	mut t := new_trie[int]()
	t.set('apple', 1)
	assert t.len() == 1
	assert t.contains('apple') == true
	assert t.get('apple') or { -1 } == 1

	t.set('app', 2)
	t.set('banana', 3)
	assert t.len() == 3
	assert t.get('app') or { -1 } == 2
	assert t.get('banana') or { -1 } == 3

	// Overwriting an existing key does not change the size.
	t.set('app', 20)
	assert t.len() == 3
	assert t.get('app') or { -1 } == 20

	// Zero values are stored values, not missing keys.
	t.set('zero', 0)
	assert t.contains('zero') == true
	assert t.get('zero') != none
	assert t.get('zero') or { -1 } == 0

	mut s := new_trie[string]()
	s.set('empty', '')
	assert s.contains('empty') == true
	assert s.get('empty') or { 'fallback' } == ''
}

fn test_trie_empty_key() {
	mut t := new_trie[string]()
	t.set('', 'root')
	assert t.len() == 1
	assert t.contains('') == true
	assert t.get('') or { 'no' } == 'root'
	assert t.keys() == ['']
	assert t.keys_with_prefix('') == ['']
	assert t.has_prefix('') == true
	assert t.longest_prefix('anything') or { 'none' } == ''

	t.set('a', 'letter')
	assert t.keys() == ['', 'a']
	assert t.keys_with_prefix('') == ['', 'a']
	assert t.longest_prefix('apple') or { 'none' } == 'a'

	assert t.delete('') == true
	assert t.contains('') == false
	assert t.len() == 1
	assert t.keys() == ['a']
}

fn test_trie_delete_and_readd() {
	mut t := new_trie[int]()
	assert t.delete('missing') == false

	t.set('cat', 1)
	t.set('car', 2)
	t.set('cart', 3)
	assert t.len() == 3

	assert t.delete('car') == true
	assert t.len() == 2
	assert t.contains('car') == false
	assert t.get('car') == none
	assert t.contains('cat') == true
	assert t.contains('cart') == true

	// Deleting an already deleted key is a no-op.
	assert t.delete('car') == false
	assert t.len() == 2

	// Re-adding a deleted key works.
	t.set('car', 20)
	assert t.len() == 3
	assert t.get('car') or { -1 } == 20
}

fn test_trie_delete_prunes_empty_nodes() {
	mut t := new_trie[int]()
	t.set('slow', 1)
	t.set('slower', 2)
	t.set('slowest', 3)
	assert t.root.children.len > 0

	// Deleting the shared prefix keeps the remaining keys intact.
	assert t.delete('slow') == true
	assert t.get('slower') or { -1 } == 2
	assert t.get('slowest') or { -1 } == 3
	assert t.keys() == ['slower', 'slowest']

	// Deleting all keys prunes the entire path back to the root.
	assert t.delete('slower') == true
	assert t.delete('slowest') == true
	assert t.len() == 0
	assert t.root.children.len == 0
	assert t.keys().len == 0
	assert t.has_prefix('slow') == false
}

fn test_trie_keys_are_sorted_and_unique() {
	mut t := new_trie[int]()
	for key in ['banana', 'apple', 'app', 'apricot', 'ban', 'a'] {
		t.set(key, key.len)
	}
	assert t.keys() == ['a', 'app', 'apple', 'apricot', 'ban', 'banana']
	assert t.len() == 6
	t.set('app', 99)
	assert t.keys() == ['a', 'app', 'apple', 'apricot', 'ban', 'banana']
	assert t.get('app') or { -1 } == 99
}

fn test_trie_prefix_queries() {
	mut t := new_trie[int]()
	for key in ['app', 'apple', 'application', 'apricot', 'banana', 'band', 'cat'] {
		t.set(key, key.len)
	}
	assert t.has_prefix('') == true
	assert t.has_prefix('app') == true
	assert t.has_prefix('appl') == true
	assert t.has_prefix('ban') == true
	assert t.has_prefix('bat') == false
	assert t.has_prefix('z') == false

	assert t.keys_with_prefix('app') == ['app', 'apple', 'application']
	assert t.keys_with_prefix('appl') == ['apple', 'application']
	assert t.keys_with_prefix('ban') == ['banana', 'band']
	assert t.keys_with_prefix('banana') == ['banana']
	assert t.keys_with_prefix('cat') == ['cat']
	assert t.keys_with_prefix('missing').len == 0
	assert t.keys_with_prefix('') == ['app', 'apple', 'application', 'apricot', 'banana', 'band',
		'cat']
}

fn test_trie_longest_prefix() {
	mut t := new_trie[string]()
	t.set('a', 'a')
	t.set('ab', 'ab')
	t.set('abc', 'abc')
	t.set('x', 'x')

	assert t.longest_prefix('') == none
	assert t.longest_prefix('abcd') or { '' } == 'abc'
	assert t.longest_prefix('abz') or { '' } == 'ab'
	assert t.longest_prefix('ay') or { '' } == 'a'
	assert t.longest_prefix('xylophone') or { '' } == 'x'
	assert t.longest_prefix('zzz') == none

	// A shorter stored key is still returned when the longer one is removed.
	assert t.delete('abc') == true
	assert t.longest_prefix('abcd') or { '' } == 'ab'
	assert t.delete('ab') == true
	assert t.longest_prefix('abcd') or { '' } == 'a'
}

fn test_trie_clear_and_reuse() {
	mut t := new_trie[int]()
	t.set('alpha', 1)
	t.set('beta', 2)
	assert t.len() == 2
	t.clear()
	assert t.len() == 0
	assert t.is_empty() == true
	assert t.keys().len == 0
	assert t.contains('alpha') == false
	assert t.get('alpha') == none
	assert t.has_prefix('') == false

	t.set('gamma', 3)
	assert t.len() == 1
	assert t.get('gamma') or { -1 } == 3
	assert t.keys() == ['gamma']
}

fn test_trie_unicode_keys() {
	mut t := new_trie[int]()
	t.set('привет', 1)
	t.set('привет мир', 2)
	t.set('мир', 3)
	assert t.get('привет') or { -1 } == 1
	assert t.get('привет мир') or { -1 } == 2
	assert t.get('мир') or { -1 } == 3
	assert t.keys_with_prefix('привет') == ['привет', 'привет мир']
	assert t.len() == 3
	assert t.keys() == ['мир', 'привет', 'привет мир']
}

fn test_trie_many_keys() {
	mut t := new_trie[int]()
	mut expected := []string{cap: 300}
	for i in 0 .. 300 {
		key := 'key_${i}'
		t.set(key, i)
		expected << key
	}
	expected.sort()
	assert t.len() == 300
	assert t.keys() == expected
	for i in 0 .. 300 {
		assert t.get('key_${i}') or { -1 } == i
	}
	assert t.keys_with_prefix('key_1').len == 111
	assert t.has_prefix('key_29') == true
	assert t.has_prefix('missing') == false
	assert t.longest_prefix('key_1234') or { '' } == 'key_123'
}

fn test_trie_randomized_set_delete_and_prefix() {
	mut seed := 97531
	mut t := new_trie[int]()
	mut reference := map[string]int{}
	for step in 0 .. 500 {
		seed = (seed * 17 + 13) % 1000003
		key := 'k${seed % 30}_${(seed >> 5) % 5}'
		if seed % 3 == 0 {
			removed := t.delete(key)
			assert removed == (key in reference)
			reference.delete(key)
		} else {
			t.set(key, step)
			reference[key] = step
		}
		assert t.len() == reference.len
	}
	mut expected_keys := reference.keys()
	expected_keys.sort()
	assert t.keys() == expected_keys
	for key, value in reference {
		assert t.contains(key) == true
		assert t.get(key) or { -1 } == value
	}
	for prefix in ['', 'k1', 'k2', 'k3', 'k4', 'k9', 'missing'] {
		mut expected_prefix := []string{}
		for key in expected_keys {
			if key.starts_with(prefix) {
				expected_prefix << key
			}
		}
		assert t.keys_with_prefix(prefix) == expected_prefix
		assert t.has_prefix(prefix) == (expected_prefix.len > 0)
	}
}

fn test_trie_long_keys_do_not_use_the_call_stack() {
	mut t := new_trie[int]()
	key := 'a'.repeat(65536)
	t.set(key, 1)
	t.set('ab', 2)
	t.set('z', 3)
	assert t.keys() == [key, 'ab', 'z']
	assert t.keys_with_prefix('a') == [key, 'ab']
}
