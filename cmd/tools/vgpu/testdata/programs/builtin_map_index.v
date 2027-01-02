// Maps of many entries: lookups, order, deletions, loops that change the map, copies.

struct Table {
mut:
	names map[string]int
	ids   map[int]string
}

enum Kind {
	a
	b
	c
}

fn fill(mut m map[string]int, n int) {
	for i in 0 .. n {
		m['key${i}'] = i
	}
}

fn order(m map[string]int) string {
	mut s := ''
	for k, v in m {
		s += '${k}=${v} '
	}
	return s
}

fn lengths() {
	// Keys of each length, which differ in one byte only, also near the ends of words.
	mut m := map[string]int{}
	for n in 0 .. 40 {
		for i in 0 .. n {
			m['a'.repeat(i) + 'b' + 'a'.repeat(n - i - 1)] = n * 100 + i
		}
		m['a'.repeat(n)] = n
	}
	mut bad := 0
	for n in 0 .. 40 {
		for i in 0 .. n {
			if m['a'.repeat(i) + 'b' + 'a'.repeat(n - i - 1)] != n * 100 + i {
				bad++
			}
		}
		if m['a'.repeat(n)] != n {
			bad++
		}
		if 'a'.repeat(n) + 'c' in m {
			bad++
		}
	}
	println('${m.len} ${bad} ${m['']}')
}

fn deletions() {
	mut m := map[string]int{}
	fill(mut m, 1000)
	for i in 0 .. 1000 {
		if i % 7 != 0 {
			m.delete('key${i}')
		}
	}
	m.delete('missing')
	m['key7'] = -7
	m.delete('key14')
	m['key14'] = -14
	m['new'] = 1
	mut sum := 0
	for i in 0 .. 1000 {
		sum += m['key${i}'] or { 1 }
	}
	println('${m.len} ${sum} ${m.keys()[..5]} ${m.keys()[m.len - 3..]}')
	for k in m.keys() {
		m.delete(k)
	}
	println('${m.len} ${m.keys()} ${'key7' in m}')
	fill(mut m, 3)
	println(order(m))
	m.clear()
	println('${m.len} ${order(m)}')
	fill(mut m, 20)
	println(order(m))
}

fn loops() {
	mut m := map[int]int{}
	for i in 0 .. 12 {
		m[i] = i * i
	}
	// Later entries that the body deletes are not visited, and new ones are.
	mut seen := []int{}
	for k, _ in m {
		seen << k
		if k < 6 {
			m.delete(k + 6)
		}
		if k == 5 {
			m[100] = 1
			m[101] = 2
		}
		if k == 100 {
			m[102] = 3
		}
	}
	println(seen)
	println(m)
	for k, mut v in m {
		if k > 3 {
			continue
		}
		v += 1000
	}
	println(m)
	for k, _ in m {
		m.delete(k)
	}
	println(m.len)
}

fn copies() {
	mut t := Table{}
	for i in 0 .. 50 {
		t.names['n${i}'] = i
		t.ids[i * 1000] = 'n${i}'
	}
	mut a := t.names.clone()
	a['n3'] = 333
	a['extra'] = 1
	a.delete('n4')
	t.names['other'] = 2
	println('${a.len} ${t.names.len} ${a['n3']} ${t.names['n3']} ${'n4' in a} ${'n4' in t.names} ${'other' in a}')
	mut b := a.move()
	println('${a.len} ${b.len} ${b['n49']} ${'n49' in a}')
	a['x'] = 1
	b['y'] = 2
	println('${a} ${b.len} ${b['y']} ${'x' in b} ${b.keys().last()}')
	c := {
		...b
		'z': 5
	}
	println('${b.len} ${c.len} ${c['z']} ${c['n10']}')
	println(b.clone() == b)
	println(c == b)
	println(t.ids[49000] + t.ids[7] + '|')
}

fn nested() {
	mut m := map[string]map[int][]string{}
	for i in 0 .. 30 {
		m['k${i % 11}'][i] << 'v${i}'
		m['k${i % 11}'][i] << 'w'
	}
	println('${m.len} ${m['k3']} ${m['k10'].len}')
	mut counts := map[Kind]int{}
	for i in 0 .. 9 {
		counts[unsafe { Kind(i % 3) }]++
	}
	println(counts)
	mut letters := map[rune]int{}
	for r in 'the quick brown fox jumps over the lazy dog' {
		letters[rune(r)]++
	}
	println('${letters.len} ${letters[`o`]} ${letters[`t`]} ${letters[`A`]}')
	mut big := map[u64]u8{}
	for i in u64(0) .. 300 {
		big[i << 55] = u8(i)
		big[i] = u8(i)
	}
	println('${big.len} ${big[u64(299) << 55]} ${big[255]}')
}

fn main() {
	lengths()
	deletions()
	loops()
	copies()
	nested()
}
