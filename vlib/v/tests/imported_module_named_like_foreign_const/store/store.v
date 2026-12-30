module store

// main imports modules of these names and cannot see the constants.
const items = [1, 2, 3]
const words = 'own'

pub fn total() int {
	mut sum := 0
	for item in items.clone() {
		sum += item
	}
	return sum + items.first() + items.index(3)
}

pub fn text() string {
	return words.to_upper() + words.repeat(2)
}
