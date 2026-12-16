// vtest vflags: -d ownership -gc none

struct Cat {
	name string
}

struct Dog {
	name string
}

type Animal = Cat | Dog

const cat = Cat{
	name: 'cat'
}

fn test_match_smartcast_cleanup() {
	mut animal := Animal{}
	animal = cat
	match mut animal {
		Cat {
			assert animal.name == cat.name
		}
		else {
			assert false
		}
	}
}
