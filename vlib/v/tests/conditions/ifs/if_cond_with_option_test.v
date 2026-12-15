import strconv

interface Sample {
mut:
	get_next() int
}

struct SampleA {
mut:
	state int
}

fn (mut sample SampleA) get_next() int {
	sample.state++
	return sample.state
}

struct SampleB {
mut:
	state int = 1
}

fn (mut sample SampleB) get_next() int {
	sample.state += 2
	return sample.state
}

fn create_sampler(input string) Sample {
	return if strconv.atoi(input) or { 0 } == 0 { Sample(SampleA{}) } else { Sample(SampleB{}) }
}

fn test_if_cond_with_option() {
	cases := {
		'0':       [1, 2]
		'1':       [3, 5]
		'invalid': [1, 2]
	}
	for input, expected in cases {
		mut sample := create_sampler(input)
		assert sample.get_next() == expected[0]
		assert sample.get_next() == expected[1]
	}
}
