struct Inner {
	s string
	a []string
	m map[string]string
	o ?string
	r rune
}

struct Own {
	v int
}

fn (o Own) str() string {
	return 'own\n${o.v}'
}

struct Deep {
	i  Inner
	l  []Own
	o  ?Own
	mo map[string]Own
	fx [2]string
	ma []map[string]int
	mm map[string]map[string]int
	mi map[int][]string
}

type Sum = Inner | Own | string

struct WithSum {
	s Sum
	t []Sum
}

type Num = int
type Text = string

struct Al {
	n Num
	t Text
}

struct Gen[T] {
	x T
}

@[params]
struct Priv {
pub mut:
	x int @[required]
mut:
	y f32
}

enum Color {
	red
}

fn main() {
	i := Inner{'a\nb', ['x\ny', 'z'], {
		'k\n': 'v\n'
	}, 'o\np', `\n`}
	println(i)
	d := Deep{
		i:  i
		l:  [Own{1}, Own{2}]
		o:  Own{3}
		mo: {
			'q': Own{4}
		}
		ma: [{
			'a': 1
		}]
		mm: {
			'x': {
				'y': 1
			}
		}
		mi: {
			1: ['a']
		}
	}
	println(d)
	println([i])
	println(WithSum{Own{1}, [Sum('a\nb'), Sum(Inner{})]})
	println(Al{2, 'x'})
	println(Text('abc'))
	println([Text('abc')])
	println([Num(1)])
	x := ?Inner(none)
	println(x)
	println([]Inner{})

	println([[1, 2]!, [3, 4]!])
}
