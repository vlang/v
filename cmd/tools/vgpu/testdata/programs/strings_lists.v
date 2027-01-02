type Num = int
type Text = string
type Mine = Point
type Value = Num | Text | bool | Mine | rune

struct Point {
	x int
	r rune
}

struct Named {
	v int
}

fn (n Named) str() string {
	return 'named\n${n.v}'
}

struct Empty {}

enum Color {
	red
	green
}

struct All {
	Point
	num    Num
	text   Text
	big    ?Num
	mine   Mine
	mines  []Mine
	link   &Mine  = unsafe { nil }
	named  &Named = unsafe { nil }
	option ?Named
	value  Value
	values []Value
	colors []Color
	small  f32
	empty  Empty
}

fn show(mut a All, b &Point) {
	println(a)
	println(b)
}

fn main() {
	println([1, -2])
	println([i8(-1), 2])
	println([u8(255), 2]!)
	println([u16(65535)])
	println([i16(-3)]!)
	println([u32(4294967295)])
	println([u64(18446744073709551615)])
	println([f32(1.5), 2])
	println([1.5, 2])
	println([true, false])
	println([`a`, `\n`])
	println([Color.red, .green])
	println([[1], [2, 3], []int{}])
	println([[1, 2]!, [3, 4]!])
	println(['a', "b'c"])
	println([]string{})
	println({
		'a': 1
		'b': 2
	})
	println({
		'a': `b`
	})
	println({
		1: 'x'
	})
	println(map[string][]int{})
	println([&Point{1, `a`}])
	println([&Named{1}])
	println([&Mine{1, `a`}])
	println({
		'a': Mine{1, `a`}
	})
	println(Mine{})
	println(&Mine{})
	println(&Named{2})
	println(Empty{})
	println([Empty{}])
	println(Value(Num(1)))
	println([Value(Text('a')), Value(true), Value(Mine{}), Value(`r`)])
	println(?int(5))
	println(?Num(5))
	println(?string('five'))
	println(?string(none))
	println(?Named(Named{3}))
	mut a := All{}
	show(mut a, &Point{3, `c`})
	a = All{
		num:    1
		text:   'text'
		big:    2
		mines:  [Mine{}]
		link:   &Mine{4, `d`}
		named:  &Named{5}
		option: Named{6}
		value:  Text('in\nside')
		values: [Value(Num(7)), Value(Mine{})]
		colors: [Color.green]
		small:  2.5
	}
	println('${a}')
	p := &Point{8, `p`}
	println('${p}|${p:25}|${*p:-25}|')
	println('${[1, 2]:10}|${[1, 2]:-10}|${{
		'a': 1
	}:12s}|')
	println([1, 2].str() + p.str() + a.point_text())
	println(Value(true).str())
}

fn (a All) point_text() string {
	return a.Point.str() + a.values.str()
}
