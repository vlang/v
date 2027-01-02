enum Color {
	red
	green = 5
	blue
}

fn (c Color) title() string { return 'T${c}' }

enum Shape {
	box
	ball
}

fn (s Shape) str() string { return if s == .box { 'B' } else { 'O' } }

struct P {
	x int
	y f64
}

fn (p P) str() string { return 'P(${p.x}, ${p.y:.2f})' }

type Name = string
type Id = int

fn (i Id) str() string { return '#${int(i)}' }

enum Small as u8 {
	a = 3
	b
}

fn main() {
	c := Color.green
	println(c.title())
	println(c.str().len)
	println('${Shape.box}${Shape.ball} ${P{1, 2.345}} ${Id(7)} ${Name('n')} ${Small.b}')
	p := P{3, 4.0}
	println('${p}|${p:12}|${p:-14}|')
	println(p.str())
	println(c)
	println(Color.blue)
	x := 5
	w := [1.5, 2.25]
	println('${w[1]:6.1f}${w[0]}${if x > 3 { 'y' } else { 'n' }:3}')
	println('${x + 1:03}${x * 2:x}${-x:4}|${u8(7):02x}|${i64(-9):b}')
	println('${'in${x:3}ner':10}|')
	println(p)
	println(Id(4))
	println(Shape.ball)
	println(w[0].str() + f32(0.1).str())
}
