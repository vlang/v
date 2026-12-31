module sites

import a.server
import a.shape
import a.shape as figure
import a.shape as label

struct Defaults {
	box   shape.Box   = shape.make(4)
	color shape.Color = shape.Color.green
}

fn count(values []int) int {
	return values.len
}

fn generic_body[T](value T) string {
	open := server.Conn.open
	return '${value} ${shape.sides[1]} ${shape.Color.green} ${open(5).id} ${server.limit} ${server.last.next()}'
}

pub fn function_name() []int {
	mut res := [count(shape.sides), shape.sides.len, shape.Box.new(6).size, shape.Box{
		size: 7
	}.size]
	for side in shape.sides {
		res << side
	}
	shape.counter++
	shape.counter += 2
	res << [shape.counter, figure.counter]
	return res
}

pub fn constant_name() ![]int {
	open := server.Conn.open
	for mut port in server.ports {
		port++
	}
	server.ports[1] = 90
	return [server.start()!, open(8).id, server.ports[0], server.ports[1]]
}

// constant_fields reads values of the module with the names of fields of the constant.
pub fn constant_fields() []string {
	value := server.limit
	next := server.last.next
	mut res := ['${server.limit} ${value + 1} ${server.limit.str()}',
		'${server.last.next()} ${next()}', '${server.ports} ${server.ports.len}',
		server.names[1] + server.names.len.str()]
	for name in server.names {
		res << name
	}
	return res
}

// array_method_names calls functions of the module that are named like methods of arrays.
pub fn array_method_names() string {
	return '${figure.clone()} ${figure.contains(1)} ${shape.clone()} ${shape.contains(4)}'
}

// string_method_names calls functions of the module that are named like methods of strings.
pub fn string_method_names() []string {
	return [label.reverse(), label.repeat(2), label.starts_with('o').str(), label.len.str()]
}

pub fn text() string {
	defaults := Defaults{}
	return generic_body('${defaults.box.size} ${defaults.color}')
}
