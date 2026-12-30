module main

import os
import v.astjson

fn test_chop_retains_possible_receiver_methods_only() {
	path := os.join_path(os.vtmp_dir(), 'vagent_ir_receiver_${os.getpid()}.v')
	source := 'module main

import os as sys

struct Shape {
	w int
}

struct Other {}

fn (s Shape) area() int {
	return s.w * s.w
}

fn (o Other) area() int {
	return 0
}

fn (s Shape) getpid() int {
	return 1
}

fn area() int {
	return 2
}

fn main() {
	p := Shape{3}
	println(p.area())
	println(sys.getpid())
}
'
	os.write_file(path, source)!
	defer {
		os.rm(path) or {}
	}
	ir := build_agent_ir(path, 'main', false)!
	assert 'main.Shape.area' in ir.reachable
	assert 'main.Other.area' in ir.reachable
	assert 'main.area' !in ir.reachable
	assert 'main.Shape.getpid' !in ir.reachable
	assert ir.edges.any(it.callee == 'sys.getpid' && it.resolution == 'external')
	reached := reachable_from(ir, [ir.target.fn])
	residual, _ := chop_residual(astjson.parse(path), ir, reached, source.split_into_lines(), source)
	assert residual.contains('fn (s Shape) area()')
	assert residual.contains('fn (o Other) area()')
	assert !residual.contains('fn area()')
}
