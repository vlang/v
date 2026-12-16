// nbody.v - direct N-body integration of a fixed planetary system.
// Stresses: floating-point sqrt, dense pair loops, small working set.
// Usage: v -prod run bench/native/workloads/nbody.v [scale]   (default 1 = 200000 steps)
module main

import math
import os

struct Body {
mut:
	x  f64
	y  f64
	z  f64
	vx f64
	vy f64
	vz f64
	m  f64
}

// size_arg reads an optional positive work scale from the command line.
// The scale multiplies the workload's base size; it is capped so that a
// silly argument cannot overflow the derived sizes.
fn size_arg() int {
	mut scale := 1
	if os.args.len > 1 {
		n := os.args[1].int()
		if n > 0 {
			scale = n
		}
	}
	if scale > 1024 {
		scale = 1024
	}
	return scale
}

// make_bodies builds one heavy star and four light planets on circular
// orbits, so the configuration is symmetric and nearly integrable.
fn make_bodies() []Body {
	mut bodies := []Body{}
	bodies << Body{
		m: 1000.0
	}
	radii := [10.0, 20.0, 30.0, 40.0]
	for i, r in radii {
		speed := math.sqrt(1000.0 / r)
		match i % 4 {
			0 {
				bodies << Body{
					x:  r
					vy: speed
					m:  0.001
				}
			}
			1 {
				bodies << Body{
					y:  r
					vx: -speed
					m:  0.001
				}
			}
			2 {
				bodies << Body{
					x:  -r
					vy: -speed
					m:  0.001
				}
			}
			else {
				bodies << Body{
					y:  -r
					vx: speed
					m:  0.001
				}
			}
		}
	}
	return bodies
}

// total_energy returns kinetic plus gravitational potential energy.
fn total_energy(bodies []Body) f64 {
	mut e := 0.0
	for i in 0 .. bodies.len {
		v2 := bodies[i].vx * bodies[i].vx + bodies[i].vy * bodies[i].vy + bodies[i].vz * bodies[i].vz
		e += 0.5 * bodies[i].m * v2
		for j in i + 1 .. bodies.len {
			dx := bodies[i].x - bodies[j].x
			dy := bodies[i].y - bodies[j].y
			dz := bodies[i].z - bodies[j].z
			d := math.sqrt(dx * dx + dy * dy + dz * dz)
			e -= bodies[i].m * bodies[j].m / d
		}
	}
	return e
}

// advance integrates the system with a leapfrog scheme and folds the
// sampled total energy into a checksum.
fn advance(mut bodies []Body, steps int, dt f64) u64 {
	n := bodies.len
	mut h := u64(1469598103934665603)
	for step in 0 .. steps {
		for i in 0 .. n {
			for j in i + 1 .. n {
				dx := bodies[i].x - bodies[j].x
				dy := bodies[i].y - bodies[j].y
				dz := bodies[i].z - bodies[j].z
				d2 := dx * dx + dy * dy + dz * dz
				inv := dt / (d2 * math.sqrt(d2))
				bodies[i].vx -= dx * inv * bodies[j].m
				bodies[i].vy -= dy * inv * bodies[j].m
				bodies[i].vz -= dz * inv * bodies[j].m
				bodies[j].vx += dx * inv * bodies[i].m
				bodies[j].vy += dy * inv * bodies[i].m
				bodies[j].vz += dz * inv * bodies[i].m
			}
		}
		for i in 0 .. n {
			bodies[i].x += bodies[i].vx * dt
			bodies[i].y += bodies[i].vy * dt
			bodies[i].z += bodies[i].vz * dt
		}
		if step % 1024 == 0 {
			e := total_energy(bodies)
			h = h * 1099511628211 + u64(i64(e * 1e6) + (1 << 40))
		}
	}
	e := total_energy(bodies)
	h ^= u64(i64(e * 1e6) + (1 << 40))
	return h
}

fn main() {
	steps := 200_000 * size_arg()
	mut bodies := make_bodies()
	dt := 0.001
	h := advance(mut bodies, steps, dt)
	println('checksum=${h}')
}
