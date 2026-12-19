// raytracer.v - small ray tracer over a fixed sphere scene.
// Stresses: floating-point math, branches, tight per-pixel loops.
// Usage: v -prod run bench/native/workloads/raytracer.v [scale]   (default 1 = 300 pixel height)
module main

import math
import os

struct Vec3 {
	x f64
	y f64
	z f64
}

struct Sphere {
	center Vec3
	radius f64
	color  Vec3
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

// add returns the component-wise sum of a and b.
fn (a Vec3) add(b Vec3) Vec3 {
	return Vec3{a.x + b.x, a.y + b.y, a.z + b.z}
}

// sub returns the component-wise difference a - b.
fn (a Vec3) sub(b Vec3) Vec3 {
	return Vec3{a.x - b.x, a.y - b.y, a.z - b.z}
}

// scale returns a multiplied by s.
fn (a Vec3) scale(s f64) Vec3 {
	return Vec3{a.x * s, a.y * s, a.z * s}
}

// dot returns the dot product of a and b.
fn (a Vec3) dot(b Vec3) f64 {
	return a.x * b.x + a.y * b.y + a.z * b.z
}

// length returns the Euclidean norm of a.
fn (a Vec3) length() f64 {
	return math.sqrt(a.dot(a))
}

// norm returns a unit vector in the direction of a.
fn (a Vec3) norm() Vec3 {
	return a.scale(1.0 / a.length())
}

// clamp01 clamps x to the [0, 1] range.
fn clamp01(x f64) f64 {
	if x < 0.0 {
		return 0.0
	}
	if x > 1.0 {
		return 1.0
	}
	return x
}

// hit_sphere returns the nearest positive ray parameter at which the ray
// origin + t * dir hits s, or -1.0 when it misses.
fn hit_sphere(s Sphere, origin Vec3, dir Vec3) f64 {
	oc := origin.sub(s.center)
	a := dir.dot(dir)
	b := 2.0 * oc.dot(dir)
	c := oc.dot(oc) - s.radius * s.radius
	disc := b * b - 4.0 * a * c
	if disc < 0.0 {
		return -1.0
	}
	t := (-b - math.sqrt(disc)) / (2.0 * a)
	if t > 0.0 {
		return t
	}
	return -1.0
}

// shade returns the linear RGB colour seen along dir from origin.
fn shade(scene []Sphere, light Vec3, origin Vec3, dir Vec3) Vec3 {
	mut best := 1e30
	mut hit := -1
	for i, s in scene {
		t := hit_sphere(s, origin, dir)
		if t > 0.0 && t < best {
			best = t
			hit = i
		}
	}
	if hit < 0 {
		k := 0.5 * (dir.norm().y + 1.0)
		return Vec3{0.7 - 0.5 * k, 0.8 - 0.3 * k, 1.0 - 0.2 * k}
	}
	s := scene[hit]
	p := origin.add(dir.scale(best))
	n := p.sub(s.center).norm()
	mut diff := n.dot(light)
	if diff < 0.0 {
		diff = 0.0
	}
	mut shadowed := false
	for j, other in scene {
		if j == hit {
			continue
		}
		if hit_sphere(other, p.add(n.scale(0.001)), light) > 0.0 {
			shadowed = true
			break
		}
	}
	mut li := 0.15 + 0.85 * diff
	if shadowed {
		li = 0.15
	}
	return s.color.scale(li)
}

fn main() {
	height := 300 * size_arg()
	width := height * 4 / 3
	scene := [
		Sphere{Vec3{-1.0, 0.0, 4.0}, 1.0, Vec3{0.9, 0.2, 0.2}},
		Sphere{Vec3{1.2, 0.0, 5.0}, 1.2, Vec3{0.2, 0.8, 0.3}},
		Sphere{Vec3{0.0, -1.1, 3.0}, 0.7, Vec3{0.2, 0.3, 0.9}},
	]
	light := Vec3{2.0, 3.0, 1.0}.norm()
	mut h := u64(1469598103934665603)
	for py in 0 .. height {
		for px in 0 .. width {
			u := (f64(px) - f64(width) * 0.5) / f64(height)
			v := (f64(height) * 0.5 - f64(py)) / f64(height)
			c := shade(scene, light, Vec3{0.0, 0.0, 0.0}, Vec3{u, v, 1.5})
			r := u8(clamp01(c.x) * 255.0)
			g := u8(clamp01(c.y) * 255.0)
			b := u8(clamp01(c.z) * 255.0)
			h = h * 1099511628211 + u64(r) * 3 + u64(g) * 5 + u64(b) * 7
		}
	}
	println('checksum=${h}')
}
