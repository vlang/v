// Constants that are another name of a constant.
const c0 = [1, 2]
const a = 'abc'
const b = a
const m = {
	'x': 1
}
const m2 = m
const t = true
const t2 = t
const arr = ['x', 'y']
const arr2 = arr
const nums = c0
const fx = [1, 2, 3]!
const fx2 = fx
const late = early
const early = 'early'
const j = a + 'z'
const j2 = j
const ru = `x`
const ru2 = ru
const fl = 1.5
const fl2 = fl

fn main() {
	println('${b} ${m2} ${t2} ${arr2} ${nums} ${fx2} ${late} ${j2} ${ru2} ${fl2}')
	println(b == a && arr2 == arr && m2['x'] == 1 && arr2[1] == 'y' && nums.len == 2 && fx2[2] == 3)
	for x in arr2 {
		print(x)
	}
	if t2 {
		println(b.len)
	}
}
