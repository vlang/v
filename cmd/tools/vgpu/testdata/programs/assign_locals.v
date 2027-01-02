// A function can have more than 64 variables, also with arguments on the stack.
struct Point {
mut:
	x int
	y int
}

fn many(a0 int, a1 int, a2 int, a3 int, a4 int, a5 int, a6 int, a7 int, a8 int, a9 int, b0 int, b1 int, b2 int, b3 int, b4 int, b5 int, b6 int, b7 string, mut last Point) !(int, string) {
	defer {
		println('many ends with ${last.x}')
	}
	mut value_number_0 := a0 * 1 + b0 // one of many values
	mut value_number_1 := a1 * 2 + b1 // one of many values
	mut value_number_2 := a2 * 3 + b2 // one of many values
	mut value_number_3 := a3 * 4 + b3 // one of many values
	mut value_number_4 := a4 * 5 + b4 // one of many values
	mut value_number_5 := a5 * 6 + b5 // one of many values
	mut value_number_6 := a6 * 7 + b6 // one of many values
	mut value_number_7 := a7 * 8 + b0 // one of many values
	mut value_number_8 := a8 * 9 + b1 // one of many values
	mut value_number_9 := a9 * 10 + b2 // one of many values
	mut value_number_10 := a0 * 11 + b3 // one of many values
	mut value_number_11 := a1 * 12 + b4 // one of many values
	mut value_number_12 := a2 * 13 + b5 // one of many values
	mut value_number_13 := a3 * 14 + b6 // one of many values
	mut value_number_14 := a4 * 15 + b0 // one of many values
	mut value_number_15 := a5 * 16 + b1 // one of many values
	mut value_number_16 := a6 * 17 + b2 // one of many values
	mut value_number_17 := a7 * 18 + b3 // one of many values
	mut value_number_18 := a8 * 19 + b4 // one of many values
	mut value_number_19 := a9 * 20 + b5 // one of many values
	mut value_number_20 := a0 * 21 + b6 // one of many values
	mut value_number_21 := a1 * 22 + b0 // one of many values
	mut value_number_22 := a2 * 23 + b1 // one of many values
	mut value_number_23 := a3 * 24 + b2 // one of many values
	mut value_number_24 := a4 * 25 + b3 // one of many values
	mut value_number_25 := a5 * 26 + b4 // one of many values
	mut value_number_26 := a6 * 27 + b5 // one of many values
	mut value_number_27 := a7 * 28 + b6 // one of many values
	mut value_number_28 := a8 * 29 + b0 // one of many values
	mut value_number_29 := a9 * 30 + b1 // one of many values
	mut value_number_30 := a0 * 31 + b2 // one of many values
	mut value_number_31 := a1 * 32 + b3 // one of many values
	mut value_number_32 := a2 * 33 + b4 // one of many values
	mut value_number_33 := a3 * 34 + b5 // one of many values
	mut value_number_34 := a4 * 35 + b6 // one of many values
	mut value_number_35 := a5 * 36 + b0 // one of many values
	mut value_number_36 := a6 * 37 + b1 // one of many values
	mut value_number_37 := a7 * 38 + b2 // one of many values
	mut value_number_38 := a8 * 39 + b3 // one of many values
	mut value_number_39 := a9 * 40 + b4 // one of many values
	mut value_number_40 := a0 * 41 + b5 // one of many values
	mut value_number_41 := a1 * 42 + b6 // one of many values
	mut value_number_42 := a2 * 43 + b0 // one of many values
	mut value_number_43 := a3 * 44 + b1 // one of many values
	mut value_number_44 := a4 * 45 + b2 // one of many values
	mut value_number_45 := a5 * 46 + b3 // one of many values
	mut value_number_46 := a6 * 47 + b4 // one of many values
	mut value_number_47 := a7 * 48 + b5 // one of many values
	mut value_number_48 := a8 * 49 + b6 // one of many values
	mut value_number_49 := a9 * 50 + b0 // one of many values
	mut value_number_50 := a0 * 51 + b1 // one of many values
	mut value_number_51 := a1 * 52 + b2 // one of many values
	mut value_number_52 := a2 * 53 + b3 // one of many values
	mut value_number_53 := a3 * 54 + b4 // one of many values
	mut value_number_54 := a4 * 55 + b5 // one of many values
	mut value_number_55 := a5 * 56 + b6 // one of many values
	mut value_number_56 := a6 * 57 + b0 // one of many values
	mut value_number_57 := a7 * 58 + b1 // one of many values
	mut value_number_58 := a8 * 59 + b2 // one of many values
	mut value_number_59 := a9 * 60 + b3 // one of many values
	mut value_number_60 := a0 * 61 + b4 // one of many values
	mut value_number_61 := a1 * 62 + b5 // one of many values
	mut value_number_62 := a2 * 63 + b6 // one of many values
	mut value_number_63 := a3 * 64 + b0 // one of many values
	mut value_number_64 := a4 * 65 + b1 // one of many values
	mut value_number_65 := a5 * 66 + b2 // one of many values
	mut value_number_66 := a6 * 67 + b3 // one of many values
	mut value_number_67 := a7 * 68 + b4 // one of many values
	mut value_number_68 := a8 * 69 + b5 // one of many values
	mut value_number_69 := a9 * 70 + b6 // one of many values
	mut value_number_70 := a0 * 71 + b0 // one of many values
	mut value_number_71 := a1 * 72 + b1 // one of many values
	mut value_number_72 := a2 * 73 + b2 // one of many values
	mut value_number_73 := a3 * 74 + b3 // one of many values
	mut value_number_74 := a4 * 75 + b4 // one of many values
	mut value_number_75 := a5 * 76 + b5 // one of many values
	mut value_number_76 := a6 * 77 + b6 // one of many values
	mut value_number_77 := a7 * 78 + b0 // one of many values
	mut value_number_78 := a8 * 79 + b1 // one of many values
	mut value_number_79 := a9 * 80 + b2 // one of many values
	mut value_number_80 := a0 * 81 + b3 // one of many values
	mut value_number_81 := a1 * 82 + b4 // one of many values
	mut value_number_82 := a2 * 83 + b5 // one of many values
	mut value_number_83 := a3 * 84 + b6 // one of many values
	mut value_number_84 := a4 * 85 + b0 // one of many values
	mut value_number_85 := a5 * 86 + b1 // one of many values
	mut value_number_86 := a6 * 87 + b2 // one of many values
	mut value_number_87 := a7 * 88 + b3 // one of many values
	mut value_number_88 := a8 * 89 + b4 // one of many values
	mut value_number_89 := a9 * 90 + b5 // one of many values
	for step in 0 .. 3 {
		first, second := step * 2, step * 3
		value_number_89 += first + second
		for name, count in {
			'a': value_number_70
			'b': value_number_80
		} {
			value_number_88 += count
			if name == 'b' && step == 2 {
				println('${step} ${count}')
			}
		}
	}
	last.x = value_number_89
	if value_number_0 == 0 {
		return error('zero: ${value_number_88}')
	}
	mut sum := 0
	sum = (sum * 3 + value_number_0) % 1000003
	sum = (sum * 3 + value_number_1) % 1000003
	sum = (sum * 3 + value_number_2) % 1000003
	sum = (sum * 3 + value_number_3) % 1000003
	sum = (sum * 3 + value_number_4) % 1000003
	sum = (sum * 3 + value_number_5) % 1000003
	sum = (sum * 3 + value_number_6) % 1000003
	sum = (sum * 3 + value_number_7) % 1000003
	sum = (sum * 3 + value_number_8) % 1000003
	sum = (sum * 3 + value_number_9) % 1000003
	sum = (sum * 3 + value_number_10) % 1000003
	sum = (sum * 3 + value_number_11) % 1000003
	sum = (sum * 3 + value_number_12) % 1000003
	sum = (sum * 3 + value_number_13) % 1000003
	sum = (sum * 3 + value_number_14) % 1000003
	sum = (sum * 3 + value_number_15) % 1000003
	sum = (sum * 3 + value_number_16) % 1000003
	sum = (sum * 3 + value_number_17) % 1000003
	sum = (sum * 3 + value_number_18) % 1000003
	sum = (sum * 3 + value_number_19) % 1000003
	sum = (sum * 3 + value_number_20) % 1000003
	sum = (sum * 3 + value_number_21) % 1000003
	sum = (sum * 3 + value_number_22) % 1000003
	sum = (sum * 3 + value_number_23) % 1000003
	sum = (sum * 3 + value_number_24) % 1000003
	sum = (sum * 3 + value_number_25) % 1000003
	sum = (sum * 3 + value_number_26) % 1000003
	sum = (sum * 3 + value_number_27) % 1000003
	sum = (sum * 3 + value_number_28) % 1000003
	sum = (sum * 3 + value_number_29) % 1000003
	sum = (sum * 3 + value_number_30) % 1000003
	sum = (sum * 3 + value_number_31) % 1000003
	sum = (sum * 3 + value_number_32) % 1000003
	sum = (sum * 3 + value_number_33) % 1000003
	sum = (sum * 3 + value_number_34) % 1000003
	sum = (sum * 3 + value_number_35) % 1000003
	sum = (sum * 3 + value_number_36) % 1000003
	sum = (sum * 3 + value_number_37) % 1000003
	sum = (sum * 3 + value_number_38) % 1000003
	sum = (sum * 3 + value_number_39) % 1000003
	sum = (sum * 3 + value_number_40) % 1000003
	sum = (sum * 3 + value_number_41) % 1000003
	sum = (sum * 3 + value_number_42) % 1000003
	sum = (sum * 3 + value_number_43) % 1000003
	sum = (sum * 3 + value_number_44) % 1000003
	sum = (sum * 3 + value_number_45) % 1000003
	sum = (sum * 3 + value_number_46) % 1000003
	sum = (sum * 3 + value_number_47) % 1000003
	sum = (sum * 3 + value_number_48) % 1000003
	sum = (sum * 3 + value_number_49) % 1000003
	sum = (sum * 3 + value_number_50) % 1000003
	sum = (sum * 3 + value_number_51) % 1000003
	sum = (sum * 3 + value_number_52) % 1000003
	sum = (sum * 3 + value_number_53) % 1000003
	sum = (sum * 3 + value_number_54) % 1000003
	sum = (sum * 3 + value_number_55) % 1000003
	sum = (sum * 3 + value_number_56) % 1000003
	sum = (sum * 3 + value_number_57) % 1000003
	sum = (sum * 3 + value_number_58) % 1000003
	sum = (sum * 3 + value_number_59) % 1000003
	sum = (sum * 3 + value_number_60) % 1000003
	sum = (sum * 3 + value_number_61) % 1000003
	sum = (sum * 3 + value_number_62) % 1000003
	sum = (sum * 3 + value_number_63) % 1000003
	sum = (sum * 3 + value_number_64) % 1000003
	sum = (sum * 3 + value_number_65) % 1000003
	sum = (sum * 3 + value_number_66) % 1000003
	sum = (sum * 3 + value_number_67) % 1000003
	sum = (sum * 3 + value_number_68) % 1000003
	sum = (sum * 3 + value_number_69) % 1000003
	sum = (sum * 3 + value_number_70) % 1000003
	sum = (sum * 3 + value_number_71) % 1000003
	sum = (sum * 3 + value_number_72) % 1000003
	sum = (sum * 3 + value_number_73) % 1000003
	sum = (sum * 3 + value_number_74) % 1000003
	sum = (sum * 3 + value_number_75) % 1000003
	sum = (sum * 3 + value_number_76) % 1000003
	sum = (sum * 3 + value_number_77) % 1000003
	sum = (sum * 3 + value_number_78) % 1000003
	sum = (sum * 3 + value_number_79) % 1000003
	sum = (sum * 3 + value_number_80) % 1000003
	sum = (sum * 3 + value_number_81) % 1000003
	sum = (sum * 3 + value_number_82) % 1000003
	sum = (sum * 3 + value_number_83) % 1000003
	sum = (sum * 3 + value_number_84) % 1000003
	sum = (sum * 3 + value_number_85) % 1000003
	sum = (sum * 3 + value_number_86) % 1000003
	sum = (sum * 3 + value_number_87) % 1000003
	sum = (sum * 3 + value_number_88) % 1000003
	sum = (sum * 3 + value_number_89) % 1000003
	return sum + a9 + b6, b7
}

fn descend(depth int) int {
	if depth == 0 {
		return 0
	}
	return 1 + descend(depth - 1)
}

fn main() {
	mut p := Point{1, 2}
	n, s := many(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 'text', mut p) or { 0, '' }
	println('${n} ${s} ${p.x} ${p.y}')
	many(0, 2, 3, 4, 5, 6, 7, 8, 9, 10, 0, 12, 13, 14, 15, 16, 17, 'text', mut p) or { println(err) }
	println(p.x)
	println(descend(1000))
}
