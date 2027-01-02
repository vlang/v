struct P {
	x int = 3
	s string
}

enum Color {
	red
	green
}

type Alias = int

type Name = string

fn p_err(n int) ! {
	if n > 2 {
		return error('big ${n}')
	}
}

fn opt(n int) ?int {
	if n > 2 {
		return none
	}
	return n
}

fn res(n int) !int {
	if n > 2 {
		return error('big ${n}')
	}
	return n
}

fn ostr(n int) ?string {
	if n > 2 {
		return none
	}
	return 's${n}'
}

fn oarr(n int) ?[]int {
	if n > 2 {
		return none
	}
	return [n]
}

fn orec(n int) ?P {
	if n > 2 {
		return none
	}
	return P{
		x: n
	}
}

fn oref(n int) ?&P {
	if n > 2 {
		return none
	}
	return &P{
		x: n
	}
}

fn omap(n int) ?map[string]int {
	if n > 2 {
		return none
	}
	return {
		'a': n
	}
}

fn obool(n int) ?bool {
	if n > 2 {
		return none
	}
	return n == 1
}

fn oenum(n int) ?Color {
	if n > 2 {
		return none
	}
	return .green
}

fn oalias(n int) ?Alias {
	if n > 2 {
		return none
	}
	return n
}

fn ou8(n int) ?u8 {
	if n > 2 {
		return none
	}
	return u8(n)
}

fn of64(n int) ?f64 {
	if n > 2 {
		return none
	}
	return f64(n)
}

fn z0_f(n int) ?int {
	return opt(n) or { none }
}

fn form_0() {
	if x := z0_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z0_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z1_f(n int) ?int {
	return opt(n) or { return none }
}

fn form_1() {
	if x := z1_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z1_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z2_f(n int) ?int {
	return opt(n) or { 7 }
}

fn form_2() {
	if x := z2_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z2_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z3_f(n int) ?int {
	return opt(n) or { return 7 }
}

fn form_3() {
	if x := z3_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z3_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z4_f(n int) !int {
	return opt(n) or { error('no') }
}

fn form_4() {
	z4_f(1) or { println(err) }
	z4_f(3) or { println(err) }
}

fn z5_f(n int) !int {
	return opt(n) or { return error('no') }
}

fn form_5() {
	z5_f(1) or { println(err) }
	z5_f(3) or { println(err) }
}

fn z6_f(n int) int {
	return opt(n) or { 7 }
}

fn form_6() {
	x := z6_f(1)
	println(x)
}

fn form_7() {
	x := opt(1) or { 7 }
	println(x)
}

fn form_8() {
	x := opt(3) or { 7 }
	println(x)
}

fn form_9() {
	mut m := map[string]int{}
	x := m['a'] or { 7 }
	println(x)
}

fn z10_f(m map[string]int, k string) ?int {
	return m[k] or { none }
}

fn form_10() {
	mut m := map[string]int{}
	m['a'] = opt(1) or { return }
	if x := z10_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z10_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z11_f(m []int, k int) ?int {
	return m[k] or { none }
}

fn form_11() {
	mut m := []int{}
	m << opt(1) or { return }
	if x := z11_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z11_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z12_f(n int) ?string {
	return ostr(n) or { none }
}

fn form_12() {
	if x := z12_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z12_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z13_f(n int) ?string {
	return ostr(n) or { return none }
}

fn form_13() {
	if x := z13_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z13_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z14_f(n int) ?string {
	return ostr(n) or { 'q' }
}

fn form_14() {
	if x := z14_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z14_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z15_f(n int) ?string {
	return ostr(n) or { return 'q' }
}

fn form_15() {
	if x := z15_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z15_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z16_f(n int) !string {
	return ostr(n) or { error('no') }
}

fn form_16() {
	z16_f(1) or { println(err) }
	z16_f(3) or { println(err) }
}

fn z17_f(n int) !string {
	return ostr(n) or { return error('no') }
}

fn form_17() {
	z17_f(1) or { println(err) }
	z17_f(3) or { println(err) }
}

fn z18_f(n int) string {
	return ostr(n) or { 'q' }
}

fn form_18() {
	x := z18_f(1)
	println(x)
}

fn form_19() {
	x := ostr(1) or { 'q' }
	println(x)
}

fn form_20() {
	x := ostr(3) or { 'q' }
	println(x)
}

fn form_21() {
	mut m := map[string]string{}
	x := m['a'] or { 'q' }
	println(x)
}

fn z22_f(m map[string]string, k string) ?string {
	return m[k] or { none }
}

fn form_22() {
	mut m := map[string]string{}
	m['a'] = ostr(1) or { return }
	if x := z22_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z22_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z23_f(m []string, k int) ?string {
	return m[k] or { none }
}

fn form_23() {
	mut m := []string{}
	m << ostr(1) or { return }
	if x := z23_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z23_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z24_f(n int) ?[]int {
	return oarr(n) or { none }
}

fn form_24() {
	if x := z24_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z24_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z25_f(n int) ?[]int {
	return oarr(n) or { return none }
}

fn form_25() {
	if x := z25_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z25_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z26_f(n int) ?[]int {
	return oarr(n) or { []int{} }
}

fn form_26() {
	if x := z26_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z26_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z27_f(n int) ?[]int {
	return oarr(n) or { return []int{} }
}

fn form_27() {
	if x := z27_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z27_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z28_f(n int) ![]int {
	return oarr(n) or { error('no') }
}

fn form_28() {
	z28_f(1) or { println(err) }
	z28_f(3) or { println(err) }
}

fn z29_f(n int) ![]int {
	return oarr(n) or { return error('no') }
}

fn form_29() {
	z29_f(1) or { println(err) }
	z29_f(3) or { println(err) }
}

fn z30_f(n int) []int {
	return oarr(n) or { []int{} }
}

fn form_30() {
	x := z30_f(1)
	println(x.len)
}

fn form_31() {
	x := oarr(1) or { []int{} }
	println(x.len)
}

fn form_32() {
	x := oarr(3) or { []int{} }
	println(x.len)
}

fn form_33() {
	mut m := map[string][]int{}
	x := m['a'] or { []int{} }
	println(x.len)
}

fn z34_f(m map[string][]int, k string) ?[]int {
	return m[k] or { none }
}

fn form_34() {
	mut m := map[string][]int{}
	m['a'] = oarr(1) or { return }
	if x := z34_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z34_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z35_f(m [][]int, k int) ?[]int {
	return m[k] or { none }
}

fn form_35() {
	mut m := [][]int{}
	m << oarr(1) or { return }
	if x := z35_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z35_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z36_f(n int) ?P {
	return orec(n) or { none }
}

fn form_36() {
	if x := z36_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z36_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z37_f(n int) ?P {
	return orec(n) or { return none }
}

fn form_37() {
	if x := z37_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z37_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z38_f(n int) ?P {
	return orec(n) or { P{} }
}

fn form_38() {
	if x := z38_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z38_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z39_f(n int) ?P {
	return orec(n) or { return P{} }
}

fn form_39() {
	if x := z39_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z39_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z40_f(n int) !P {
	return orec(n) or { error('no') }
}

fn form_40() {
	z40_f(1) or { println(err) }
	z40_f(3) or { println(err) }
}

fn z41_f(n int) !P {
	return orec(n) or { return error('no') }
}

fn form_41() {
	z41_f(1) or { println(err) }
	z41_f(3) or { println(err) }
}

fn z42_f(n int) P {
	return orec(n) or { P{} }
}

fn form_42() {
	x := z42_f(1)
	println(x.x)
}

fn form_43() {
	x := orec(1) or { P{} }
	println(x.x)
}

fn form_44() {
	x := orec(3) or { P{} }
	println(x.x)
}

fn form_45() {
	mut m := map[string]P{}
	x := m['a'] or { P{} }
	println(x.x)
}

fn z46_f(m map[string]P, k string) ?P {
	return m[k] or { none }
}

fn form_46() {
	mut m := map[string]P{}
	m['a'] = orec(1) or { return }
	if x := z46_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z46_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z47_f(m []P, k int) ?P {
	return m[k] or { none }
}

fn form_47() {
	mut m := []P{}
	m << orec(1) or { return }
	if x := z47_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z47_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z48_f(n int) ?&P {
	return oref(n) or { none }
}

fn form_48() {
	if x := z48_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z48_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z49_f(n int) ?&P {
	return oref(n) or { return none }
}

fn form_49() {
	if x := z49_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z49_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z50_f(n int) ?&P {
	return oref(n) or { unsafe { nil } }
}

fn form_50() {
	if x := z50_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z50_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z51_f(n int) ?&P {
	return oref(n) or { return unsafe { nil } }
}

fn form_51() {
	if x := z51_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z51_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z52_f(n int) !&P {
	return oref(n) or { error('no') }
}

fn form_52() {
	z52_f(1) or { println(err) }
	z52_f(3) or { println(err) }
}

fn z53_f(n int) !&P {
	return oref(n) or { return error('no') }
}

fn form_53() {
	z53_f(1) or { println(err) }
	z53_f(3) or { println(err) }
}

fn z54_f(n int) &P {
	return oref(n) or { unsafe { nil } }
}

fn form_54() {
	x := z54_f(1)
	println(x.x)
}

fn form_55() {
	x := oref(1) or { unsafe { nil } }
	println(x.x)
}

fn form_56() {
	mut m := map[string]&P{}
	x := m['a'] or { unsafe { nil } }
	println(1)
}

fn z57_f(m map[string]&P, k string) ?&P {
	return m[k] or { none }
}

fn form_57() {
	mut m := map[string]&P{}
	m['a'] = oref(1) or { return }
	if x := z57_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z57_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z58_f(m []&P, k int) ?&P {
	return m[k] or { none }
}

fn form_58() {
	mut m := []&P{}
	m << oref(1) or { return }
	if x := z58_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z58_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z59_f(n int) ?map[string]int {
	return omap(n) or { none }
}

fn form_59() {
	if x := z59_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z59_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z60_f(n int) ?map[string]int {
	return omap(n) or { return none }
}

fn form_60() {
	if x := z60_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z60_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z61_f(n int) ?map[string]int {
	return omap(n) or { map[string]int{} }
}

fn form_61() {
	if x := z61_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z61_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z62_f(n int) ?map[string]int {
	return omap(n) or { return map[string]int{} }
}

fn form_62() {
	if x := z62_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z62_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z63_f(n int) !map[string]int {
	return omap(n) or { error('no') }
}

fn form_63() {
	z63_f(1) or { println(err) }
	z63_f(3) or { println(err) }
}

fn z64_f(n int) !map[string]int {
	return omap(n) or { return error('no') }
}

fn form_64() {
	z64_f(1) or { println(err) }
	z64_f(3) or { println(err) }
}

fn z65_f(n int) map[string]int {
	return omap(n) or { map[string]int{} }
}

fn form_65() {
	x := z65_f(1)
	println(x.len)
}

fn form_66() {
	x := omap(1) or { map[string]int{} }
	println(x.len)
}

fn form_67() {
	x := omap(3) or { map[string]int{} }
	println(x.len)
}

fn z68_f(m map[string]map[string]int, k string) ?map[string]int {
	return m[k] or { none }
}

fn form_68() {
	mut m := map[string]map[string]int{}
	m['a'] = omap(1) or { return }
	if x := z68_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z68_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z69_f(m []map[string]int, k int) ?map[string]int {
	return m[k] or { none }
}

fn form_69() {
	mut m := []map[string]int{}
	m << omap(1) or { return }
	if x := z69_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z69_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z70_f(n int) ?bool {
	return obool(n) or { none }
}

fn form_70() {
	if x := z70_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z70_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z71_f(n int) ?bool {
	return obool(n) or { return none }
}

fn form_71() {
	if x := z71_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z71_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z72_f(n int) ?bool {
	return obool(n) or { true }
}

fn form_72() {
	if x := z72_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z72_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z73_f(n int) ?bool {
	return obool(n) or { return true }
}

fn form_73() {
	if x := z73_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z73_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z74_f(n int) !bool {
	return obool(n) or { error('no') }
}

fn form_74() {
	z74_f(1) or { println(err) }
	z74_f(3) or { println(err) }
}

fn z75_f(n int) !bool {
	return obool(n) or { return error('no') }
}

fn form_75() {
	z75_f(1) or { println(err) }
	z75_f(3) or { println(err) }
}

fn z76_f(n int) bool {
	return obool(n) or { true }
}

fn form_76() {
	x := z76_f(1)
	println(x)
}

fn form_77() {
	x := obool(1) or { true }
	println(x)
}

fn form_78() {
	x := obool(3) or { true }
	println(x)
}

fn form_79() {
	mut m := map[string]bool{}
	x := m['a'] or { true }
	println(x)
}

fn z80_f(m map[string]bool, k string) ?bool {
	return m[k] or { none }
}

fn form_80() {
	mut m := map[string]bool{}
	m['a'] = obool(1) or { return }
	if x := z80_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z80_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z81_f(m []bool, k int) ?bool {
	return m[k] or { none }
}

fn form_81() {
	mut m := []bool{}
	m << obool(1) or { return }
	if x := z81_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z81_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z82_f(n int) ?Color {
	return oenum(n) or { none }
}

fn form_82() {
	if x := z82_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z82_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z83_f(n int) ?Color {
	return oenum(n) or { return none }
}

fn form_83() {
	if x := z83_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z83_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z84_f(n int) ?Color {
	return oenum(n) or { return .red }
}

fn form_84() {
	if x := z84_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z84_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z85_f(n int) !Color {
	return oenum(n) or { error('no') }
}

fn form_85() {
	z85_f(1) or { println(err) }
	z85_f(3) or { println(err) }
}

fn z86_f(n int) !Color {
	return oenum(n) or { return error('no') }
}

fn form_86() {
	z86_f(1) or { println(err) }
	z86_f(3) or { println(err) }
}

fn z87_f(m map[string]Color, k string) ?Color {
	return m[k] or { none }
}

fn form_87() {
	mut m := map[string]Color{}
	m['a'] = oenum(1) or { return }
	if x := z87_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z87_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z88_f(m []Color, k int) ?Color {
	return m[k] or { none }
}

fn form_88() {
	mut m := []Color{}
	m << oenum(1) or { return }
	if x := z88_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z88_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z89_f(n int) ?Alias {
	return oalias(n) or { none }
}

fn form_89() {
	if x := z89_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z89_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z90_f(n int) ?Alias {
	return oalias(n) or { return none }
}

fn form_90() {
	if x := z90_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z90_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z91_f(n int) ?Alias {
	return oalias(n) or { 7 }
}

fn form_91() {
	if x := z91_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z91_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z92_f(n int) ?Alias {
	return oalias(n) or { return 7 }
}

fn form_92() {
	if x := z92_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z92_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z93_f(n int) !Alias {
	return oalias(n) or { error('no') }
}

fn form_93() {
	z93_f(1) or { println(err) }
	z93_f(3) or { println(err) }
}

fn z94_f(n int) !Alias {
	return oalias(n) or { return error('no') }
}

fn form_94() {
	z94_f(1) or { println(err) }
	z94_f(3) or { println(err) }
}

fn z95_f(n int) Alias {
	return oalias(n) or { 7 }
}

fn form_95() {
	x := z95_f(1)
	println(x)
}

fn form_96() {
	x := oalias(1) or { 7 }
	println(x)
}

fn form_97() {
	x := oalias(3) or { 7 }
	println(x)
}

fn form_98() {
	mut m := map[string]Alias{}
	x := m['a'] or { 7 }
	println(x)
}

fn z99_f(m map[string]Alias, k string) ?Alias {
	return m[k] or { none }
}

fn form_99() {
	mut m := map[string]Alias{}
	m['a'] = oalias(1) or { return }
	if x := z99_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z99_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z100_f(m []Alias, k int) ?Alias {
	return m[k] or { none }
}

fn form_100() {
	mut m := []Alias{}
	m << oalias(1) or { return }
	if x := z100_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z100_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z101_f(n int) ?u8 {
	return ou8(n) or { none }
}

fn form_101() {
	if x := z101_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z101_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z102_f(n int) ?u8 {
	return ou8(n) or { return none }
}

fn form_102() {
	if x := z102_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z102_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z103_f(n int) ?u8 {
	return ou8(n) or { 7 }
}

fn form_103() {
	if x := z103_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z103_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z104_f(n int) ?u8 {
	return ou8(n) or { return 7 }
}

fn form_104() {
	if x := z104_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z104_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z105_f(n int) !u8 {
	return ou8(n) or { error('no') }
}

fn form_105() {
	z105_f(1) or { println(err) }
	z105_f(3) or { println(err) }
}

fn z106_f(n int) !u8 {
	return ou8(n) or { return error('no') }
}

fn form_106() {
	z106_f(1) or { println(err) }
	z106_f(3) or { println(err) }
}

fn z107_f(n int) u8 {
	return ou8(n) or { 7 }
}

fn form_107() {
	x := z107_f(1)
	println(x)
}

fn form_108() {
	x := ou8(1) or { 7 }
	println(x)
}

fn form_109() {
	x := ou8(3) or { 7 }
	println(x)
}

fn form_110() {
	mut m := map[string]u8{}
	x := m['a'] or { 7 }
	println(x)
}

fn z111_f(m map[string]u8, k string) ?u8 {
	return m[k] or { none }
}

fn form_111() {
	mut m := map[string]u8{}
	m['a'] = ou8(1) or { return }
	if x := z111_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z111_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z112_f(m []u8, k int) ?u8 {
	return m[k] or { none }
}

fn form_112() {
	mut m := []u8{}
	m << ou8(1) or { return }
	if x := z112_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z112_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z113_f(n int) ?f64 {
	return of64(n) or { none }
}

fn form_113() {
	if x := z113_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z113_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z114_f(n int) ?f64 {
	return of64(n) or { return none }
}

fn form_114() {
	if x := z114_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z114_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z115_f(n int) ?f64 {
	return of64(n) or { 1.5 }
}

fn form_115() {
	if x := z115_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z115_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z116_f(n int) ?f64 {
	return of64(n) or { return 1.5 }
}

fn form_116() {
	if x := z116_f(1) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z116_f(3) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z117_f(n int) !f64 {
	return of64(n) or { error('no') }
}

fn form_117() {
	z117_f(1) or { println(err) }
	z117_f(3) or { println(err) }
}

fn z118_f(n int) !f64 {
	return of64(n) or { return error('no') }
}

fn form_118() {
	z118_f(1) or { println(err) }
	z118_f(3) or { println(err) }
}

fn z119_f(n int) f64 {
	return of64(n) or { 1.5 }
}

fn form_119() {
	x := z119_f(1)
	println(x)
}

fn form_120() {
	x := of64(1) or { 1.5 }
	println(x)
}

fn form_121() {
	x := of64(3) or { 1.5 }
	println(x)
}

fn form_122() {
	mut m := map[string]f64{}
	x := m['a'] or { 1.5 }
	println(x)
}

fn z123_f(m map[string]f64, k string) ?f64 {
	return m[k] or { none }
}

fn form_123() {
	mut m := map[string]f64{}
	m['a'] = of64(1) or { return }
	if x := z123_f(m, 'a') {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z123_f(m, 'b') {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z124_f(m []f64, k int) ?f64 {
	return m[k] or { none }
}

fn form_124() {
	mut m := []f64{}
	m << of64(1) or { return }
	if x := z124_f(m, 0) {
		_ = x
		println(1)
	} else {
		println(2)
	}
	if y := z124_f(m, 4) {
		_ = y
		println(1)
	} else {
		println(2)
	}
}

fn z125_f(n int) ?(int, string) {
	x := opt(n) or { return none }
	return x, 'a'
}

fn form_125() {
	a, b := z125_f(3) or { 4, 'u' }
	println(a)
	println(b)
}

fn z126_f(n int) !int {
	return res(n) or { res(n - 2) }
}

fn form_126() {
	println(z126_f(3) or { 9 })
	println(z126_f(7) or { 9 })
}

fn z127_f(n int) !int {
	return res(n) or { err }
}

fn form_127() {
	println(z127_f(7) or {
		println(err)
		9
	})
}

fn z128_f(n int) !int {
	return res(n) or { error('x: ${err}') }
}

fn form_128() {
	println(z128_f(7) or {
		println(err)
		9
	})
}

fn z129_f(n int) !int {
	return res(n) or {
		println('side')
		error('x: ${err}')
	}
}

fn form_129() {
	println(z129_f(7) or {
		println(err)
		9
	})
}

fn z130_f(n int) ?int {
	return opt(n) or {
		println('side')
		none
	}
}

fn form_130() {
	println(z130_f(7) or { 9 })
}

fn z131_f(n int) ?int {
	return if n > 1 { opt(n) or { none } } else { 5 }
}

fn form_131() {
	println(z131_f(7) or { 9 })
	println(z131_f(2) or { 9 })
	println(z131_f(0) or { 9 })
}

fn z132_f(n int) ?int {
	return if n > 1 { opt(n) or { return none } } else { 5 }
}

fn form_132() {
	println(z132_f(7) or { 9 })
	println(z132_f(2) or { 9 })
	println(z132_f(0) or { 9 })
}

fn z133_f(n int) ?int {
	return match n {
		1 { opt(n) or { none } }
		7 { opt(n) or { none } }
		else { 5 }
	}
}

fn form_133() {
	println(z133_f(7) or { 9 })
	println(z133_f(1) or { 9 })
	println(z133_f(0) or { 9 })
}

fn z134_f(n int) ?int {
	return opt(n) or { none }
}

fn form_134() {
	println(z134_f(7) or { 9 })
}

fn z135_f(n int) ?int {
	return unsafe { opt(n) or { none } }
}

fn form_135() {
	println(z135_f(7) or { 9 })
}

fn z136_f(n int) ! {
	p_err(n) or { return error('c: ${err}') }
}

fn form_136() {
	z136_f(7) or { println(err) }
}

fn z137_f(n int) ?string {
	return ostr(n) or { ostr(1)? + 'z' }
}

fn form_137() {
	println(z137_f(7) or { 'n' })
}

fn form_138() {
	x := opt(7) or { 0 }
	println(x + (opt(1) or { -1 }))
}

fn form_139() {
	println(opt(7) or { -1 })
}

fn form_140() {
	mut x := 5
	x = opt(7) or { -1 }
	println(x)
}

fn form_141() {
	x := [opt(7) or { 2 }, opt(1) or { 3 }]
	println(x.len)
	println(x[0])
}

fn form_142() {
	p := P{
		x: opt(7) or { 4 }
		s: ostr(1) or { '' }
	}
	println(p.x)
	println(p.s)
}

fn form_143() {
	if (opt(7) or { -1 }) < 0 {
		println('neg')
	}
}

fn form_144() {
	for i in 0 .. (opt(1) or { 0 }) {
		println(i)
	}
}

fn form_145() {
	x := orec(7) or { P{ x: 9 } }
	println(x.x)
}

fn form_146() {
	x := (orec(7) or { P{} }).x
	println(x)
}

fn form_147() {
	x := oarr(7) or { [] }
	println(x.len)
}

fn form_148() {
	x := oarr(7) or { [1, 2] }
	println(x.len)
}

fn form_149() {
	x := omap(7) or {
		{
			'q': 3
		}
	}
	println(x.len)
}

fn form_150() {
	x := oref(7) or { &P{ x: 8 } }
	println(x.x)
}

fn form_151() {
	x := ou8(7) or { `a` }
	println(x)
}

fn form_152() {
	x := of64(7) or { 2 }
	println(x)
}

fn form_153() {
	x := opt(7) or { u8(2) }
	println(x)
}

fn form_154() {
	x := opt(7) or {
		println('a')
		4
	}
	println(x)
}

fn form_155() {
	x := res(7) or { err.msg().len }
	println(x)
}

fn form_156() {
	x := res(7) or { err.code() }
	println(x)
}

fn form_157() {
	opt(7) or { 4 }
}

fn form_158() {
	ostr(7) or { println('e') }
}

fn form_159() {
	x := oalias(7) or { 4 }
	println(x)
}

fn form_160() {
	x := oalias(7) or { Alias(4) }
	println(x)
}

fn main() {
	form_0()
	form_1()
	form_2()
	form_3()
	form_4()
	form_5()
	form_6()
	form_7()
	form_8()
	form_9()
	form_10()
	form_11()
	form_12()
	form_13()
	form_14()
	form_15()
	form_16()
	form_17()
	form_18()
	form_19()
	form_20()
	form_21()
	form_22()
	form_23()
	form_24()
	form_25()
	form_26()
	form_27()
	form_28()
	form_29()
	form_30()
	form_31()
	form_32()
	form_33()
	form_34()
	form_35()
	form_36()
	form_37()
	form_38()
	form_39()
	form_40()
	form_41()
	form_42()
	form_43()
	form_44()
	form_45()
	form_46()
	form_47()
	form_48()
	form_49()
	form_50()
	form_51()
	form_52()
	form_53()
	form_54()
	form_55()
	form_56()
	form_57()
	form_58()
	form_59()
	form_60()
	form_61()
	form_62()
	form_63()
	form_64()
	form_65()
	form_66()
	form_67()
	form_68()
	form_69()
	form_70()
	form_71()
	form_72()
	form_73()
	form_74()
	form_75()
	form_76()
	form_77()
	form_78()
	form_79()
	form_80()
	form_81()
	form_82()
	form_83()
	form_84()
	form_85()
	form_86()
	form_87()
	form_88()
	form_89()
	form_90()
	form_91()
	form_92()
	form_93()
	form_94()
	form_95()
	form_96()
	form_97()
	form_98()
	form_99()
	form_100()
	form_101()
	form_102()
	form_103()
	form_104()
	form_105()
	form_106()
	form_107()
	form_108()
	form_109()
	form_110()
	form_111()
	form_112()
	form_113()
	form_114()
	form_115()
	form_116()
	form_117()
	form_118()
	form_119()
	form_120()
	form_121()
	form_122()
	form_123()
	form_124()
	form_125()
	form_126()
	form_127()
	form_128()
	form_129()
	form_130()
	form_131()
	form_132()
	form_133()
	form_134()
	form_135()
	form_136()
	form_137()
	form_138()
	form_139()
	form_140()
	form_141()
	form_142()
	form_143()
	form_144()
	form_145()
	form_146()
	form_147()
	form_148()
	form_149()
	form_150()
	form_151()
	form_152()
	form_153()
	form_154()
	form_155()
	form_156()
	form_157()
	form_158()
	form_159()
	form_160()
}
