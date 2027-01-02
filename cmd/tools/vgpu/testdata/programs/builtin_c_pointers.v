struct S_ {
	x int
}

fn C.isatty(p &int) i32
fn C.rmdir(p &u8) i32
fn C.unlink(p &char) i32
fn C.ctermid(p &i32) i32
fn C.setlogin(p &u32) i32
fn C.fclose(p &C.FILE) i32
fn C.getsid(p voidptr) i32
fn C.getpgid(p &f64) i32

const letter = 'a'

fn f0(p &int) {}

fn f1(p &u8) {}

fn f2(p &char) {}

fn f3(p &i32) {}

fn f4(p &u32) {}

fn f6(p &S_) {}

fn f7(p voidptr) {}

fn f8(p &f64) {}

fn case0() {
	if false {
		mut x := u8(1)
		C.isatty(&x)
	}
	println(1)
}

fn case1() {
	if false {
		mut x := i32(1)
		C.isatty(&x)
	}
	println(1)
}

fn case2() {
	if false {
		mut x := u32(1)
		C.isatty(&x)
	}
	println(1)
}

fn case3() {
	if false {
		mut x := u16(1)
		C.isatty(&x)
	}
	println(1)
}

fn case4() {
	if false {
		mut x := i8(1)
		C.isatty(&x)
	}
	println(1)
}

fn case5() {
	if false {
		C.isatty(0)
	}
	println(1)
}

fn case6() {
	if false {
		C.isatty(unsafe { nil })
	}
	println(1)
}

fn case7() {
	if false {
		f0(unsafe { nil })
	}
	println(1)
}

fn case8() {
	if false {
		C.isatty(voidptr(3))
	}
	println(1)
}

fn case9() {
	if false {
		f0(voidptr(3))
	}
	println(1)
}

fn case10() {
	if false {
		C.isatty(letter.str)
	}
	println(1)
}

fn case11() {
	if false {
		mut x := 1
		C.rmdir(&x)
	}
	println(1)
}

fn case12() {
	if false {
		mut x := i8(1)
		C.rmdir(&x)
	}
	println(1)
}

fn case13() {
	if false {
		mut x := i8(1)
		f1(&x)
	}
	println(1)
}

fn case14() {
	if false {
		C.rmdir(0)
	}
	println(1)
}

fn case15() {
	if false {
		C.rmdir(unsafe { nil })
	}
	println(1)
}

fn case16() {
	if false {
		f1(unsafe { nil })
	}
	println(1)
}

fn case17() {
	if false {
		C.rmdir(voidptr(3))
	}
	println(1)
}

fn case18() {
	if false {
		f1(voidptr(3))
	}
	println(1)
}

fn case19() {
	if false {
		C.rmdir(letter.str)
	}
	println(1)
}

fn case20() {
	if false {
		f1(letter.str)
	}
	println(1)
}

fn case21() {
	if false {
		C.rmdir(c'a')
	}
	println(1)
}

fn case22() {
	if false {
		f1(c'a')
	}
	println(1)
}

fn case23() {
	if false {
		mut x := u8(1)
		C.unlink(&x)
	}
	println(1)
}

fn case24() {
	if false {
		mut x := u8(1)
		f2(&x)
	}
	println(1)
}

fn case25() {
	if false {
		mut x := i8(1)
		C.unlink(&x)
	}
	println(1)
}

fn case26() {
	if false {
		C.unlink(0)
	}
	println(1)
}

fn case27() {
	if false {
		C.unlink(unsafe { nil })
	}
	println(1)
}

fn case28() {
	if false {
		f2(unsafe { nil })
	}
	println(1)
}

fn case29() {
	if false {
		C.unlink(voidptr(3))
	}
	println(1)
}

fn case30() {
	if false {
		f2(voidptr(3))
	}
	println(1)
}

fn case31() {
	if false {
		C.unlink(letter.str)
	}
	println(1)
}

fn case32() {
	if false {
		f2(letter.str)
	}
	println(1)
}

fn case33() {
	if false {
		C.unlink(c'a')
	}
	println(1)
}

fn case34() {
	if false {
		f2(c'a')
	}
	println(1)
}

fn case35() {
	if false {
		mut x := 1
		C.ctermid(&x)
	}
	println(1)
}

fn case36() {
	if false {
		mut x := u32(1)
		C.ctermid(&x)
	}
	println(1)
}

fn case37() {
	if false {
		mut x := u32(1)
		f3(&x)
	}
	println(1)
}

fn case38() {
	if false {
		C.ctermid(0)
	}
	println(1)
}

fn case39() {
	if false {
		C.ctermid(unsafe { nil })
	}
	println(1)
}

fn case40() {
	if false {
		f3(unsafe { nil })
	}
	println(1)
}

fn case41() {
	if false {
		C.ctermid(voidptr(3))
	}
	println(1)
}

fn case42() {
	if false {
		f3(voidptr(3))
	}
	println(1)
}

fn case43() {
	if false {
		mut x := 1
		C.setlogin(&x)
	}
	println(1)
}

fn case44() {
	if false {
		mut x := i32(1)
		C.setlogin(&x)
	}
	println(1)
}

fn case45() {
	if false {
		mut x := i32(1)
		f4(&x)
	}
	println(1)
}

fn case46() {
	if false {
		C.setlogin(0)
	}
	println(1)
}

fn case47() {
	if false {
		C.setlogin(unsafe { nil })
	}
	println(1)
}

fn case48() {
	if false {
		f4(unsafe { nil })
	}
	println(1)
}

fn case49() {
	if false {
		C.setlogin(voidptr(3))
	}
	println(1)
}

fn case50() {
	if false {
		f4(voidptr(3))
	}
	println(1)
}

fn case51() {
	if false {
		C.fclose(0)
	}
	println(1)
}

fn case52() {
	if false {
		C.fclose(unsafe { nil })
	}
	println(1)
}

fn case53() {
	if false {
		C.fclose(voidptr(3))
	}
	println(1)
}

fn case54() {
	if false {
		f6(unsafe { nil })
	}
	println(1)
}

fn case55() {
	if false {
		f6(voidptr(3))
	}
	println(1)
}

fn case56() {
	if false {
		mut x := 1
		C.getsid(&x)
	}
	println(1)
}

fn case57() {
	if false {
		mut x := 1
		f7(&x)
	}
	println(1)
}

fn case58() {
	if false {
		mut x := u8(1)
		C.getsid(&x)
	}
	println(1)
}

fn case59() {
	if false {
		mut x := u8(1)
		f7(&x)
	}
	println(1)
}

fn case60() {
	if false {
		mut x := i32(1)
		C.getsid(&x)
	}
	println(1)
}

fn case61() {
	if false {
		mut x := i32(1)
		f7(&x)
	}
	println(1)
}

fn case62() {
	if false {
		mut x := u32(1)
		C.getsid(&x)
	}
	println(1)
}

fn case63() {
	if false {
		mut x := u32(1)
		f7(&x)
	}
	println(1)
}

fn case64() {
	if false {
		mut x := 1.5
		C.getsid(&x)
	}
	println(1)
}

fn case65() {
	if false {
		mut x := 1.5
		f7(&x)
	}
	println(1)
}

fn case66() {
	if false {
		mut x := S_{}
		C.getsid(&x)
	}
	println(1)
}

fn case67() {
	if false {
		mut x := S_{}
		f7(&x)
	}
	println(1)
}

fn case68() {
	if false {
		mut x := u16(1)
		C.getsid(&x)
	}
	println(1)
}

fn case69() {
	if false {
		mut x := u16(1)
		f7(&x)
	}
	println(1)
}

fn case70() {
	if false {
		mut x := i8(1)
		C.getsid(&x)
	}
	println(1)
}

fn case71() {
	if false {
		mut x := i8(1)
		f7(&x)
	}
	println(1)
}

fn case72() {
	if false {
		mut x := true
		C.getsid(&x)
	}
	println(1)
}

fn case73() {
	if false {
		mut x := true
		f7(&x)
	}
	println(1)
}

fn case74() {
	if false {
		C.getsid(0)
	}
	println(1)
}

fn case75() {
	if false {
		f7(0)
	}
	println(1)
}

fn case76() {
	if false {
		C.getsid(unsafe { nil })
	}
	println(1)
}

fn case77() {
	if false {
		f7(unsafe { nil })
	}
	println(1)
}

fn case78() {
	if false {
		C.getsid(voidptr(3))
	}
	println(1)
}

fn case79() {
	if false {
		f7(voidptr(3))
	}
	println(1)
}

fn case80() {
	if false {
		C.getsid(letter.str)
	}
	println(1)
}

fn case81() {
	if false {
		f7(letter.str)
	}
	println(1)
}

fn case82() {
	if false {
		C.getsid(c'a')
	}
	println(1)
}

fn case83() {
	if false {
		f7(c'a')
	}
	println(1)
}

fn case84() {
	if false {
		mut x := 1
		C.getpgid(&x)
	}
	println(1)
}

fn case85() {
	if false {
		C.getpgid(0)
	}
	println(1)
}

fn case86() {
	if false {
		C.getpgid(unsafe { nil })
	}
	println(1)
}

fn case87() {
	if false {
		f8(unsafe { nil })
	}
	println(1)
}

fn case88() {
	if false {
		C.getpgid(voidptr(3))
	}
	println(1)
}

fn case89() {
	if false {
		f8(voidptr(3))
	}
	println(1)
}

fn main() {
	case0()
	case1()
	case2()
	case3()
	case4()
	case5()
	case6()
	case7()
	case8()
	case9()
	case10()
	case11()
	case12()
	case13()
	case14()
	case15()
	case16()
	case17()
	case18()
	case19()
	case20()
	case21()
	case22()
	case23()
	case24()
	case25()
	case26()
	case27()
	case28()
	case29()
	case30()
	case31()
	case32()
	case33()
	case34()
	case35()
	case36()
	case37()
	case38()
	case39()
	case40()
	case41()
	case42()
	case43()
	case44()
	case45()
	case46()
	case47()
	case48()
	case49()
	case50()
	case51()
	case52()
	case53()
	case54()
	case55()
	case56()
	case57()
	case58()
	case59()
	case60()
	case61()
	case62()
	case63()
	case64()
	case65()
	case66()
	case67()
	case68()
	case69()
	case70()
	case71()
	case72()
	case73()
	case74()
	case75()
	case76()
	case77()
	case78()
	case79()
	case80()
	case81()
	case82()
	case83()
	case84()
	case85()
	case86()
	case87()
	case88()
	case89()
}
