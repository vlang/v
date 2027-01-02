const esc = 'a\tb\x41\v\$c'

const dollar = '$'

const zero = `\0`

const tab = `\v`

fn show(s string) {
	println(s.len)
	println(s)
}

fn bytes(s string) {
	for c in s {
		println(c)
	}
}

fn form_0() {
	bytes('a\az')
}

fn form_1() {
	bytes('a\bz')
}

fn form_2() {
	bytes('a\fz')
}

fn form_3() {
	bytes('a\vz')
}

fn form_4() {
	bytes('a\ez')
}

fn form_5() {
	bytes('a\nz')
}

fn form_6() {
	bytes('a\rz')
}

fn form_7() {
	bytes('a\tz')
}

fn form_8() {
	bytes('a\\z')
}

fn form_9() {
	bytes("a'z")
}

fn form_10() {
	bytes('a\"z')
}

fn form_11() {
	bytes('a\`z')
}

fn form_12() {
	bytes('a\$z')
}

fn form_13() {
	bytes('a\x41z')
}

fn form_14() {
	bytes('a\xffz')
}

fn form_15() {
	bytes('a\101z')
}

fn form_16() {
	bytes('a\1z')
}

fn form_17() {
	bytes('a\12z')
}

fn form_18() {
	bytes('a\u0041z')
}

fn form_19() {
	bytes('a\u00e9z')
}

fn form_20() {
	bytes('a\u20acz')
}

fn form_21() {
	bytes('a\U0001F600z')
}

fn form_22() {
	bytes('a\?z')
}

fn form_23() {
	bytes('a\{z')
}

fn form_24() {
	bytes('a\}z')
}

fn form_25() {
	bytes('a$z')
}

fn form_26() {
	bytes('a$$z')
}

fn form_27() {
	bytes('a$az')
}

fn form_28() {
	bytes('a{z')
}

fn form_29() {
	bytes('a}z')
}

fn form_30() {
	bytes('a\${x}z')
}

fn form_31() {
	bytes('a$(x)z')
}

fn form_32() {
	bytes('a@{x}z')
}

fn form_33() {
	bytes('a$5z')
}

fn form_34() {
	bytes('aa$z')
}

fn form_35() {
	bytes('a\0z')
}

fn form_36() {
	bytes('a\x00z')
}

fn form_37() {
	bytes('a\08z')
}

fn form_38() {
	bytes('a\x80z')
}

fn form_39() {
	bytes('a\xc3\xa9z')
}

fn form_40() {
	bytes('a\377z')
}

fn form_41() {
	bytes('a\u0000z')
}

fn form_42() {
	bytes('a\az')
}

fn form_43() {
	bytes('a\bz')
}

fn form_44() {
	bytes('a\fz')
}

fn form_45() {
	bytes('a\vz')
}

fn form_46() {
	bytes('a\ez')
}

fn form_47() {
	bytes('a\nz')
}

fn form_48() {
	bytes('a\rz')
}

fn form_49() {
	bytes('a\tz')
}

fn form_50() {
	bytes('a\\z')
}

fn form_51() {
	bytes("a\'z")
}

fn form_52() {
	bytes('a"z')
}

fn form_53() {
	bytes('a\`z')
}

fn form_54() {
	bytes('a\$z')
}

fn form_55() {
	bytes('a\x41z')
}

fn form_56() {
	bytes('a\xffz')
}

fn form_57() {
	bytes('a\101z')
}

fn form_58() {
	bytes('a\1z')
}

fn form_59() {
	bytes('a\12z')
}

fn form_60() {
	bytes('a\u0041z')
}

fn form_61() {
	bytes('a\u00e9z')
}

fn form_62() {
	bytes('a\u20acz')
}

fn form_63() {
	bytes('a\U0001F600z')
}

fn form_64() {
	bytes('a\?z')
}

fn form_65() {
	bytes('a\{z')
}

fn form_66() {
	bytes('a\}z')
}

fn form_67() {
	bytes('a$z')
}

fn form_68() {
	bytes('a$$z')
}

fn form_69() {
	bytes('a$az')
}

fn form_70() {
	bytes('a{z')
}

fn form_71() {
	bytes('a}z')
}

fn form_72() {
	bytes('a\${x}z')
}

fn form_73() {
	bytes('a$(x)z')
}

fn form_74() {
	bytes('a@{x}z')
}

fn form_75() {
	bytes('a$5z')
}

fn form_76() {
	bytes('aa$z')
}

fn form_77() {
	bytes('a\0z')
}

fn form_78() {
	bytes('a\x00z')
}

fn form_79() {
	bytes('a\08z')
}

fn form_80() {
	bytes('a\x80z')
}

fn form_81() {
	bytes('a\xc3\xa9z')
}

fn form_82() {
	bytes('a\377z')
}

fn form_83() {
	bytes('a\u0000z')
}

fn form_84() {
	x := `\a`
	println(int(x))
}

fn form_85() {
	x := u8(`\a`)
	println(x)
}

fn form_86() {
	println('a${u8(`\a`)}b')
}

fn form_87() {
	y := u8(5)
	println(y == `\a`)
}

fn form_88() {
	x := `\b`
	println(int(x))
}

fn form_89() {
	x := u8(`\b`)
	println(x)
}

fn form_90() {
	println('a${u8(`\b`)}b')
}

fn form_91() {
	y := u8(5)
	println(y == `\b`)
}

fn form_92() {
	x := `\f`
	println(int(x))
}

fn form_93() {
	x := u8(`\f`)
	println(x)
}

fn form_94() {
	println('a${u8(`\f`)}b')
}

fn form_95() {
	y := u8(5)
	println(y == `\f`)
}

fn form_96() {
	x := `\v`
	println(int(x))
}

fn form_97() {
	x := u8(`\v`)
	println(x)
}

fn form_98() {
	println('a${u8(`\v`)}b')
}

fn form_99() {
	y := u8(5)
	println(y == `\v`)
}

fn form_100() {
	x := `\e`
	println(int(x))
}

fn form_101() {
	x := u8(`\e`)
	println(x)
}

fn form_102() {
	println('a${u8(`\e`)}b')
}

fn form_103() {
	y := u8(5)
	println(y == `\e`)
}

fn form_104() {
	x := `\0`
	println(int(x))
}

fn form_105() {
	x := u8(`\0`)
	println(x)
}

fn form_106() {
	println('a${u8(`\0`)}b')
}

fn form_107() {
	y := u8(5)
	println(y == `\0`)
}

fn form_108() {
	x := `\x41`
	println(int(x))
}

fn form_109() {
	x := u8(`\x41`)
	println(x)
}

fn form_110() {
	println('a${u8(`\x41`)}b')
}

fn form_111() {
	y := u8(5)
	println(y == `\x41`)
}

fn form_112() {
	x := `\x00`
	println(int(x))
}

fn form_113() {
	x := u8(`\x00`)
	println(x)
}

fn form_114() {
	println('a${u8(`\x00`)}b')
}

fn form_115() {
	y := u8(5)
	println(y == `\x00`)
}

fn form_116() {
	x := `\xff`
	println(int(x))
}

fn form_117() {
	x := u8(`\xff`)
	println(x)
}

fn form_118() {
	println('a${u8(`\xff`)}b')
}

fn form_119() {
	y := u8(5)
	println(y == `\xff`)
}

fn form_120() {
	x := `\x80`
	println(int(x))
}

fn form_121() {
	x := u8(`\x80`)
	println(x)
}

fn form_122() {
	println('a${u8(`\x80`)}b')
}

fn form_123() {
	y := u8(5)
	println(y == `\x80`)
}

fn form_124() {
	x := `\xe9`
	println(int(x))
}

fn form_125() {
	x := u8(`\xe9`)
	println(x)
}

fn form_126() {
	println('a${u8(`\xe9`)}b')
}

fn form_127() {
	y := u8(5)
	println(y == `\xe9`)
}

fn form_128() {
	x := `\101`
	println(int(x))
}

fn form_129() {
	x := u8(`\101`)
	println(x)
}

fn form_130() {
	println('a${u8(`\101`)}b')
}

fn form_131() {
	y := u8(5)
	println(y == `\101`)
}

fn form_132() {
	x := `\u00e9`
	println(int(x))
}

fn form_133() {
	x := u8(`\u00e9`)
	println(x)
}

fn form_134() {
	println('a${u8(`\u00e9`)}b')
}

fn form_135() {
	y := u8(5)
	println(y == `\u00e9`)
}

fn form_136() {
	x := `\u20ac`
	println(int(x))
}

fn form_137() {
	x := u8(`\u20ac`)
	println(x)
}

fn form_138() {
	println('a${u8(`\u20ac`)}b')
}

fn form_139() {
	y := u8(5)
	println(y == `\u20ac`)
}

fn form_140() {
	x := `\U0001F600`
	println(int(x))
}

fn form_141() {
	x := u8(`\U0001F600`)
	println(x)
}

fn form_142() {
	println('a${u8(`\U0001F600`)}b')
}

fn form_143() {
	y := u8(5)
	println(y == `\U0001F600`)
}

fn form_144() {
	x := `\$`
	println(int(x))
}

fn form_145() {
	x := u8(`\$`)
	println(x)
}

fn form_146() {
	println('a${u8(`\$`)}b')
}

fn form_147() {
	y := u8(5)
	println(y == `\$`)
}

fn form_148() {
	x := `\'`
	println(int(x))
}

fn form_149() {
	x := u8(`\'`)
	println(x)
}

fn form_150() {
	println('a${u8(`\'`)}b')
}

fn form_151() {
	y := u8(5)
	println(y == `\'`)
}

fn form_152() {
	x := `\"`
	println(int(x))
}

fn form_153() {
	x := u8(`\"`)
	println(x)
}

fn form_154() {
	println('a${u8(`\"`)}b')
}

fn form_155() {
	y := u8(5)
	println(y == `\"`)
}

fn form_156() {
	x := `"`
	println(int(x))
}

fn form_157() {
	x := u8(`"`)
	println(x)
}

fn form_158() {
	println('a${u8(`"`)}b')
}

fn form_159() {
	y := u8(5)
	println(y == `"`)
}

fn form_160() {
	x := `'`
	println(int(x))
}

fn form_161() {
	x := u8(`'`)
	println(x)
}

fn form_162() {
	println('a${u8(`'`)}b')
}

fn form_163() {
	y := u8(5)
	println(y == `'`)
}

fn form_164() {
	x := `\``
	println(int(x))
}

fn form_165() {
	x := u8(`\``)
	println(x)
}

fn form_166() {
	println('a${u8(`\``)}b')
}

fn form_167() {
	y := u8(5)
	println(y == `\``)
}

fn form_168() {
	x := `\\`
	println(int(x))
}

fn form_169() {
	x := u8(`\\`)
	println(x)
}

fn form_170() {
	println('a${u8(`\\`)}b')
}

fn form_171() {
	y := u8(5)
	println(y == `\\`)
}

fn form_172() {
	x := `$`
	println(int(x))
}

fn form_173() {
	x := u8(`$`)
	println(x)
}

fn form_174() {
	println('a${u8(`$`)}b')
}

fn form_175() {
	y := u8(5)
	println(y == `$`)
}

fn form_176() {
	x := `\xc3\xa9`
	println(int(x))
}

fn form_177() {
	x := u8(`\xc3\xa9`)
	println(x)
}

fn form_178() {
	println('a${u8(`\xc3\xa9`)}b')
}

fn form_179() {
	y := u8(5)
	println(y == `\xc3\xa9`)
}

fn form_180() {
	x := `é`
	println(int(x))
}

fn form_181() {
	x := u8(`é`)
	println(x)
}

fn form_182() {
	println('a${u8(`é`)}b')
}

fn form_183() {
	y := u8(5)
	println(y == `é`)
}

fn form_184() {
	x := `\1`
	println(int(x))
}

fn form_185() {
	x := u8(`\1`)
	println(x)
}

fn form_186() {
	println('a${u8(`\1`)}b')
}

fn form_187() {
	y := u8(5)
	println(y == `\1`)
}

fn form_188() {
	x := `\?`
	println(int(x))
}

fn form_189() {
	x := u8(`\?`)
	println(x)
}

fn form_190() {
	println('a${u8(`\?`)}b')
}

fn form_191() {
	y := u8(5)
	println(y == `\?`)
}

fn form_192() {
	x := `\u0041`
	println(int(x))
}

fn form_193() {
	x := u8(`\u0041`)
	println(x)
}

fn form_194() {
	println('a${u8(`\u0041`)}b')
}

fn form_195() {
	y := u8(5)
	println(y == `\u0041`)
}

fn form_196() {
	x := `\{`
	println(int(x))
}

fn form_197() {
	x := u8(`\{`)
	println(x)
}

fn form_198() {
	println('a${u8(`\{`)}b')
}

fn form_199() {
	y := u8(5)
	println(y == `\{`)
}

fn form_200() {
	x := `\xe2\x82\xac`
	println(int(x))
}

fn form_201() {
	x := u8(`\xe2\x82\xac`)
	println(x)
}

fn form_202() {
	println('a${u8(`\xe2\x82\xac`)}b')
}

fn form_203() {
	y := u8(5)
	println(y == `\xe2\x82\xac`)
}

fn form_204() {
	println(int(zero))
	println(int(tab))
}

fn form_205() {
	bytes(esc)
}

fn form_206() {
	show(esc)
}

fn form_207() {
	bytes(dollar)
}

fn form_208() {
	show(dollar + esc)
}

fn form_209() {
	x := 5
	show('$${x}\${x}$x')
}

fn form_210() {
	show('a' + '$' + 'b')
}

fn form_211() {
	println('a$b'.replace('$', 'd'))
}

fn form_212() {
	println('a$b'.replace('b', '$'))
}

fn form_213() {
	println('a$b'.replace('$', '\v'))
}

fn form_214() {
	println('a$b'.contains('$'))
}

fn form_215() {
	println('$'.starts_with('$'))
}

fn form_216() {
	show(r'a\tb$c\x41')
}

fn form_217() {
	show(r'a${1}')
}

fn form_218() {
	show('multi
	line
  $ x')
}

fn form_219() {
	show('a\
b')
}

fn form_220() {
	x := 5
	show('a\
    b${x}')
}

fn form_221() {
	show('a\
    b')
}

fn form_222() {
	show('\u00e9\u20ac')
}

fn form_223() {
	println('a\$b')
}

fn form_224() {
	println('a\tb')
}

fn form_225() {
	x := 'q'
	println(x == '$')
}

fn form_226() {
	println('a$b' in ['a$b', 'a$b'])
}

fn form_227() {
	println(['a$b', '$'].len)
}

fn form_228() {
	match 'a$' {
		'a$' { println('yes') }
		else { println('no') }
	}
}

fn form_229() {
	show('const %v${5} %t${6}')
}

fn form_230() {
	show('failed    cmd: ${5}')
}

fn form_231() {
	show('`@{...}` is not `\${...}`')
}

fn form_232() {
	show('a\$b${3}')
}

fn form_233() {
	println('a'.replace('a', '\u00e9'))
}

fn form_234() {
	println('a\vb'.split('\v').len)
}

fn form_235() {
	println('a\x01b'.contains('\x01'))
}

fn form_236() {
	x := `a`
	println(match x {
		`\v`, `\f` { 1 }
		else { 2 }
	})
}

fn form_237() {
	x := u8(12)
	println(match x {
		`\v`, `\f` { 1 }
		else { 2 }
	})
}

fn form_238() {
	x := u8(0)
	println(x in [`\v`, `\0`])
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
	form_161()
	form_162()
	form_163()
	form_164()
	form_165()
	form_166()
	form_167()
	form_168()
	form_169()
	form_170()
	form_171()
	form_172()
	form_173()
	form_174()
	form_175()
	form_176()
	form_177()
	form_178()
	form_179()
	form_180()
	form_181()
	form_182()
	form_183()
	form_184()
	form_185()
	form_186()
	form_187()
	form_188()
	form_189()
	form_190()
	form_191()
	form_192()
	form_193()
	form_194()
	form_195()
	form_196()
	form_197()
	form_198()
	form_199()
	form_200()
	form_201()
	form_202()
	form_203()
	form_204()
	form_205()
	form_206()
	form_207()
	form_208()
	form_209()
	form_210()
	form_211()
	form_212()
	form_213()
	form_214()
	form_215()
	form_216()
	form_217()
	form_218()
	form_219()
	form_220()
	form_221()
	form_222()
	form_223()
	form_224()
	form_225()
	form_226()
	form_227()
	form_228()
	form_229()
	form_230()
	form_231()
	form_232()
	form_233()
	form_234()
	form_235()
	form_236()
	form_237()
	form_238()
}
