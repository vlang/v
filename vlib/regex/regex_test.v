import regex
import rand

/******************************************************************************
*
* Test section
*
******************************************************************************/
struct TestItem {
	src string
	q   string
	s   int
	e   int
}

// vfmt off
const match_test_suite = [
	// minus in CC
	TestItem{"d.def",r"abc.\.[\w\-]{,100}",-1,0},
	TestItem{"abc12345.asd",r"abc.\.[\w\-]{,100}",-1,4},
	TestItem{"abca.exe",r"abc.\.[\w\-]{,100}",0,8},
	TestItem{"abc2.exe-test_12",r"abc.\.[\w\-]{,100}",0,16},
	TestItem{"abcdefGHK",r"[a-f]+\A+",0,9},
	TestItem{"ab-cd-efGHK",r"[a-f\-g]+\A+",0,11},

	// base OR
	TestItem{"a",r"a|b",0,1},
	TestItem{"a",r"b|a",0,1},
	TestItem{"b",r"a|b",0,1},
	TestItem{"b",r"b|a",0,1},
	TestItem{"c",r"b|a",-1,0},

	// test base
	TestItem{"[ciao]",r"(.)ciao(.)",0,6},
	TestItem{"[ciao] da me",r"(.)ciao(.)",0,6},

	// positive
	TestItem{"this is a good.",r"this",0,4},
	TestItem{"this is a good.",r"good",10,14},
	TestItem{"this is a good.",r"go+d",10,14},
	TestItem{"this is a good.",r"g[oae]+d",10,14},
	TestItem{"this is a goed.",r"g[oae]+d",10,14},
	TestItem{"this is a good.",r"g[oae]*d",10,14},
	TestItem{"this is a goaezd.",r"g[ea-cm-z]*d",10,16},
	TestItem{"this is a good.",r"this (\w+) a",0,9},
	TestItem{"this is a good.",r"this( \w+){2} g",0,11},
	TestItem{"this is a good.",r"( ?\w+){,1}",0,4},
	TestItem{"this is a good.",r"( ?\w+)+",0,14},
	TestItem{"this is a good.",r"this( \w+)+",0,14},
	TestItem{"this is a good sample.",r"( ?\w+){,2}",0,7},
	TestItem{"this is a good sample.",r"( ?\w+){,3}",0,9},
	TestItem{"this is a good sample.",r"( ?\w+){,4}",0,14},
	TestItem{"this is a good sample.",r"( ?\w+){,5}",0,21},
	TestItem{"this is a good sample.",r"( ?\w+){2,3}",0,9},
	TestItem{"this is a good sample.",r"(\s?\w+){2,3}",0,9},
	TestItem{"this these those.",r"(th[ei]se?\s|\.)+",0,11},
	TestItem{"this these those ",r"(th[eio]se? ?)+",0,17},
	TestItem{"this these those ",r"(th[eio]se? )+",0,17},
	TestItem{"this,these,those. over",r"(th[eio]se?[,. ])+",0,17},
	TestItem{"soday,this,these,those. over",r".+(th[eio]se?[,. ])+",0,23},

	TestItem{"cpapaz",r"(c(pa)+z)",0,6},
	TestItem{"this is a cpapaz over",r"(c(pa)+z)",10,16},
	TestItem{"this is a cpapapez over",r"(c(p[ae])+z)",10,18},
	TestItem{"test@post.pip.com",r"[a-z0-9_]+@([a-z0-9_]+\.?)+",0,17},
	TestItem{"test1@post.pip.com, pera",r"[\w]+@([\w]+\.)+\w+",0,18},
	TestItem{"pippo@pera.com ",r"[a-z0-9_]+@([a-z0-9_]+\.?)+",0,14},
	TestItem{"adce aabe",r"(a(ab)+)|(a(dc)+)e",0,4},
	TestItem{"zadce aabe",r"(a(ab)+)|(a(dc)+)e",1,5},
	TestItem{"abbz accz addz.",r"c|(d)|e|(ab+)",0,3},
	TestItem{"this those these ciao",r"((t[hieo]+se?)\s*)+",0,17},
	TestItem{"this ciao",r"((t[hieo]+se?)\s*)+",0,5},
	TestItem{"this cpapaz adce aabe",r"(c(pa)+z)(\s[\a]+){2}",5,21},
	TestItem{"1234this cpapaz adce aabe",r"(c(pa)+z)(\s[\a]+){2}$",9,25},
	TestItem{"this cpapaz adce aabe third",r"(c(pa)+z)(\s[\a]+){2}",5,21},
	TestItem{"123cpapaz ole. pippo",r"(c(pa)+z)(\s+\a+[\.,]?)+",3,20},

	TestItem{"this is a good sample.",r".*i(\w)+",0,4},
	TestItem{"soday,this,these,those. over",r".*,(th[eio]se?[,. ])+",0,23},
	TestItem{"soday,this,these,thesa.thesi over",r".*,(th[ei]se?[,. ])+(thes[ai][,. ])+",0,29},
	TestItem{"cpapaz ole. pippo,",r".*(c(pa)+z)(\s+\a+[\.,]?)+",0,18},
	TestItem{"cpapaz ole. pippo",r"(c(pa)+z)(\s+\a+[\.,]?)+",0,17},
	TestItem{"cpapaz ole. pippo, 852",r".*(c(pa)+z)(\s+\a+[\.,]?)+",0,18},
	TestItem{"123cpapaz ole. pippo",r".*(c(pa)+z)(\s+\a+[\.,]?)+",0,20},
	TestItem{"...cpapaz ole. pippo",r".*(c(pa)+z)(\s+\a+[\.,]?)+",0,20},

	TestItem{"cpapaz ole. pippo,",r".*c.+ole.*pi",0,14},
	TestItem{"cpapaz ole. pipipo,",r".*c.+ole.*p([ip])+o",0,18},
	TestItem{"cpapaz ole. pipipo",r"^.*c.+ol?e.*p([ip])+o$",0,18},
	TestItem{"abbb",r"ab{2,3}?",0,3},
	TestItem{" pippo pera",r"\s(.*)pe(.*)",0,11},
	TestItem{" abb",r"\s(.*)",0,4},

	TestItem{"/home/us_er/pippo/info-01.txt", r"(/?[-\w_]+)*\.txt$",0,29}

	// negative
	TestItem{"zthis ciao",r"((t[hieo]+se?)\s*)+",-1,0},
	TestItem{"this is a good.",r"thes",-1,2},
	TestItem{"test1post.pip.com, pera",r"[\w]+@([\w]+\.)+\w+",-1,9},
	TestItem{"this cpapaz adce",r"(c(pa)+z)(\s[\a]+){2}",-1,0},
	TestItem{"this cpapaz adce aabe third",r"(c(pa)+z)(\s[\a]+){2}$",-1,0},
	TestItem{"1234this cpapaz adce aabe ter",r"(c(pa)+z)(\s[\a]+){2}$",-1,0},
	TestItem{"cpapaz ole. pipipo,",r"^.*c.+ol?e.*p([ip])+o$",-1,0},

	// check unicode
	TestItem{"this is a Ⅰ Ⅱ Ⅲ Ⅳ Ⅴ Ⅵ test",r".*a [Ⅰ-Ⅵ ]+",0,34},
	TestItem{"123Ⅰ Ⅱ Ⅲ Ⅳ Ⅴ Ⅵ test",r"[Ⅰ-Ⅴ\s]+",3,23},

	// new edge cases
	TestItem{"12345678", r"[0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9]",-1,8},
	TestItem{"12345678", r"[0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9]",0,8},
	TestItem{"123456789", r"^[0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9][0-9]$",0,9}
	TestItem{"12345678", r"^\d{8}$",0,8},
	TestItem{"12345678", r"^\d{7}$",-1,0},
	TestItem{"12345678", r"^\d{9}$",-1,8},

	TestItem{"eth", r"(oth)|(eth)",0,3},
	TestItem{"et", r"(oth)|(eth)",-1,2},
	TestItem{"et", r".*(oth)|(eth)",-1,2},
	TestItem{"peoth", r".*(ith)|(eth)",-1,5},

	TestItem{"poth", r"(eth)|(oth)",1,4},
	TestItem{"poth", r"(oth)|(eth)",1,4},
	TestItem{"poth", r".(oth)|(eth)$",0,4},
	TestItem{"poth", r"^.(oth)|(eth)$",0,4},
	TestItem{"poth", r"^\w+$",0,4},

	// test dot_char
	TestItem{"8-11 l: qllllqllklhlvtl", r"^(\d+)-(\d+) ([a-z]): (.*)$",0,23},
	TestItem{"accccb deer", r"^a(.*)b d(.+)r",0,11},
	TestItem{"accccb deer", r"^a(.*)b d(.+)",0,11},
	TestItem{"accccb deer", r"^(.*)$",0,11},
	TestItem{"accccb deer", r"^a(.*)b d(.+)p",-1,11},
	TestItem{"##.#....#.##.####...#.##", r".{18}[.#]",0,19},
	TestItem{"#.#......##.#..#..##........##....###...##...######.......#.....#..#......#...#........###.#..#.", r'.*#[.#]{4}##[.#]{4}##[.#]{4}###',0,49},

	// test bcksls chars
	TestItem{"[ an s. s! ]( wi4ki:something )", r"\[.*\]\( *(\w*:*\w+) *\)",0,31},
	TestItem{"[ an s. s! ](wiki:something)", r"\[.*\]\( *(\w*:*\w+) *\)",0,28},
	TestItem{"p_p", r"\w+",0,3},
	TestItem{"p_é", r"\w+",0,2},

	// Crazywulf tests (?:^|[()])(\d+)(*)(\d+)(?:$|[()])
    TestItem{"1*1", r"(\d+)([*])(\d+)",0,3},
    TestItem{"+1*1", r"^(\d+)([*])(\d+)",-1,0},
    TestItem{"*1*1", r"(?:^|[*])(\d+)([*])(\d+)",0,4},
    TestItem{"*1*1", r"(?:^|[*()])(\d+)([*])(\d+)",0,4},
    TestItem{")1*1", r"(?:^|[*()])(\d+)([*])(\d+)",0,4},
    TestItem{"(1*1", r"(?:^|[*()])(\d+)([*])(\d+)",0,4},
    TestItem{"*1*1(", r"(?:^|[*()])(\d+)([*])(\d+)(?:$|[*()])",0,5},
    TestItem{" 1*1(", r"(?:^|[*()])(\d+)([*])(\d+)(?:$|[*()])",-1,0},
    TestItem{"1*1 ", r"(?:^|[*()])(\d+)([*])(\d+)(?:$|[*()])",-1,0},

    // particular groups
    TestItem{"ababababac", r"ab(.*)(ac)",0,10},

    // backslash on finish string
    TestItem{"a", r"\S+",0,1},
    TestItem{"aaaa", r"\S+",0,4},
    TestItem{"aaaa ", r"\S+",0,4},

    // multiple dot char
    TestItem{"aba", r"a*(b*)*a",0,3},
    TestItem{"/*x*/", r"/\**(.*)\**/",0,5},
    TestItem{"/*x*/", r"/*(.*)*/",0,5},

    // test last IST check
    TestItem{"refs/remotes/origin/mastep", r"refs/remotes/origin/(.*)",0,26},
    TestItem{"refs/remotes/origin/master", r"refs/remotes/origin/(.*)",0,26},
    TestItem{"refs/remotes/origin/mastep", r"refs/remotes/origin/(\w*)",0,26},
    TestItem{"refs/remotes/origin/master", r"refs/remotes/origin/(\w*)",0,26},

    // test \S+ vs [^\s]+
    TestItem{"ab.c", r"\S+\.",0,3},
    TestItem{"ab.c", r"[^\s]+\.",0,3},
    TestItem{"ab.c", r"\S*\.",0,3},
    TestItem{"ab.c", r"[^\s]*\.",0,3},
    TestItem{"ab c", r"[\S]+\s",0,3},
    TestItem{"ab c", r"[^\s]+\s",0,3},

    // test last charr classes neg class
    TestItem{"/a/", r"^/a/[^/]+$", -1,3},
    TestItem{"/a/b",r"^/a/[^/]+$", 0,4},

    // test `\0` as terminator
    TestItem{"abc", "^abc\0$", -1,3},
    TestItem{"abc\0", "^abc\0$", 0,4},

    // test has `\0` chars
    TestItem{"abcxyz", "^abc\0xyz$", -1,3},
    TestItem{"abc\0xyz", "^abc\0xyz$", 0,7},

    // test hex byte chars
    TestItem{"abc_xyz", r"abc\x5Fxyz", 0,7},
    TestItem{"abc_xyz", r"^abc\x5fxyz$", 0,7},
    TestItem{"abcAxyz", r"^abc\x41xyz$", 0,7},
    TestItem{"abcAAxyz", r"^abc\x41+xyz$", 0,8},
    TestItem{"abcALxyz", r"^abc\x41\x4Cxyz$", 0,8},
    TestItem{"abcAAxyz", r"^abc\X4141xyz$", 0,8},
    TestItem{"abcALxyz", r"^abc\X414cxyz$", 0,8},
    TestItem{"abcALxyz", r"^abc\X414Cxyz$", 0,8},
    TestItem{"abcBxyz", r"^abc\x41+xyz$", -1,3},

    // test anchor
    TestItem{"abc", r"^abc$",0,3},
    TestItem{"abc", r"^abc+$",0,3},
    TestItem{"abcd", r"^abc+$",-1,0},
]

struct TestItemRe {
	src string
	q   string
	rep string
	r   string
}

const match_test_suite_replace = [
	// replace tests
	TestItemRe{
		"oggi pibao è andato a casa di pbababao ed ha trovato pibabababao",
		r"(pi?(ba)+o)",
		"CIAO",
		"oggi CIAO è andato a casa di CIAO ed ha trovato CIAO"
	},
	TestItemRe{
		"Today is a good day and tomorrow will be for sure.",
		r"[Tt]o\w+",
		"CIAO",
		"CIAO is a good day and CIAO will be for sure."
	},
	TestItemRe{
		"Today is a good day and tomorrow will be for sure.",
		r"(a\w) ",
		r"[\0] ",
		"Tod[ay] is a good d[ay] and tomorrow will be for sure."
	},
	TestItemRe{
		"Today is a good day and tomorrow will be for sure.",
		r"(a\w) ",
		r"[\0_\0] ",
		"Tod[ay_ay] is a good d[ay_ay] and tomorrow will be for sure."
	},
	TestItemRe{
		"Today is a good day and tomorrow will be for sure.",
		r"(a\w) ",
		r"[\0\1] ",
		"Tod[ay] is a good d[ay] and tomorrow will be for sure."
	},
]

const match_test_suite_replace_simple = [
	// replace tests
	TestItemRe{
		"oggi pibao è andato a casa di pbababao ed ha trovato pibabababao",
		r"(pi?(ba)+o)",
		"CIAO",
		"oggi CIAO è andato a casa di CIAO ed ha trovato CIAO"
	},
	TestItemRe{
		"Today is a good day and tomorrow will be for sure.",
		r"[Tt]o\w+",
		"CIAO",
		"CIAO is a good day and CIAO will be for sure."
	},
]

struct TestItemCGroup {
	src string
	q   string
	s   int
	e   int
	cg  []int // [number of items (3*# item), id_group_0, start_0, end_0, id_group_1, start1, start2,... ]
	cgn map[string]int
}

const cgroups_test_suite = [
	TestItemCGroup{
		"http://www.ciao.mondo/hello/pippo12_/pera.html",
		r"(?P<format>https?)|(?:ftps?)://(?P<token>[\w_]+[\.|/])+",0,42,
		[7, 0, 0, 4, 1, 7, 11, 1, 11, 16, 1, 16, 22, 1, 22, 28, 1, 28, 37, 1, 37, 42],
		{'format':int(0),'token':1}
	},
	TestItemCGroup{
		"http://www.ciao.mondo/hello/pippo12_/pera.html",
		r"(?P<format>https?)|(?P<format>ftps?)://(?P<token>[\w_]+.)+",0,46,
		[8, 0, 0, 4, 1, 7, 11, 1, 11, 16, 1, 16, 22, 1, 22, 28, 1, 28, 37, 1, 37, 42, 1, 42, 46]
		//[8, 0, 0, 4, 1, 7, 10, 1, 11, 15, 1, 16, 21, 1, 22, 27, 1, 28, 36, 1, 37, 41, 1, 42, 46],
		{'format':int(0),'token':1}
	},
	TestItemCGroup{
		"http://www.ciao.mondo/hello/pippo12_/pera.html",
		r"(?P<format>https?)|(?P<format>ftps?)://([\w_]+\.)+",0,16,
		[3, 0, 0, 4, 1, 7, 11, 1, 11, 16],
		{'format':int(0)}
	},
	TestItemCGroup{
		"acc +13 pippo",
		r"(\w+)\s(.)([0-9]+) \w+",0,13,
		[0, 3, 4, 5, 5, 7],
		map[string]int{}
	},
	TestItemCGroup{
		"acc +13",
		r"(\w+)\s(.)([0-9]+)",0,7,
		[0, 3, 4, 5, 5, 7],
		map[string]int{}
	},
	TestItemCGroup{
		"ababababac",
		r"ab(.*)(ac)",0,10,
		[2, 8, 8, 10],
		map[string]int{}
	},
]

struct Test_find_all {
	src     string
	q       string
	res     []int    // [0,4,5,6...]
	res_str []string // ['find0','find1'...]
}

const find_all_test_suite = [
	Test_find_all{
		"abcd 1234 efgh 1234 ghkl1234 ab34546df",
		r"\d+",
		[5, 9, 15, 19, 24, 28, 31, 36],
		['1234', '1234', '1234', '34546']
	},
	Test_find_all{
		"abcd 1234 efgh 1234 ghkl1234 ab34546df",
		r"\a+",
		[0, 4, 10, 14, 20, 24, 29, 31, 36, 38],
		['abcd', 'efgh', 'ghkl', 'ab', 'df']
	},
	Test_find_all{
		"oggi pippo è andato a casa di pluto ed ha trovato pippo",
		r"p[iplut]+o",
		[5, 10, 31, 36, 51, 56],
		['pippo', 'pluto', 'pippo']
	},
	Test_find_all{
		"oggi pibao è andato a casa di pbababao ed ha trovato pibabababao",
		r"(pi?(ba)+o)",
		[5, 10, 31, 39, 54, 65],
		['pibao', 'pbababao', 'pibabababao']
	},
	Test_find_all{
		"Today is a good day and tomorrow will be for sure.",
		r"[Tt]o\w+",
		[0, 5, 24, 32],
		['Today', 'tomorrow']
	},
	Test_find_all{
		"pera\nurl = https://github.com/dario/pig.html\npippo",
		r"url *= *https?://[\w./]+",
		[5, 44],
		['url = https://github.com/dario/pig.html']
	},
	Test_find_all{
		"pera\nurl = https://github.com/dario/pig.html\npippo",
		r"url *= *https?://.*"+'\n',
		[5, 45],
		['url = https://github.com/dario/pig.html\n']
	},
	Test_find_all{
		"#.#......##.#..#..##........##....###...##...######.......#.....#..#......#...#........###.#..#.",
		r"#[.#]{4}##[.#]{4}##[.#]{4}###",
		[29, 49],
		['#....###...##...####']
	},
	Test_find_all{
		"#.#......##.#..#..##........##....###...##...######.......#.....#..#......#...#........###.#..#.",
		r".*#[.#]{4}##[.#]{4}##[.#]{4}###",
		[0, 49],
		['#.#......##.#..#..##........##....###...##...####']
	},
	Test_find_all{
		"1234 Aa dddd Aaf 12334 Aa opopo Aaf",
		r"Aa.+Aaf",
		[5, 16, 23, 35],
		['Aa dddd Aaf', 'Aa opopo Aaf']
	},
	Test_find_all{
		"@for something @endfor @for something else @endfor altro testo @for body @endfor uno due @for senza dire più @endfor pippo",
		r"@for.+@endfor",
		[0, 22, 23, 50, 63, 80, 89, 117],
		['@for something @endfor', '@for something else @endfor', '@for body @endfor', '@for senza dire più @endfor']
	},
	Test_find_all{
		"+++pippo+++\n elvo +++ pippo2 +++ +++ oggi+++",
		r"\+{3}.*\+{3}",
		[0, 11, 18, 32, 33, 44],
		['+++pippo+++', '+++ pippo2 +++', '+++ oggi+++']
	},
	Test_find_all{
		"ab",
		r"[^\n]*",
		[0, 2, 2, 2],
		['ab', '']
	},
	Test_find_all{
		"ab",
		r"([^\n]*)",
		[0, 2],
		['ab']
	},
	Test_find_all{
		"ab",
		r"([^\n]|a)*",
		[0, 2, 2, 2],
		['ab', '']
	},
	Test_find_all{
		"",
		r"a*",
		[0, 0],
		['']
	},
	Test_find_all{
		"b",
		r"a*",
		[0, 0, 1, 1],
		['', '']
	}
]


struct Test_split {
	src string
	q   string
	res []string // ['abc','def',...]
}

const split_test_suite = [
		Test_split{'abcd 1234 efgh 1234 ghkl1234 ab34546df', r'\d+', ['abcd ', ' efgh ', ' ghkl',
			' ab', 'df']},
		Test_split{'abcd 1234 efgh 1234 ghkl1234 ab34546df', r'\a+', ['', ' 1234 ', ' 1234 ', '1234 ',
			'34546', '']},
		Test_split{'oggi pippo è andato a casa di pluto ed ha trovato pippo', r'p[iplut]+o', [
			'oggi ', ' è andato a casa di ', ' ed ha trovato ', '']},
		Test_split{'oggi pibao è andato a casa di pbababao ed ha trovato pibabababao', r'(pi?(ba)+o)', [
			'oggi ', ' è andato a casa di ', ' ed ha trovato ', '']},
		Test_split{'Today is a good day and tomorrow will be for sure.', r'[Tt]o\w+', [
			'', ' is a good day and ', ' will be for sure.']},
		Test_split{'pera\nurl = https://github.com/dario/pig.html\npippo', r'url *= *https?://[\w./]+', [
			'pera\n', '\npippo']},
		Test_split{'pera\nurl = https://github.com/dario/pig.html\npippo', r'url *= *https?://.*' +
			'\n', ['pera\n', 'pippo']},
		Test_split{'#.#......##.#..#..##........##....###...##...######.......#.....#..#......#...#........###.#..#.', r'#[.#]{4}##[.#]{4}##[.#]{4}###', [
			'#.#......##.#..#..##........#', '##.......#.....#..#......#...#........###.#..#.']},
		Test_split{'#.#......##.#..#..##........##....###...##...######.......#.....#..#......#...#........###.#..#.', r'.*#[.#]{4}##[.#]{4}##[.#]{4}###', [
			'', '##.......#.....#..#......#...#........###.#..#.']},
		Test_split{'1234 Aa dddd Aaf 12334 Aa opopo Aaf', r'Aa.+Aaf', ['1234 ', ' 12334 ', '']},
		Test_split{'@for something @endfor @for something else @endfor altro testo @for body @endfor uno due @for senza dire più @endfor pippo', r'@for.+@endfor', [
			'', ' ', ' altro testo ', ' uno due ', ' pippo']},
		Test_split{'+++pippo+++\n elvo +++ pippo2 +++ +++ oggi+++', r'\+{3}.*\+{3}', [
			'', '\n elvo ', ' ', '']},
		Test_split{'foobar', r'\d', ['foobar']},
		Test_split{'1234', r'\d+', ['', '']},
		Test_split{'a-', r'-', ['a', '']},
		Test_split{'-a', r'-', ['', 'a']},
	]
// vfmt on

fn test_regex() {
	// check capturing groups
	for c, to in cgroups_test_suite {
		// debug print
		$if debug {
			println('${c} [${to.src}] [q${to.q}] (${to.s}, ${to.e})')
		}

		mut re := regex.regex_opt(to.q) or {
			eprintln('err: ${err}')
			assert false
			continue
		}

		if to.cgn.len > 0 {
			re.group_csave_flag = true
			// re.group_csave = [-1].repeat(3*20+1)
		}

		start, end := re.match_string(to.src)

		if start != to.s || end != to.e {
			tmp_str := if start >= 0 && end > start { to.src[start..end] } else { '' }
			println('#${c} [${to.src}] q[${to.q}] res[${tmp_str}] base:[${to.s},${to.e}] ${start}, ${end}')
			eprintln('ERROR!')
			assert false
			continue
		}

		// check cgroups
		if to.cgn.len > 0 {
			if re.group_csave.len == 0 || re.group_csave[0] != to.cg[0] {
				eprintln('Capturing group len error! found: ${re.group_csave[0]} true ground: ${to.cg[0]}')
				assert false
				continue
			}

			// check captured groups
			mut ln := re.group_csave[0] * 3
			for ln > 0 {
				if re.group_csave[ln] != to.cg[ln] {
					eprintln('Capturing group failed on ${ln} item!')
					assert false
				}
				ln--
			}

			// check named captured groups
			for k, expected in to.cgn {
				if expected != (re.group_map[k] - 1) { // we have -1 because the map not found is 0, in groups we start from 0 and we store using +1
					eprintln('Named capturing group error! [${k}]')
					assert false
					continue
				}
			}
		} else {
			// check normal captured groups
			if re.groups.len != to.cg.len {
				assert false
			}
			for ln := 0; ln < re.groups.len; ln++ {
				if re.groups[ln] != to.cg[ln] {
					eprintln("Capture group doesn't match:")
					eprintln('true ground: ${to.cg}')
					eprintln('elaborated : ${re.groups}')
					assert false
				}
			}
		}
	}

	// check find_all
	for c, to in find_all_test_suite {
		// debug print
		$if debug {
			println('#${c} [${to.src}] q[${to.q}] (${to.res}, ${to.res_str})')
		}

		mut re := regex.regex_opt(to.q) or {
			eprintln('err: ${err}')
			assert false
			continue
		}

		re.reset()
		res := re.find_all(to.src)
		if res != to.res {
			eprintln('err: find_all !!')
			println('#${c} exp: ${to.res} calculated: ${res}')
			assert false
		}

		res_str := re.find_all_str(to.src)
		if res_str != to.res_str {
			eprintln('err: find_all_str !!')
			println('#${c} exp: ${to.res_str} calculated: ${res_str}')
			assert false
		}
	}

	// check split
	for c, to in split_test_suite {
		// debug print
		$if debug {
			println('#${c} [${to.src}] q[${to.q}] (${to.res})')
		}

		mut re := regex.regex_opt(to.q) or {
			eprintln('err: ${err}')
			assert false
			continue
		}

		re.reset()
		res := re.split(to.src)
		if res != to.res {
			eprintln('err: split !!')
			println('#${c} exp: ${to.res} calculated: ${res}')
			assert false
		}
	}

	// check replace
	for c, to in match_test_suite_replace {
		// debug print
		$if debug {
			println('#${c} [${to.src}] q[${to.q}] ${to.r}')
		}

		mut re := regex.regex_opt(to.q) or {
			eprintln('err: ${err}')
			assert false
			continue
		}

		res := re.replace(to.src, to.rep)
		if res != to.r {
			eprintln('#${c} [${to.src}] q[${to.q}] expected: ${to.r} calculated: ${res}')
			assert false
			continue
		}
	}

	// check replace simple
	for c, to in match_test_suite_replace_simple {
		// debug print
		$if debug {
			println('#${c} [${to.src}] q[${to.q}] ${to.r}')
		}

		mut re := regex.regex_opt(to.q) or {
			eprintln('err: ${err}')
			assert false
			continue
		}

		res := re.replace_simple(to.src, to.rep)
		if res != to.r {
			eprintln('#${c} [${to.src}] q[${to.q}] expected: ${to.r} calculated: ${res}')
			assert false
			continue
		}
	}

	// check match and find
	for c, to in match_test_suite {
		// debug print
		$if debug {
			println('#${c} [${to.src}] q[${to.q}] ${to.s} ${to.e}')
		}

		// test the find
		if to.s > 0 {
			mut re := regex.regex_opt(to.q) or {
				eprintln('err: ${err}')
				assert false
				continue
			}
			// q_str := re.get_query()
			// eprintln("Query: ${q_str}")
			start, end := re.find(to.src)

			if start != to.s || end != to.e {
				err_str := re.get_parse_error_string(start)
				eprintln('ERROR : ${err_str} start: ${start} end: ${end}')
				assert false
			} else {
				// tmp_str := text[start..end]
				// println("found in [${start}, ${end}] => [${tmp_str}]")
				assert true
			}
			continue
		}

		// test the match
		mut re := regex.new()
		// re.debug = true

		re.compile_opt(to.q) or {
			eprintln('err: ${err}')
			assert false
			continue
		}
		// println("#${c} [${to.src}] q[${to.q}]")
		start, end := re.match_string(to.src)

		if start != to.s || end != to.e {
			tmp_str := if start >= 0 && end > start { to.src[start..end] } else { '' }
			eprintln('#${c} [${to.src}] q[${to.q}] res[${tmp_str}] ${start}, ${end}')
			eprintln('ERROR!')
			assert false
			continue
		}

		// test the match predicate
		if to.s >= 0 {
			assert re.matches_string(to.src)
		} else {
			assert !re.matches_string(to.src)
		}

		// rerun to test consistency
		tmp_str1 := to.src.clone()
		start1, end1 := re.match_string(tmp_str1)
		if start1 != start || end1 != end {
			eprintln('two run ERROR!!')
			assert false
			continue
		}
	}

	$if debug {
		println('DONE!')
	}
}

fn test_zero_length_find_matches() {
	mut re := regex.regex_opt(r'a*') or { panic(err) }
	start_1, end_1 := re.match_string('')
	assert start_1 == 0
	assert end_1 == 0
	start_2, end_2 := re.match_string('b')
	assert start_2 == 0
	assert end_2 == 0
	start_3, end_3 := re.find('')
	assert start_3 == 0
	assert end_3 == 0
	start_4, end_4 := re.find('b')
	assert start_4 == 0
	assert end_4 == 0
	start_5, end_5 := re.find_from('b', 1)
	assert start_5 == 1
	assert end_5 == 1
	assert re.find_all('') == [0, 0]
	assert re.find_all('b') == [0, 0, 1, 1]
	assert re.find_all_str('') == ['']
	assert re.find_all_str('b') == ['', '']
}

fn test_case_insensitive_flag() {
	mut re := regex.regex_opt(r'hello') or { panic(err) }
	re.flag |= regex.f_ci
	start1, end1 := re.match_string('HeLLo')
	assert start1 == 0
	assert end1 == 5

	mut class_re := regex.regex_opt(r'^[A-Z]+$') or { panic(err) }
	class_re.flag |= regex.f_ci
	start2, end2 := class_re.match_string('abcXYZ')
	assert start2 == 0
	assert end2 == 6

	mut neg_class_re := regex.regex_opt(r'^[^a]+$') or { panic(err) }
	neg_class_re.flag |= regex.f_ci
	start3, _ := neg_class_re.match_string('A')
	assert start3 == -1

	mut validator_re := regex.regex_opt(r'^\a+$') or { panic(err) }
	validator_re.flag |= regex.f_ci
	start4, end4 := validator_re.match_string('AbC')
	assert start4 == 0
	assert end4 == 3
}

// test regex_base function
fn test_regex_func() {
	query := r'\d\dabcd'
	test_str := '78abcd'
	mut re, re_err, err_pos := regex.regex_base(query)
	if re_err == regex.compile_ok {
		start, end := re.match_string(test_str)
		assert start == 0 && end == 6
	} else {
		eprintln('Error in query string in pos ${err_pos}')
		eprintln('Error: ${re.get_parse_error_string(re_err)}')
		assert false
	}
}

fn my_repl_1(re regex.RE, in_txt string, start int, end int) string {
	s0 := re.get_group_by_id(in_txt, 0)
	println('[${start}, ${end}] => ${s0}')
	return 'a' + s0.to_upper()
}

fn test_regex_func_replace1() {
	txt := 'abbabbbabbbbaabba'
	query := r'a(b+)'
	mut re := regex.regex_opt(query) or { panic(err) }
	result := re.replace_by_fn(txt, my_repl_1)

	assert result == 'aBBaBBBaBBBBaaBBa'
}

fn my_repl(re regex.RE, in_txt string, start int, end int) string {
	s0 := re.get_group_by_id(in_txt, 0)[0..1] + 'X'
	s1 := re.get_group_by_id(in_txt, 1)[0..1] + 'X'
	s2 := re.get_group_by_id(in_txt, 2)[0..1] + 'X'
	return '${s0}${s1}${s2}'
}

// test regex replace function
fn test_regex_func_replace() {
	filler := "E il primo dei tre regni dell'Oltretomba cristiano visitato da Dante nel corso del viaggio, con la guida di Virgilio."
	txt := r'"content": "They dont necessarily flag "you will be buying these shares on margin!"", "channel_id"'
	query := r'"(content":\s+")(.*)(, "channel_id")'
	mut re := regex.regex_opt(query) or { panic(err) }

	mut txt1 := ''
	mut txt2 := ''

	for _ in 0 .. 3 {
		rnd := int(10 + rand.u32() % 20)
		txt1 += txt + filler[0..rnd] + '\n'
		txt2 += 'cXTX,X' + filler[0..rnd] + '\n'
	}

	result := re.replace_by_fn(txt1, my_repl)
	$if debug {
		eprintln(result)
		eprintln(txt2)
	}
	assert result == txt2
}

fn rest_regex_replace_n() {
	s := 'dario 1234 pepep 23454 pera'
	query := r'\d+'

	mut re := regex.regex_opt(query) or { panic(err) }

	assert re.replace_n(s, '[repl]', 0) == 'dario 1234 pepep 23454 pera'
	assert re.replace_n(s, '[repl]', -1) == 'dario 1234 pepep [repl] pera'
	assert re.replace_n(s, '[repl]', 1) == 'dario [repl] pepep 23454 pera'
	assert re.replace_n(s, '[repl]', 2) == 'dario [repl] pepep [repl] pera'
	assert re.replace_n(s, '[repl]', -2) == 'dario [repl] pepep [repl] pera'
	assert re.replace_n(s, '[repl]', 3) == 'dario [repl] pepep [repl] pera'
	assert re.replace_n(s, '[repl]', -3) == 'dario [repl] pepep [repl] pera'

	// mut res := re.replace_n(s, "[repl]", -1)
	// println("source: ${s}")
	// println("res   : ${res}")
}

// test quantifier wrong sequences
const test_quantifier_sequences_list = [
	r'+{3}.*+{3}',
	r'+{3}.*?{3}',
	r'+{3}.**{3}',
	r'+{3}.*\+{3}*',
	r'+{3}.*\+{3}+',
	r'+{3}.*\+{3}??',
	r'+{3}.*\+{3}{4}',
]

fn test_utf8_after_long_quantifier() {
	for pattern in [r'a{2}é', r'a{2,3}é', r'a{2,}é'] {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		assert re.matches_string('aaé')
		assert !re.matches_string('aae')
	}
}

fn test_quantifier_sequences() {
	for pattern in test_quantifier_sequences_list {
		_, re_err, _ := regex.regex_base(pattern)
		if re_err != regex.err_syntax_error {
			eprintln('pattern: ${pattern} => ${re_err}')
		}
		assert re_err == regex.err_syntax_error
	}
}

// test group index in find
struct Test_find_groups {
	src string
	q   string
	s   int   // start index
	e   int   // end index
	res []int // groups indexes
}

// vfmt off
const find_groups_test_suite = [
	Test_find_groups{
		"aabbbccccdd",
		r"(b+)(c+)",
		2,
		9,
		[2, 5, 5, 9],
	},
	Test_find_groups{
		"aabbbccccdd",
		r"(a+).*(c+)",
		0,
		9,
		[0, 2, 5, 9],
	},
	Test_find_groups{
		"aabbbccccdd",
		r"((b+).*)(d+)",
		2,
		11,
		[2, 9, 2, 5, 9, 11],
	},
]
// vfmt on

fn test_groups_in_find() {
	for test_obj in find_groups_test_suite {
		src_text := test_obj.src
		query := test_obj.q
		mut re := regex.regex_opt(query) or { panic(err) }
		start, end := re.find(src_text)
		// Debug print do not remove!!
		/*
		println("---------")
		println("src_text:[${src_text}]")
		println("query   :[${query}]")
		println("[${start}, ${end}]")
		println(re.groups)
		mut gi := 0
		for gi < re.groups.len {
			if re.groups[gi] >= 0 {
				println('${gi / 2} :[${src_text[re.groups[gi]..re.groups[gi + 1]]}]')
			}
			gi += 2
		}
		*/
		// check
		assert start == test_obj.s
		assert end == test_obj.e
		assert re.groups == test_obj.res
	}
}

const err_query_list = [
	r'([a]|[b])*',
]

fn test_errors() {
	mut count := 0
	for query in err_query_list {
		_, err, _ := regex.regex_base(query)
		if err != regex.compile_ok {
			count++
		}
	}
	assert count == err_query_list.len
}

fn test_long_query() {
	test_len := 32768
	base_string := rand.string(test_len)
	mut buf := []u8{len: test_len * 3}

	// Adjacent groups: (a)(b)(c).
	for i, c in base_string {
		buf[3 * i] = `(`
		buf[3 * i + 1] = c
		buf[3 * i + 2] = `)`
	}
	mut re := regex.regex_opt(buf.bytestr()) or { panic(err) }
	mut start, mut end := re.match_string(base_string)
	assert start >= 0 && end == base_string.len

	// Nested groups: (a(b(c))).
	for i, c in base_string {
		buf[2 * i] = `(`
		buf[2 * i + 1] = c
	}
	for i in 2 * test_len .. buf.len {
		buf[i] = `)`
	}
	re = regex.regex_opt(buf.bytestr()) or { panic(err) }
	start, end = re.match_string(base_string)
	assert start >= 0 && end == base_string.len
}

struct Test_negation_group {
	src string
	res bool
}

const negation_groups = [
	Test_negation_group{'automobile', false},
	Test_negation_group{'botomobile', true},
	Test_negation_group{'auto_caravan', false},
	Test_negation_group{'moto_mobile', true},
	Test_negation_group{'pippole', true},
	Test_negation_group{'boring test', false},
]

fn test_negation_groups() {
	mut query := r'(?!auto)\w+le'
	mut re := regex.regex_opt(query) or { panic(err) }
	for test in negation_groups {
		start, _ := re.match_string(test.src)
		assert (start >= 0) == test.res
	}
}

// One row of the character-class tables: a fully anchored pattern, the text it
// runs against, and whether it should match.
struct ClassCase {
	pattern string
	text    string
	matches bool
}

const metachar_cases = [
	ClassCase{r'^\d+$', '123', true},
	ClassCase{r'^\d+$', '12a', false},
	ClassCase{r'^\d+$', '', false},
	ClassCase{r'^\D+$', 'abc', true},
	ClassCase{r'^\D+$', 'a1', false},
	ClassCase{r'^\w+$', 'a_1', true},
	ClassCase{r'^\w+$', 'a-1', false},
	ClassCase{r'^\W+$', '!@#', true},
	ClassCase{r'^\W+$', 'a!', false},
	ClassCase{r'^\s+$', ' \t\n', true},
	ClassCase{r'^\s+$', ' a', false},
	ClassCase{r'^\S+$', 'abc', true},
	ClassCase{r'^\S+$', 'a b', false},
	ClassCase{r'^\a+$', 'abc', true},
	ClassCase{r'^\a+$', 'aBc', false},
	ClassCase{r'^\A+$', 'ABC', true},
	ClassCase{r'^\A+$', 'aBC', false},
]

const class_body_cases = [
	ClassCase{r'^[abc]+$', 'abcabc', true},
	ClassCase{r'^[abc]+$', 'abd', false},
	ClassCase{r'^[a-z]+$', 'abc', true},
	ClassCase{r'^[a-z]+$', 'aB', false},
	ClassCase{r'^[a-zA-Z0-9]+$', 'aZ9', true},
	ClassCase{r'^[a-zA-Z0-9]+$', 'aZ9_', false},
	ClassCase{r'^[^0-9]+$', 'abc', true},
	ClassCase{r'^[^0-9]+$', 'a1', false},
	ClassCase{r'[^^a]', '^', false},
	ClassCase{r'[^^a]', 'a', false},
	ClassCase{r'[^^a]', 'b', true},
	ClassCase{r'[^^]', '^', false},
	ClassCase{r'[^^]', 'a', true},
	ClassCase{r'^[a-z-]+$', 'a-b', true},
	ClassCase{r'^[-a-z]+$', '-a', true},
	ClassCase{r'^[\d]+$', '123', true},
	ClassCase{r'^[\w]+$', 'a_1', true},
	ClassCase{r'^[\s]+$', ' ', true},
	ClassCase{r'^[\S]+$', 'a', true},
	ClassCase{r'^[^\d]+$', 'abc', true},
	ClassCase{r'^[^\d]+$', '1', false},
	ClassCase{r'^[^\s]+$', 'a', true},
	ClassCase{r'^[\w-]+$', 'a-b', true},
	ClassCase{r'^[a-z\-]+$', 'a-', true},
	ClassCase{r'^[a-z\-]+$', 'a_b', false},
]

const escaped_cases = [
	ClassCase{r'^\.+$', '..', true},
	ClassCase{r'^\.+$', 'ab', false},
	ClassCase{r'^\*+$', '**', true},
	ClassCase{r'^\++$', '++', true},
	ClassCase{r'^\?+$', '??', true},
	ClassCase{r'^\(+$', '((', true},
	ClassCase{r'^\)+$', '))', true},
	ClassCase{r'^\[+$', '[[', true},
	ClassCase{r'^\]+$', ']]', true},
	ClassCase{r'^\{+$', '{{', true},
	ClassCase{r'^\}+$', '}}', true},
	ClassCase{r'^\|+$', '||', true},
	ClassCase{r'^\^+$', '^^', true},
	ClassCase{r'^\!+$', '!!', true},
	ClassCase{r'^\:+$', '::', true},
	ClassCase{r'^\-+$', '--', true},
	ClassCase{r'^\\+$', '\\\\', true},
]

const unescaped_cases = [
	ClassCase{r'^.+$', '..', true},
	ClassCase{r'^a*b$', 'b', true},
]

fn check_class_cases(cases []ClassCase) {
	mut re := regex.RE{}
	for c in cases {
		if re.prog_len == 0 || re.query != c.pattern {
			re = regex.regex_opt(c.pattern) or { panic(err) }
		}
		assert re.matches_string(c.text) == c.matches, 'pattern "${c.pattern}" on "${c.text}": want ${c.matches}'
	}
}

fn test_metachars_match_their_character_sets() {
	check_class_cases(metachar_cases)
}

fn test_char_class_bodies_match_their_listed_characters() {
	check_class_cases(class_body_cases)
}

fn test_backslash_escapes_a_meta_character() {
	check_class_cases(escaped_cases)
}

fn test_unescaped_meta_characters_keep_their_special_meaning() {
	check_class_cases(unescaped_cases)
}

// A negated class steps over the newline, because the module has no "dotall"
// split: both `.` and `[^x]` match `\n`.
//
// NOTE: `\n`, `\t`, `\r`, `\v` and `\f` are not escapes in this engine. Outside
// a class they are `err_syntax_error`; inside one the backslash is dropped and
// only the letter remains, so `[^\n]` means "not the letter n" and happily
// matches the newline itself.
fn test_negated_char_class_matches_a_newline() {
	mut any := regex.regex_opt(r'[^a]') or { panic(err) }
	start, end := any.match_string('\n')
	assert start == 0 && end == 1

	mut run := regex.regex_opt(r'[^a]+') or { panic(err) }
	run_start, run_end := run.match_string('b\nb')
	assert run_start == 0 && run_end == 3

	mut not_letter_n := regex.regex_opt(r'[^\n]+') or { panic(err) }
	nn_start, nn_end := not_letter_n.match_string('ab\ncd')
	assert nn_start == 0 && nn_end == 5
}

const unsupported_escape_patterns = [r'\n', r'\t', r'\r', r'\v', r'\f', r'\0']!

fn test_newline_and_tab_escapes_are_not_supported() {
	for pattern in unsupported_escape_patterns {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_syntax_error, 'pattern "${pattern}" gave ${re_err}'
	}
	// the class form keeps only the letter
	mut letter := regex.regex_opt(r'[\n]') or { panic(err) }
	assert letter.matches_string('n')
	assert !letter.matches_string('\n')
}

// `\s` is the fixed western set from the module constants, so a non-breaking
// space is not a space here.
fn test_space_metachar_is_the_ascii_space_set() {
	spaces := [' ', '\t', '\n', '\r', '\v', '\f']
	mut re := regex.regex_opt(r'^\s+$') or { panic(err) }
	for ch in spaces {
		assert re.matches_string(ch), 'expected "${ch.bytes()}" to be a space'
	}
	assert !re.matches_string('\u00a0')
	assert !re.matches_string('x')
}

fn test_char_class_ranges_cross_ascii_boundaries() {
	mut digits := regex.regex_opt(r'^[0-9]+$') or { panic(err) }
	assert digits.matches_string('0123456789')
	assert !digits.matches_string('0123456789a')

	mut alnum := regex.regex_opt(r'^[0-9a-fA-F]+$') or { panic(err) }
	assert alnum.matches_string('deadBEEF09')
	assert !alnum.matches_string('deadBEEF09g')

	mut punct := regex.regex_opt(r'^[!-/]+$') or { panic(err) }
	assert punct.matches_string('!"#$%&\'()*+,-./')
	assert !punct.matches_string('!"/a')
}

// NOTE: `\x`.. and `\X`.. escapes are only parsed as bytes outside a class.
// Inside a class, `\x` is a literal `x`. In `[\x41-\x43]` the range runs from `1` to `x`.
fn test_hex_escapes_are_not_parsed_inside_a_char_class() {
	mut hex := regex.regex_opt(r'^[\x41]+$') or { panic(err) }
	assert !hex.matches_string('A')
	assert hex.matches_string('x41')

	mut hex_range := regex.regex_opt(r'^[\x41-\x43]+$') or { panic(err) }
	assert hex_range.matches_string('ABCD')
	assert hex_range.matches_string('abc')
}

const unterminated_class_patterns = [r'[]', r'[]]', r'[^]', r'[a', r'[abc', r'[\d']!

fn test_unterminated_char_class_is_a_syntax_error() {
	for pattern in unterminated_class_patterns {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_syntax_error, 'pattern "${pattern}" gave ${re_err}'
	}
}

const reversed_range_patterns = [r'[z-a]', r'[9-0]', r'[Z-A]', r'[^z-a]', r'[Z-\B]', r'[β-α]']!

fn test_reversed_char_class_range_is_a_syntax_error() {
	for valid in [r'[a-a]', r'[a-\z]'] {
		regex.regex_opt(valid) or { panic(err) }
	}
	for pattern in reversed_range_patterns {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_syntax_error, 'pattern "${pattern}" gave ${re_err}'
		if _ := regex.regex_opt(pattern) {
			assert false, 'pattern "${pattern}" should be rejected'
		}
	}
}

const literal_hyphen_patterns = ['^[a-z-]+$', '^[a-z0-9-]+$', '^[a-z0-9_-]+$', '^[-a-z]+$', r'^[a-z\-]+$']!
const literal_hyphen_matches = ['-', 'a-c', 'abc', '---']!
const literal_hyphen_misses = ['', 'A', 'a+c']!

fn test_char_class_literal_hyphens() {
	for pattern in literal_hyphen_patterns {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		for text in literal_hyphen_matches {
			assert re.matches_string(text), '${pattern}: ${text}'
		}
		for text in literal_hyphen_misses {
			assert !re.matches_string(text), '${pattern}: ${text}'
		}
	}
	mut re := regex.regex_opt('^[-]+$') or { panic(err) }
	assert re.matches_string('-')
	assert re.matches_string('---')
	assert !re.matches_string('a')
	mut negated := regex.regex_opt('^[^a-z-]+$') or { panic(err) }
	assert negated.matches_string('123_')
	assert !negated.matches_string('-')
	assert !negated.matches_string('abc')
}

fn test_char_class_minus_after_shorthand() ! {
	re := regex.regex_opt(r'^[\d-z]+$')!
	assert re.matches_string('5-z')
	assert !re.matches_string('m')
	negated := regex.regex_opt(r'^[^\d-a]$')!
	assert negated.matches_string('m')
	assert !negated.matches_string('5')
	assert !negated.matches_string('-')
	assert !negated.matches_string('a')
}

fn test_char_class_minus_after_range() {
	patterns := ['^[a-z-0-9]+$', '^[0-9-a-z]+$', '^[a-b-c-d]+$', '^[a-z-A-Z]+$']
	matching := [
		['abc', '123', 'abc123', 'abc-123', '-'],
		['123', 'abc', '123-abc'],
		['abcd', 'abcd-', 'a-b-c-d'],
		['abc', 'xyz', 'abc-xyz'],
	]
	not_matching := [
		['', 'A', '_', '!'],
		['', 'A', '_'],
		['', 'e', 'A'],
		['', '123', '_'],
	]
	for i, pattern in patterns {
		re := regex.regex_opt(pattern) or { panic(err) }
		for text in matching[i] {
			assert re.matches_string(text), '${pattern}: ${text}'
		}
		for text in not_matching[i] {
			assert !re.matches_string(text), '${pattern}: ${text}'
		}
	}
}

const mixed_case_range_matches = ['AZ', 'az', 'a-Z', '-']!
const negated_range_matches = ['A', '_', '!']!
const negated_range_misses = ['a', 'z', '-', '0', '9', 'A-a']!

fn test_char_class_minus_after_range_with_uppercase_and_negation() {
	positive := regex.regex_opt('^[a-z-A-Z]+$') or { panic(err) }
	for text in mixed_case_range_matches {
		assert positive.matches_string(text)
	}
	negative := regex.regex_opt('^[^a-z-0-9]+$') or { panic(err) }
	for text in negated_range_matches {
		assert negative.matches_string(text)
	}
	for text in negated_range_misses {
		assert !negative.matches_string(text)
	}
}

fn test_char_class_minus_after_range_preserves_escapes_and_class_boundaries() {
	escaped := regex.regex_opt(r'^[a-z\-0-9]+$') or { panic(err) }
	assert escaped.matches_string('abc-123')
	assert !escaped.matches_string('A')
	separate := regex.regex_opt('^[a-z][-0-9]+$') or { panic(err) }
	assert separate.matches_string('a-7')
	assert separate.matches_string('z09')
	assert !separate.matches_string('aA')
	assert !separate.matches_string('a')
}

const unicode_range_matches = ['αβγ', 'α-12', '-']!
const unicode_range_misses = ['δ', 'A', '_']!

fn test_char_class_minus_after_unicode_range() {
	re := regex.regex_opt('^[α-γ-0-9]+$') or { panic(err) }
	for text in unicode_range_matches {
		assert re.matches_string(text)
	}
	for text in unicode_range_misses {
		assert !re.matches_string(text)
	}
}

fn test_or_with_multiple_character_group_tokens() {
	mut re := regex.regex_opt('^((cat)|(dog))$') or { panic(err) }
	assert re.matches_string('cat')
	assert re.matches_string('dog')
	assert !re.matches_string('catdog')
	assert !re.matches_string('cow')
}

// One row of the flag tables: the pattern, the text, and the (start, end)
// pair, all run with the named flag set.
struct FlagCase {
	pattern string
	text    string
	start   int
	end     int
}

// One row of the case folding table: the same fields plus the start index the
// pattern reports *without* the flag, so the flag is proven to be what changed
// the answer.
struct CaseFoldCase {
	pattern     string
	text        string
	start       int
	end         int
	plain_start int
}

// `f_nl` stops the match at the first newline, which the default (stop at end
// of string) does not.
const new_line_flag_cases = [
	FlagCase{r'a.c', 'a\nc', -1, 1},
	FlagCase{r'\w+', 'ab\ncd', 0, 2},
	FlagCase{r'\w+', '\nab', -1, 0},
	FlagCase{r'abc', 'abc', 0, 3},
]

// `f_bin` ignores the utf-8 decoding, so a multibyte character is no longer a
// single token.
const binary_flag_cases = [
	FlagCase{'é', 'é', 0, 2},
	FlagCase{'aé', 'aé', 0, 3},
]

// `f_efm` returns as soon as the first token of the query matches.
const first_match_flag_cases = [
	FlagCase{r'abc', 'abc', 1, 2},
	FlagCase{r'\d+', '123', 1, 2},
]

// `f_ci` folds ASCII case on simple chars, on char classes and on the
// backslash validators alike.
const case_insensitive_cases = [
	CaseFoldCase{
		pattern:     r'hello'
		text:        'HeLLo'
		start:       0
		end:         5
		plain_start: -1
	},
	CaseFoldCase{
		pattern:     r'^[A-Z]+$'
		text:        'abcXYZ'
		start:       0
		end:         6
		plain_start: -1
	},
	CaseFoldCase{
		pattern:     r'^\a+$'
		text:        'AbC'
		start:       0
		end:         3
		plain_start: -1
	},
	CaseFoldCase{
		pattern:     r'^[a-f]+$'
		text:        'ABCdef'
		start:       0
		end:         6
		plain_start: -1
	},
	CaseFoldCase{
		pattern:     r'^[^a]+$'
		text:        'B'
		start:       0
		end:         1
		plain_start: 0
	},
]

fn test_dot_matches_a_newline_because_there_is_no_dotall_flag() {
	mut re := regex.regex_opt(r'a.c') or { panic(err) }
	start, end := re.match_string('a\nc')
	assert start == 0 && end == 3

	// the same, through a group and a star
	mut star := regex.regex_opt(r'^a(.*)b$') or { panic(err) }
	star_start, star_end := star.match_string('a\nb')
	assert star_start == 0 && star_end == 3
}

const consecutive_dot_patterns = [r'..', r'a..b', r'...', r'.{2}.', r'.*.', r'.?.']!

fn test_consecutive_dots_are_a_syntax_error() {
	for pattern in consecutive_dot_patterns {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_consecutive_dots, 'pattern "${pattern}" gave ${re_err}'
	}
}

fn test_new_line_flag_stops_the_match_at_a_newline() {
	for c in new_line_flag_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		re.flag |= regex.f_nl
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}" with f_nl'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}

	// the same cases without the flag run on to the end of the string
	mut plain := regex.regex_opt(r'a.c') or { panic(err) }
	plain_start, plain_end := plain.match_string('a\nc')
	assert plain_start == 0 && plain_end == 3
}

fn test_binary_flag_treats_a_multibyte_char_as_bytes() {
	for c in binary_flag_cases {
		mut utf8 := regex.regex_opt(c.pattern) or { panic(err) }
		utf8_start, utf8_end := utf8.match_string(c.text)
		assert utf8_start == c.start, 'utf8 pattern "${c.pattern}" on "${c.text}"'
		assert utf8_end == c.end, 'utf8 pattern "${c.pattern}" on "${c.text}"'
	}
	mut bin := regex.regex_opt('é') or { panic(err) }
	bin.flag |= regex.f_bin
	bin_start, bin_end := bin.match_string('é')
	assert bin_start == regex.no_match_found, 'got start ${bin_start}'
	assert bin_end == 0
}

fn test_first_match_flag_exits_on_the_first_token() {
	for c in first_match_flag_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		re.flag |= regex.f_efm
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}" with f_efm'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_case_insensitive_flag_folds_ascii_case() {
	for c in case_insensitive_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		re.flag |= regex.f_ci
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}" with f_ci'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'

		mut plain := regex.regex_opt(c.pattern) or { panic(err) }
		plain_start, _ := plain.match_string(c.text)
		assert plain_start == c.plain_start, '${msg}: without the flag the start was ${plain_start}, want ${c.plain_start}'
	}
}

// A case folded pattern must accept the lower and the upper spelling of the
// same word, which is what matching the lowercased pattern by hand gives.
fn test_case_insensitive_matching_equals_the_lowercased_pattern() {
	words := ['Hello', 'WORLD', 'MiXeD', 'abc', 'ABC', 'xYz', 'AaBbCc']
	for word in words {
		mut folded := regex.regex_opt(word) or { panic(err) }
		folded.flag |= regex.f_ci
		lower := word.to_lower()
		upper := word.to_upper()
		mut lowered := regex.regex_opt(lower) or { panic(err) }
		mut uppered := regex.regex_opt(upper) or { panic(err) }
		assert folded.matches_string(lower) == lowered.matches_string(lower), 'word "${word}": folded and lowercased disagree on the lower spelling'
		assert folded.matches_string(upper) == uppered.matches_string(upper), 'word "${word}": folded and uppercased disagree on the upper spelling'
	}
}

// The backslash validators are ASCII only, so a non ASCII letter is not a
// word char here even though the dot matches it as one token.
fn test_word_chars_are_ascii_only() {
	mut re := regex.regex_opt(r'\w+') or { panic(err) }
	start, end := re.match_string('héllo wörld')
	assert start == 0 && end == 1

	mut cls := regex.regex_opt(r'[a-z]+') or { panic(err) }
	cls_start, cls_end := cls.match_string('café')
	assert cls_start == 0 && cls_end == 3

	mut dot := regex.regex_opt(r'.+') or { panic(err) }
	dot_start, dot_end := dot.match_string('aé')
	assert dot_start == 0 && dot_end == 3
}

// A multibyte character is a single token: the pattern advances by its full
// byte length, and a `find` reports byte offsets.
fn test_a_multibyte_char_is_one_token() {
	mut re := regex.regex_opt('é') or { panic(err) }
	start, end := re.find('xéy')
	assert start == 1 && end == 3

	mut cls := regex.regex_opt('[é]') or { panic(err) }
	cls_start, cls_end := cls.find('xéy')
	assert cls_start == 1 && cls_end == 3

	mut range := regex.regex_opt('[à-ÿ]+') or { panic(err) }
	r_start, r_end := range.match_string('àáâ abc')
	assert r_start == 0 && r_end == 6
}

// `get_query` rebuilds the query from the compiled program. It is idempotent:
// compiling its output gives the same program back.
fn test_get_query_round_trips() {
	patterns := [r'abc', r'a+b*c?', r'a{2,4}?', r'[a-z]+', r'^a$', r'(a)(?:b)(?!c)', r'\d\w\s',
		r'a|b|c', r'[^x]', r'.', r'\x41', r'(?P<n>ab)+', r'[a-z\-]+']
	for pattern in patterns {
		mut first := regex.regex_opt(pattern) or { panic(err) }
		query := first.get_query()
		mut second := regex.regex_opt(query) or {
			assert false, 'pattern "${pattern}": rebuilt query "${query}" does not compile'
			continue
		}
		assert second.get_query() == query, 'pattern "${pattern}": rebuilt query "${query}" is not stable'
	}
}

// `get_code` dumps the compiled program: one line per token, ending in a
// PROG_END instruction.
fn test_get_code_dumps_the_compiled_program() {
	mut re := regex.regex_opt(r'a+b') or { panic(err) }
	code := re.get_code()
	assert code.contains('v RegEx compiler v ${regex.v_regex_version} output:')
	assert code.contains('ist: 7fffffff [a]      query_ch {  1,MAX}')
	assert code.contains('ist: 7fffffff [b]      query_ch {  1,  1}')
	assert code.contains('ist: 88000000 PROG_END {  0,  0}')
	assert code.ends_with('========================================\n')
}

// With `debug` set, `get_query` prefixes each capturing group with its id and
// marks a non capturing one with `#-1`.
fn test_get_query_prints_group_ids_when_debugging() {
	mut re := regex.regex_opt(r'(a)(?:b)') or { panic(err) }
	assert re.get_query() == '(a)(?:b)'
	re.debug = 1
	assert re.get_query() == '#0(a)#-1(?:b)'
	re.debug = 0
	assert re.get_query() == '(a)(?:b)'
}

fn test_anchor_start() {
	mut re := regex.regex_opt(r'^\w+') or { panic(err) }
	start, end := re.find('id.')
	assert start == 0
	assert end == 2
}

fn test_anchor_end() {
	mut re := regex.regex_opt(r'\w+$') or { panic(err) }
	start, end := re.find('(id')
	assert start == 1
	assert end == 3
}

fn test_anchor_both() {
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	start, end := re.find('(id)')
	assert start == -1
	assert end == -1
}

fn test_anchor_both_find_multiline() {
	text := 'TITLE\n\nThis is a test.'
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	start, end := re.find(text)
	assert start == 0
	assert end == 5
}

fn test_anchor_both_find_all_multiline() {
	text := 'TITLE\n\nThis is a test.'
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	res := re.find_all(text)
	assert res == [0, 5]
}

fn test_anchor_both_find_all_str_multiline() {
	text := 'TITLE\n\nThis is a test.'
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	res := re.find_all_str(text)
	assert res == ['TITLE']
}

fn bounds_replacement(_ regex.RE, text string, start int, end int) string {
	assert start >= 0 && end <= text.len
	return '#'
}

const non_word_boundary_patterns = [r'\W', r'\D', r'\S', r'[^a-z]', r'.']!
const non_word_boundary_texts = ['', 'z', 'zz']!

fn test_non_word_classes_do_not_match_the_end_of_the_subject() {
	for pattern in non_word_boundary_patterns {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		start, end := re.match_string('')
		assert start == -1 && end == 0, pattern
		assert re.find_all('') == []int{}, pattern
		assert re.find_all_str('') == []string{}, pattern
	}
	mut re := regex.regex_opt(r'\W') or { panic(err) }
	for text in non_word_boundary_texts {
		start, end := re.find(text)
		assert start == -1 && end == -1
		from_start, from_end := re.find_from(text, text.len)
		assert from_start == -1 && from_end == -1
		assert re.find_all(text) == []int{}
		assert re.find_all_str(text) == []string{}
		assert re.split(text) == [text]
		assert re.replace(text, '#') == text
		assert re.replace_simple(text, '#') == text
		assert re.replace_n(text, '#', 1) == text
		assert re.replace_by_fn(text, bounds_replacement) == text
	}
}

const consuming_token_patterns = [r'.+', r'\W+', r'[^a-z]+']!

fn test_consuming_tokens_stop_at_the_subject_boundary() {
	for pattern in consuming_token_patterns {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		start, end := re.find('!!')
		assert start == 0 && end == 2, pattern
		assert re.find_all('!!') == [0, 2], pattern
		assert re.find_all_str('!!') == ['!!'], pattern
	}
	mut required := regex.regex_opt(r'a\W') or { panic(err) }
	start, _ := required.match_string('a')
	assert start == -1
	mut optional := regex.regex_opt(r'a\W?') or { panic(err) }
	opt_start, opt_end := optional.match_string('a')
	assert opt_start == 0 && opt_end == 1
	mut empty := regex.regex_opt(r'a*') or { panic(err) }
	assert empty.find_all('b') == [0, 0, 1, 1]
}

fn test_match_base_uses_the_explicit_length_without_a_terminator() {
	bytes := [u8(`a`), `!`]
	mut re := regex.regex_opt(r'a\W') or { panic(err) }
	start, _ := re.match_base(bytes.data, 1)
	assert start == -1
	full_start, full_end := re.match_base(bytes.data, bytes.len)
	assert full_start == 0 && full_end == 2
	mut any := regex.regex_opt(r'.') or { panic(err) }
	// A truncated multibyte sequence must not read the following bytes.
	utf8_bytes := [u8(0xe2), 0x82, 0xac]
	utf8_start, utf8_end := any.match_base(utf8_bytes.data, 1)
	assert utf8_start == 0 && utf8_end == 1
}

fn test_nul_bytes_inside_the_subject_are_still_matchable() {
	mut re := regex.regex_opt(r'\W') or { panic(err) }
	text := '\x00'
	start, end := re.match_string(text)
	assert start == 0 && end == 1
	assert re.find_all(text) == [0, 1]
	mut any := regex.regex_opt(r'.') or { panic(err) }
	empty_start, empty_end := any.match_base(unsafe { nil }, 0)
	assert empty_start == -1 && empty_end == 0
}

const required_final_token_patterns = [r'^a+.$', r'^a+a$', r'^[a]+.$', r'^\w+.$', r'^([^a-z]+.)$']!

fn test_boundary_keeps_the_final_real_character_for_a_required_token() {
	for pattern in required_final_token_patterns {
		text := if pattern == r'^([^a-z]+.)$' { '!!!' } else { 'aaa' }
		mut re := regex.regex_opt(pattern)!
		start, end := re.match_string(text)
		assert start == 0 && end == text.len, '${pattern}: ${start}, ${end}'
	}
	mut unicode_re := regex.regex_opt(r'^é+.$')!
	start, end := unicode_re.match_string('ééé')
	assert start == 0 && end == 'ééé'.len
}

fn test_exit_on_first_match_respects_the_exact_buffer_length() {
	bytes := [u8(`a`)]
	mut re := regex.regex_opt('a')!
	re.flag |= regex.f_efm
	start, end := re.match_base(bytes.data, bytes.len)
	assert start == 1 && end == 1
}

fn test_complex_matching001() {
	tmp_text := r"@[export:'something']
const (
some_const   = [1114111, 127, 2047, 65535, 1114111]!

)

@[export:'something_empty']
const (
empty_const   = ()
)
"
	query := r'\[export:\S+\]\sconst\s\(\s+\S+\s{3}=\s\('
	mut re := regex.regex_opt(query) or { panic(err) }
	mut a := re.find_all(tmp_text)
	assert a == [88, 140]
}

fn test_complex_matching002() {
	text := '<?xml version="1.0" encoding="utf-8"?>
<resources>
    <string name="v_app_name">V0</string>
    <!-- comment -->
    <string name="v_lib_name">v1</string>
    <string name="v_lib_name2">v2</string>
</resources>
'

	mut re := regex.regex_opt(r'.*<resources>.+<string name="v_lib_name">([^<]+)') or { panic(err) }

	start, _ := re.match_string(text)
	if start >= 0 && re.groups.len > 0 {
		// check that we have obtained our 'v1' value
		assert text#[re.groups[0]..re.groups[1]] == 'v1'
		return
	}
	assert false
}

fn test_complex_matching003() {
	text := 'abcdefgt1234abcd<tag name="mio_tag">value</tag>'

	mut re := regex.regex_opt(r'\w*<tag\s*name\s*="mio_tag">([^<]+)') or { panic(err) }

	start, end := re.match_string(text)
	if start >= 0 && re.groups.len > 0 {
		println('found ${text#[start..end]}')
		println('group: ${text#[re.groups[0]..re.groups[1]]}')
		return
	}
	assert false
}

// One row of the error table: the pattern, the error code `regex_base` must
// report, and the offset in the pattern it must point at.
struct ErrCase {
	pattern string
	code    int
	pos     int
}

const err_cases = [
	// consecutive dots are rejected, use a quantifier instead
	ErrCase{r'..', regex.err_consecutive_dots, 1},
	ErrCase{r'a..b', regex.err_consecutive_dots, 2},
	// OR between two char classes
	ErrCase{r'[a]|[b]', regex.err_invalid_or_with_cc, 3},
	ErrCase{r'([a]|[b])*', regex.err_invalid_or_with_cc, 4},
	// unbalanced groups, in both directions
	ErrCase{r'(a', regex.err_group_not_balanced, 2},
	ErrCase{r'a)', regex.err_group_not_balanced, 2},
	ErrCase{r'((a)', regex.err_group_not_balanced, 2},
	// quantifier on a negation group
	ErrCase{r'(?!a)+', regex.err_neg_group_quantifier, 5},
	ErrCase{r'(?!a)*', regex.err_neg_group_quantifier, 5},
	// unsupported question mark group syntax
	ErrCase{r'(?x)a', regex.err_group_qm_notation, 2},
	ErrCase{r'(?)a', regex.err_group_qm_notation, 2},
	ErrCase{r'(?<n>a)', regex.err_group_qm_notation, 2},
	// unsupported backslash escapes
	ErrCase{r'\b', regex.err_syntax_error, 2},
	ErrCase{r'\q', regex.err_syntax_error, 2},
	ErrCase{r'\n', regex.err_syntax_error, 2},
	ErrCase{r'\', regex.err_syntax_error, 1},
	// unterminated char class
	ErrCase{r'[a', regex.err_syntax_error, 0},
	ErrCase{r'[]', regex.err_syntax_error, 0},
	// malformed {} bounds
	ErrCase{r'a{', regex.err_syntax_error, 1},
	ErrCase{r'a{1', regex.err_syntax_error, 1},
	ErrCase{r'a{,', regex.err_syntax_error, 1},
	ErrCase{r'a{}', regex.err_syntax_error, 1},
	// OR at the very end of the program
	ErrCase{r'a|', regex.err_syntax_error, 1},
]

fn test_invalid_patterns_report_the_expected_error_code() {
	for c in err_cases {
		_, re_err, err_pos := regex.regex_base(c.pattern)
		assert re_err == c.code, 'pattern "${c.pattern}": got ${re_err}, want ${c.code}'
		assert err_pos == c.pos, 'pattern "${c.pattern}": error at ${err_pos}, want ${c.pos}'
	}
}

// `compile_opt` wraps the same code in an `IError`, and formats a caret under
// the offending column of the query.
fn test_compile_opt_returns_a_coded_error_with_a_caret() {
	regex.regex_opt(r'ab[cd') or {
		assert err.code() == regex.err_syntax_error
		assert err.msg() == '\nquery: ab[cd\nerr  : --^\nERROR: err_syntax_error\n'
		return
	}
	assert false, 'expected the pattern to fail'
}

fn test_get_parse_error_string_names_every_code() {
	codes := [regex.compile_ok, regex.no_match_found, regex.err_char_unknown, regex.err_undefined,
		regex.err_internal_error, regex.err_cc_alloc_overflow, regex.err_syntax_error,
		regex.err_groups_overflow, regex.err_groups_max_nested, regex.err_group_not_balanced,
		regex.err_group_qm_notation, regex.err_invalid_or_with_cc, regex.err_neg_group_quantifier,
		regex.err_consecutive_dots]
	names := ['compile_ok', 'no_match_found', 'err_char_unknown', 'err_undefined', 'err_internal_error',
		'err_cc_alloc_overflow', 'err_syntax_error', 'err_groups_overflow', 'err_groups_max_nested',
		'err_group_not_balanced', 'err_group_qm_notation', 'err_invalid_or_with_cc',
		'err_neg_group_quantifier', 'err_consecutive_dots']
	mut re := regex.new()
	for i, code in codes {
		assert re.get_parse_error_string(code) == names[i], 'code ${code}'
	}
	assert re.get_parse_error_string(-99) == 'err_unknown'
}

fn test_error_constants_have_documented_values() {
	assert regex.compile_ok == 0
	assert regex.no_match_found == -1
	assert regex.err_char_unknown == -2
	assert regex.err_undefined == -3
	assert regex.err_internal_error == -4
	assert regex.err_cc_alloc_overflow == -5
	assert regex.err_syntax_error == -6
	assert regex.err_groups_overflow == -7
	assert regex.err_groups_max_nested == -8
	assert regex.err_group_not_balanced == -9
	assert regex.err_group_qm_notation == -10
	assert regex.err_invalid_or_with_cc == -11
	assert regex.err_neg_group_quantifier == -12
	assert regex.err_consecutive_dots == -13
}

// `regex_base` and `regex_opt` share `impl_compile`, so they must agree on
// which patterns compile, and `regex_opt`'s error code must be the one
// `regex_base` reported.
fn test_regex_opt_and_regex_base_agree_on_every_pattern() {
	good := [r'abc', r'\d+', r'^a$', r'[a-z]+', r'(a)(b)', r'(?:a)', r'(?P<n>a)', r'a{2,3}?', r'(?!a)\w+',
		r'a|b', r'\.']
	bad := [r'..', r'[a]|[b]', r'(a', r'a)', r'(?!a)+', r'(?x)a', r'\b', r'[a', r'a{', r'a|']
	for pattern in good {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.compile_ok, 'pattern "${pattern}" gave ${re_err}'
		regex.regex_opt(pattern) or { assert false, 'pattern "${pattern}" was rejected' }
	}
	for pattern in bad {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err != regex.compile_ok, 'pattern "${pattern}" unexpectedly compiled'
		regex.regex_opt(pattern) or {
			assert err.code() == re_err, 'pattern "${pattern}": regex_opt gave ${err.code()}, regex_base gave ${re_err}'
			continue
		}
		assert false, 'pattern "${pattern}" unexpectedly compiled'
	}
}

fn test_new_then_compile_opt_behaves_like_regex_opt() {
	mut re := regex.new()
	re.compile_opt(r'\d+') or { panic(err) }
	assert re.matches_string('123')
	assert !re.matches_string('abc')
	re.compile_opt(r'a{') or {
		assert err.code() == regex.err_syntax_error
		return
	}
	assert false, 'expected the second pattern to fail'
}

fn test_module_constants() {
	assert regex.v_regex_version == '1.0 alpha'
	assert regex.max_code_len == 256
	assert regex.max_quantifier == 1073741824
	assert regex.spaces == [` `, `\t`, `\n`, `\r`, `\v`, `\f`]
	assert regex.new_line_list == [`\n`, `\r`]
}

// One row of the anchor tables: a pattern, the text it runs against, and the
// (start, end) pair the matcher must report.
struct ScanCase {
	pattern string
	text    string
	start   int
	end     int
}

// `match_string` is anchored at offset 0: the pattern has to match from the
// first byte, and `^`/`$` are the only way to widen that.
const anchored_match_cases = [
	ScanCase{r'^abc$', 'abc', 0, 3},
	ScanCase{r'^abc$', 'abcd', -1, 0},
	ScanCase{r'abc', 'abc', 0, 3},
	ScanCase{r'abc', 'xabc', -1, 0},
	ScanCase{r'^abc', 'abc', 0, 3},
	ScanCase{r'^abc', 'xabc', -1, 0},
	ScanCase{r'abc$', 'abc', 0, 3},
	ScanCase{r'abc$', 'abcx', -1, 0},
	// `$` is satisfied by the position right before a trailing newline
	ScanCase{r'^abc$', 'abc\n', 0, 3},
	ScanCase{r'^', 'abc', 0, 0},
	ScanCase{r'$', 'abc', -1, 0},
	// `^` and `$` are only anchors at the two ends of the pattern
	ScanCase{r'a$b', 'a$b', 0, 3},
	ScanCase{r'a^b', 'a$b', -1, 1},
	ScanCase{r'a', 'aaa', 0, 1},
	ScanCase{r'\w+$', 'ab\ncd', 0, 2},
]

// `find` scans forward from offset 0 until the pattern matches, so the same
// pattern that refuses `match_string` can succeed here.
const find_match_cases = [
	ScanCase{r'abc', 'xabcx', 1, 4},
	ScanCase{r'abc$', 'xabc', 1, 4},
	ScanCase{r'abc$', 'abcx', -1, -1},
	ScanCase{r'^abc', 'xabc', -1, -1},
	ScanCase{r'^abc$', 'abcd', -1, -1},
	ScanCase{r'a', 'aaa', 0, 1},
	ScanCase{r'\w+$', 'one two\n', 4, 7},
]

const find_all_cases = [
	ScanCase{r'\d+', 'abcd 1234 efgh', 0, 0},
	ScanCase{r'a*', 'aaa', 0, 0},
	ScanCase{r'a*', 'b', 0, 0},
	ScanCase{r'a*', '', 0, 0},
	ScanCase{r',', 'a,b,,c', 0, 0},
]

const find_all_expected = [
	[int(5), 9],
	[int(0), 3, 3, 3],
	[int(0), 0, 1, 1],
	[int(0), 0],
	[int(1), 2, 3, 4, 4, 5],
]

const find_all_str_expected = [
	['1234'],
	['aaa', ''],
	['', ''],
	[''],
	[',', ',', ','],
]

// One row of the `find_from` table: where to start scanning, and the
// (start, end) pair that must come back.
struct FromCase {
	from       int
	want_start int
	want_end   int
}

const find_from_cases = [
	FromCase{-1, -1, -1},
	FromCase{0, 0, 3},
	FromCase{2, 2, 3},
	FromCase{3, -1, -1},
	FromCase{9, -1, -1},
]

// Adjacent rows can share a pattern because each search resets the match state.
fn compile_scan_pattern(mut re regex.RE, pattern string) {
	if re.prog_len == 0 || re.query != pattern {
		re = regex.regex_opt(pattern) or { panic(err) }
	}
}

fn test_match_string_is_anchored_at_the_start_of_the_text() {
	mut re := regex.RE{}
	for c in anchored_match_cases {
		compile_scan_pattern(mut re, c.pattern)
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_find_scans_forward_from_offset_zero() {
	mut re := regex.RE{}
	for c in find_match_cases {
		compile_scan_pattern(mut re, c.pattern)
		start, end := re.find(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_matches_string_agrees_with_match_string() {
	mut re := regex.RE{}
	for c in anchored_match_cases {
		compile_scan_pattern(mut re, c.pattern)
		assert re.matches_string(c.text) == (c.start >= 0), 'pattern "${c.pattern}" on "${c.text}"'
	}
}

fn test_find_all_returns_start_end_pairs() {
	mut re := regex.RE{}
	for i, c in find_all_cases {
		compile_scan_pattern(mut re, c.pattern)
		assert re.find_all(c.text) == find_all_expected[i], 'pattern "${c.pattern}" on "${c.text}"'
	}
}

fn test_find_all_str_returns_the_matched_substrings() {
	mut re := regex.RE{}
	for i, c in find_all_cases {
		compile_scan_pattern(mut re, c.pattern)
		assert re.find_all_str(c.text) == find_all_str_expected[i], 'pattern "${c.pattern}" on "${c.text}"'
	}
}

// `find_all_str` must report exactly the text between each (start, end) pair
// that `find_all` reports, for every shape of pattern.
fn test_find_all_str_agrees_with_find_all_indexes() {
	patterns := [r'\d+', r'\a+', r'a*', r',', r'\s', r'(ab)+', r'x', r'[ab]']
	texts := ['', 'a', 'ab 12 cd', 'a,b,,c', 'abab', '   ', 'xyz']
	for pattern in patterns {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		for text in texts {
			indexes := re.find_all(text)
			strs := re.find_all_str(text)
			mut rebuilt := []string{cap: indexes.len / 2}
			for i := 0; i < indexes.len; i += 2 {
				rebuilt << text#[indexes[i]..indexes[i + 1]]
			}
			assert rebuilt == strs, 'pattern "${pattern}" on "${text}": find_all ${indexes} vs find_all_str ${strs}'
		}
	}
}

fn test_find_from_start_index() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	for c in find_from_cases {
		start, end := re.find_from('123', c.from)
		msg := '\\d+ on "123" from ${c.from}'
		assert start == c.want_start, '${msg}: start ${start}, want ${c.want_start}'
		assert end == c.want_end, '${msg}: end ${end}, want ${c.want_end}'
	}
}

fn test_find_all_is_bounded_by_the_start_anchor() {
	mut re := regex.regex_opt(r'^\w+$') or { panic(err) }
	assert re.find_all('one\ntwo') == [0, 3]

	mut unanchored := regex.regex_opt(r'\w+') or { panic(err) }
	assert unanchored.find_all('one\ntwo') == [0, 3, 4, 7]
}

// A zero-length match is still a match: `a*` reports one empty span per
// position, which is what makes `find_all` count the input length.
fn test_zero_length_matches_are_reported_for_every_position() {
	mut re := regex.regex_opt(r'a*') or { panic(err) }
	assert re.find_all('') == [0, 0]
	assert re.find_all('b') == [0, 0, 1, 1]
	assert re.find_all_str('') == ['']
	assert re.find_all_str('b') == ['', '']
	empty_start, empty_end := re.find('')
	assert empty_start == 0 && empty_end == 0
	b_start, b_end := re.find('b')
	assert b_start == 0 && b_end == 0
	from_start, from_end := re.find_from('b', 1)
	assert from_start == 1 && from_end == 1
	assert re.matches_string('b')
}

// `\d+` cannot match the empty string, so every finder must come back empty
// rather than reporting a zero-width span at the end.
fn test_no_match_is_reported_without_a_zero_length_span() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	match_start, match_end := re.match_string('')
	assert match_start == -1 && match_end == 0
	find_start, find_end := re.find('')
	assert find_start == -1 && find_end == -1
	assert re.find_all('') == []int{}
	assert re.find_all_str('') == []string{}
}

fn test_repeated_use_of_one_regex_object_is_stable() {
	mut re := regex.regex_opt(r'(\w+) (\w+)') or { panic(err) }
	first_start, first_end := re.match_string('ab cd')
	assert first_start == 0 && first_end == 5
	assert re.groups == [0, 2, 3, 5]
	second_start, second_end := re.match_string('ef gh')
	assert second_start == 0 && second_end == 5
	assert re.groups == [0, 2, 3, 5]
}

// One row of the replace tables: the pattern, the input, the replacement
// template, and the resulting string.
struct ReplaceCase {
	pattern string
	text    string
	repl    string
	want    string
	n       int
}

// `\0` in the template is the whole match, `\1`..`\9` are group 1..9, and a
// lone backslash is a literal one. An out of range group substitutes nothing.
const replace_cases = [
	ReplaceCase{
		pattern: r'(\d+)'
		text:    'abc 123 def'
		repl:    r'[\0]'
		want:    'abc [123] def'
	},
	ReplaceCase{
		pattern: r'(a\w) '
		text:    'Today is a good day.'
		repl:    r'[\0] '
		want:    'Tod[ay] is a good day.'
	},
	ReplaceCase{
		pattern: r'(a\w) '
		text:    'Today is a good day.'
		repl:    r'[\1] '
		want:    'Tod[] is a good day.'
	},
	ReplaceCase{
		pattern: r'(a)(\w) '
		text:    'Today is a good day.'
		repl:    r'[\0_\1] '
		want:    'Tod[a_y] is a good day.'
	},
	ReplaceCase{
		pattern: r'(a)\w '
		text:    'Today is a good day.'
		repl:    r'[\9] '
		want:    'Tod[] is a good day.'
	},
	ReplaceCase{
		pattern: r'\d'
		text:    'a1b2'
		repl:    r'\'
		want:    r'a\b\'
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'no digits here'
		repl:    '#'
		want:    'no digits here'
	},
]

// `replace_simple` is `replace` without template parsing, so `\0` stays
// literal text.
const replace_simple_cases = [
	ReplaceCase{
		pattern: r'(pi?(ba)+o)'
		text:    'oggi pibao di pbababao'
		repl:    'CIAO'
		want:    'oggi CIAO di CIAO'
	},
	ReplaceCase{
		pattern: r'[Tt]o\w+'
		text:    'Today and tomorrow.'
		repl:    'X'
		want:    'X and X.'
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'no digits'
		repl:    '#'
		want:    'no digits'
	},
	ReplaceCase{
		pattern: r'\d'
		text:    'a1b2'
		repl:    r'[\0]'
		want:    r'a[\0]b[\0]'
	},
]

// `replace_n` takes a positive count from the left, a negative one from the
// right, and 0 to do nothing. A count past the number of matches replaces all.
const replace_n_cases = [
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a 1 b 22 c 333'
		n:       0
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b 22 c 333'
		n:       1
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b # c 333'
		n:       2
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b # c #'
		n:       3
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b # c #'
		n:       9
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a 1 b 22 c #'
		n:       -1
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a 1 b # c #'
		n:       -2
	},
	ReplaceCase{
		pattern: r'\d+'
		text:    'a 1 b 22 c 333'
		repl:    '#'
		want:    'a # b # c #'
		n:       -9
	},
]

// One row of the split tables: the pattern, the input, and the sections.
struct SplitCase {
	pattern string
	text    string
	want    []string
}

const split_cases = [
	SplitCase{
		pattern: r'-+'
		text:    'one--two---three'
		want:    ['one', 'two', 'three']
	},
	SplitCase{
		pattern: r','
		text:    'a,b,c'
		want:    ['a', 'b', 'c']
	},
	SplitCase{
		pattern: r'\s'
		text:    'a b c'
		want:    ['a', 'b', 'c']
	},
	SplitCase{
		pattern: r'\d'
		text:    '1234'
		want:    ['', '', '', '', '']
	},
	SplitCase{
		pattern: r'-'
		text:    '-a'
		want:    ['', 'a']
	},
	SplitCase{
		pattern: r'-'
		text:    'a-'
		want:    ['a', '']
	},
	SplitCase{
		pattern: r'-'
		text:    'a-b'
		want:    ['a', 'b']
	},
	// no match: the whole input is the only section
	SplitCase{
		pattern: r'\d'
		text:    'foobar'
		want:    ['foobar']
	},
	// a pattern that can only match the empty string splits per character
	SplitCase{
		pattern: r'-*'
		text:    'ab'
		want:    ['a', 'b']
	},
]

const split_texts = ['', 'a', 'ab 12 cd', 'a,b,,c', 'abab', '   ', 'x--y', 'one two three']

fn test_replace_expands_group_references() {
	for c in replace_cases {
		re := regex.regex_opt(c.pattern) or { panic(err) }
		assert re.replace(c.text, c.repl) == c.want, 'pattern "${c.pattern}" repl "${c.repl}" on "${c.text}"'
	}
}

fn test_replace_simple_does_not_parse_templates() {
	for c in replace_simple_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		assert re.replace_simple(c.text, c.repl) == c.want, 'pattern "${c.pattern}" repl "${c.repl}" on "${c.text}"'
	}
}

fn test_replace_n_counts_from_either_end() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	for c in replace_n_cases {
		assert re.replace_n(c.text, c.repl, c.n) == c.want, 'pattern "${c.pattern}" count ${c.n}'
	}
}

fn test_replaces_over_the_same_sets_agree() {
	// with no group reference in the template, `replace` and `replace_simple`
	// must produce the same string
	for c in replace_simple_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		if c.repl.contains('\\') {
			continue
		}
		assert re.replace(c.text, c.repl) == re.replace_simple(c.text, c.repl), 'pattern "${c.pattern}"'
	}
}

// For a separator that cannot match the empty string, `split` must return
// exactly one more section than `find_all_str` found separators, and joining
// the sections back must give the input with the separators removed.
fn test_split_and_find_all_str_agree() {
	pairs := [
		SplitCase{r'-+', 'one--two---three', ['one', 'two', 'three']},
		SplitCase{r',', 'a,b,c', ['a', 'b', 'c']},
		SplitCase{r'\s', 'a b c', ['a', 'b', 'c']},
		SplitCase{r'\d', '1234', ['', '', '', '', '']},
		SplitCase{r'\d', 'foobar', ['foobar']},
	]
	for c in pairs {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		sections := re.split(c.text)
		found := re.find_all_str(c.text)
		assert sections == c.want, 'pattern "${c.pattern}" on "${c.text}": ${sections}'
		assert sections.len == found.len + 1, 'pattern "${c.pattern}" on "${c.text}": ${sections.len} sections for ${found.len} separators'
		assert sections.join('') == c.want.join(''), 'pattern "${c.pattern}" on "${c.text}"'
	}
}

fn test_split_matches_the_expected_sections() {
	for c in split_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		assert re.split(c.text) == c.want, 'pattern "${c.pattern}" on "${c.text}"'
	}
}

// An empty input still splits: `find_all` is empty, so the single section is
// the empty string itself.
fn test_split_on_an_empty_input() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	assert re.split('') == ['']
	assert re.find_all('') == []int{}
}

fn test_split_on_text_without_the_separator_is_a_single_section() {
	mut re := regex.regex_opt(r'ZZZ') or { panic(err) }
	for text in split_texts {
		assert re.split(text) == [text], 'text "${text}"'
	}
}

// The callback receives the live regex and the match bounds, so it can read
// the captures recorded for the match it is being asked about, and fall back
// to the matched text when the pattern has no groups at all.
fn widen_repl(re regex.RE, in_txt string, start int, end int) string {
	group := re.get_group_by_id(in_txt, 0)
	return '[' + if group.len > 0 { group } else { in_txt[start..end] } + ']'
}

fn upper_repl(re regex.RE, in_txt string, start int, end int) string {
	group := re.get_group_by_id(in_txt, 0)
	return (if group.len > 0 { group } else { in_txt[start..end] }).to_upper()
}

// `replace_by_fn` gets the regex, the whole input and the match bounds, and
// its return value is spliced in for every non overlapping match.
fn test_replace_by_fn_uses_the_match_bounds() {
	mut words := regex.regex_opt(r'([a-z]+)') or { panic(err) }
	assert words.replace_by_fn('ab 12 cd', widen_repl) == '[ab] 12 [cd]'
	assert words.replace_by_fn('ab 12 cd', upper_repl) == 'AB 12 CD'
}

// With no match the callback is never called and the input is returned as is.
fn test_replace_by_fn_with_no_match_returns_the_input() {
	mut re := regex.regex_opt(r'\d+') or { panic(err) }
	assert re.replace_by_fn('abc', widen_repl) == 'abc'
	assert re.replace_by_fn('', widen_repl) == ''
}

// A pattern requiring at least one digit cannot replace anything in empty input.
fn test_replace_on_an_empty_input() {
	re := regex.regex_opt(r'\d+') or { panic(err) }
	assert re.replace('', '#') == ''
}

// `replace` takes a shared receiver and clones the mutable state, so a
// constant compiled regex can be reused across calls without the second call
// seeing the first one's group data.
const shared_digits = regex.regex_opt(r'(\d+)')!

fn test_replace_on_a_const_regex_is_repeatable() {
	assert shared_digits.replace('abc 123 def', r'[\0]') == 'abc [123] def'
	assert shared_digits.replace('abc 123 def', r'[\0]') == 'abc [123] def'
	assert shared_digits.groups.len == 0
	assert shared_digits.replace('4 5 6', r'[\0]') == '[4] [5] [6]'
}

const zero_width_split_patterns = ['', r'a{0}', r'()', r'(?:)']!

fn test_zero_width_split_does_not_invent_boundary_sections() {
	for pattern in zero_width_split_patterns {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		assert re.split('a') == ['a'], pattern
		assert re.split('ab') == ['a', 'b'], pattern
		assert re.split('') == [''], pattern
	}
}

const replace_re = regex.regex_opt(r'(\d+)')!

fn test_replace_on_const_regex() {
	assert replace_re.replace('abc 123 def', r'[\0]') == 'abc [123] def'
	assert replace_re.groups.len == 0
}

// One row of the OR tables: the pattern, the text, and the (start, end) pair.
struct OrCase {
	pattern string
	text    string
	start   int
	end     int
}

// The OR operator works on single tokens, not on whole alternatives, so
// `abc|bde` reads as `ab` then `c|b` then `de`.
const or_token_cases = [
	OrCase{r'abc|bde', 'abcde', 0, 5},
	OrCase{r'a|b', 'b', 0, 1},
	OrCase{r'a|b', 'c', -1, 0},
]

const grouped_or_cases = [
	OrCase{r'^((cat)|(dog))$', 'cat', 0, 3},
	OrCase{r'^((cat)|(dog))$', 'dog', 0, 3},
	OrCase{r'^((cat)|(dog))$', 'catdog', -1, 0},
	OrCase{r'^((cat)|(dog))$', 'cow', -1, 0},
	OrCase{r'((a)|(b))+', 'abab', 0, 4},
	OrCase{r'((a)|(b))+', 'a', 0, 1},
]

// One row of the capture table: the pattern, the text, and the flat
// `groups` array `[start0, end0, start1, end1, ...]`.
struct CaptureCase {
	pattern string
	text    string
	start   int
	end     int
	groups  []int
}

const capture_cases = [
	CaptureCase{
		pattern: r'(\w+)@(\w+)'
		text:    'user@host'
		start:   0
		end:     9
		groups:  [int(0), 4, 5, 9]
	},
	CaptureCase{
		pattern: r'(?:a)(b)'
		text:    'ab'
		start:   0
		end:     2
		groups:  [int(1), 2]
	},
]

// The same table, but driven through `find`, which is free to start further
// into the text.
const capture_find_cases = [
	CaptureCase{
		pattern: r'(b+)(c+)'
		text:    'aabbbccccdd'
		start:   2
		end:     9
		groups:  [int(2), 5, 5, 9]
	},
]

const quantified_bare_or_cases = [r'(a|b)+', r'(a|b)*', r'(?:a|b)+', r'(?:a|b)*']

fn check_or_cases(cases []OrCase) {
	mut re := regex.RE{}
	for c in cases {
		if re.prog_len == 0 || re.query != c.pattern {
			re = regex.regex_opt(c.pattern) or { panic(err) }
		}
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_or_operator_works_on_single_tokens() {
	check_or_cases(or_token_cases)
}

fn test_or_inside_groups_selects_whole_alternatives() {
	check_or_cases(grouped_or_cases)
}

const rejected_class_or_patterns = [r'[a]|[b]', r'([a]|[b])*', r'x[a]|[b]y']!

fn test_or_between_two_char_classes_is_rejected() {
	for pattern in rejected_class_or_patterns {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_invalid_or_with_cc, 'pattern "${pattern}" gave ${re_err}'
	}
}

fn test_capturing_groups_report_their_bounds() {
	for c in capture_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
		assert re.groups == c.groups, '${msg}: groups ${re.groups}, want ${c.groups}'
	}
}

fn test_capturing_groups_follow_a_find_offset() {
	for c in capture_find_cases {
		mut re := regex.regex_opt(c.pattern) or { panic(err) }
		start, end := re.find(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
		assert re.groups == c.groups, '${msg}: groups ${re.groups}, want ${c.groups}'
	}
}

fn test_group_count_and_ids() {
	mut two := regex.regex_opt(r'(a)(b)') or { panic(err) }
	assert two.group_count == 2
	// `groups` is allocated by the first match, not by the compiler
	assert two.groups.len == 0
	two.match_string('ab')
	assert two.groups.len == 4

	// a non capturing group does not consume an id
	mut one := regex.regex_opt(r'(?:a)(b)') or { panic(err) }
	assert one.group_count == 1

	// no groups at all
	mut plain := regex.regex_opt(r'abc') or { panic(err) }
	assert plain.group_count == 0
	assert plain.groups.len == 0
	assert plain.get_group_list() == []regex.Re_group{}
}

fn test_quantified_group_with_a_bare_or_matches_alternatives() {
	for pattern in quantified_bare_or_cases {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		assert re.matches_string('abab'), pattern
		start, end := re.match_string('abab')
		assert start == 0 && end == 4, pattern
	}
}

fn test_named_groups_are_addressable_by_name() {
	mut re := regex.regex_opt(r'(?P<user>\w+)@(?P<host>\w+)') or { panic(err) }
	start, end := re.match_string('user@host')
	assert start == 0 && end == 9
	assert re.group_map == {
		'user': int(1)
		'host': int(2)
	}
	assert re.get_group_by_name('user@host', 'user') == 'user'
	assert re.get_group_by_name('user@host', 'host') == 'host'
	user_start, user_end := re.get_group_bounds_by_name('user')
	assert user_start == 0 && user_end == 4
	host_start, host_end := re.get_group_bounds_by_name('host')
	assert host_start == 5 && host_end == 9
}

fn test_unknown_group_names_and_ids_report_nothing() {
	mut re := regex.regex_opt(r'(?P<a>\w+)@(?P<b>\w+)') or { panic(err) }
	re.match_string('user@host')
	assert re.get_group_by_name('user@host', 'missing') == ''
	missing_start, missing_end := re.get_group_bounds_by_name('missing')
	assert missing_start == -1 && missing_end == -1
	assert re.get_group_by_id('user@host', 9) == ''
	oob_start, oob_end := re.get_group_bounds_by_id(9)
	assert oob_start == -1 && oob_end == -1
	assert re.get_group_by_id('user@host', 0) == 'user'
	assert re.get_group_by_id('user@host', 1) == 'host'
	id_start, id_end := re.get_group_bounds_by_id(0)
	assert id_start == 0 && id_end == 4
}

// The same name used twice recycles one id instead of allocating a second.
fn test_a_repeated_group_name_recycles_its_id() {
	mut re := regex.regex_opt(r'(?P<x>a)|(?P<x>b)') or { panic(err) }
	start, end := re.match_string('b')
	assert start == 0 && end == 1
	assert re.group_count == 1
	assert re.group_map == {
		'x': int(1)
	}
	assert re.get_group_by_name('b', 'x') == 'b'
}

fn test_get_group_list_matches_the_groups_array() {
	mut re := regex.regex_opt(r'(\w+) (\w+)') or { panic(err) }
	re.match_string('ab cd')
	assert re.get_group_list() == [
		regex.Re_group{
			start: 0
			end:   2
		},
		regex.Re_group{
			start: 3
			end:   5
		},
	]
}

// NOTE: a failed match does not clear the groups it already filled. The
// end-of-text handler stores whatever the first group had reached before the
// match collapsed, so `(\w+)@(\w+)` on "zzz" leaves group 0 as [0, 3] even
// though the overall match failed.
fn test_a_failed_match_keeps_the_groups_it_filled() {
	mut re := regex.regex_opt(r'(\w+)@(\w+)') or { panic(err) }
	start, _ := re.match_string('zzz')
	assert start == regex.no_match_found
	assert re.groups == [int(0), 3, -1, -1]
	assert re.get_group_by_id('zzz', 0) == 'zzz'
	kept_start, kept_end := re.get_group_bounds_by_id(0)
	assert kept_start == 0 && kept_end == 3
	assert re.get_group_by_id('zzz', 1) == ''
}

// A fresh regex has no group storage at all: `groups` is allocated by the
// first match.
fn test_groups_are_allocated_by_the_first_match() {
	mut re := regex.regex_opt(r'(a)(b)') or { panic(err) }
	assert re.groups.len == 0
	assert re.get_group_by_id('ab', 0) == ''
	assert re.get_group_by_id('ab', 1) == ''
	assert re.get_group_list() == []regex.Re_group{}
}

fn test_group_queries_before_match_and_with_negative_id() {
	mut re := regex.regex_opt(r'(?P<n>\d+)')!
	name_start, name_end := re.get_group_bounds_by_name('n')
	assert name_start == -1 && name_end == -1
	assert re.get_group_by_name('12', 'n') == ''
	id_start, id_end := re.get_group_bounds_by_id(0)
	assert id_start == -1 && id_end == -1
	re.match_string('12')
	assert re.get_group_by_name('12', 'n') == '12'
	negative_start, negative_end := re.get_group_bounds_by_id(-1)
	assert negative_start == -1 && negative_end == -1
	assert re.get_group_by_id('12', -1) == ''
}

fn test_negation_group_blocks_a_matching_prefix() {
	mut re := regex.regex_opt(r'(?!auto)\w+le') or { panic(err) }
	assert !re.matches_string('automobile')
	assert re.matches_string('botomobile')
	assert re.matches_string('moto_mobile')
	assert !re.matches_string('auto_caravan')

	mut simple := regex.regex_opt(r'(?!ab)\w+') or { panic(err) }
	assert !simple.matches_string('abcd')
	start, end := simple.match_string('xabcd')
	assert start == 0 && end == 5
}

fn test_nested_groups_are_numbered_outside_in() {
	mut re := regex.regex_opt(r'((b+).*)(d+)') or { panic(err) }
	start, end := re.find('aabbbccccdd')
	assert start == 2 && end == 11
	assert re.groups == [int(2), 9, 2, 5, 9, 11]
	assert re.get_group_by_id('aabbbccccdd', 0) == 'bbbcccc'
	assert re.get_group_by_id('aabbbccccdd', 1) == 'bbb'
	assert re.get_group_by_id('aabbbccccdd', 2) == 'dd'
}

const unmatched_group_offsets = [0, 10, 15]!

fn test_unmatched_group_bounds_remain_negative_after_scanning() {
	text := 'zzzzzzzzzzzzzzbza'
	mut re := regex.regex_opt(r'(?P<x>a)(?P<y>b)?') or { panic(err) }
	for from in unmatched_group_offsets {
		start, end := re.find_from(text, from)
		assert start == 16 && end == 17
		x_start, x_end := re.get_group_bounds_by_name('x')
		assert x_start == 16 && x_end == 17
		y_start, y_end := re.get_group_bounds_by_name('y')
		assert y_start == -1 && y_end == -1
	}
	start, end := re.find(text)
	assert start == 16 && end == 17
	assert re.groups == [16, 17, -1, -1]
}

const empty_group_patterns = [r'()', r'(?:)', r'(){3}', r'(?:)*', r'(())', r'(a{0})', r'((ab){0})']!
const empty_group_texts = ['', 'abc']!

fn test_empty_groups_match_without_consuming_input() {
	for pattern in empty_group_patterns {
		for text in empty_group_texts {
			mut re := regex.regex_opt(pattern) or { panic(err) }
			start, end := re.match_string(text)
			assert start == 0 && end == 0, '${pattern} on "${text}": ${start}, ${end}'
		}
	}
	mut re := regex.regex_opt(r'()b') or { panic(err) }
	start, end := re.find('ab')
	assert start == 1 && end == 2
	assert re.groups == [1, 1]
	assert re.get_group_list() == [regex.Re_group{ start: 1, end: 1 }]
}

// One row of the quantifier tables: the pattern, the text, and the
// (start, end) pair the matcher must report.
struct QuantCase {
	pattern string
	text    string
	start   int
	end     int
}

const short_quantifier_cases = [
	QuantCase{r'a?b', 'ab', 0, 2},
	QuantCase{r'a?b', 'b', 0, 1},
	QuantCase{r'a?b', 'aab', -1, 1},
	QuantCase{r'a+b', 'ab', 0, 2},
	QuantCase{r'a+b', 'aaab', 0, 4},
	QuantCase{r'a+b', 'b', -1, 0},
	QuantCase{r'a*b', 'b', 0, 1},
	QuantCase{r'a*b', 'aaab', 0, 4},
]

const bounded_quantifier_cases = [
	QuantCase{r'ab{2}', 'ab', -1, 2},
	QuantCase{r'ab{2}', 'abb', 0, 3},
	QuantCase{r'ab{2}', 'abbb', 0, 3},
	QuantCase{r'ab{2,}', 'ab', -1, 2},
	QuantCase{r'ab{2,}', 'abbb', 0, 4},
	QuantCase{r'ab{,2}', 'a', 0, 1},
	QuantCase{r'ab{,2}', 'abb', 0, 3},
	QuantCase{r'ab{,2}', 'abbb', 0, 3},
	QuantCase{r'ab{2,3}', 'ab', -1, 2},
	QuantCase{r'ab{2,3}', 'abb', 0, 3},
	QuantCase{r'ab{2,3}', 'abbb', 0, 4},
	QuantCase{r'a{0}b', 'b', 0, 1},
]

// The lazy flag only exists for the `{n,m}` form: `{2,4}?` stops at the
// minimum, while `{2,4}` runs to the maximum.
const lazy_quantifier_cases = [
	QuantCase{r'a{2,4}?', 'aaaa', 0, 2},
	QuantCase{r'a{2,4}', 'aaaa', 0, 4},
	QuantCase{r'a{,3}?', 'aaa', 0, 1},
	QuantCase{r'a{,3}', 'aaaaa', 0, 3},
	QuantCase{r'a{2,}?', 'aaaa', 0, 2},
	QuantCase{r'(ab){1,3}?', 'ababab', 0, 2},
	QuantCase{r'(ab){1,3}', 'ababab', 0, 6},
]

// A quantifier can be attached to any token kind, not only to a simple char.
const quantifiable_token_cases = [
	QuantCase{r'[ab]{2}', 'abab', 0, 2},
	QuantCase{r'[ab]{2}', 'a', -1, 1},
	QuantCase{r'\d{2}', '123', 0, 2},
	QuantCase{r'\w{3}', 'abcd', 0, 3},
	QuantCase{r'.{2}', 'abc', 0, 2},
	QuantCase{r'.{2}', 'a\nbc', 0, 2},
	QuantCase{r'(ab){2}', 'ababab', 0, 4},
	QuantCase{r'(ab){2}', 'abab', 0, 4},
	QuantCase{r'(ab){2}', 'ab', -1, 2},
]

const invalid_quantifier_patterns = [
	r'a??',
	r'a**',
	r'a*+',
	r'a++',
	r'a+*',
	r'a?*',
	r'a?+',
	r'a{2}{3}',
	r'a{2}*',
	r'a{2}+',
	r'a{2}??',
	// lazy short quantifiers are rejected, only `{n,m}?` carries the flag
	r'a*?',
	r'a+?',
	r'.+?',
	r'\d+?',
	r'[ab]+?',
	r'(ab)+?',
	r'(ab)*?',
	// unterminated or non numeric bounds
	r'a{',
	r'a{1',
	r'a{,',
	r'a{}',
	r'a{a}',
	r'a{1,2',
]

fn check_quantifier_cases(cases []QuantCase) {
	mut re := regex.RE{}
	for c in cases {
		if re.prog_len == 0 || re.query != c.pattern {
			re = regex.regex_opt(c.pattern) or { panic(err) }
		}
		start, end := re.match_string(c.text)
		msg := 'pattern "${c.pattern}" on "${c.text}"'
		assert start == c.start, '${msg}: start ${start}, want ${c.start}'
		assert end == c.end, '${msg}: end ${end}, want ${c.end}'
	}
}

fn test_short_quantifiers() {
	check_quantifier_cases(short_quantifier_cases)
}

fn test_bounded_quantifiers() {
	check_quantifier_cases(bounded_quantifier_cases)
}

fn test_lazy_quantifiers_stop_at_the_minimum() {
	check_quantifier_cases(lazy_quantifier_cases)
}

fn test_quantifiers_apply_to_every_token_kind() {
	check_quantifier_cases(quantifiable_token_cases)
}

fn test_invalid_quantifier_sequences_are_syntax_errors() {
	for pattern in invalid_quantifier_patterns {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_syntax_error, 'pattern "${pattern}" gave ${re_err}'
	}
}

// `{n,m}` bounds are parsed as plain integers, so a minimum above the maximum
// or a bound far past any input length compiles without complaint.
fn test_inverted_and_huge_bounds_compile() {
	mut inverted := regex.regex_opt(r'a{3,2}') or { panic(err) }
	assert !inverted.matches_string('aa')

	mut huge := regex.regex_opt(r'a{999999999999}') or { panic(err) }
	assert !huge.matches_string('aa')
}

const zero_width_quantifier_patterns = [r'a{0}', r'.{0}', r'\w{0}', r'[ab]{0}', r'(ab){0}']!
const zero_width_quantifier_texts = ['', 'a', 'aaa', 'b']!

fn test_zero_width_quantifier_does_not_consume_input() {
	for pattern in zero_width_quantifier_patterns {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		for text in zero_width_quantifier_texts {
			start, end := re.match_string(text)
			assert start == 0 && end == 0, '${pattern} on "${text}": ${start}, ${end}'
			found_start, found_end := re.find(text)
			assert found_start == 0 && found_end == 0
		}
	}
	mut middle := regex.regex_opt(r'a{0}b') or { panic(err) }
	start, end := middle.match_string('ab')
	assert start == -1 && end == 0
	found_start, found_end := middle.find('ab')
	assert found_start == 1 && found_end == 2
	ok_start, ok_end := middle.match_string('b')
	assert ok_start == 0 && ok_end == 1
}

const leading_quantifier_patterns = [r'*a', r'+a', r'?a', r'|a']!

// A quantifier cannot be used at all in front of the first token: `pc > 0` is
// false there, so `*a` compiles as a literal `*` followed by `a`.
fn test_leading_quantifier_is_a_literal_character() {
	for pattern in leading_quantifier_patterns {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.compile_ok, 'pattern "${pattern}" gave ${re_err}'
	}
	mut re := regex.regex_opt(r'*a') or { panic(err) }
	start, end := re.match_string('*a')
	assert start == 0 && end == 2
	assert !re.matches_string('a')
}

fn test_greedy_star_runs_to_the_last_possible_match() {
	mut re := regex.regex_opt(r'a.*b') or { panic(err) }
	start, end := re.match_string('axbxb')
	assert start == 0 && end == 3
}

const zero_repeat_lookahead_patterns = [r'.*a{0}', r'.*(ab){0}', r'.*[ab]{0}', r'.*\w{0}', r'[b]*a{0}',
	r'[b]*(ab){0}', r'\w*a{0}', r'\w*(ab){0}']!

fn test_zero_repeat_tokens_do_not_control_lookahead() {
	for pattern in zero_repeat_lookahead_patterns {
		mut re := regex.regex_opt(pattern)!
		start, end := re.match_string('bbb')
		assert start == 0 && end == 3, '${pattern}: ${start}, ${end}'
	}
}

const large_empty_group_patterns = [r'(a{0}){1000000000}', r'((a{0})){1000000000}']!

fn test_large_empty_group_minimum_does_not_repeat_the_body() {
	for pattern in large_empty_group_patterns {
		mut re := regex.regex_opt(pattern)!
		start, end := re.match_string('')
		assert start == 0 && end == 0, '${pattern}: ${start}, ${end}'
	}
}

struct AlternationBoundaryCase {
	pattern string
	input   string
	start   int
	end     int
}

fn test_alternation_repetition_boundaries_and_utf8() {
	cases := [
		AlternationBoundaryCase{'a|b|c|d', 'xxdyy', 2, 3},
		AlternationBoundaryCase{'(a|b){2,3}', 'abac', 0, 3},
		AlternationBoundaryCase{'(a|b)*z', 'z', 0, 1},
		AlternationBoundaryCase{'(a|b)*z', 'abaz', 0, 4},
		// Reluctant repetition keeps the existing minimum-only continuation behavior.
		AlternationBoundaryCase{'(a|b){1,3}?z', 'abz', 1, 3},
		AlternationBoundaryCase{'(é|😀)+', 'é😀x', 0, 6},
		AlternationBoundaryCase{'((ab)|(cd)){2}', 'abcdx', 0, 4},
		AlternationBoundaryCase{'((ab)|(cd)){2,3}', 'abcdabx', 0, 6},
	]!
	for item in cases {
		mut re := regex.regex_opt(item.pattern)!
		start, end := re.find(item.input)
		assert start == item.start, '${item.pattern} on ${item.input}'
		assert end == item.end, '${item.pattern} on ${item.input}'
	}
	mut re := regex.regex_opt('(a|b){2}z')!
	start, _ := re.find('az')
	assert start == -1
}

const alternation_chain_patterns = ['a|b|c', 'c|b|a', '(a)|(b)|(c)']!
const alternation_chain_inputs = ['a', 'b', 'c']!

fn test_alternation_chain_matches_every_branch() {
	for pattern in alternation_chain_patterns {
		mut re := regex.regex_opt(pattern)!
		for input in alternation_chain_inputs {
			start, end := re.find(input)
			assert start == 0, '${pattern} on ${input}'
			assert end == input.len
		}
	}
}

const quantified_alternation_inputs = ['a', 'b', 'ab', 'baaba']!

fn test_quantified_alternation_preserves_previous_matches() {
	mut repeated := regex.regex_opt('(a|b)+')!
	for input in quantified_alternation_inputs {
		start, end := repeated.find(input)
		assert start == 0
		assert end == input.len
	}
	mut re := regex.regex_opt('d(a|b)+z')!
	start, end := re.find('xxdabbazyy')
	assert start == 2
	assert end == 8
	assert re.get_group_by_id('xxdabbazyy', 0) == 'a'
	not_found, _ := re.find('dcz')
	assert not_found == -1
}

const token_alternation_matches = ['catog', 'cadog']!
const token_alternation_misses = ['cat', 'dog']!

fn test_alternation_keeps_documented_token_semantics() {
	mut re := regex.regex_opt('(cat|dog)')!
	for input in token_alternation_matches {
		start, end := re.find(input)
		assert start == 0
		assert end == input.len
	}
	for input in token_alternation_misses {
		start, _ := re.find(input)
		assert start == -1
	}
	mut grouped := regex.regex_opt('((cat)|(dog))+')!
	start, end := grouped.find('dogcat')
	assert start == 0
	assert end == 6
}

fn test_get_query_preserves_escaped_literals() {
	for pattern in [r'1\.5\(a\)', r'\^\$\|\.\*\+\?\[\]\{\}\\', r'é\.λ😀'] {
		re := regex.regex_opt(pattern)!
		assert re.get_query() == pattern
	}
}

fn test_get_query_preserves_character_class_escapes() {
	for pattern in [r'[a\-z]', r'[\]a]', r'[\^\\]', r'[^\-\d]', r'[α-γ\-]'] {
		re := regex.regex_opt(pattern)!
		assert re.get_query() == pattern
		mut rebuilt := regex.regex_opt(re.get_query())!
		mut original := regex.regex_opt(pattern)!
		for text in ['a', 'k', 'z', '-', ']', '^', '\\', '5', 'γ'] {
			assert rebuilt.matches_string(text) == original.matches_string(text)
		}
	}
}

fn test_escaped_range_endpoints_are_literals() {
	mut re := regex.regex_opt(r'^[!-\]]$')!
	assert re.matches_string('A')
	assert re.matches_string(']')
	assert !re.matches_string('A]')
	assert !re.matches_string('^')
	for pattern in [r'[!-\]]', r'[!-\-]', r'[!-\\]', r'[\--\^]'] {
		query := regex.regex_opt(pattern)!.get_query()
		assert query == pattern
	}
	_, code, _ := regex.regex_base(r'[!-\d]')
	assert code == regex.err_syntax_error
}

fn test_hex_escapes_retain_zero_bytes() {
	mut single := regex.regex_opt(r'^a\x00b$')!
	assert !single.matches_string('ab')
	assert single.matches_string('a\x00b')
	assert single.get_query() == r'^a\x00b$'
	mut double := regex.regex_opt(r'^\X0041$')!
	assert !double.matches_string('A')
	assert double.matches_string('\x00A')
	assert double.get_query() == r'^\x00\x41$'
	mut zeros := regex.regex_opt(r'^\X0000$')!
	assert zeros.matches_string('\x00\x00')
	assert !zeros.matches_string('\x00')
}

fn test_search_preserves_utf8_boundaries_and_binary_offsets() {
	mut re := regex.regex_opt(r'[^é]')!
	assert re.find_all('é') == []int{}
	assert re.replace_simple('é', '-') == 'é'
	start, end := re.find('éz')
	assert start == 2 && end == 3
	from, to := re.find_from('éz', 1)
	assert from == 2 && to == 3
	assert re.find_all_str('éαé') == ['α']
	mut empty := regex.regex_opt('')!
	assert empty.find_all('é水😀') == [0, 0, 2, 2, 5, 5, 9, 9]
	assert empty.split('é水😀') == ['é', '水', '😀']
	empty.flag |= regex.f_bin
	assert empty.find_all('é') == [0, 0, 1, 1, 2, 2]
}

fn test_search_continuous_capture_offsets_are_absolute() {
	mut re := regex.regex_opt(r'(\d)+')!
	re.group_csave_flag = true
	re.find('ab12')
	assert re.group_csave == [2, 0, 2, 3, 0, 3, 4]
	re.find_from('éx12', 2)
	assert re.group_csave == [2, 0, 3, 4, 0, 4, 5]
	assert re.groups == [4, 5]
}

fn test_replacement_continues_after_empty_matches() {
	mut re := regex.regex_opt(r'\d*')!
	assert re.replace('a12b', '#') == '#a##b#'
	for text in ['a12b', 'é12水', '12', ''] {
		expected := re.replace_simple(text, '#')
		assert re.replace(text, '#') == expected
		assert re.replace_by_fn(text, bounds_replacement) == expected
	}
	assert re.replace_by_fn('é12', widen_repl) == '[]é[12][]'
}
