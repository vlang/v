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

fn test_newline_and_tab_escapes_are_not_supported() {
	for pattern in [r'\n', r'\t', r'\r', r'\v', r'\f', r'\0'] {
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
// Inside one, the backslash is dropped and `x`, the digits and the `-` become
// literal class members, so `[\x41-\x43]` is the set `{x, 4, 1}` plus the
// range `1`..`\` and does match `ABCD` for reasons unrelated to hex.
fn test_hex_escapes_are_not_parsed_inside_a_char_class() {
	mut hex := regex.regex_opt(r'^[\x41]+$') or { panic(err) }
	assert !hex.matches_string('A')
	assert hex.matches_string('x41')

	mut hex_range := regex.regex_opt(r'^[\x41-\x43]+$') or { panic(err) }
	assert hex_range.matches_string('ABCD')
}

fn test_unterminated_char_class_is_a_syntax_error() {
	for pattern in [r'[]', r'[]]', r'[^]', r'[a', r'[abc', r'[\d'] {
		_, re_err, _ := regex.regex_base(pattern)
		assert re_err == regex.err_syntax_error, 'pattern "${pattern}" gave ${re_err}'
	}
}

fn test_char_class_literal_hyphens() {
	for pattern in ['^[a-z-]+$', '^[a-z0-9-]+$', '^[a-z0-9_-]+$', '^[-a-z]+$', r'^[a-z\-]+$']! {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		for text in ['-', 'a-c', 'abc', '---']! {
			assert re.matches_string(text), '${pattern}: ${text}'
		}
		for text in ['', 'A', 'a+c']! {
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

fn test_char_class_minus_after_range_with_uppercase_and_negation() {
	positive := regex.regex_opt('^[a-z-A-Z]+$') or { panic(err) }
	for text in ['AZ', 'az', 'a-Z', '-']! {
		assert positive.matches_string(text)
	}
	negative := regex.regex_opt('^[^a-z-0-9]+$') or { panic(err) }
	for text in ['A', '_', '!']! {
		assert negative.matches_string(text)
	}
	for text in ['a', 'z', '-', '0', '9', 'A-a']! {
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

fn test_char_class_minus_after_unicode_range() {
	re := regex.regex_opt('^[α-γ-0-9]+$') or { panic(err) }
	for text in ['αβγ', 'α-12', '-']! {
		assert re.matches_string(text)
	}
	for text in ['δ', 'A', '_']! {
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

fn test_consecutive_dots_are_a_syntax_error() {
	for pattern in [r'..', r'a..b', r'...', r'.{2}.', r'.*.', r'.?.'] {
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

fn test_non_word_classes_do_not_match_the_end_of_the_subject() {
	for pattern in [r'\W', r'\D', r'\S', r'[^a-z]', r'.'] {
		mut re := regex.regex_opt(pattern) or { panic(err) }
		start, end := re.match_string('')
		assert start == -1 && end == 0, pattern
		assert re.find_all('') == []int{}, pattern
		assert re.find_all_str('') == []string{}, pattern
	}
	mut re := regex.regex_opt(r'\W') or { panic(err) }
	for text in ['', 'z', 'zz']! {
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

fn test_consuming_tokens_stop_at_the_subject_boundary() {
	for pattern in [r'.+', r'\W+', r'[^a-z]+'] {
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

fn test_boundary_keeps_the_final_real_character_for_a_required_token() {
	for pattern in [r'^a+.$', r'^a+a$', r'^[a]+.$', r'^\w+.$', r'^([^a-z]+.)$'] {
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
