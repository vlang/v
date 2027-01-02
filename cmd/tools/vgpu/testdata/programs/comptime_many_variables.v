// More than 252 variables are live at once, some in value blocks and behind a defer.
struct Target {
	os   string
	arch string
}

struct Prefs {
mut:
	a      int
	b      []int
	target Target
	defs   []string
}

fn f(x int) !int {
	if x > 90000 {
		return error('e')
	}
	return x + 1
}

fn bare(os string, prefs Prefs) string {
	mut v0, mut v1, mut v2, mut v3, mut v4 := 0, 1, 2, 3, 4
	mut v5, mut v6, mut v7, mut v8, mut v9 := 5, 6, 7, 8, 9
	mut v10, mut v11, mut v12, mut v13, mut v14 := 10, 11, 12, 13, 14
	mut v15, mut v16, mut v17, mut v18, mut v19 := 15, 16, 17, 18, 19
	mut v20, mut v21, mut v22, mut v23, mut v24 := 20, 21, 22, 23, 24
	mut v25, mut v26, mut v27, mut v28, mut v29 := 25, 26, 27, 28, 29
	mut v30, mut v31, mut v32, mut v33, mut v34 := 30, 31, 32, 33, 34
	mut v35, mut v36, mut v37, mut v38, mut v39 := 35, 36, 37, 38, 39
	mut v40, mut v41, mut v42, mut v43, mut v44 := 40, 41, 42, 43, 44
	mut v45, mut v46, mut v47, mut v48, mut v49 := 45, 46, 47, 48, 49
	mut v50, mut v51, mut v52, mut v53, mut v54 := 50, 51, 52, 53, 54
	mut v55, mut v56, mut v57, mut v58, mut v59 := 55, 56, 57, 58, 59
	mut v60, mut v61, mut v62, mut v63, mut v64 := 60, 61, 62, 63, 64
	mut v65, mut v66, mut v67, mut v68, mut v69 := 65, 66, 67, 68, 69
	mut v70, mut v71, mut v72, mut v73, mut v74 := 70, 71, 72, 73, 74
	mut v75, mut v76, mut v77, mut v78, mut v79 := 75, 76, 77, 78, 79
	mut v80, mut v81, mut v82, mut v83, mut v84 := 80, 81, 82, 83, 84
	mut v85, mut v86, mut v87, mut v88, mut v89 := 85, 86, 87, 88, 89
	mut v90, mut v91, mut v92, mut v93, mut v94 := 90, 91, 92, 93, 94
	mut v95, mut v96, mut v97, mut v98, mut v99 := 95, 96, 97, 98, 99
	mut v100, mut v101, mut v102, mut v103, mut v104 := 100, 101, 102, 103, 104
	mut v105, mut v106, mut v107, mut v108, mut v109 := 105, 106, 107, 108, 109
	mut v110, mut v111, mut v112, mut v113, mut v114 := 110, 111, 112, 113, 114
	mut v115, mut v116, mut v117, mut v118, mut v119 := 115, 116, 117, 118, 119
	mut v120, mut v121, mut v122, mut v123, mut v124 := 120, 121, 122, 123, 124
	mut v125, mut v126, mut v127, mut v128, mut v129 := 125, 126, 127, 128, 129
	mut v130, mut v131, mut v132, mut v133, mut v134 := 130, 131, 132, 133, 134
	mut v135, mut v136, mut v137, mut v138, mut v139 := 135, 136, 137, 138, 139
	mut v140, mut v141, mut v142, mut v143, mut v144 := 140, 141, 142, 143, 144
	mut v145, mut v146, mut v147, mut v148, mut v149 := 145, 146, 147, 148, 149
	mut v150, mut v151, mut v152, mut v153, mut v154 := 150, 151, 152, 153, 154
	mut v155, mut v156, mut v157, mut v158, mut v159 := 155, 156, 157, 158, 159
	mut v160, mut v161, mut v162, mut v163, mut v164 := 160, 161, 162, 163, 164
	mut v165, mut v166, mut v167, mut v168, mut v169 := 165, 166, 167, 168, 169
	mut v170, mut v171, mut v172, mut v173, mut v174 := 170, 171, 172, 173, 174
	mut v175, mut v176, mut v177, mut v178, mut v179 := 175, 176, 177, 178, 179
	mut v180, mut v181, mut v182, mut v183, mut v184 := 180, 181, 182, 183, 184
	mut v185, mut v186, mut v187, mut v188, mut v189 := 185, 186, 187, 188, 189
	mut v190, mut v191, mut v192, mut v193, mut v194 := 190, 191, 192, 193, 194
	mut v195, mut v196, mut v197, mut v198, mut v199 := 195, 196, 197, 198, 199
	mut v200, mut v201, mut v202, mut v203, mut v204 := 200, 201, 202, 203, 204
	mut v205, mut v206, mut v207, mut v208, mut v209 := 205, 206, 207, 208, 209
	mut v210, mut v211, mut v212, mut v213, mut v214 := 210, 211, 212, 213, 214
	mut v215, mut v216, mut v217, mut v218, mut v219 := 215, 216, 217, 218, 219
	mut v220, mut v221, mut v222, mut v223, mut v224 := 220, 221, 222, 223, 224
	mut v225, mut v226, mut v227, mut v228, mut v229 := 225, 226, 227, 228, 229
	mut v230, mut v231, mut v232, mut v233, mut v234 := 230, 231, 232, 233, 234
	mut v235, mut v236, mut v237, mut v238, mut v239 := 235, 236, 237, 238, 239
	mut v240, mut v241, mut v242, mut v243, mut v244 := 240, 241, 242, 243, 244
	mut v245, mut v246, mut v247, mut v248, mut v249 := 245, 246, 247, 248, 249
	mut v250, mut v251, mut v252, mut v253, mut v254 := 250, 251, 252, 253, 254
	mut v255, mut v256, mut v257, mut v258, mut v259 := 255, 256, 257, 258, 259
	mut v260, mut v261, mut v262, mut v263, mut v264 := 260, 261, 262, 263, 264
	mut v265, mut v266, mut v267, mut v268, mut v269 := 265, 266, 267, 268, 269
	mut v270, mut v271, mut v272, mut v273, mut v274 := 270, 271, 272, 273, 274
	mut v275, mut v276, mut v277, mut v278, mut v279 := 275, 276, 277, 278, 279
	mut v280, mut v281, mut v282, mut v283, mut v284 := 280, 281, 282, 283, 284
	mut v285, mut v286, mut v287, mut v288, mut v289 := 285, 286, 287, 288, 289
	mut v290, mut v291, mut v292, mut v293, mut v294 := 290, 291, 292, 293, 294
	mut v295, mut v296, mut v297, mut v298, mut v299 := 295, 296, 297, 298, 299
	if 'f' in prefs.defs {
		custom := if os.len > 20 { os } else { '' }
		dir := if prefs.b.len > 3 {
			custom
		} else {
			name := prefs.target.os
			cand := match name {
				'free' { 'free_bare' }
				'mac', 'dar' {
					if prefs.a == v290 {
						eprintln('no')
						exit(1)
					}
					'mac_bare'
				}
				'win' { return 'win' }
				else { 'linux' }
			}
			cand + '_${v299}'
		}
		return dir
	}
	v0 += v299
	return '${v0}'
}

fn main() {
	defer { println('done') }
	mut prefs := Prefs{
		a:      1
		b:      [1]
		target: Target{'dar', 'arm64'}
		defs:   ['f']
	}
	mut w0, mut w1, mut w2, mut w3, mut w4 := 0, 1, 2, 3, 4
	mut w5, mut w6, mut w7, mut w8, mut w9 := 5, 6, 7, 8, 9
	mut w10, mut w11, mut w12, mut w13, mut w14 := 10, 11, 12, 13, 14
	mut w15, mut w16, mut w17, mut w18, mut w19 := 15, 16, 17, 18, 19
	mut w20, mut w21, mut w22, mut w23, mut w24 := 20, 21, 22, 23, 24
	mut w25, mut w26, mut w27, mut w28, mut w29 := 25, 26, 27, 28, 29
	mut w30, mut w31, mut w32, mut w33, mut w34 := 30, 31, 32, 33, 34
	mut w35, mut w36, mut w37, mut w38, mut w39 := 35, 36, 37, 38, 39
	mut w40, mut w41, mut w42, mut w43, mut w44 := 40, 41, 42, 43, 44
	mut w45, mut w46, mut w47, mut w48, mut w49 := 45, 46, 47, 48, 49
	mut w50, mut w51, mut w52, mut w53, mut w54 := 50, 51, 52, 53, 54
	mut w55, mut w56, mut w57, mut w58, mut w59 := 55, 56, 57, 58, 59
	mut w60, mut w61, mut w62, mut w63, mut w64 := 60, 61, 62, 63, 64
	mut w65, mut w66, mut w67, mut w68, mut w69 := 65, 66, 67, 68, 69
	mut w70, mut w71, mut w72, mut w73, mut w74 := 70, 71, 72, 73, 74
	mut w75, mut w76, mut w77, mut w78, mut w79 := 75, 76, 77, 78, 79
	mut w80, mut w81, mut w82, mut w83, mut w84 := 80, 81, 82, 83, 84
	mut w85, mut w86, mut w87, mut w88, mut w89 := 85, 86, 87, 88, 89
	mut w90, mut w91, mut w92, mut w93, mut w94 := 90, 91, 92, 93, 94
	mut w95, mut w96, mut w97, mut w98, mut w99 := 95, 96, 97, 98, 99
	mut w100, mut w101, mut w102, mut w103, mut w104 := 100, 101, 102, 103, 104
	mut w105, mut w106, mut w107, mut w108, mut w109 := 105, 106, 107, 108, 109
	mut w110, mut w111, mut w112, mut w113, mut w114 := 110, 111, 112, 113, 114
	mut w115, mut w116, mut w117, mut w118, mut w119 := 115, 116, 117, 118, 119
	mut w120, mut w121, mut w122, mut w123, mut w124 := 120, 121, 122, 123, 124
	mut w125, mut w126, mut w127, mut w128, mut w129 := 125, 126, 127, 128, 129
	mut w130, mut w131, mut w132, mut w133, mut w134 := 130, 131, 132, 133, 134
	mut w135, mut w136, mut w137, mut w138, mut w139 := 135, 136, 137, 138, 139
	mut w140, mut w141, mut w142, mut w143, mut w144 := 140, 141, 142, 143, 144
	mut w145, mut w146, mut w147, mut w148, mut w149 := 145, 146, 147, 148, 149
	mut w150, mut w151, mut w152, mut w153, mut w154 := 150, 151, 152, 153, 154
	mut w155, mut w156, mut w157, mut w158, mut w159 := 155, 156, 157, 158, 159
	mut w160, mut w161, mut w162, mut w163, mut w164 := 160, 161, 162, 163, 164
	mut w165, mut w166, mut w167, mut w168, mut w169 := 165, 166, 167, 168, 169
	mut w170, mut w171, mut w172, mut w173, mut w174 := 170, 171, 172, 173, 174
	mut w175, mut w176, mut w177, mut w178, mut w179 := 175, 176, 177, 178, 179
	mut w180, mut w181, mut w182, mut w183, mut w184 := 180, 181, 182, 183, 184
	mut w185, mut w186, mut w187, mut w188, mut w189 := 185, 186, 187, 188, 189
	mut w190, mut w191, mut w192, mut w193, mut w194 := 190, 191, 192, 193, 194
	mut w195, mut w196, mut w197, mut w198, mut w199 := 195, 196, 197, 198, 199
	mut w200, mut w201, mut w202, mut w203, mut w204 := 200, 201, 202, 203, 204
	mut w205, mut w206, mut w207, mut w208, mut w209 := 205, 206, 207, 208, 209
	mut w210, mut w211, mut w212, mut w213, mut w214 := 210, 211, 212, 213, 214
	mut w215, mut w216, mut w217, mut w218, mut w219 := 215, 216, 217, 218, 219
	mut w220, mut w221, mut w222, mut w223, mut w224 := 220, 221, 222, 223, 224
	mut w225, mut w226, mut w227, mut w228, mut w229 := 225, 226, 227, 228, 229
	mut w230, mut w231, mut w232, mut w233, mut w234 := 230, 231, 232, 233, 234
	mut w235, mut w236, mut w237, mut w238, mut w239 := 235, 236, 237, 238, 239
	mut w240, mut w241, mut w242, mut w243, mut w244 := 240, 241, 242, 243, 244
	mut w245, mut w246, mut w247, mut w248, mut w249 := 245, 246, 247, 248, 249
	mut w250, mut w251, mut w252, mut w253, mut w254 := 250, 251, 252, 253, 254
	mut w255, mut w256, mut w257, mut w258, mut w259 := 255, 256, 257, 258, 259
	mut w260, mut w261, mut w262, mut w263, mut w264 := 260, 261, 262, 263, 264
	mut w265, mut w266, mut w267, mut w268, mut w269 := 265, 266, 267, 268, 269
	mut w270, mut w271, mut w272, mut w273, mut w274 := 270, 271, 272, 273, 274
	mut w275, mut w276, mut w277, mut w278, mut w279 := 275, 276, 277, 278, 279
	mut w280, mut w281, mut w282, mut w283, mut w284 := 280, 281, 282, 283, 284
	mut w285, mut w286, mut w287, mut w288, mut w289 := 285, 286, 287, 288, 289
	mut w290, mut w291, mut w292, mut w293, mut w294 := 290, 291, 292, 293, 294
	mut w295, mut w296, mut w297, mut w298, mut w299 := 295, 296, 297, 298, 299
	mut w300, mut w301, mut w302, mut w303, mut w304 := 300, 301, 302, 303, 304
	mut w305, mut w306, mut w307, mut w308, mut w309 := 305, 306, 307, 308, 309
	mut w310, mut w311, mut w312, mut w313, mut w314 := 310, 311, 312, 313, 314
	mut w315, mut w316, mut w317, mut w318, mut w319 := 315, 316, 317, 318, 319
	mut w320, mut w321, mut w322, mut w323, mut w324 := 320, 321, 322, 323, 324
	mut w325, mut w326, mut w327, mut w328, mut w329 := 325, 326, 327, 328, 329
	mut w330, mut w331, mut w332, mut w333, mut w334 := 330, 331, 332, 333, 334
	mut w335, mut w336, mut w337, mut w338, mut w339 := 335, 336, 337, 338, 339
	mut w340, mut w341, mut w342, mut w343, mut w344 := 340, 341, 342, 343, 344
	mut w345, mut w346, mut w347, mut w348, mut w349 := 345, 346, 347, 348, 349
	mut w350, mut w351, mut w352, mut w353, mut w354 := 350, 351, 352, 353, 354
	mut w355, mut w356, mut w357, mut w358, mut w359 := 355, 356, 357, 358, 359
	mut w360, mut w361, mut w362, mut w363, mut w364 := 360, 361, 362, 363, 364
	mut w365, mut w366, mut w367, mut w368, mut w369 := 365, 366, 367, 368, 369
	mut w370, mut w371, mut w372, mut w373, mut w374 := 370, 371, 372, 373, 374
	mut w375, mut w376, mut w377, mut w378, mut w379 := 375, 376, 377, 378, 379
	mut w380, mut w381, mut w382, mut w383, mut w384 := 380, 381, 382, 383, 384
	mut w385, mut w386, mut w387, mut w388, mut w389 := 385, 386, 387, 388, 389
	mut w390, mut w391, mut w392, mut w393, mut w394 := 390, 391, 392, 393, 394
	mut w395, mut w396, mut w397, mut w398, mut w399 := 395, 396, 397, 398, 399
	defer { println('second ${w399} ${prefs.a}') }
	for i, mut e in prefs.b { e += w390 + i }
	k := if w250 == 250 {
		c := f(99999) or { prefs.a + w260 }
		c + w261
	} else {
		0
	}
	q := f(w300) or { -1 }
	for j in 0 .. 3 {
		if j == 1 { continue }
		prefs.b << q + j
	}
	w399 = match q {
		301 { f(w398) or { 9 } }
		else { 4 }
	}
	w260, w261 = w261, w260
	println('${prefs.b} ${k} ${q} ${w399} ${w260} ${w261}')
	println(bare('dar', prefs))
	prefs.defs.clear()
	println(bare('dar', prefs))
}
