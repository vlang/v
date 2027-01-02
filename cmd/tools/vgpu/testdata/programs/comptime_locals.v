// More locals than most functions have need a larger frame.
fn many(n int, text string) int {
	v0, v1, v2, v3, v4, v5, v6, v7 := n + 0, n + 1, n + 2, n + 3, n + 4, n + 5, n + 6, n + 7
	v8, v9, v10, v11, v12, v13, v14, v15 := n + 8, n + 9, n + 10, n + 11, n + 12, n + 13, n + 14, n + 15
	v16, v17, v18, v19, v20, v21, v22, v23 := n + 16, n + 17, n + 18, n + 19, n + 20, n + 21, n + 22, n + 23
	v24, v25, v26, v27, v28, v29, v30, v31 := n + 24, n + 25, n + 26, n + 27, n + 28, n + 29, n + 30, n + 31
	v32, v33, v34, v35, v36, v37, v38, v39 := n + 32, n + 33, n + 34, n + 35, n + 36, n + 37, n + 38, n + 39
	if n > 196 {
		return v39 + text.len
	}
	v40, v41, v42, v43, v44, v45, v46, v47 := n + 40, n + 41, n + 42, n + 43, n + 44, n + 45, n + 46, n + 47
	v48, v49, v50, v51, v52, v53, v54, v55 := n + 48, n + 49, n + 50, n + 51, n + 52, n + 53, n + 54, n + 55
	v56, v57, v58, v59, v60, v61, v62, v63 := n + 56, n + 57, n + 58, n + 59, n + 60, n + 61, n + 62, n + 63
	v64, v65, v66, v67, v68, v69, v70, v71 := n + 64, n + 65, n + 66, n + 67, n + 68, n + 69, n + 70, n + 71
	v72, v73, v74, v75, v76, v77, v78, v79 := n + 72, n + 73, n + 74, n + 75, n + 76, n + 77, n + 78, n + 79
	if n > 191 {
		return v79 + text.len
	}
	v80, v81, v82, v83, v84, v85, v86, v87 := n + 80, n + 81, n + 82, n + 83, n + 84, n + 85, n + 86, n + 87
	v88, v89, v90, v91, v92, v93, v94, v95 := n + 88, n + 89, n + 90, n + 91, n + 92, n + 93, n + 94, n + 95
	v96, v97, v98, v99, v100, v101, v102, v103 := n + 96, n + 97, n + 98, n + 99, n + 100, n + 101, n + 102, n + 103
	v104, v105, v106, v107, v108, v109, v110, v111 := n + 104, n + 105, n + 106, n + 107, n + 108, n + 109, n + 110, n + 111
	mut sum := 0
	for i in 0 .. 3 {
		if i == 1 {
			continue
		}
		sum += v0 + v1 + v2 + v3 + v4 + v5 + v6 + v7
		sum += v8 + v9 + v10 + v11 + v12 + v13 + v14 + v15
		sum += v16 + v17 + v18 + v19 + v20 + v21 + v22 + v23
		sum += v24 + v25 + v26 + v27 + v28 + v29 + v30 + v31
		sum += v32 + v33 + v34 + v35 + v36 + v37 + v38 + v39
		sum += v40 + v41 + v42 + v43 + v44 + v45 + v46 + v47
		sum += v48 + v49 + v50 + v51 + v52 + v53 + v54 + v55
		sum += v56 + v57 + v58 + v59 + v60 + v61 + v62 + v63
		sum += v64 + v65 + v66 + v67 + v68 + v69 + v70 + v71
		sum += v72 + v73 + v74 + v75 + v76 + v77 + v78 + v79
		sum += v80 + v81 + v82 + v83 + v84 + v85 + v86 + v87
		sum += v88 + v89 + v90 + v91 + v92 + v93 + v94 + v95
		sum += v96 + v97 + v98 + v99 + v100 + v101 + v102 + v103
		sum += v104 + v105 + v106 + v107 + v108 + v109 + v110 + v111
	}
	return if n > 0 { many(n - 1, text) + sum } else { sum }
}

fn main() {
	println(many(0, 'a'))
	println(many(3, 'a'))
	println(many(194, 'four'))
	println(many(199, 'four'))
}
