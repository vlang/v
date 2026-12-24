#!/usr/bin/env bash

set -e

phase="${1-all}"
if [[ $# -gt 1 ]] || [[ "$phase" != all && "$phase" != tests && "$phase" != examples ]]; then
	printf 'Usage: %s [all|tests|examples]\n' "$0" >&2
	exit 2
fi

function show() {
	printf "\u001b[35m$1\u001b[0m\n"
}

# compile_examples compiles all V files of a folder, with three compilers side by side. Each uses
# one CPU (VJOBS=1), and the smallest runner has three.
function compile_examples() {
	local groups=3 group_index logs file i status=0
	local examples=() group=() pids=()
	while IFS= read -r file; do
		examples+=("$file")
	done < <(find "$1" -name '*.v' | LC_ALL=C sort)
	if [[ ${#examples[@]} -le $groups ]]; then
		echo "Too few examples in $1: ${#examples[@]}" >&2
		return 1
	fi
	# The first one fills the module cache for the others.
	v should-compile-all "${examples[0]}"
	logs=$(mktemp -d)
	for ((group_index = 0; group_index < groups; group_index++)); do
		group=()
		for ((i = 1 + group_index; i < ${#examples[@]}; i += groups)); do
			group+=("${examples[i]}")
		done
		v should-compile-all "${group[@]}" >"$logs/$group_index" 2>&1 &
		pids+=("$!")
	done
	for group_index in "${!pids[@]}"; do
		wait "${pids[group_index]}" || status=$?
		printf '::group::Examples, part %s of %s\n' "$((group_index + 1))" "$groups"
		cat "$logs/$group_index"
		echo '::endgroup::'
	done
	rm -rf "$logs"
	return "$status"
}

rm -rf ~/.vmodules/gui/ ~/.vmodules/vglyph/

export VJOBS=1
show "Clone https://github.com/vlang/vglyph"
v retry -- git clone --filter=blob:none --quiet https://github.com/vlang/vglyph ~/.vmodules/vglyph/
show "Use latest vlang/vglyph commit"
git -C ~/.vmodules/vglyph/ log -1 --oneline
show "Clone https://github.com/vlang/gui"
v retry -- git clone --filter=blob:none --quiet https://github.com/vlang/gui ~/.vmodules/gui/
show "Use latest vlang/gui commit"
git -C ~/.vmodules/gui/ log -1 --oneline
# Remove once vlang/gui no longer returns null references from safe functions.
gui_patch="$(cd "$(dirname "$0")/.." && pwd)/gui_current_v.patch"
if git -C ~/.vmodules/gui/ apply --check "$gui_patch"; then
	show "Apply $gui_patch"
	git -C ~/.vmodules/gui/ apply "$gui_patch"
else
	git -C ~/.vmodules/gui/ apply --reverse --check "$gui_patch"
fi
if [[ "$(uname)" == 'Darwin' ]]; then
	export VFLAGS="${VFLAGS:-} -cc clang"
fi
if [[ "$phase" != examples ]]; then
	show "Check module for syntax and semantic errors"
	v -shared -check ~/.vmodules/gui
	show "Execute Tests"
	v test ~/.vmodules/gui/
fi
if [[ "$phase" != tests ]]; then
	show "Compile Examples"
	compile_examples ~/.vmodules/gui/examples
fi
rm -rf ~/.vmodules/gui/ ~/.vmodules/vglyph/
