#!/bin/sh
# native.sh <root> <dir> <main.o> <input>...: print the objects to link for the C inputs of a V program.
# An input without a built object is compiled into <dir> from the .c or .h file beside it. A header can
# define static functions. Those that main.o needs become external; nm finds them, nothing parses C.
set -eu
root=$1 dir=$2 main=$3
shift 3
n=0
for input in "$@"; do
	base=${input%.*}
	source=
	for suffix in c h; do
		[ -n "$source" ] || [ ! -f "$base.$suffix" ] || source=$base.$suffix
	done
	if [ -f "$input" ] || [ "${input##*.}" != o ] || [ -z "$source" ]; then
		printf '%s\n' "$input"
		continue
	fi
	n=$((n + 1))
	object=$dir/native$n.o
	compile() {
		xcrun clang -arch arm64 -mmacosx-version-min=11.0 -w -I "$root/thirdparty/tcc/include" \
			-I "$(dirname "$source")" -x c -c "$@" -o "$object" >&2
	}
	compile -O0 -Xclang -femit-all-decls "$source"
	xcrun nm -u "$main" | sort -u > "$dir/undefined"
	local=$(xcrun nm "$object" | awk '$2 == "t" { print $3 }' | sort -u | comm -12 - "$dir/undefined")
	if [ -n "$local" ]; then
		{
			printf '#include "%s"\n' "$source"
			for name in $local; do
				printf '__asm__(".globl %s");\nvoid *vgpu_keep%s(void) { return (void *)%s; }\n' \
					"$name" "$name" "${name#_}"
			done
		} > "$dir/native$n.c"
		compile -O2 "$dir/native$n.c"
	else
		compile -O2 "$source"
	fi
	printf '%s\n' "$object"
done
