#!/bin/sh
# Check aggregate coverage and failure reporting without running the OpenBSD workloads.
set -eu
repo=$(CDPATH= cd "$(dirname "$0")/.." && pwd -P)
vexe=${VEXE:-"$repo/v"}
work=$(mktemp -d "${TMPDIR:-/tmp}/v-openbsd-ci.XXXXXX")
trap 'rm -rf "$work"' EXIT
"$vexe" -skip-running -o "$work/runner" "$repo/ci/openbsd_ci.vsh"

checkout="$work/checkout with spaces"
mkdir -p "$checkout/cmd/tools/fast" "$work/bin"
# The OS information is irrelevant to these local runner checks.
for tool in sysctl git; do
    printf '#!/bin/sh\nexit 0\n' > "$work/bin/$tool"
    chmod +x "$work/bin/$tool"
done
cat > "$work/fake v" <<'MOCK'
#!/bin/sh
set -eu
[ "$VJOBS" = 1 ] || exit 91
[ "$VFLAGS" = '-cc clang' ] || exit 92
record() {
    printf '%s\n' "$1" >> "$EVENTS"
    case ",$FAIL_TASKS," in *,"$1",*) exit 7 ;; esac
}
case "$*" in
    doctor) record v_doctor ;;
    '-cg -cstrict -o vstrict1 cmd/v')
        record build_v_with_prealloc
        cp "$0" vstrict1 ;;
    '-o vprealloc -prealloc cmd/v') cp "$0" vprealloc ;;
    'run examples/hello_world.v') ;;
    '-o v3 cmd/v') cp "$0" v3 ;;
    '-o v4 cmd/v') cp "$0" v4 ;;
    '-d debug_malloc -d debug_realloc -o vdebug1 cmd/v') ;;
    # The prealloc test groups run with the flags each one needs.
    '-prealloc -gc none'*) ;;
    cmd/tools/test_if_v_test_system_works.v)
        record verify_v_test_works
        printf '#!/bin/sh\nexit 0\n' > cmd/tools/test_if_v_test_system_works
        chmod +x cmd/tools/test_if_v_test_system_works ;;
    '-o fast .') record build_fast_script ;;
    '-silent test vlib/math') record check_math ;;
    '-silent -d pure_v_math -exclude @vlib/math/*.c.v test vlib/math') ;;
    '-silent test vlib/compress') record check_compress ;;
    'test vlib/v/slow_tests/assembly') record test_inline_assembly ;;
    '-silent test-self')
        [ "$VTEST_JUST_ESSENTIAL" = 1 ] || exit 93
        [ "$VTEST_RUN_TIMEOUT" = 1800 ] || exit 95
        record run_essential_tests ;;
    '-silent test cmd/tools/vwatch_stdin_test.v') record test_vwatch_stdin ;;
    '-W build-examples') record build_examples ;;
    *) echo "Unexpected compiler invocation: $*" >&2; exit 94 ;;
esac
MOCK
chmod +x "$work/fake v"
sed -n '/^const all_tasks = {/,/^}/p' "$repo/ci/openbsd_ci.vsh" |
    sed -n "s/^[[:space:]]*'\([^']*\)'.*/\1/p" > "$work/expected"
[ -s "$work/expected" ]

for failures in '' check_math,run_essential_tests; do
    : > "$work/events"
    status=0
    (cd "$checkout" && GITHUB_JOB=clang-openbsd VFLAGS='-cc clang' VJOBS=8 \
        PATH="$work/bin:$PATH" V_CI_VEXE="$work/fake v" EVENTS="$work/events" \
        FAIL_TASKS="$failures" "$work/runner" all) > "$work/output" 2>&1 || status=$?
    expected_status=0
    [ -z "$failures" ] || expected_status=1
    if [ "$status" -ne "$expected_status" ] || ! cmp "$work/expected" "$work/events"; then
        cat "$work/output"
        exit 1
    fi
    if [ -n "$failures" ]; then
        grep -F "2 task(s) failed: ['check_math', 'run_essential_tests']" "$work/output"
    fi
done
echo 'OpenBSD aggregate task coverage, direct execution and failure reporting passed'
