#!/bin/bash
# --diff-base reports only the violations on lines changed since the base ref.

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
PROJECT_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"
CLI="$PROJECT_DIR/bin/mallet"

RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m'

TESTS_RUN=0
TESTS_PASSED=0
TESTS_FAILED=0

pass() {
    TESTS_PASSED=$((TESTS_PASSED + 1))
    echo -e "  ${GREEN}PASS${NC}: $1"
}

fail() {
    TESTS_FAILED=$((TESTS_FAILED + 1))
    echo -e "  ${RED}FAIL${NC}: $1"
    if [ -n "$2" ]; then
        echo "        $2"
    fi
}

run_test() {
    TESTS_RUN=$((TESTS_RUN + 1))
    echo "Test $TESTS_RUN: $1"
}

echo "========================================"
echo "Mallet CLI --diff-base Tests"
echo "========================================"
echo ""

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

git_in() {
    git -C "$WORK" -c user.name=test -c user.email=test@example.com "$@"
}

LONG_OLD="(defun old-function-with-a-long-name () (list 1 2 3))"
LONG_NEW="(defun new-function-with-a-long-name () (list 4 5 6))"

git_in init -q -b main
echo '(:mallet-config (:extends :none) (:enable :line-length :max 30))' > "$WORK/.mallet.lisp"
printf '%s\n' "$LONG_OLD" > "$WORK/a.lisp"
git_in add .
git_in commit -q -m base
git_in switch -q -c topic
printf '%s\n%s\n' "$LONG_OLD" "$LONG_NEW" > "$WORK/a.lisp"
git_in commit -q -am change

run_test "without --diff-base, the old violation is reported too"
OUTPUT=$("$CLI" --format line "$WORK/a.lisp" 2>/dev/null || true)
if [ "$(echo "$OUTPUT" | grep -c 'line-length')" = "2" ]; then
    pass "both lines reported"
else
    fail "expected 2 violations" "$OUTPUT"
fi

run_test "with --diff-base, only the line the branch added is reported"
EXIT_CODE=0
OUTPUT=$("$CLI" --fail-on info --diff-base main --format line "$WORK/a.lisp" 2>/dev/null) || EXIT_CODE=$?
if [ "$EXIT_CODE" = "1" ] && echo "$OUTPUT" | grep -q 'a.lisp:2:' && ! echo "$OUTPUT" | grep -q 'a.lisp:1:'; then
    pass "only line 2 reported, exit 1"
else
    fail "expected only line 2 and exit 1 (got exit $EXIT_CODE)" "$OUTPUT"
fi

run_test "commits that reached the base after the branch left it do not count"
git_in switch -q main
printf '%s\n' "(defun b () 1)" > "$WORK/b.lisp"
git_in add b.lisp
git_in commit -q -m "later on main"
git_in switch -q topic
EXIT_CODE=0
OUTPUT=$("$CLI" --fail-on info --diff-base main --format line "$WORK/a.lisp" 2>/dev/null) || EXIT_CODE=$?
if [ "$EXIT_CODE" = "1" ] && echo "$OUTPUT" | grep -q 'a.lisp:2:'; then
    pass "line 2 still reported against the merge base"
else
    fail "expected line 2 against the merge base (got exit $EXIT_CODE)" "$OUTPUT"
fi

run_test "an uncommitted change counts"
printf '%s\n%s\n%s\n' "$LONG_OLD" "$LONG_NEW" "$LONG_NEW" > "$WORK/a.lisp"
OUTPUT=$("$CLI" --fail-on info --diff-base main --format line "$WORK/a.lisp" 2>/dev/null || true)
if echo "$OUTPUT" | grep -q 'a.lisp:3:'; then
    pass "uncommitted line 3 reported"
else
    fail "expected line 3" "$OUTPUT"
fi
git_in checkout -q a.lisp

run_test "a file the branch did not touch reports nothing"
printf '%s\n' "$LONG_OLD" > "$WORK/c.lisp"
git_in add c.lisp
git_in commit -q -m "c on topic"
git_in switch -q main
git_in merge -q --no-edit topic
git_in switch -q topic
EXIT_CODE=0
OUTPUT=$("$CLI" --fail-on info --diff-base main --format line "$WORK/c.lisp" 2>/dev/null) || EXIT_CODE=$?
if [ "$EXIT_CODE" = "0" ] && ! echo "$OUTPUT" | grep -q 'line-length'; then
    pass "no violation and exit 0 for an untouched file"
else
    fail "expected exit 0 (got $EXIT_CODE)" "$OUTPUT"
fi

run_test "an untracked file is reported in full"
printf '%s\n%s\n' "$LONG_OLD" "$LONG_NEW" > "$WORK/new.lisp"
OUTPUT=$("$CLI" --fail-on info --diff-base main --format line "$WORK/new.lisp" 2>/dev/null || true)
if [ "$(echo "$OUTPUT" | grep -c 'line-length')" = "2" ]; then
    pass "both lines of the untracked file reported"
else
    fail "expected 2 violations" "$OUTPUT"
fi
rm -f "$WORK/new.lisp"

run_test "an unknown ref is a usage error (exit 3)"
EXIT_CODE=0
OUTPUT=$("$CLI" --diff-base no-such-ref "$WORK/a.lisp" 2>&1) || EXIT_CODE=$?
if [ "$EXIT_CODE" = "3" ] && echo "$OUTPUT" | grep -q -- '--diff-base no-such-ref'; then
    pass "exit 3 with the ref in the message"
else
    fail "expected exit 3 (got $EXIT_CODE)" "$OUTPUT"
fi

run_test "--diff-base without a value is a usage error (exit 3)"
EXIT_CODE=0
OUTPUT=$("$CLI" --diff-base 2>&1) || EXIT_CODE=$?
if [ "$EXIT_CODE" = "3" ]; then
    pass "exit 3"
else
    fail "expected exit 3 (got $EXIT_CODE)" "$OUTPUT"
fi

echo ""
echo "========================================"
echo "Tests run: $TESTS_RUN, passed: $TESTS_PASSED, failed: $TESTS_FAILED"
echo "========================================"
[ "$TESTS_FAILED" = "0" ]
