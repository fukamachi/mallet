#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
mallet="${MALLET_TEST_CORE:-$(pwd -P)/bin/mallet}"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
: >"$work/qlfile"

check() {
    printf '%b' "$2" >"$work/input.lisp"
    (cd "$work" && "$mallet" --no-color --none --enable "$1" input.lisp >out 2>&1) || [ $? -eq 1 ]
    got=$(sed -n "s/.*Function '\([^']*\)' \(.*\) (max.*/\1 \2/p" "$work/out" | LC_ALL=C sort)
    want=$(printf '%b' "$3" | LC_ALL=C sort)
    [ "$got" = "$want" ] || {
        printf '%s on %s\nwanted:\n%s\ngot:\n%s\n' "$1" "$2" "$want" "$got"; exit 1; }
}
len='function-length:max=0'
lines() { printf '%s is %s lines' "$1" "$2"; }

check $len '(defun f ()\n (live))' "$(lines f 2)"
for feature in '#+(or)' '#+nil' '#-(and)' '#+NIL' '#+ (or)' '#+(and (or))'; do
    check $len "(defun f ()\n $feature (dead)\n (live))" "$(lines f 2)"
    check $len "(defun f ()\n $feature\n (dead\n  1\n  2)\n (live))" "$(lines f 2)"
    check $len "(defun f ()\n $feature (dead\n\n  ;; gone\n  )\n (live))" "$(lines f 2)"
done
check $len '(defun f ()\n (list #+nil dead\n  1))' "$(lines f 3)"
check $len '(defun f ()\n #+nil (dead) (live)\n (live))' "$(lines f 3)"
check $len '(defun f ()\n (list #+nil (dead\n  ) 1))' "$(lines f 3)"
check $len '(defun f ()\n #+sbcl\n (live)\n (live))' "$(lines f 4)"
check $len '(defun f ()\n #-(or)\n (live)\n (live))' "$(lines f 4)"

ratio='comment-ratio:max=0,min-lines=0'
for dead in '#+(or) (dead)' '#+(or)\n (dead\n  1\n  2)'; do
    check $ratio "(defun f ()\n ;; note\n $dead\n (live))" \
        'f has comment ratio of 0.33'
done
check $len '(defun f ()\n (live)\n #+(or)\n (dead))' "$(lines f 2)"
check $len '(defun f ()\n (live)\n #+nil (dead)) ; end' "$(lines f 2)"
check $len '(defun f ()\n #| note |# #+nil (dead)\n #+nil (dead) #| note |# (live)\n (live))' "$(lines f 3)"
check $len '(defun f ()\n (live)\n #-(or)\n (live))' "$(lines f 4)"
check $len '(defun f ()\n #+sbcl\n #-sbcl\n (dead)\n (live))' "$(lines f 2)"
check $len '(defun f ()\n ;; note\n #+nil (dead) #| outer #| nested |# |# (live)\n (live))' "$(lines f 3)"
check $ratio '(defun f ()\n ;; note\n #+nil (dead) #| outer #| nested |# |# (live)\n (live))' 'f has comment ratio of 0.25'
check $len '(defun f ()\n (list 1\n  #+nil 2\n  )\n (values))' "$(lines f 3)"
check $ratio '(defun f ()\n ;; note\n (list 1\n  #+nil 2\n  )\n (values))' 'f has comment ratio of 0.25'
check $len '(defun f ()\n (list (list 1\n  #+nil 2\n  )\n  )\n (values))' "$(lines f 3)"
check $len '(defun f ()\n (list 1\n  #+nil 2\n  ) (values)\n (values))' "$(lines f 4)"
check $len '(defun f ()\n (list 1\n  #+sbcl 2\n  )\n (values))' "$(lines f 5)"
