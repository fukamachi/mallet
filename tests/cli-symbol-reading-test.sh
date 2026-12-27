#!/bin/sh
# Rules read a docstring, a lambda-list keyword, '::' and a test package as the Lisp reader does.
set -eu
cd "$(dirname "$0")/.."
mallet="${MALLET_TEST_CORE:-$(pwd -P)/bin/mallet}"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
mkdir "$work/.git"
cd "$work"

# check RULE SOURCE LINES: the lines RULE reports, space separated.
check() {
    printf "$2" >case.lisp
    "$mallet" --no-color --none --enable "$1" case.lisp >out 2>&1 || [ $? -eq 1 ]
    got=$(sed -n 's/^  \([0-9]*\):[0-9]* .*/\1/p' out | tr '\n' ' ')
    [ "${got% }" = "$3" ] || { echo "$1 on $2: reported '${got% }', expected '$3'"; cat out; exit 1; }
}

check missing-docstring:exported-only=false '(defun a (x) x (print x))\n' 1
check missing-docstring:exported-only=false "(defun a (x) 'x (print x))\n" 1
check missing-docstring:exported-only=false '(defun a (x) :x (print x))\n(defun b (x) "Doc: x." x)\n' 1
check missing-struct-docstring:exported-only=false '(defstruct point "Coordinates: x and y." x y)\n' ''
check missing-struct-docstring:exported-only=false '(defstruct point x y)\n(defstruct q cl:t)\n' '1 2'
check mixed-optional-and-key '(defun f (|&optional| |&key|) (list |&optional| |&key|))\n' ''
check no-allow-other-keys '(defun f (|&allow-other-keys|) |&allow-other-keys|)\n' ''
check mixed-optional-and-key '(defun f (&optional a &key b) (list a b))\n(defun g (|&OPTIONAL| a &KEY b) (list a b))\n' '1 2'
check no-allow-other-keys '(defun f (&key a &Allow-Other-Keys) a)\n' 1
check double-colon-access '(defpackage #:|foo:| (:export #:bar))\n(foo\\::bar)\n' ''
check double-colon-access '(foo:\\:bar)\n(|a::b|)\n(foo::bar)\n' 3
check double-colon-access '(defpackage #:app (:use #:cl))\n(in-package #:app)\n(foo::bar)\n(defpackage #:app/tests (:use #:cl #:rove))\n' 3
check double-colon-access '(defpackage #:app (:use #:cl))\n(defpackage #:app/tests (:use #:cl #:rove))\n(in-package #:app/tests)\n(foo::bar)\n(in-package #:app)\n(foo::baz)\n' 6
check double-colon-access '(defpackage #:app/tests (:use #:cl #:rove))\n(foo::bar)\n(in-package #:app/tests)\n(foo::baz)\n' ''
check double-colon-access '(defpackage #:app/tests (:use #:cl #:rove))\n(foo::bar)\n' ''
check missing-variable-docstring:exported-only=false '(defvar *a* 1 doc)\n(defparameter *b* 2 doc)\n(defvar *c* 3 "Doc: c.")\n' '1 2'
check missing-docstring:exported-only=false '(defgeneric a (x) (:documentation doc))\n(defgeneric b (x) (:documentation "B."))\n' 1
# The exemption stays unless the package in effect is surely no test package.
pk='(defpackage #:app (:use #:cl))\n(defpackage #:a/t (:use #:cl #:rove) (:nicknames #:at))\n'
for here in '(in-package #:at)' '(in-package "A/T")' '(in-package #:a/t)'; do
    check double-colon-access "$pk(in-package #:app)\n$here\n(foo::bar)\n" ''
done
for here in '(eval-when (:execute) (in-package #:a/t))' '#+sbcl (in-package #:a/t)' '(in-package #.name)'; do
    check double-colon-access "$pk(in-package #:app)\n$here\n(foo::bar)\n" ''
done
check double-colon-access "$pk(defpackage #:a/t2 (:use #:cl #:a/t))\n(in-package #:a/t2)\n(foo::bar)\n" ''
check double-colon-access "$pk(in-package \"APP\")\n(foo::bar)\n" 4
check missing-package-docstring '(defpackage #:a (:documentation doc))\n(defpackage #:b (:documentation ""))\n' 1
check double-colon-access '(defpackage #:tests (:use #:cl #:rove))\n(defpackage #:app (keyword:use #:cl #:tests))\n(in-package #:app)\n(foo::bar)\n' ''
check double-colon-access '(|defpackage| #:app (:use #:cl))\n(defpackage #:tests (:use #:cl #:rove))\n(in-package #:app)\n(foo::bar)\n' ''
check double-colon-access '(defpackage #:tests (:use #:cl #:rove))\n(defpackage #:app (:shadowing-import-from #:tests #:foo))\n(in-package #:app)\n(foo::bar)\n' ''
echo ok
