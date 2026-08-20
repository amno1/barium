#!/bin/sh

build()
{
    echo
    echo
    echo ";;;; Building $1"
    ccl <<EOF
(require :uiop)
(load "~/.ccl-init.lisp")
(ql:quickload :barium-demo)

(setf uiop:*image-entry-point* #'barium-demo:$1)
(uiop:dump-image "$1.ccl" :executable t)
EOF
}

if [ ! -z "$1" ]
then
    build "$1"
    exit 0
fi

PROGRAMS="bmi-calculator chatroom molview tonegen"

for PROGRAM in $PROGRAMS
do
    build $PROGRAM
done
