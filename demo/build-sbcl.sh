#!/bin/sh

build()
{
    echo
    echo
    echo ";;;; Building $1"
    sbcl <<EOF
(require :uiop)
(load "~/.sbclrc")
(ql:quickload :barium-demo)

(setf uiop:*image-entry-point* #'barium-demo:$1)
(uiop:dump-image "$1.sbcl" :executable t :compression 9)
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
