#!/bin/sh

# test if sbcl is installed
# test if rlwrap is installed

curl -O https://beta.quicklisp.org/quicklisp.lisp

sbcl --load quicklisp.lisp
* (quicklisp-quickstart:install)
* (ql:add-to-init-file)
<ENTER>

cd ~/quicklisp/local-projects
ln -s /home/tom/src/barium .
ln -s /home/tom/src/cl-opengl .
ln -s /home/tom/src/cl-xcb-xlib .

rlwrap sbcl
* (ql:quickload :barium-test)
* (ba-test:test-menu)
