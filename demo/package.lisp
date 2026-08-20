;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(defpackage :barium-demo
  (:use #:cl)
  (:local-nicknames (:ba :barium)
                    (:base :barium-base))
  (:export
   #:bmi-calculator
   #:chatroom
   #:molview
   #:tonegen))
