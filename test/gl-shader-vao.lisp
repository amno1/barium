;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

;; Adapted from the cl-opengl shader-vao demo

(in-package #:barium-test)

(defvar *shader-vao-vertex-program*
  "#version 330

// The location is 0 because that's the vertex attribute we associate with vertex positions.
layout (location = 0) in vec3 in_Position;

uniform mat4 projectionMatrix;
uniform float angle;

// This is interpolated and used in the fragment shader.
smooth out vec2 pos;

void main()
{
  mat2 rotationMatrix = mat2(cos(angle), sin(angle), -sin(angle), cos(angle));
  float scaleFactor = 1.0 + 0.5 * sin(1.75 * angle);
  vec2 vertPos = scaleFactor * rotationMatrix * in_Position.xy;
  pos = vertPos * 5.0;

  gl_Position = projectionMatrix * vec4(vertPos, 0.0, 1.0);
}
")

(defvar *shader-vao-fragment-program*
  "#version 330

out vec4 out_Color;
smooth in vec2 pos;

uniform float angle;

void main()
{
  mat2 rotationMatrix = mat2( cos(angle), sin(angle), -sin(angle), cos(angle) );
  vec2 rpos = mod(rotationMatrix * pos, 2.0 );

  if ((rpos.x > 1.0 && rpos.y > 1.0 ) || (rpos.x < 1.0 && rpos.y < 1.0))
    out_Color = vec4(0.1, 0.1, 0.1, 1.0);
  else
    out_Color = vec4(0.5, 0.5, 0.7, 1.0);
}
")

(defclass shader-vao ()
  ((vbuff :accessor vertex-buffer)
   (ibuff :accessor index-buffer)
   (vs :accessor vertex-shader)
   (fs :accessor fragment-shader)
   (va :accessor vertex-array)
   (program :accessor program)
   (angle :accessor angle :initform 0.0)))

;;; First, we create buffers for our vertex and index
;;; data. Then, we create the vertex array object that we actually use
;;; for rendering directly. Finally, we load the shader objects.
(defmethod init ((w shader-vao))
  ;; An array buffer can be used to store vertex position, colors,
  ;; normals, or other data. We need to allocate an GL array, copy the
  ;; data to the array, and tell OpenGL that the buffers data comes
  ;; from this GL array. Like most OpenGL state objects, we bind the
  ;; buffer before we can make changes to its state.
  (unless (gl::features-present-p (>= :glsl-version 3.3))
    (error "GLSL version 3.3 or above is required"))
  (let ((buffers (gl:gen-buffers 2)))
    (setf (vertex-buffer w) (elt buffers 0)
          (index-buffer w) (elt buffers 1)))
  (gl:bind-buffer :array-buffer (vertex-buffer w))
  (let ((arr (gl:alloc-gl-array :float 12))
        (verts #(-0.5 -0.5 0.0
                 -0.5 0.5 0.0
                 0.5 -0.5 0.0
                 0.5 0.5 0.0)))
    (dotimes (i (length verts))
      (setf (gl:glaref arr i) (aref verts i)))
    (gl:buffer-data :array-buffer :static-draw arr)
    (gl:free-gl-array arr))

  ;; 0 is always reserved as an unbound object.
  (gl:bind-buffer :array-buffer 0)

  ;; An element array buffer stores vertex indices. We fill it in the
  ;; same way as an array buffer.
  (gl:bind-buffer :element-array-buffer (index-buffer w))
  (let ((arr (gl:alloc-gl-array :unsigned-short 6))
        (indexes #(0 2 1 1 2 3)))
    (dotimes (i (length indexes))
      (setf (gl:glaref arr i) (aref indexes i)))
    (gl:buffer-data :element-array-buffer :static-draw arr)
    (gl:free-gl-array arr))
  (gl:bind-buffer :element-array-buffer 0)

  ;; Vertex array objects manage which vertex attributes are
  ;; associated with which data buffers.
  (setf (vertex-array w) (gl:gen-vertex-array))
  (gl:bind-vertex-array (vertex-array w))

  ;; To associate our VBO data with this VAO, we bind it, specify
  ;; which vertex attribute we want to associate it with, and specify
  ;; where the data comes from.
  (gl:bind-buffer :array-buffer (vertex-buffer w))
  ;; In this program, we use attribute 0 for position. If you had
  ;; per-vertex normals, you could use a different attribute for those
  ;; as well.
  (gl:enable-vertex-attrib-array 0)
  ;; Using a null pointer as the data source indicates that we want
  ;; the vertex data to come from the currently bound array-buffer.
  (gl:vertex-attrib-pointer 0 3 :float nil 0 (cffi:null-pointer))

  ;; To associate an element array with this VAO, all we need to do is
  ;; bind the element array buffer we want to use.
  (gl:bind-buffer :element-array-buffer (index-buffer w))

  ;; Once we're done, we can unbind the VAO, and rebind it when we want to render it.
  (gl:bind-vertex-array 0)

  ;; A program object is a collection of shader objects to be used
  ;; together in a single pipeline for rendering objects. To create a
  ;; program, you first create the individual shaders. Then you attach
  ;; the shaders to the program and link the program together.
  (let ((vs (gl:create-shader :vertex-shader))
        (fs (gl:create-shader :fragment-shader)))
    (setf (vertex-shader w) vs)
    (setf (fragment-shader w) fs)
    (gl:shader-source vs *shader-vao-vertex-program*)
    (gl:compile-shader vs)
    (gl:shader-source fs *shader-vao-fragment-program*)
    (gl:compile-shader fs)
    ;; If the shader doesn't compile, you can print errors with:
    ;; (print (gl:get-shader-info-log vs))
    ;; (print (gl:get-shader-info-log fs))

    (setf (program w) (gl:create-program))
    ;; You can attach the same shader to multiple different programs.
    (gl:attach-shader (program w) vs)
    (gl:attach-shader (program w) fs)
    ;; Don't forget to link the program after attaching the
    ;; shaders. This step actually puts the attached shader together
    ;; to form the program.
    (gl:link-program (program w))
    ;; If we want to render using this program object, or add
    ;; uniforms, we need to use the program. This is similar to
    ;; binding a buffer.
    (gl:use-program (program w))))

(defmethod tick ((w shader-vao))
  (when (slot-boundp w 'program)
    (let ((seconds-per-revolution 6))
      (incf (angle w)
            (/ (* 2 pi) (* *frames-per-second* seconds-per-revolution))))
    (gl:uniformf (gl:get-uniform-location (program w) "angle") (angle w))))

(defmethod display ((w shader-vao))
  (when (slot-boundp w 'program)
    (gl:clear-color 0.0 0.0 0.2 1.0)
    (gl:clear :color-buffer-bit :depth-buffer-bit)

    ;; Since we never use any other program object, this is unnecessary
    ;; in this program. Typically, though, you'll have multiple program
    ;; objects, so you'll need to 'use' each one to activate it.
    (gl:use-program (program w))
    (gl:bind-vertex-array (vertex-array w))

    ;; This call actually does the rendering. The vertex data comes from
    ;; the currently-bound VAO. If the input array is null, the indices
    ;; will be taken from the element array buffer bound in the current
    ;; VAO.
    (gl:draw-elements :triangles
                      (gl:make-null-gl-array :unsigned-short)
                      :count 6)))

(defmethod reshape ((w shader-vao) width height)
  (gl:viewport 0 0 width height)
  (gl:matrix-mode :projection)
  (gl:load-identity)
  ;; Ensure that projection matrix ratio always matches the window size ratio,
  ;; so the polygon will always look square.
  (let ((right (max (float (/ width height)) 1.0))
        (top (max (float (/ height width)) 1.0)))
    (glu:ortho-2d (- right) right (- top) top))
  (when (program w)
    (let ((proj-mat (gl:get-float :projection-matrix))
          (loc (gl:get-uniform-location (program w) "projectionMatrix")))
      (gl:uniform-matrix loc 4 (vector proj-mat))))
  (gl:matrix-mode :modelview)
  (gl:load-identity))

(defmethod fini ((w shader-vao))
  ;; Note: It doesn't matter whether we delete the program or the
  ;; linked shaders first. If a shader is linked to a program, the
  ;; shader isn't destroyed until after the program is
  ;; destroyed. Similarly, if the program is destroyed, the shaders
  ;; are detached.
  (when (slot-boundp w 'vs)
    (gl:delete-shader (vertex-shader w))
    (slot-makunbound w 'vs))
  (when (slot-boundp w 'fs)
    (gl:delete-shader (fragment-shader w))
    (slot-makunbound w 'fs))
  (when (slot-boundp w 'program)
    (gl:delete-program (program w))
    (slot-makunbound w 'program))

  (when (slot-boundp w 'vbuff)
    (gl:delete-buffers (list (vertex-buffer w) (index-buffer w)))
    (slot-makunbound w 'vbuff))
  (when (slot-boundp w 'va)
    (gl:delete-vertex-arrays (list (vertex-array w)))
    (slot-makunbound w 'va)))

(define-barium-test test-gl-shader-vao ()
  (with-objects ()
      ((win window :width 300 :height 335
                   :title "gl-shader-vao | Barium test" :background #x000033)
       (gl-area gl-area :parent win)
       (sv shader-vao)
       (refresh base:periodic-lambda
                :interval (/ 1 *frames-per-second*)
                :lambda (lambda ()
                          (gl-make-current gl-area)
                          (tick sv)
                          (redraw gl-area)
                          nil))
       (close button :parent win :text "Close"))

    (grid-pack win :columns 1 gl-area close)
    (grid-col-configure win 1 :weight 1)
    (grid-row-configure win 1 :weight 1)

    (with-event (gl-area resize-event (width height))
      (reshape sv width height))

    (with-signal gl-area :draw
      (display sv))

    (with-event (gl-area map-notify-event ())
      (init sv)
      (add-event-source refresh))

    (with-event (gl-area destroy-notify-event ())
      (remove-event-source refresh))

    (with-signal close :clicked
      (close-window win))

    (with-signal win :close
      (gl-make-current gl-area)
      (fini sv))

    (show win)))
