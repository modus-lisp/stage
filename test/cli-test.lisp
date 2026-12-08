;;;; cli-test.lisp -- bin/stage's MAIN: its help, its bad arguments, and a picture of a model.

(in-package #:stage-test)

(defun %main (&rest args)
  (let ((*standard-output* (make-broadcast-stream)) (*error-output* (make-broadcast-stream)))
    (stage-cli:main args)))

(deftest cli
  (check (= 0 (%main "--help")))
  (check (= 0 (%main "render" "-h")))
  (check (= 2 (%main)) "nothing to do")
  (check (= 2 (%main "draw" "x.obj")) "an unknown verb")
  (check (= 2 (%main "render" "x.obj" "--size" "big")) "a bad size")
  (check (= 2 (%main "render" "x.obj" "--wat")) "an unknown option")
  (check (= 1 (%main "render" "/nonexistent/x.obj")) "a missing file")
  (let ((obj (merge-pathnames "stage-cli-test.obj" (uiop:temporary-directory)))
        (ppm (merge-pathnames "stage-cli-test.ppm" (uiop:temporary-directory))))
    (with-open-file (o obj :direction :output :if-exists :supersede)
      (format o "v -1 0 0~%v 1 0 0~%v 0 1.5 0~%v 0 0.5 1~%f 1 2 3~%f 1 4 2~%f 2 4 3~%f 3 4 1~%"))
    (let ((*scene* nil))
      (check (= 0 (%main "render" (namestring obj) (namestring ppm) "--size" "64x48")))
      (with-open-file (in ppm :element-type '(unsigned-byte 8))
        (check (= (+ (length (format nil "P6~%64 48~%255~%")) (* 3 64 48)) (file-length in)) "a 64x48 PPM"))
      ;; the model in the middle of the picture, the clear colour at the corner
      (let ((b (make-raster-backend 64 48)))
        (render-scene b)
        (check (/= (raster-pixel b 32 24) (raster-pixel b 1 1)) "the model, framed")))
    (delete-file obj) (delete-file ppm)))
