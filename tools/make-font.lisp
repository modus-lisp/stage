;;;; make-font.lisp -- stage's text face: Liberation Sans rasterized by scribe into src/font-data.lisp.
;;;;
;;;;   sbcl --script tools/make-font.lisp [TTF] [PPEM]      (default: scribe's LiberationSans-Regular.ttf, 48)
;;;;
;;;; Run on a build machine, once: rasterizing outlines in the game would cost every start, and stage would need scribe
;;;; (and brotli-pure, cram) wherever it runs.  Needs scribe beside stage (or MODUS_SCRIBE_DIR).
;;;;
;;;; src/font-data.lisp holds *FONT-DATA*: (ppem ascent descent line-gap glyphs), each glyph
;;;; (code advance left top width height pixels) -- ADVANCE in 1/64 px, LEFT and TOP the bitmap's origin from the pen
;;;; (y down, so TOP is negative above the baseline), PIXELS a string, one character a pixel's coverage in sixteenths:
;;;; #\0..#\f, or #\g..#\z a run of 2..21 empty pixels.  Liberation Sans is under the SIL Open Font License 1.1
;;;; (scribe's fonts/LICENSE-Liberation.txt, copied to src/LICENSE-Liberation.txt); its glyphs, so rasterized, go
;;;; with it.

(require :asdf)
(let ((root (truename (or (sb-ext:posix-getenv "MODUS_SCRIBE_DIR")
                          (merge-pathnames "../../scribe/" (make-pathname :name nil :type nil :defaults *load-truename*))))))
  (dolist (name '("scribe/" "brotli-pure/" "cram/"))
    (push (merge-pathnames (concatenate 'string "../" name) root) asdf:*central-registry*)))
(asdf:load-system "scribe" :verbose nil)

(defparameter *codes*
  (append (loop for c from 32 to 126 collect c)
          '(#xB0 #xB7 #xD7 #x2013 #x2014 #x2018 #x2019 #x201C #x201D #x2022 #x2026 #x2190 #x2191 #x2192 #x2193))
  "ASCII, and: degree, middle dot, times, en and em dashes, curly quotes, bullet, ellipsis, the four arrows.")

(defun encode (cov w h)
  (with-output-to-string (o)
    (let ((zeros 0))
      (flet ((flush ()
               (loop while (> zeros 0)
                     do (if (= zeros 1)
                            (progn (write-char #\0 o) (setf zeros 0))
                            (let ((k (min zeros 21))) (write-char (code-char (+ (char-code #\g) (- k 2))) o) (decf zeros k))))))
        (dotimes (i (* w h))
          (let ((v (min 15 (round (* 15 (aref cov i))))))
            (if (zerop v) (incf zeros) (progn (flush) (write-char (char-downcase (digit-char v 16)) o)))))
        (flush)))))

(defun main (args)
  (let* ((here (make-pathname :name nil :type nil :defaults *load-truename*))
         (ttf (or (first args) (namestring (asdf:system-relative-pathname :scribe "fonts/LiberationSans-Regular.ttf"))))
         (ppem (if (second args) (parse-integer (second args)) 48))
         (bytes (with-open-file (s ttf :element-type '(unsigned-byte 8))
                  (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
         (font (scribe:open-font bytes))
         (scale (/ ppem (scribe:font-units-per-em font)))
         (glyphs
           (loop for code in *codes*
                 for gid = (scribe:font-glyph-index font code)
                 when (and gid (plusp gid))
                   collect (multiple-value-bind (cov w h left top adv) (scribe:rasterize-glyph font gid ppem)
                             (list code (round (* 64 adv)) (round left) (round top) (if cov w 0) (if cov h 0)
                                   (if cov (encode cov w h) ""))))))
    (with-open-file (o (merge-pathnames "../src/font-data.lisp" here) :direction :output :if-exists :supersede)
      (let ((*print-pretty* nil))
        (format o ";;;; font-data.lisp -- written by tools/make-font.lisp; do not edit.  Liberation Sans (SIL Open Font~%~
                   ;;;; License 1.1: src/LICENSE-Liberation.txt), rasterized at ~D px by scribe.~%~%(in-package #:stage)~%~%~
                   (defparameter *font-data*~%  '(~D ~D ~D ~D~%    (" ppem ppem
                (ceiling (* (scribe:font-ascent font) scale)) (ceiling (* (- (scribe:font-descent font)) scale))
                (round (* (scribe:font-line-gap font) scale)))
        (dolist (g glyphs) (format o "~%     ~S" g))
        (format o ")))~%")))
    (format t "~D glyphs at ~D px~%" (length glyphs) ppem)))

(main (cdr sb-ext:*posix-argv*))
