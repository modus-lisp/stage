;;;; text.lisp -- words in the scene: a panel of text drawn into a texture on a quad (Unity's TextMeshPro, plainly).
;;;;
;;;;   (add-component sign 'text-panel :text "Grab and throw" :size 0.08 :width 1.2)
;;;;   (setf (text-panel-text (get-component hud 'text-panel)) (format nil "~,1F fps" fps))
;;;;
;;;; The panel is its object's XY plane, WIDTH metres across and as tall as its lines need (or HEIGHT), read from its
;;;; +Z side -- turn it so +Z faces the reader (FACE-TOWARD).  Lines wrap at spaces; a #\Newline breaks one.  SIZE is
;;;; the em in metres (capitals are about 0.7 of it).  The face is Liberation Sans (src/font-data.lisp, baked by
;;;; tools/make-font.lisp); characters it lacks show as `?'.  The texture is drawn again only when the text or a field
;;;; changes, so a panel costs nothing a frame while it says the same thing.

(in-package #:stage)

(defexport *text-pixels-per-em* *text-budget* text-panel text-panel-text text-panel-size text-panel-color text-panel-background text-panel-width
  text-panel-height text-panel-padding text-panel-align text-panel-pixels-per-meter text-panel-double-sided
  text-panel-quad text-width text-lines face-toward)

;;; ---- the face ----------------------------------------------------------------------------------------------------

(defstruct (glyph (:constructor %make-glyph (advance left top width height coverage)))
  advance left top width height coverage)       ; ADVANCE px; COVERAGE (unsigned-byte 8) rows, WIDTH x HEIGHT

(defvar *font* nil "(ppem ascent descent line-gap table), the font data decoded the first time text is laid out.")

(defun %decode-coverage (s w h)
  (let ((out (make-array (* w h) :element-type '(unsigned-byte 8) :initial-element 0)) (i 0))
    (loop for c across s
          do (let ((d (digit-char-p c 16)))
               (if d
                   (progn (setf (aref out i) (* 17 d)) (incf i))
                   (incf i (+ 2 (- (char-code c) (char-code #\g)))))))
    out))

(defun %font ()
  (or *font*
      (destructuring-bind (ppem ascent descent gap glyphs) *font-data*
        (let ((table (make-hash-table)))
          (dolist (g glyphs)
            (destructuring-bind (code adv left top w h px) g
              (setf (gethash code table) (%make-glyph (/ adv 64.0) left top w h (%decode-coverage px w h)))))
          (setf *font* (list ppem ascent descent gap table))))))

(defun %glyph (ch)
  (let ((table (fifth (%font))))
    (or (gethash (char-code ch) table) (gethash (char-code #\?) table))))

;;; ---- laying out --------------------------------------------------------------------------------------------------

(defun %advance (string scale)
  (loop for ch across string sum (* scale (glyph-advance (%glyph ch)))))

(defun text-width (string size)
  "How wide STRING is on one line at SIZE (the em, metres)."
  (%advance string (/ size (first (%font)))))

(defun %wrap (text max scale)
  "TEXT's lines: broken at newlines, then at spaces so none is wider than MAX (px at SCALE) when it can be helped."
  (let ((lines '()))
    (dolist (para (uiop:split-string text :separator '(#\Newline)) (nreverse lines))
      (let ((line ""))
        (dolist (word (uiop:split-string para :separator '(#\Space)))
          (let ((try (if (string= line "") word (concatenate 'string line " " word))))
            (if (or (string= line "") (<= (%advance try scale) max))
                (setf line try)
                (progn (push line lines) (setf line word)))))
        (push line lines)))))

(defun text-lines (text size width)
  "TEXT's lines, wrapped to WIDTH metres at SIZE."
  (%wrap text width (/ size (first (%font)))))

;;; ---- the panel ---------------------------------------------------------------------------------------------------

(defcomponent text-panel ()
  ((text "")
   (size 0.06 :documentation "The em, metres.")
   (color '(1 1 1) :documentation "The letters': (r g b) or (r g b a), 0..1.")
   (background '(0.08 0.09 0.12 0.88) :documentation "Behind them, or NIL: the letters alone.")
   (width 1.0 :documentation "Metres across.")
   (height nil :documentation "Metres tall, or NIL: as many lines as the text has.")
   (padding 0.03)
   (align :left :documentation ":LEFT, :CENTER or :RIGHT.")
   (pixels-per-meter nil :documentation "The texture's detail, or NIL: *TEXT-PIXELS-PER-EM* over SIZE.")
   (double-sided nil :documentation "Seen from behind too (backwards).")
   (quad nil :transient t :documentation "The quad it is drawn on, a child named \"Text\".")
   (drawn nil :transient t :accessor %text-drawn :documentation "What it was drawn from last."))
  (:documentation "Text in the scene, on its object's XY plane, read from +Z."))

(defvar *text-pixels-per-em* 36
  "A panel's texture detail when it names none: its em this many pixels (36 reads well at arm's length in a headset,
   and a window's text is seldom bigger).")

(defvar *text-budget* 400000
  "Texture pixels the text panels may draw in a frame, or NIL for no limit: past it, the rest wait for the next
   frames (a scene of many signs starts at once and fills in, instead of stopping for all of them).")
(defvar %text-spent 0)
(defvar %text-frame -1)

(defun %ppm (p)
  (or (text-panel-pixels-per-meter p) (/ *text-pixels-per-em* (max 1e-4 (text-panel-size p)))))

(defun %rgba-bytes (c)
  (let ((v (%color4 c)))
    (values (round (* 255 (max 0 (min 1 (aref v 0))))) (round (* 255 (max 0 (min 1 (aref v 1)))))
            (round (* 255 (max 0 (min 1 (aref v 2))))) (round (* 255 (max 0 (min 1 (aref v 3))))))))

(defun %panel-key (p)
  (list (text-panel-text p) (text-panel-size p) (text-panel-color p) (text-panel-background p) (text-panel-width p)
        (text-panel-height p) (text-panel-padding p) (text-panel-align p) (text-panel-pixels-per-meter p)
        (text-panel-double-sided p)))

(defun %samples (n d0 scale limit)
  "For N destination pixels from D0 (a float, px) at SCALE: each one's source index and its 0..256 weight toward the
   next, as two fixnum vectors -- the bilinear sampling worked out once a row or column, not once a pixel."
  (let ((idx (make-array n :element-type 'fixnum)) (frac (make-array n :element-type 'fixnum)) (base (floor d0)))
    (dotimes (k n (values idx frac))
      (let* ((s (- (/ (- (+ base k 0.5) d0) scale) 0.5)) (i (floor s)))
        (setf (aref idx k) (max -1 (min limit i)) (aref frac k) (round (* 256 (- s i))))))))

(defun %draw-glyph (rgba tw th g x0 y0 scale r gr b a)
  "G's coverage at SCALE, its pen at (X0, Y0) px, blended in letter colour R GR B A over RGBA (TW x TH).  Integer
   arithmetic within: Modus boxes floats."
  (let* ((w (glyph-width g)) (h (glyph-height g)) (cov (glyph-coverage g))
         (dx0 (+ x0 (* scale (glyph-left g)))) (dy0 (+ y0 (* scale (glyph-top g))))
         (dw (1+ (ceiling (* w scale)))) (dh (1+ (ceiling (* h scale))))
         (px0 (floor dx0)) (py0 (floor dy0)))
    (declare (type (simple-array (unsigned-byte 8) (*)) rgba cov) (type fixnum w h tw th dw dh px0 py0 r gr b a))
    (when (plusp (* w h))
      (multiple-value-bind (xi xf) (%samples dw dx0 scale w)
        (multiple-value-bind (yi yf) (%samples dh dy0 scale h)
          (declare (type (simple-array fixnum (*)) xi xf yi yf))
          (flet ((at (x y)
                   (declare (type fixnum x y))
                   (if (and (< -1 x w) (< -1 y h)) (aref cov (+ x (* y w))) 0)))
            (dotimes (j dh)
              (let ((py (+ py0 j)) (iy (aref yi j)) (fy (aref yf j)))
                (declare (type fixnum py iy fy))
                (when (< -1 py th)
                  (dotimes (i dw)
                    (let ((px (+ px0 i)) (ix (aref xi i)) (fx (aref xf i)))
                      (declare (type fixnum px ix fx))
                      (when (< -1 px tw)
                        (let* ((top (+ (* (- 256 fx) (at ix iy)) (* fx (at (1+ ix) iy))))
                               (bot (+ (* (- 256 fx) (at ix (1+ iy))) (* fx (at (1+ ix) (1+ iy)))))
                               (c (ash (+ (* (- 256 fy) top) (* fy bot)) -16))            ; 0..255
                               (al (ash (* c a) -8)))                                     ; and the colour's alpha
                          (declare (type fixnum top bot c al))
                          (when (plusp al)
                            (let ((k (* 4 (+ px (* py tw)))) (ia (- 255 al)))
                              (declare (type fixnum k ia))
                              (setf (aref rgba k) (floor (+ (* r al) (* (aref rgba k) ia)) 255)
                                    (aref rgba (+ k 1)) (floor (+ (* gr al) (* (aref rgba (+ k 1)) ia)) 255)
                                    (aref rgba (+ k 2)) (floor (+ (* b al) (* (aref rgba (+ k 2)) ia)) 255)
                                    (aref rgba (+ k 3)) (min 255 (+ al (floor (* (aref rgba (+ k 3)) ia) 255)))))))))))))))))))

(defun %draw-panel (p)
  (destructuring-bind (ppem ascent descent gap table) (%font)
    (declare (ignore table))
    (let* ((ppm (%ppm p))
           (scale (/ (* (text-panel-size p) ppm) ppem))
           (pad (* (text-panel-padding p) ppm))
           (tw (max 1 (min 4096 (round (* (text-panel-width p) ppm)))))
           (line-h (* scale (+ ascent descent gap)))
           (lines (%wrap (text-panel-text p) (- tw (* 2 pad)) scale))
           (th (max 1 (min 4096 (round (if (text-panel-height p)
                                           (* (text-panel-height p) ppm)
                                           (+ (* 2 pad) (* (length lines) line-h)))))))
           (rgba (make-array (* 4 tw th) :element-type '(unsigned-byte 8) :initial-element 0)))
      (when (text-panel-background p)
        (multiple-value-bind (r g b a) (%rgba-bytes (text-panel-background p))
          (loop for k from 0 below (length rgba) by 4
                do (setf (aref rgba k) r (aref rgba (+ k 1)) g (aref rgba (+ k 2)) b (aref rgba (+ k 3)) a))))
      (multiple-value-bind (r g b a) (%rgba-bytes (text-panel-color p))
        (loop for line in lines for row from 0
              for base = (+ pad (* scale ascent) (* row line-h))
              while (< (- base (* scale ascent)) th)
              do (let* ((lw (%advance line scale))
                        (x (ecase (text-panel-align p)
                             (:left pad) (:center (/ (- tw lw) 2.0)) (:right (- tw pad lw)))))
                   (loop for ch across line
                         do (let ((gl (%glyph ch)))
                              (%draw-glyph rgba tw th gl x base scale r g b a)
                              (incf x (* scale (glyph-advance gl))))))))
      (values rgba tw th))))

(defun %panel-quad (p)
  (let ((q (text-panel-quad p)))
    (if (and q (not (destroyed-p q)))
        q
        (let ((q (create-primitive :quad :parent (game-object-of p) :collider nil
                                         :material (make-material :shader :unlit :transparent t))))
          (setf (name q) "Text" (text-panel-quad p) q)))))

(defun %over-budget-p (p)
  "Whether P's drawing waits for a later frame: this frame's *TEXT-BUDGET* is spent (the first panel a frame always
   draws).  Charges P's pixels when it may go."
  (let ((f (frame-count)))
    (unless (eql f %text-frame) (setf %text-frame f %text-spent 0)))
  (and *text-budget* (plusp %text-spent) (>= %text-spent *text-budget*)))

(defun %refresh-panel (p)
  (let ((key (%panel-key p)))
    (unless (or (equal key (%text-drawn p)) (%over-budget-p p))
      (setf (%text-drawn p) key)
      (multiple-value-bind (rgba tw th) (%draw-panel p)
        (incf %text-spent (* tw th))
        (let* ((q (%panel-quad p)) (m (mesh-renderer-material (get-component q 'mesh-renderer)))
               (ppm (%ppm p)) (old (material-texture m)))
          (if (and old (= (texture-width old) tw) (= (texture-height old) th))
              (progn (replace (texture-rgba old) rgba) (texture-changed old))
              (setf (material-texture m) (make-texture tw th :rgba rgba :wrap :clamp :name "text")))
          (setf (material-cull m) (if (text-panel-double-sided p) :none :back))
          (material-changed m)
          ;; the quad is 1 x 1: scaled to the texture's size, its top edge at the object's origin + half the height
          (setf (local-scale q) (vec3 (/ tw ppm) (/ th ppm) 1)
                (local-position q) (vec3 0 0 0)))))))

(defmethod start ((p text-panel)) (%refresh-panel p))
(defmethod late-update ((p text-panel)) (%refresh-panel p))

(defun face-toward (x point)
  "Turn X about the vertical so its +Z (a text panel's front) faces POINT, level."
  (let* ((from (world-position x)) (d (v- point from)) (flat (vec3 (vx d) 0 (vz d))))
    (when (> (vlength-sq flat) 1e-10)
      ;; LOOK-AT points -Z at its target: aim it the other way
      (setf (world-rotation x) (quat-look-rotation (vneg (vnormalize flat)))))
    x))
