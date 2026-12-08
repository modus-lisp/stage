;;;; input.lisp -- the keyboard, the mouse, touches and game controllers, as a frame sees them.
;;;;
;;;; The platform feeds events in (INPUT-KEY, INPUT-MOUSE-MOVE, INPUT-TOUCH, INPUT-GAMEPAD ...) as they come; a frame
;;;; asks what is held now, and what went down or up since the last frame, as Unity's Input does:
;;;;
;;;;   (key-held :w)  (key-down :space)  (key-up :escape)          a key held / pressed this frame / let go
;;;;   (mouse-button-down :left)  (mouse-position)  (mouse-delta)  (scroll-delta)
;;;;   (touches)  (gamepad-axis :left-x)  (gamepad-button-down :a)
;;;;   (axis :horizontal)  (axis-raw :vertical)  (button-down :jump) virtual axes and buttons: keys, sticks and the
;;;;                                                                mouse together, smoothed as Unity's are
;;;;
;;;; Keys are keywords: :a .. :z, :0 .. :9, :space :return :escape :tab :backspace :left :right :up :down
;;;; :left-shift :right-shift :left-control :left-alt :f1 .. :f12 ...  KEYSYM-KEY turns an X11 keysym (kiln's, glass's)
;;;; into one.  The app loop calls INPUT-NEW-FRAME before it feeds a frame's events.

(in-package #:stage)

(defexport *input* input input-new-frame input-key input-text input-mouse-move input-mouse-delta input-mouse-button
  input-scroll input-touch input-gamepad input-focus keysym-key
  key-held key-down key-up any-key-down input-string mouse-position mouse-delta scroll-delta mouse-button-held
  mouse-button-down mouse-button-up touches touch-count touch touch-id touch-position touch-delta touch-phase
  touch-start-position gamepad-connected-p gamepad-axis gamepad-button-held gamepad-button-down gamepad-button-up
  define-axis axis axis-raw button-held button-down button-up reset-axes cursor-locked *cursor-lock-hook*)

(defstruct (touch (:constructor %make-touch (id position start-position)))
  id position start-position (delta (vec2)) (phase :began))

(defstruct (gamepad (:constructor %make-gamepad ()))
  (axes '()) (buttons '()) (pressed '()) (released '()))

(defstruct (input (:constructor %%make-input ()) (:conc-name in-))
  (held (make-hash-table :test 'eq)) (pressed '()) (released '()) (text (make-string-output-stream))
  (typed "")
  (mouse (vec2)) (mouse-delta (vec2)) (scroll (vec2))
  (buttons '()) (buttons-pressed '()) (buttons-released '())
  (touches '()) (pads (make-hash-table)) (locked nil)
  (axes (make-hash-table :test 'eq)))

(defvar *input* nil "What the platform has said; one for the whole program, as there is one keyboard.")
(defun %make-input ()
  "A fresh input state, with Unity's default axes (RESET-AXES)."
  (let ((in (%%make-input))) (let ((*input* in)) (reset-axes)) in))

(defvar *cursor-lock-hook* nil "The platform's (lambda (on)): hide the pointer and hold it, sending only motion.")

;;; ---- fed by the platform -----------------------------------------------------------------------------------------

(defun input-new-frame (&optional (in *input*))
  "Forget what happened last frame (pressed, released, motion, text, ended touches) -- before this frame's events."
  (setf (in-pressed in) '() (in-released in) '()
        (in-buttons-pressed in) '() (in-buttons-released in) '()
        (in-mouse-delta in) (vec2) (in-scroll in) (vec2)
        (in-typed in) (get-output-stream-string (in-text in)))
  (setf (in-touches in) (remove :ended (in-touches in) :key #'touch-phase))
  (dolist (tc (in-touches in)) (setf (touch-phase tc) :stationary (touch-delta tc) (vec2)))
  (maphash (lambda (k p) (declare (ignore k)) (setf (gamepad-pressed p) '() (gamepad-released p) '())) (in-pads in)))

(defun input-key (key down &optional (in *input*))
  "KEY (a keyword) went down or came up."
  (if down
      (unless (gethash key (in-held in)) (setf (gethash key (in-held in)) t) (push key (in-pressed in)))
      (when (gethash key (in-held in)) (remhash key (in-held in)) (push key (in-released in)))))

(defun input-text (string &optional (in *input*)) (write-string string (in-text in)))

(defun input-mouse-move (x y &optional (in *input*))
  "The pointer is at X Y, pixels from the view's top left; the change is motion too (unless locked)."
  (let ((old (in-mouse in)))
    (unless (in-locked in)
      (setf (in-mouse-delta in) (v+ (in-mouse-delta in) (vec2 (- x (vx old)) (- y (vy old))))))
    (setf (in-mouse in) (vec2 x y))))

(defun input-mouse-delta (dx dy &optional (in *input*))
  "The pointer moved DX DY without moving (a locked pointer's motion)."
  (setf (in-mouse-delta in) (v+ (in-mouse-delta in) (vec2 dx dy))))

(defun input-mouse-button (button down &optional (in *input*))
  "BUTTON :LEFT :RIGHT or :MIDDLE went down or came up."
  (if down
      (unless (member button (in-buttons in)) (push button (in-buttons in)) (push button (in-buttons-pressed in)))
      (when (member button (in-buttons in))
        (setf (in-buttons in) (remove button (in-buttons in))) (push button (in-buttons-released in)))))

(defun input-scroll (dx dy &optional (in *input*)) (setf (in-scroll in) (v+ (in-scroll in) (vec2 dx dy))))

(defun input-touch (id phase x y &optional (in *input*))
  "Finger ID: PHASE :BEGAN, :MOVED or :ENDED at X Y."
  (let ((tc (find id (in-touches in) :key #'touch-id)))
    (case phase
      (:began (setf (in-touches in) (remove id (in-touches in) :key #'touch-id))
       (setf (in-touches in) (append (in-touches in) (list (%make-touch id (vec2 x y) (vec2 x y))))))
      (t (when tc
           (setf (touch-delta tc) (v+ (touch-delta tc) (v- (vec2 x y) (touch-position tc)))
                 (touch-position tc) (vec2 x y)
                 (touch-phase tc) (if (eq phase :ended) :ended :moved)))))))

(defun input-gamepad (index axes buttons &optional (in *input*))
  "Controller INDEX now: AXES a plist (:left-x v ...), BUTTONS the list of those held (:a :b ...); NIL AXES says it is
   gone."
  (if (null axes)
      (remhash index (in-pads in))
      (let* ((p (or (gethash index (in-pads in)) (setf (gethash index (in-pads in)) (%make-gamepad))))
             (old (gamepad-buttons p)))
        (setf (gamepad-axes p) axes
              (gamepad-pressed p) (union (gamepad-pressed p) (set-difference buttons old))
              (gamepad-released p) (union (gamepad-released p) (set-difference old buttons))
              (gamepad-buttons p) buttons))))

(defun input-focus (focused &optional (in *input*))
  "The window lost focus (FOCUSED NIL): every key and button counts as let go, so nothing sticks down."
  (unless focused
    (maphash (lambda (k v) (declare (ignore v)) (push k (in-released in))) (in-held in))
    (clrhash (in-held in))
    (setf (in-buttons-released in) (append (in-buttons in) (in-buttons-released in)) (in-buttons in) '())))

;;; ---- asked by a frame --------------------------------------------------------------------------------------------

(defun key-held (key) (and (gethash key (in-held *input*)) t))
(defun key-down (key) "Pressed this frame." (and (member key (in-pressed *input*)) t))
(defun key-up (key) "Let go this frame." (and (member key (in-released *input*)) t))
(defun any-key-down () (or (in-pressed *input*) (in-buttons-pressed *input*)))
(defun input-string () "The text typed this frame." (in-typed *input*))
(defun mouse-position () (vcopy (in-mouse *input*)))
(defun mouse-delta () (vcopy (in-mouse-delta *input*)))
(defun scroll-delta () (vcopy (in-scroll *input*)))
(defun mouse-button-held (b) (and (member b (in-buttons *input*)) t))
(defun mouse-button-down (b) (and (member b (in-buttons-pressed *input*)) t))
(defun mouse-button-up (b) (and (member b (in-buttons-released *input*)) t))
(defun touches () (copy-list (in-touches *input*)))
(defun touch-count () (length (in-touches *input*)))
(defun touch (i) (nth i (in-touches *input*)))
(defun gamepad-connected-p (&optional (index 0)) (and (gethash index (in-pads *input*)) t))
(defun gamepad-axis (axis &optional (index 0))
  (let ((p (gethash index (in-pads *input*)))) (if p (f (or (getf (gamepad-axes p) axis) 0)) 0.0)))
(defun gamepad-button-held (b &optional (index 0))
  (let ((p (gethash index (in-pads *input*)))) (and p (member b (gamepad-buttons p)) t)))
(defun gamepad-button-down (b &optional (index 0))
  (let ((p (gethash index (in-pads *input*)))) (and p (member b (gamepad-pressed p)) t)))
(defun gamepad-button-up (b &optional (index 0))
  (let ((p (gethash index (in-pads *input*)))) (and p (member b (gamepad-released p)) t)))

(defun cursor-locked () (in-locked *input*))
(defun (setf cursor-locked) (on)
  (setf (in-locked *input*) (and on t))
  (when *cursor-lock-hook* (funcall *cursor-lock-hook* (and on t)))
  on)

;;; ---- virtual axes and buttons ------------------------------------------------------------------------------------
;;;
;;; An axis is keys pushing it to -1 and +1 (eased there by SENSITIVITY and back by GRAVITY, units a second, as
;;; Unity's are), and a stick, a trigger or the mouse's motion added straight.  A button is an axis's positive side.

(defstruct (axis-spec (:conc-name axis-))
  name (negative '()) (positive '()) (pad-axis nil) (pad-buttons '()) (pad-invert nil) (mouse nil) (mouse-buttons '())
  (sensitivity 3.0) (gravity 3.0) (dead 0.19) (snap t) (scale 0.1) (value 0.0))

(defun define-axis (name &rest keys &key negative positive pad-axis pad-buttons pad-invert mouse mouse-buttons
                                      (sensitivity 3.0) (gravity 3.0) (dead 0.19) (snap t) (scale 0.1))
  "A virtual axis or button NAME: NEGATIVE / POSITIVE keys, a controller's PAD-AXIS (:left-x ...) and PAD-BUTTONS,
   MOUSE motion (:x or :y, times SCALE) and MOUSE-BUTTONS."
  (declare (ignore keys))
  (setf (gethash name (in-axes *input*))
        (make-axis-spec :name name :negative negative :positive positive :pad-axis pad-axis :pad-buttons pad-buttons
                        :pad-invert pad-invert :mouse mouse :mouse-buttons mouse-buttons :sensitivity sensitivity
                        :gravity gravity :dead dead :snap snap :scale scale))
  name)

(defun reset-axes ()
  "Unity's default axes and buttons."
  (clrhash (in-axes *input*))
  (define-axis :horizontal :negative '(:a :left) :positive '(:d :right) :pad-axis :left-x)
  (define-axis :vertical :negative '(:s :down) :positive '(:w :up) :pad-axis :left-y)
  (define-axis :mouse-x :mouse :x)
  (define-axis :mouse-y :mouse :y)
  (define-axis :look-x :pad-axis :right-x :mouse :x)
  (define-axis :look-y :pad-axis :right-y :mouse :y)
  (define-axis :jump :positive '(:space) :pad-buttons '(:a))
  (define-axis :fire1 :positive '(:left-control) :mouse-buttons '(:left) :pad-buttons '(:right-shoulder))
  (define-axis :fire2 :positive '(:left-alt) :mouse-buttons '(:right) :pad-buttons '(:b))
  (define-axis :submit :positive '(:return :space) :pad-buttons '(:a))
  (define-axis :cancel :positive '(:escape) :pad-buttons '(:b))
  t)

(setf *input* (%make-input))

(defun %axis (name)
  (or (gethash name (in-axes *input*)) (error "no axis named ~S (DEFINE-AXIS)" name)))

(defun %keys-value (a)
  (+ (if (some #'key-held (axis-positive a)) 1 0) (if (some #'key-held (axis-negative a)) -1 0)))

(defun %direct-value (a)
  "What the stick and the mouse say now, unsmoothed."
  (let ((v 0.0))
    (when (axis-pad-axis a)
      (let ((s (gamepad-axis (axis-pad-axis a)))) (when (> (abs s) (axis-dead a)) (incf v (if (axis-pad-invert a) (- s) s)))))
    (case (axis-mouse a)
      (:x (incf v (* (axis-scale a) (vx (in-mouse-delta *input*)))))
      (:y (incf v (* (axis-scale a) (- (vy (in-mouse-delta *input*)))))))   ; up the screen is positive
    v))

(defun axis-raw (name)
  "NAME's value now, -1..1 from keys (no easing) plus the stick and the mouse."
  (let ((a (%axis name))) (f (+ (%keys-value a) (%direct-value a)))))

(defun axis (name)
  "NAME's value: keys eased toward -1..1 (see DEFINE-AXIS), plus the stick and the mouse."
  (let ((a (%axis name))) (f (+ (axis-value a) (%direct-value a)))))

(defun %update-axes (scene)
  "Each frame: the keys' share of every axis eased toward where they push it."
  (declare (ignore scene))
  (let ((dt (unscaled-delta-time)))
    (maphash (lambda (k a)
               (declare (ignore k))
               (let ((target (%keys-value a)) (v (axis-value a)))
                 (when (and (axis-snap a) (/= target 0) (< (* target v) 0)) (setf v 0.0))
                 (setf (axis-value a)
                       (if (zerop target)
                           (move-towards v 0.0 (* (axis-gravity a) dt))
                           (move-towards v target (* (axis-sensitivity a) dt))))))
             (in-axes *input*))))

(pushnew '%update-axes *frame-hooks*)

(defun button-held (name)
  (let ((a (%axis name)))
    (or (some #'key-held (axis-positive a)) (some #'gamepad-button-held (axis-pad-buttons a))
        (some #'mouse-button-held (axis-mouse-buttons a)))))
(defun button-down (name)
  (let ((a (%axis name)))
    (or (some #'key-down (axis-positive a)) (some #'gamepad-button-down (axis-pad-buttons a))
        (some #'mouse-button-down (axis-mouse-buttons a)))))
(defun button-up (name)
  (let ((a (%axis name)))
    (or (some #'key-up (axis-positive a)) (some #'gamepad-button-up (axis-pad-buttons a))
        (some #'mouse-button-up (axis-mouse-buttons a)))))

;;; ---- X11 keysyms (kiln, glass, VNC) ------------------------------------------------------------------------------

(defparameter *keysyms*
  '((#x20 . :space) (#xff0d . :return) (#xff8d . :return) (#xff1b . :escape) (#xff09 . :tab) (#xff08 . :backspace)
    (#xffff . :delete) (#xff63 . :insert) (#xff50 . :home) (#xff57 . :end) (#xff55 . :page-up) (#xff56 . :page-down)
    (#xff51 . :left) (#xff52 . :up) (#xff53 . :right) (#xff54 . :down)
    (#xffe1 . :left-shift) (#xffe2 . :right-shift) (#xffe3 . :left-control) (#xffe4 . :right-control)
    (#xffe9 . :left-alt) (#xffea . :right-alt) (#xffe7 . :left-meta) (#xffe8 . :right-meta)
    (#xffeb . :left-super) (#xffec . :right-super) (#xffe5 . :caps-lock)
    (#x2d . :minus) (#x3d . :equals) (#x5b . :left-bracket) (#x5d . :right-bracket) (#x3b . :semicolon)
    (#x27 . :quote) (#x2c . :comma) (#x2e . :period) (#x2f . :slash) (#x5c . :backslash) (#x60 . :backquote)))

(defun keysym-key (keysym)
  "The key an X11 KEYSYM is: a letter either case is its lower-case keyword, F1 :F1, and so on; NIL if unknown."
  (cond ((<= #x61 keysym #x7a) (intern (string (code-char (- keysym 32))) :keyword))
        ((<= #x41 keysym #x5a) (intern (string (code-char keysym)) :keyword))
        ((<= #x30 keysym #x39) (intern (string (code-char keysym)) :keyword))
        ((<= #xffbe keysym #xffc9) (intern (format nil "F~D" (- keysym #xffbd)) :keyword))
        ((<= #xffb0 keysym #xffb9) (intern (format nil "KEYPAD-~D" (- keysym #xffb0)) :keyword))
        (t (cdr (assoc keysym *keysyms*)))))
