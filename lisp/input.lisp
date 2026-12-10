(in-package #:mahogany)

(declaim (type fixnum *keyboard-focus-bits*
               +click-mask+
               +wheel-mask+
               +sloppy-mask+))
(defconstant +click-mask+ 1)
(defconstant +wheel-mask+ (ash 1 1))
(defconstant +sloppy-mask+ (ash 1 2))

(defglobal *keyboard-focus-bits* +click-mask+)

(config-system:define-setf-config
    (keyboard-focus-type :click
     :type (member :click-and-wheel :click :ignore :sloppy))
    "How keyboard focus is changed based on mouse input.
Values:
  :click
     Change when a button on the mouse is clicked
  :click-and-wheel
     Change when a button is clicked or the scroll whell is used.
  :sloppy (not implemented)
     Change focus when the mouse is moved over surface, is clicked,
     or the wheel is used.
  :ignore
     Do not change focus after the mouse is used."
  (:setter (val)
           (setf *keyboard-focus-bits*
                 (case val
                   (:click-and-wheel
                    (logior +click-mask+ +wheel-mask+))
                   (:sloppy
                    (logior +click-mask+ +wheel-mask+ +sloppy-mask+))
                   (:click
                    +click-mask+)
                   (:ignore 0)))
           val)
  (:getter ()
           (macrolet ((not-set-p (&rest args)
                        `(= *keyboard-focus-bits* (logior ,@args))))
             (cond
               ((not-set-p +click-mask+ +wheel-mask+ +sloppy-mask+)
                :sloppy)
               ((not-set-p +click-mask+ +wheel-mask+)
                :click-and-wheel)
               ((not-set-p +click-mask+)
                :click)
               ((= *keyboard-focus-bits* 0)
                :ignore)))))

;; wl_keyboard.repeat_info has two int32 and the protocol requires both to be non-negative.
(deftype keyboard-repeat-value () '(unsigned-byte 31))

(declaim (type keyboard-repeat-value *keyboard-repeat-rate* *keyboard-repeat-delay*))
;; wlroots default, so we don't need to update at startup.
(defglobal *keyboard-repeat-rate* 25)
(defglobal *keyboard-repeat-delay* 600)

(defun %apply-keyboard-repeat ()
  "Push the current repeat settings to the seat."
  (when (state-server *compositor-state*)
    (hrt:hrt-seat-set-repeat-info (server-seat *compositor-state*)
                                  *keyboard-repeat-rate*
                                  *keyboard-repeat-delay*)))

(config-system:define-setf-config
    (keyboard-repeat-rate 25 :type keyboard-repeat-value)
    "How many times a second a held key repeats, in Hz. 0 disables repeat."
  (:setter (val)
           (setf *keyboard-repeat-rate* val)
           (%apply-keyboard-repeat)
           val)
  (:getter () *keyboard-repeat-rate*))

(config-system:define-setf-config
    (keyboard-repeat-delay 600 :type keyboard-repeat-value)
    "How long a key must be held before it starts repeating, in milliseconds."
  (:setter (val)
           (setf *keyboard-repeat-delay* val)
           (%apply-keyboard-repeat)
           val)
  (:getter () *keyboard-repeat-delay*))

(defglobal *touchpad-tap-to-click* :default)
(defglobal *touchpad-disable-while-typing* :default)
(defglobal *touchpad-accel-speed* nil)

(deftype touchpad-state () '(member :default t nil))

(defun %touchpad-state (val)
  (declare (type touchpad-state val))
  (ecase val
    (:default :hrt-touchpad-default)
    ((t) :hrt-touchpad-enabled)
    ((nil) :hrt-touchpad-disabled)))

(config-system:define-setf-config
    (touchpad-tap-to-click :default :type touchpad-state)
    "Whether tapping the touchpad is a click: one finger left, two right,
three middle.

Applies to every tap-capable touchpad, and to any plugged in later. :default
goes back to libinput default for each device."
  (:setter (val)
           (setf *touchpad-tap-to-click* val)
           (when (state-server *compositor-state*)
             (hrt:hrt-seat-set-touchpad-tap (server-seat *compositor-state*)
                                            (%touchpad-state val)))
           val)
  (:getter () *touchpad-tap-to-click*))

(config-system:define-setf-config
    (touchpad-disable-while-typing :default :type touchpad-state)
    "Whether the touchpad stops responding while you are typing.

Applies to every touchpad that supports it, and to any plugged in later.
:default goes back to libinput default for each device."
  (:setter (val)
           (setf *touchpad-disable-while-typing* val)
           (when (state-server *compositor-state*)
             (hrt:hrt-seat-set-touchpad-dwt (server-seat *compositor-state*)
                                            (%touchpad-state val)))
           val)
  (:getter () *touchpad-disable-while-typing*))

(config-system:define-setf-config
    (touchpad-accel-speed nil :type (or null (real -1 1)))
    "Pointer speed for the touchpad, from -1 (slowest) through 0 to 1 (fastest).
NIL goes back to libinput's default, which is the same as 0."
  (:setter (val)
           (setf *touchpad-accel-speed* val)
           (when (state-server *compositor-state*)
             (let ((seat (server-seat *compositor-state*)))
               (if val
                   (hrt:hrt-seat-set-touchpad-accel seat (float val 1.0d0))
                   (hrt:hrt-seat-reset-touchpad-accel seat))))
           val)
  (:getter () *touchpad-accel-speed*))

(defun %unkown-keybinding-message (key-state last)
  (declare (optimize (speed 3) (safety 0))
           (type key-state key-state)
           (type key last))
  (with-output-to-string (s)
    (format s "Keybinding \"")
    (dolist (k (reverse (key-state-sequence key-state)))
      (pprint-key k s)
      (format s " "))
    (pprint-key last s)
    (format s "\"~%is undefined.")))

(defun reset-keybinding-state (state)
  (declare (type mahogany-state state))
  (log-string :trace "Reseting keyboard state")
  (state-ungrab-seat state)
  (server-keystate-reset state))

(defun check-and-run-keybinding (key seat key-state)
  (declare (type key key)
           (type key-state key-state)
           (optimize (speed 3)))
  (when (not (key-modifier-key-p key))
    (let* ((handling-keybinding (key-state-active-p key-state)))
      (multiple-value-bind (matched result)
          (key-state-advance key key-state)
        (cond
          (;; A known keybinding was pressed:
           matched
           (cond
             (result
              (reset-keybinding-state *compositor-state*)
              ;; Only consume the pressed key if we have a command
              ;; and not a special keyword:
              (if (eq :pass-through result)
                  (return-from check-and-run-keybinding nil)
                  (execute-command result
		                   (key-state-sequence key-state) seat)))
             (t (state-grab-seat *compositor-state*)
                t)))
          (;; No keybinding was pressed but we were expecting one.
           handling-keybinding
           (toast-message *compositor-state* (%unkown-keybinding-message key-state key))
           (reset-keybinding-state *compositor-state*)
           ;; Since we still took an action (canceling the keybinding),
           ;; still consume the pressed key
           t)
          ;; No action was taken, don't consume the pressed key:
          (t  nil))))))

(defun handle-key-event (state key seat event-state)
  (declare (type key key)
           (type (unsigned-byte 32) event-state)
           (type mahogany-state state)
           (optimize (speed 3)))
  (let ((key-state (state-key-state state)))
    (declare (type key-state key-state))
    (if (= event-state wl:+wl-keyboard-key-state-pressed+)
        (check-and-run-keybinding key seat key-state)
        (key-state-active-p key-state))))

(defun %focus-frame-under-cursor (seat)
  (declare (optimize (speed 2)))
  (declare (type cffi:foreign-pointer seat))
  (let* ((group (state-current-group *compositor-state*))
         (popup-view (hrt:hrt-seat-popup-view-under-cursor seat))
         (found (silence-notes
                  (if (cffi:null-pointer-p popup-view)
                      (tree:frame-at (mahogany-group-tiled-container group)
                                     (hrt:hrt-seat-cursor-lx seat)
                                     (hrt:hrt-seat-cursor-ly seat))
                      ;; The popup under the cursor can be over another frame than the one its view is in
                      (alexandria:if-let
                          ((view (gethash (cffi:pointer-address popup-view)
                                          (state-views *compositor-state*))))
                        (hrt::view-container view)
                        (log-string :error "Could not find mahogany view associated with pointer ~S"
                                    (cffi:pointer-address popup-view)))))))
    (if found
        (state-focus-frame *compositor-state* found seat)
        nil)))

(hrt:define-hrt-callback handle-mouse-wheel-event :void
    ((seat (:pointer (:struct hrt:hrt-seat)))
     (event :pointer))
    ()
  (declare (optimize (speed 3))
           #+sbcl
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and
         (not (state-locked-p *compositor-state*))
         (not (zerop (logand *keyboard-focus-bits* +wheel-mask+))))
    (%focus-frame-under-cursor seat))
  (hrt:hrt-seat-notify-axis seat event))

(hrt:define-hrt-callback handle-mouse-button-event :void
    ((seat (:pointer (:struct hrt:hrt-seat)))
     (event :pointer))
    ()
  (declare (optimize (speed 3))
           #+sbcl
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (when (and
         (not (state-locked-p *compositor-state*))
         (not (zerop (logand *keyboard-focus-bits* +click-mask+))))
    (%focus-frame-under-cursor seat))
  (hrt:hrt-seat-notify-button seat event))

(hrt:define-hrt-callback keyboard-callback :bool
    ((seat (:pointer (:struct hrt:hrt-seat)))
     (info (:pointer (:struct hrt:hrt-keypress-info))))
    ()
  (declare (optimize (speed 3))
           #+sbcl
           (sb-ext:muffle-conditions sb-ext:compiler-note))
  (cffi:with-foreign-slots ((hrt:keysyms hrt:modifiers hrt:keysyms-len hrt:wl-key-state)
                            info (:struct hrt:hrt-keypress-info))
    ;; don't check for key commands if we are collecting args:
    (when (or *collecting-args-p*
              (state-locked-p *compositor-state*))
      (log-string :trace "Not checking keybinding due to lock or interactive command")
      (return-from keyboard-callback nil))
    ;; I'm not sure why this is an array, but it's what tinywl does:
    (dotimes (i hrt:keysyms-len)
      (let ((key (make-key (cffi:mem-aref hrt:keysyms :uint32 i) hrt:modifiers)))
        (when (handle-key-event *compositor-state* key seat hrt:wl-key-state)
          (return t))))))
