(in-package #:mahogany)

(defvar *default-group-name* "DEFAULT")

;; If there turns out to be more choices than
;; minimize and maximize, make this a bitmask or separate them out:
(config-system:defconfig *follow-config-events* :all
  (member :none :all :minimize :maximize)
  "The client window management events that the compositor listends to.")

(config-system:defconfig *shutdown-timeout-msec* 1000
  (signed-byte 32) ;; This goes to a a C int; unless this is running
  ;; on a weird machine, it's going to big enough on all platforms.
  "How long to wait for connected clients to disconnect after compositor
sends a close event prior to exiting. Units are in milliseconds.")

(declaim (type (or null hrt:timer-handle) *shutdown-timer*))
(defglobal *shutdown-timer* nil)

(declaim (inline %find-output-container))
(defun %find-output-container (hrt-output state)
  "Return the output-container tracking HRT-OUTPUT, or NIL when STATE has none
or HRT-OUTPUT is NIL or a null pointer."
  (declare (type mahogany-state state)
           (type (or null cffi:foreign-pointer) hrt-output))
  (when (and hrt-output (not (cffi:null-pointer-p hrt-output)))
    (find hrt-output (state-cur-outputs state)
          :key #'tree::output-container-output-ptr
          :test #'cffi:pointer-eq)))

(declaim (inline %next-group-index))
(defun %next-group-index (state)
  (declare (type mahogany-state state))
  (mahogany/util::find-free-number
   (map 'list #'mahogany-group-number (state-groups state)) 1))

(defun %add-group (state name index)
  (declare (type mahogany-state state)
           (type string name)
           (type fixnum index))
  (with-accessors ((groups state-groups)
                   (current-group state-current-group)
                   (server state-server))
      state
    (let* ((default-group (make-mahogany-group name index server)))
      (setf (mahogany-group-active-p default-group) t)
      (vector-push-extend default-group groups)
      default-group)))

(defun server-state-init (state server output-callbacks seat-callbacks view-callbacks
			  layer-shell-callbacks
                          &key (debug-level 3))
  (declare (type mahogany-state state))
  (setf (state-server state) server)
  (unless (hrt:server-init server
                           output-callbacks seat-callbacks view-callbacks
                           layer-shell-callbacks
                           debug-level)
    (error 'mahogany/util:mahogany-panic
           :text "Could not initialize the compositor."))
  (let ((default-group (%add-group state *default-group-name*
                                   (%next-group-index state))))
    (setf (%state-current-group state) default-group)))

(defun server-state-reset (state)
  (declare (type mahogany-state state))
  (with-accessors ((groups state-groups)
                   (server state-server)
                   (hidden-groups state-hidden-groups)
                   (views state-views)
                   (layer-surfaces state-layer-surfaces))
      state
    ;; Clear the current frame so that subsequent cleanup code
    ;; doesn't try to switch focus to an invalid frame:
    (setf (state-%current-frame state) nil)
    ;; This kicks off the destruction sequence, which
    ;; calls the various output and seat removal callbacks. At the end, we
    ;; are left in a state where all hrt and wlroots based objects
    ;; are invalid.
    (hrt:server-finish server)
    ;; The actual scene object is freed during hrt-server-finish:
    (setf server nil)
    ;; Since we don't listen to the callbacks that destroy the
    ;; infrastructure needed for groups to work, we just clear them
    ;; out here. Do a bit of checking and logging to make sure
    ;; everything that needed to be cleaned up was.
    (flet ((clear-toplevel-tbl (table type)
             (declare (type hash-table table)
                      (type string type))
             (let ((lst (list)))
               (maphash (lambda (k v)
                          (declare (ignore k))
                          (push v lst))
                        table)
               (when lst
                 (log-string :error "~A were orphaned: ~A~%" type lst)))
             (clrhash table)))
      (clear-toplevel-tbl views "views")
      (clear-toplevel-tbl layer-surfaces "layer surfaces"))
    (ring-list:clear-list hidden-groups)
    (setf (state-%current-group state) nil)
    (setf groups (adjust-array groups 0 :fill-pointer 0))))

(defun server-stop (state)
  (declare (type mahogany-state state))
  (hrt:hrt-server-stop (state-server state)))

(defun %handle-shutdown-timer (timer)
  (declare (type hrt:timer-handle timer))
  (let* ((state (hrt:timer-handle-data timer))
        (num-views (hash-table-count (state-views state))))
    (declare (type mahogany-state state))
    (cond
      ((> num-views 0)
       (toast-message state
                      (format nil "Waiting for ~A client~:P to close."
                              num-views))
       (hrt:timer-handle-update timer *shutdown-timeout-msec*))
      (t
       (hrt:timer-handle-destroy timer)
       (server-stop state)))))

(defun server-shutdown-cancel (state)
  (declare (type mahogany-state state))
  (log-string :info "Shutdown: shutdown canceled.")
  (hrt:timer-handle-destroy *shutdown-timer*)
  (setf *shutdown-timer* nil)
  (toast-message state "Quitting Canceled."))

(defun server-shutdown-gracefully (state)
  (declare (type mahogany-state state))
  (let ((num-views (hash-table-count (state-views state))))
    (cond
      ((> num-views 0)
       (log-string :info "Shutdown: Waiting for clients to disconnect.")
       (toast-message state
                      (format nil "Waiting for ~A client~:P to close."
                              num-views))
       (maphash (lambda (_ view)
                  (declare (ignore _))
                  (hrt:view-request-close view))
                (state-views state))
       (unless *shutdown-timer*
         (let ((timer (hrt:server-make-timer
                       (state-server state)
                       #'%handle-shutdown-timer state)))
           (hrt:timer-handle-update timer *shutdown-timeout-msec*)
           (setf *shutdown-timer* timer))))
      (t
       (log-string :info "Shutdown: No clients, exiting now.")
       (server-stop state)))))

(config-system:defconfig *show-group-name* t
  boolean
  "Whether to name the group in a toast message when switching to it.")

(config-system:defconfig *group-name-delay* 500
  fixnum
  "How long the group name is shown for, in milliseconds.")

(defun (setf %state-current-group) (group state)
  "Set the current group to this group. This function does not deal with
the hidden groups; if directly setting a group, see (setf state-current-group)"
  (declare (type mahogany-state state)
           (type mahogany-group group))
  (with-accessors ((server state-server))
      state
    (when (not (find group (state-groups state) :test #'equalp))
      (error (format nil "Group ~S is not part of this state" group)))
    (when (state-%current-group state)
      (group-suspend (state-current-group state) (hrt:hrt-server-seat server)))
    (setf (state-%current-group state) group)
    (group-wakeup group (hrt:hrt-server-seat server))
    (alexandria:when-let ((group-frame (mahogany-group-current-frame group)))
      (state-focus-frame state group-frame (server-seat state))
      (when *show-group-name*
        (toast-message state (mahogany-group-name group)
                       :ms-delay *group-name-delay*)))
    (hrt:dirty-view-transaction))
  group)

(defun (setf state-current-group) (group state)
  "Set the current group, moving the current group to the previous item in the
hidden group list"
  (declare (type mahogany-state state)
           (type mahogany-group group))
  (let ((hidden-groups (state-hidden-groups state)))
    (if (ring-list:swap-previous-find hidden-groups
                                      group (state-current-group state))
        (setf (%state-current-group state) group)
        ;; We still want to show the group name even if we didn't need to do anything:
        (when *show-group-name*
          (toast-message state (mahogany-group-name group)
                         :ms-delay *group-name-delay*)))
    group))

(defun %state-select-group (state designator)
  "Retrieve a group based on the given designator. If a number,
the group with that number is returned"
  (declare (type mahogany-state state))
  (etypecase designator
    (null nil)
    (integer
     (let ((groups (state-groups state)))
       (find designator groups :key #'mahogany-group-number
             :test #'=)))))

(defun state-select-group (state designator)
  (declare (type mahogany-state state))
  (let ((group (%state-select-group state designator)))
    (when group
      (setf (state-current-group state) group))))

(defun group-frame-p (frame)
  ;; TODO: It might be better to start storing the
  ;; group that a frame is in, so we can use that
  ;; instead of just relying on the type. It would
  ;; also make it possible to pass arbitrary frames
  ;; to state-focus-frame
  (not (typep frame 'tree::layer-shell-frame)))

(defun state-focus-frame (state new-frame seat)
  "Focus the given frame. The frame must either be a member of
the current group or a layer shell frame"
  (declare (type mahogany-state state))
  (with-accessors ((cur-frame state-%current-frame)
                   (cur-group state-current-group))
      state
    (unless (eql cur-frame new-frame)
      ;; Determine if the frame is in a group:
      (let ((cur-in-group (group-frame-p cur-frame))
            (next-in-group (group-frame-p new-frame)))
        (if next-in-group
            (group-focus-frame cur-group new-frame seat)
            (progn
              (when cur-in-group
                (group-unfocus cur-group seat))
              (tree:mark-frame-focused new-frame seat))))
      (setf cur-frame new-frame))))

(defun server-keystate-reset (state)
  (setf (state-key-state state)
        (make-key-state (state-keybindings state))))

(defun (setf state-keybindings) (kmaps state)
  (declare (type list kmaps)
           (type mahogany-state state))
  (setf (state-%keybindings state) kmaps)
  (unless (key-state-active-p (state-key-state state))
    (server-keystate-reset state)))

(defglobal *output-debounce-msec* 1)

(defstruct pending-output-changes
  (added nil :type list))

(defun %get-output-list (pending-changes outputs)
  (declare (type vector outputs)
           (type pending-output-changes pending-changes))
  (let* ((added (pending-output-changes-added pending-changes))
         (all-outputs (concatenate 'list outputs added)))
    (values all-outputs added)))

(defun %add-output-container (state mh-output)
  (declare (type mahogany-state state))
  (let ((cur-outputs (state-cur-outputs state))
        (groups (state-groups state))
        (output-container (tree::make-output-container mh-output)))
    (vector-push-extend output-container cur-outputs)
    (loop for g across groups
          do (group-add-output g output-container))))

(defun %add-output (state mh-output)
  (declare (type mahogany-state state))
  (vector-push-extend mh-output (state-outputs state))
  (when (hrt:output-enabled mh-output)
    (%add-output-container state mh-output)))

(defun %update-output-enabled (state mh-output)
  (declare (type mahogany-state state)
           (type hrt:output mh-output))
  (if (hrt:output-enabled mh-output)
      (unless (%find-output-container (hrt:output-hrt-output mh-output)
                                      state)
        (%add-output-container state mh-output))
      (%remove-output-container state mh-output)))

(defun %try-backup-configs (full-list)
  (let ((config-map (make-hash-table :test 'equalp)))
	(map nil (lambda (output)
			   (setf (gethash output config-map) nil))
		 (state-outputs *compositor-state*))
    (tagbody
       (when (hrt::output-configure-atomic config-map)
         (go :end))
       (log-string :error "Backup default configuration modeset failed")
       ;; Since that didn't work, try configuring the
       ;; outputs individually to see if one of them works.
       ;; This strategy is just a guess; I'm not sure
       ;; why the above code would fail.
       (dolist (output full-list)
         (when (hrt:output-configure output nil)
           (clrhash config-map)
           (setf (gethash output config-map) nil)
           (go :end)))
       (error 'mahogany/util:mahogany-panic
              :text "Failed to set any configurations")
     :end
       (log-string :info "Backup output configuration applied."))
    config-map))

(defun state-use-output-layout (state output-layout)
  (declare (type mahogany-state state)
           (type mh/output-config:output-layout-config output-layout))
  (let ((config-map
          (mh/output-config:get-configuration-map
           output-layout
           (state-outputs state))))
    (if config-map
        (if (hrt::output-configure-atomic config-map)
            (maphash (lambda (output config)
                       (declare (ignore config))
                       (%update-output-enabled *compositor-state* output))
                     config-map)
            (let ((config-name (mh/output-config:output-layout-config-name output-layout)))
              (error 'mahogany/util:recoverable-error
                     :text (format nil "Could not apply output configuration: ~S" config-name))))
        (let ((config-name (mh/output-config:output-layout-config-name output-layout)))
          (error 'mahogany/util:invalid-operation
                 :text (format nil
                               "Output layout ~S is not applicable to the current set of connected outputs"
                               config-name))))))

(defun state-output-layouts-rescan (state)
  (declare (type mahogany-state state))
  (let ((outputs (map 'list #'tree:output-container-output (state-cur-outputs state))))
    (multiple-value-bind (config-map layout)
        (find-output-configurations outputs)
      ;; Because we presumably already have a valid mode,
      ;; this is not a fatal error:
      (let ((success (hrt::output-configure-atomic config-map)))
        (unless success
          (log-string :error "Failed to apply output configuration ~A"
                      layout))
        success))))

(defun process-output-changes (timer)
  (declare (type hrt:timer-handle timer))
  (hrt:timer-handle-destroy timer)
  (setf (state-pending-output-timer *compositor-state*) nil)
  (multiple-value-bind (full-list added)
      (%get-output-list (hrt:timer-handle-data timer)
                        (state-outputs *compositor-state*))
    (log-string
     :trace
     "After configuration:~%~2TAdded: ~S~%~2T~%~2TAll: ~S"
     added full-list)
    ;; If there aren't any outputs,
    ;; configuration will always fail.
    (when (> (length full-list) 0)
      (multiple-value-bind (config-map layout)
          (find-output-configurations full-list)
        (log-string :info "Applying output configuration ~S:~%  ~S"
                    (when layout
                      (mahogany/output-config:output-layout-config-name layout))
                    (with-output-to-string (s)
                      (maphash (lambda (x y) (format s "  (~S ~S)~%" x y)) config-map)))
        (unless (hrt::output-configure-atomic config-map)
          (log-string :error "Failed to apply output configuration ~A"
                      layout)
          (setf config-map (%try-backup-configs full-list)))
        (dolist (new-output added)
          (remhash new-output config-map)
          (%add-output *compositor-state* new-output))
        ;; Because we removed the newly added outputs to the
        ;; map, it now contains just the outputs that need to have their
        ;; enabled-ness updated:
        (maphash (lambda (output config)
                   (declare (ignore config))
                   (%update-output-enabled *compositor-state* output))
                 config-map)))
    (unless (state-%current-frame *compositor-state*)
      (let ((cur-group (state-current-group *compositor-state*)))
        (group-focus cur-group (server-seat *compositor-state*))
        (setf (state-%current-frame *compositor-state*) (mahogany-group-current-frame cur-group))))))

(defun %make-output-process-timer (state change-data)
  (declare (type mahogany-state state))
  (let ((timer (hrt:server-make-timer (state-server state)
                                      #'process-output-changes
                                      change-data)))
    (hrt:timer-handle-update timer *output-debounce-msec*)
    timer))

(defun mahogany-state-output-add (state hrt-output)
  (declare (type mahogany-state state)
           (type cffi:foreign-pointer hrt-output))
  (let* ((mh-output (hrt:make-output hrt-output)))
    (log-string :debug "New output added ~S" (hrt:output-full-name mh-output))
    (alexandria:if-let ((timer (state-pending-output-timer state)))
      (let ((data (hrt:timer-handle-data timer)))
        (hrt:timer-handle-update timer *output-debounce-msec*)
        (push mh-output (pending-output-changes-added data)))
      (setf (state-pending-output-timer state)
            (%make-output-process-timer
             state
             (make-pending-output-changes
              :added (list mh-output)))))))

(declaim (inline %find-output))
(defun %find-output (hrt-output state)
  "Return the output tracking HRT-OUTPUT, or NIL if STATE has none."
  (declare (type mahogany-state state))
  (alexandria:when-let ((container (%find-output-container hrt-output state)))
    (tree:output-container-output container)))

(defun %remove-output-container (state hrt-output)
  (declare (type mahogany-state state)
           (type hrt:output hrt-output))
  (with-accessors ((cur-outputs state-cur-outputs)
                   (cur-frame state-%current-frame)
                   (groups state-groups))
      state
    (alexandria:if-let ((output-container (%find-output-container
                          (hrt:output-hrt-output hrt-output)
                          state)))
      (let ((mh-output (tree::output-container-output output-container)))
        (log-string :debug "Output removed ~S" (hrt:output-full-name mh-output))
        (loop for g across groups
              do (group-remove-output g output-container (server-seat state)))
        (setf cur-outputs (delete output-container cur-outputs :test #'equalp))
        ;; We could have removed the current frame,
        ;; so switch our focus around to keep us in a valid state.
        ;; Leave the rest of the output shuffling for the
        ;; configuration timer handler
        (typecase cur-frame
          (tree:layer-container
           (let ((container (tree:frame-parent cur-frame)))
             (when (hrt:output= (tree:output-container-output container)
                                hrt-output)
               (setf cur-frame (mahogany-group-current-frame
                            (state-current-group state))))))
          (t
           (setf cur-frame (mahogany-group-current-frame
                            (state-current-group state)))))
        (when cur-frame
          (tree:mark-frame-focused cur-frame (server-seat state))))
      (log-string :error "Removed an output that was never added to a container"))))

(defun mahogany-state-output-remove (state hrt-output)
  (declare (type mahogany-state state)
           (type cffi:foreign-pointer hrt-output))
  (with-accessors ((outputs state-outputs))
      state
    ;; The output is now invalid, so remove it from the state.
    (alexandria:if-let ((mh-output (find hrt-output (state-outputs state)
                                         :test #'cffi:pointer-eq
                                         :key #'hrt:output-hrt-output)))
      (progn
        ;; Again, we just found the location of this thing. Do
        ;; we really need to search it again?
        (setf outputs (delete mh-output outputs :test #'equalp))
        (%remove-output-container state mh-output)
        (hrt:destroy-output mh-output))
      (log-string :error "Removed an output that was never added"))
    ;; Start the timer:
    (alexandria:if-let ((timer (state-pending-output-timer state)))
      (let ((data (hrt:timer-handle-data timer)))
        (hrt:timer-handle-update timer *output-debounce-msec*)
        ;; We really shouldn't be using pointer-eq here,
        ;;  but it appears to be the best choice right now
        (alexandria:deletef (pending-output-changes-added data)
                            hrt-output
                            :test #'cffi:pointer-eq
                            :key #'hrt:output-hrt-output))
      (setf (state-pending-output-timer state)
            (%make-output-process-timer
             state
             (make-pending-output-changes
              :added (list)))))))

(defun %next-group-name (index)
  (concatenate 'string "GROUP-" (write-to-string index)))

(defun state-next-group-name (state)
  (let ((index (%next-group-index state)))
    (%next-group-name index)))

(defun state-find-group (state name)
  "Return the group in STATE named NAME, or NIL if there is none."
  (declare (type mahogany-state state)
           (type string name))
  (find name (state-groups state)
        :key #'mahogany-group-name :test #'string=))

(defun mahogany-state-group-add (state &key group-name (make-current t))
  (declare (type mahogany-state state))
  (let ((index (%next-group-index state)))
    (unless group-name
      (setf group-name (%next-group-name index)))
    (let ((new-group (%add-group state group-name index)))
      (with-accessors ((hidden-groups state-hidden-groups)
                       (state-outputs state-cur-outputs))
          state
        (loop for o across state-outputs
              do (group-add-output new-group o))
        (cond
          (make-current
           (ring-list:add-item hidden-groups
                               (state-current-group state))
           (setf (%state-current-group state) new-group))
          (t
           (ring-list:add-item hidden-groups new-group)))
        (log-string :trace "Hidden groups: ~S" hidden-groups))
      new-group)))

(defun mahogany-state-group-remove (state group)
  (declare (type mahogany-state state))
  (with-accessors ((groups state-groups)
                   (hidden-groups state-hidden-groups))
      state
    (when (= (length groups) 1)
      (log-string :warn "Cannot remove the only group")
      (return-from mahogany-state-group-remove))
    (if (find group groups :test #'equalp)
        (let* ((server (state-server state))
               (scene-tree (hrt:hrt-server-scene-tree server))
               (seat (hrt:hrt-server-seat server)))
          (cond
            ((equal group (state-current-group state))
             (let ((new-current (ring-list:pop-item hidden-groups)))
               (setf (%state-current-group state) new-current)
               (group-wakeup new-current seat)))
            (t
             (ring-list:remove-item hidden-groups group)))
          (setf groups (delete group groups
                               :test #'equalp))
          (group-transfer-views (state-current-group state) group)
          (destroy-mahogany-group group scene-tree seat)
          (log-string :trace "Hidden groups: ~S" hidden-groups))
        (log-string :error "could not find group to delete"))))

(defun mahogany-state-output-reconfigure (state)
  (declare (type mahogany-state state))
  (hrt:with-view-transaction ()
    (with-accessors ((groups state-groups)) state
      (loop for g across groups
            do (group-reconfigure-outputs g (state-cur-outputs state))))))

(defun mahogany-state-layers-arrange (state output)
  (declare (type mahogany-state state)
           (type tree:output-container output))
  (let ((hrt-output (tree:output-container-output output)))
    (log-string :debug "layer shell layers re-arranged on output ~S"
              (hrt:output-full-name hrt-output))
    (hrt:with-view-transaction ()
      (with-accessors ((groups state-groups)) state
        (loop for g across groups
              do (group-rearrange-output g hrt-output))))))

(defun mahogany-state-view-add (state view-ptr)
  (declare (type mahogany-state state)
           (type cffi:foreign-pointer view-ptr))
  (with-accessors ((view-tbl state-views)
                   (current-group state-current-group)
                   (server state-server))
      state
    (let ((new-view (group-add-initialize-view current-group view-ptr)))
      (setf (gethash (cffi:pointer-address view-ptr) view-tbl) new-view))))

(defun %find-view-in-groups (view groups)
  (find-if (lambda (g) (member view (mahogany-group-views g))) groups))

(defmacro %with-found-group (state (group-var view) &body body)
  `(alexandria:if-let ((,group-var (%find-view-in-groups ,view (state-groups ,state))))
     (progn
       ,@body)
     (log-string :error "Could not find mahogany view in any groups!")))

(defun mahogany-state-view-remove (state view-ptr)
  (declare (type mahogany-state state)
           (type cffi:foreign-pointer view-ptr))
  (with-slots (views groups) state
    (alexandria:if-let ((view (gethash (cffi:pointer-address view-ptr) views)))
      (progn
        (%with-found-group state (group view)
          (group-remove-view group view))
        (remhash (cffi:pointer-address view-ptr) views))
      (log-string :error "Could not find mahogany view associated with pointer ~S" view-ptr))))

(defun %cur-frame-set-from-group (state group)
  "Set the state's current frame to the given group's frame
if the group is current."
  (declare (type mahogany-state state)
           (type mahogany-group group))
  ;; We could get away with moving this check up to avoid redundancy,
  ;; as only some of the callers will call this with a group that
  ;; isn't current. This is safer though:
  (if (eq group (state-current-group state))
      (let ((cur-frame (mahogany-group-current-frame group)))
        (setf (state-%current-frame state) cur-frame)
        (tree:mark-frame-focused cur-frame (server-seat state)))
      (log-string :trace "Not changing current frame: group ~S not current"
                  (mahogany-group-name group))))

(defun mahogany-state-view-fullscreen (state view output set-fullscreen)
  (declare (type mahogany-state state)
         (type hrt:view view)
         (type (or null hrt:output) output))
  (%with-found-group state (group view)
    (log-string :debug
                "~@<Fullscreen requested (~:[no~;yes~]):~I ~:_view ~S ~:_on output ~S~:>"
                set-fullscreen view output)
	(group-set-fullscreen group view output set-fullscreen)
    (%cur-frame-set-from-group state group)))

(defun mahogany-state-view-map (state view)
  (declare (type mahogany-state state)
           (type hrt:view view))
  (%with-found-group state (group view)
    (group-map-view group view)
    ;; Mapping the view can cause focus to change:
    (%cur-frame-set-from-group state group)))

(defun mahogany-state-view-unmap (state view)
  (declare (type mahogany-state state)
           (type hrt:view view))
  (%with-found-group state (group view)
    (group-unmap-view group view)
    ;; Unmapping the view can cause focus to change:
    (%cur-frame-set-from-group state group)))

(defun mahogany-state-view-size-changed (state view)
  (declare (type mahogany-state state)
	       (type hrt:view view)
           (ignore state view))
  ;; For now, just check to see if the view is now under the cursor:
  (hrt:dirty-view-transaction)
  ;; TODO: Center the view in its frame if the dimensions do not match. May
  ;;  also need to do something if it's now bigger than the frame:
  )

(defun mahogany-state-view-maximize (state view)
  (declare (type mahogany-state state)
           (type hrt:view view))
  (%with-found-group state (group view)
    (if (member *follow-config-events* '(:all :maximize))
        (group-maximize-view group view)
        (hrt:view-configure view))))

(defun mahogany-state-view-minimize (state view)
  (declare (type mahogany-state state)
           (type hrt:view view))
  (%with-found-group state (group view)
    (if (member *follow-config-events* '(:all :minimize))
        (group-minimize-view group view)
        (hrt:view-configure view))))

(defun state-next-hidden-frame (state)
  (declare (type mahogany-state state))
  (when (group-frame-p (state-current-frame state))
    (let ((group (state-current-group state)))
      (group-next-hidden group)
      (%cur-frame-set-from-group state group))))

(defun state-prev-hidden-frame (state)
  (declare (type mahogany-state state))
  (when (group-frame-p (state-current-frame state))
    (let ((group (state-current-group state)))
      (group-previous-hidden group)
      (%cur-frame-set-from-group state group))))

(defun state-next-hidden-group (state)
  (declare (type mahogany-state state))
  (let ((current-group (state-current-group state))
        (hidden-groups (state-hidden-groups state)))
    (when (> (ring-list:ring-list-size hidden-groups) 0)
      (setf (%state-current-group state) (ring-list:swap-next hidden-groups current-group))
      (log-string :trace "Hidden groups: ~S" hidden-groups))))

(defun state-prev-hidden-group (state)
  (declare (type mahogany-state state))
  (let ((current-group (state-current-group state))
        (hidden-groups (state-hidden-groups state)))
    (when (> (ring-list:ring-list-size hidden-groups) 0)
      (setf (%state-current-group state) (ring-list:swap-previous hidden-groups current-group))
      (log-string :trace "Hidden groups: ~S" hidden-groups))))

(config-system:defconfig grab-pointer-cursor "help"
  string
  "The cursor image to use for the grab pointer.")

(defun state-move-view (state source dest view)
  "Move the given view from SOURCE to DEST groups"
  (group-move-view source dest view)
  (%cur-frame-set-from-group state source))

(defun state-transfer-views (state source dest)
  (group-transfer-views source dest)
  (%cur-frame-set-from-group state source))

(defun state-remove-cur-group-frame (state)
  (declare (type mahogany-state state))
  (when (group-frame-p (state-current-frame state))
    (let ((cur-group (state-current-group state)))
      (group-remove-current-frame cur-group)
      (%cur-frame-set-from-group state cur-group))))

(defun state-grab-seat (state)
  (declare (type mahogany-state state))
  (let ((seat (server-seat state)))
    (unless (hrt:seat-grabbed-p seat)
      (tree:unmark-frame-focused (state-%current-frame state)
                                 seat)
      (hrt:seat-grab seat grab-pointer-cursor))))

(defun state-ungrab-seat (state)
  (declare (type mahogany-state state))
  (let ((seat (server-seat state)))
    (hrt:hrt-seat-ungrab seat)
    (tree:mark-frame-focused (state-%current-frame state)
                             seat)))

(defun state-lock (state)
  (declare (type mahogany-state state))
  (when (key-state-active-p (state-key-state state))
    (reset-keybinding-state state))
  (let ((seat (server-seat state)))
    (tree:unmark-frame-focused (state-%current-frame state)
                               seat)))

(defun state-unlock (state)
  (declare (type mahogany-state state))
  (let ((seat (server-seat state)))
    (tree:mark-frame-focused (state-%current-frame state)
                             seat)))

(defun state-set-cursor-theme (state theme-name &optional (cursor-size 24))
  (declare (type mahogany-state state))
  (hrt:seat-cursor-set-theme (server-seat state)
									   theme-name
                                       cursor-size))

(defun mahogany-set-keymap (state &key (rules (cffi:null-pointer)) (keymap-flags :no-flags))
  "Set the xkb keymap using the provided rules and flags. Signals a
KEYMAP-CREATION-ERROR if the rules are invalid or malformed."
  (declare (type mahogany-state state))
  (let* ((seat (hrt:hrt-server-seat (state-server state)))
	 (success (hrt:hrt-seat-set-keymap seat rules keymap-flags)))
    (unless success
      ;; TODO: register with xkb's logging handling to get
      ;; some sort of usable error message?
      ;; Either that, or just turn this into a warning or return a boolean?
      (error 'xkb:keymap-creation-error))))

(declaim (ftype (function (mahogany-state cffi:foreign-pointer) (or null hrt:output))
                %get-or-autoassign-output))
(defun %get-or-autoassign-output (state hrt-layer-shell)
  (declare (type mahogany-state state))
  (alexandria:if-let ((hrt-output (hrt:hrt-layer-surface-output hrt-layer-shell)))
    (%find-output hrt-output state)
    (let ((current-output (group-current-output (state-current-group state))))
      ;; TODO: try to use the fallback output:
      (unless current-output
	    (log-string :error "Could not auto-assign output to layer surface")
	    (return-from %get-or-autoassign-output nil))
      (hrt:hrt-layer-shell-surface-set-output hrt-layer-shell
                                              (hrt:output-hrt-output current-output))
      current-output)))

(defun mahogany-state-layer-shell-handle (state hrt-layer-shell)
  (declare (type mahogany-state state))
  (let ((output (%get-or-autoassign-output state hrt-layer-shell)))
    (if (and output
             (hrt:layer-shell-surface-place hrt-layer-shell output))
        (hrt:hrt-layer-shell-finish-init hrt-layer-shell)
        (hrt:hrt-layer-shell-surface-abort hrt-layer-shell))))

(defun state-layer-surface-add (state hrt-layer-surface)
  (declare (type mahogany-state state))
  (let* ((surfaces (state-layer-surfaces state))
         (new-surface (hrt:make-layer-surface hrt-layer-surface))
         (interactivity (hrt:layer-surface-keyboard-interactivity new-surface)))
    (setf (gethash (cffi:pointer-address hrt-layer-surface) surfaces) new-surface)
    (alexandria:if-let ((output-container (%find-output-container
                                           (hrt:layer-surface-output new-surface)
                                           state)))
      (progn
        (log-string
         :info
         "New Layer surface on output ~S~%, layer ~S with keyboard ~S keyboard"
         (tree::output-container-output output-container)
         (hrt::layer-surface-layer new-surface)
         interactivity)
        ;; If the surface can't be focused, don't do anything to place it.
        ;; Otherwise, add it to the tree data structure so we can navigate
        ;; to it by keyboard. The only difference between exclusive and
        ;; "on demand" surfaces is that we focus exclusive surfaces when
        ;; they appear.
        ;; We need to do something different
        ;; in the future for bottom or background surfaces.
        (unless (eq :layer-shell-keyboard-none interactivity)
          (let ((add-node (tree::output-container-add-layer-shell output-container new-surface)))
            (when (eq :layer-shell-keyboard-exclusive interactivity)
              (state-focus-frame state add-node (server-seat state))))))
      (log-string :debug "Layer surface mapped on an output we don't track"))))

(defun state-layer-surface-remove (state hrt-layer-surface)
  (declare (type mahogany-state state))
  (let ((surfaces (state-layer-surfaces state))
        (surface-ptr (cffi:pointer-address hrt-layer-surface)))
    (alexandria:if-let ((surface (gethash surface-ptr surfaces)))
      (let* ((output-container (%find-output-container
                                (hrt:layer-surface-output surface)
                                state))
             ;; Surfaces without keyboard interactivity never get a frame
             (removed-frame (when (and output-container
                                       (hrt::layer-surface-container surface))
                              (tree::output-container-remove-layer-shell
                               output-container surface))))
        (when (and removed-frame (eq (state-current-frame state) removed-frame))
          (state-focus-frame state (mahogany-group-current-frame
                                    (state-current-group state))
                             (server-seat state)))
        (remhash surface-ptr surfaces))
      (log-string :error "Unmapping layer surface that was never mapped"))))
