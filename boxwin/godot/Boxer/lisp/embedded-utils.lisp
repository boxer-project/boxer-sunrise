(in-package :boxer)

;;;
;;; Godot Repaint Pass 1
;;;

(defmethod godot-dimensions ((self screen-row) depth)
  (with-slots (wid hei actual-obj screen-chas baseline x-offset y-offset) self
    ;; Watch out, this is a little flaky since we aren't going through the
    ;; normal deletion protocol for inferior screen boxes
    (clear-storage-vector screen-chas)

    (do* ((cha-no 0 (+ cha-no 1))
          (inf-actual-obj (cha-at-cha-no actual-obj cha-no)
                          (cha-at-cha-no actual-obj cha-no))
          (inf-screen-obj))

      ;; do* check /return
      ((null inf-actual-obj)
        nil)

      ;; do* statements
      ;; now match screen and editor...
      (setq inf-screen-obj
            (if (cha? inf-actual-obj)
              inf-actual-obj
              (allocate-screen-obj-for-use-in
                              inf-actual-obj (lowest-screen-box self))))
      (append-screen-cha self inf-screen-obj)
      (unless (screen-cha? inf-screen-obj)
        (godot-dimensions inf-screen-obj depth)))))

(defmethod godot-dimensions ((self screen-box) depth)
  ;; Increment for screen-box, but now for screen-rows
  (setf depth (1+ depth))

  ;; Bits from internal-dimensions
  (with-slots (actual-obj box-type screen-rows ) self
    (port-redisplaying-history (actual-obj)
      (cond ((and (port-box? actual-obj)
                  (port-has-been-displayed-enough? actual-obj))
              ;; The Actual Box is part of a circular structure AND
              ;; we have already displayed the port the required number
              ;; of times, so we erase and remove whatever is in
              ;; the box, then...
              (when (and (not-null screen-rows)
                        (not (box-ellipsis-style? screen-rows)))
                (queue-for-deallocation-screen-rows-from screen-rows 0)
                (kill-screen-rows-from self 0))
              ;; put a Box ellipsis marker into the
              ;; inferiors slot of the screen box
              (setq screen-rows *box-ellipsis-current-style*))
            (t
              ;; If the port has an ellipsis marker when it shouldn't,
              ;; then erase and remove it
              (when (and (port-box? actual-obj)
                        (box-ellipsis-style? screen-rows))
                ;; PORTNOTE: still needed ?
                (setq screen-rows (allocate-storage-vector 8)))

            (do*
              ;; Vars
              ((row-no 0 (1+ row-no))
               (inf-actual-obj (first-inferior-row actual-obj)
                               (next-row inf-actual-obj))
               (inf-screen-obj (screen-row-at-row-no self row-no inf-actual-obj)
                               (screen-row-at-row-no self row-no inf-actual-obj)))
              ;; End / Result
              ((or (null inf-actual-obj))
                ;; If there are less rows than the last repaint we'll need to trim the extra
                ;; screen-rows
                (sv-delete-to-end screen-rows row-no)
                nil)
              ;; Step
              (setf (slot-value inf-screen-obj 'actual-obj) inf-actual-obj)
              (setf (screen-box inf-screen-obj) self)
              (setf (slot-value inf-actual-obj 'screen-objs) (list (cons self inf-screen-obj)))
              (godot-dimensions inf-screen-obj depth)))))))

(defmethod godot-dimensions ((self sprite-screen-box) depth)
  nil)

;;;
;;; End Godot Repaint Pass 1
;;;

(defun link_initial_box_to_node (gdnode gdrow)
  (godot-dimensions *outermost-screen-box* 1)

  (putprop *outermost-screen-box* gdnode :gdnode)
  (putprop (first-screen-row *outermost-screen-box*) gdrow :gdnode)

  (putprop *initial-box* gdnode :gdnode)
  (putprop (first-inferior-row *initial-box*) gdrow :gdnode)

  (setup-initial-fonts)

  (gdboxer-set-property gdnode "boxer_box" *initial-box*)
  (gdboxer-set-property gdnode "boxer_screen_box" *outermost-screen-box*)

  (gdboxer-set-property gdrow "boxer_screen_row" (first-screen-row *outermost-screen-box*))

  (let ((godot-name-row (gdboxer-get-name-row gdnode))
        (world-name (name *initial-box*)))
    ;; Currently the initial box name is always a string...
    (dotimes (cha-no (length world-name))
      (godot-insert-cha-signal godot-name-row (char world-name cha-no) cha-no))))

(defmethod fetch-godot-obj (obj)
  (format t "~%nil fetch-godot-obj~%")
  nil)

(defmethod fetch-godot-obj ((self box))
  (fixup-screen-obj self)
  (let* ((godot-box (getprop self :gdnode)))
    (unless godot-box
      (setf godot-box (gdboxer-make-box-internal self (car (screen-objs self))))
      (putprop self godot-box :gdnode))
    godot-box))

(defmethod fetch-godot-obj ((self graphics-sheet))
  (let* ((godot-graphics-sheet (getprop self :gdnode)))
    (unless godot-graphics-sheet
      (setf godot-graphics-sheet (gdboxer-make-graphics-sheet self))
      (putprop self godot-graphics-sheet :gdnode))
    godot-graphics-sheet))

(defmethod fetch-godot-obj ((self row))
  ;; Hack for now until we remove usage of this
  (let ((first-scr-obj (car (screen-objs self))))
    (unless first-scr-obj
      (setf first-scr-obj (fixup-screen-obj self))
      (setf (slot-value self 'screen-objs) (list (cons self first-scr-obj))))
    (fetch-godot-obj first-scr-obj)))

(defmethod fetch-godot-obj ((self turtle))
  (let* ((godot-turtle (getprop self :gdnode)))
    (unless godot-turtle
      (setf godot-turtle (gdboxer-make-turtle self))
      (putprop self godot-turtle :gdnode))
    godot-turtle))

(defmethod fetch-godot-obj ((self screen-box))
  ;; TODO just for now, get this from the actual box
  (fetch-godot-obj (screen-obj-actual-obj self)))

(defmethod fetch-godot-obj ((self screen-row))
  (let ((godot-row (getprop self :gdnode)))
    (unless godot-row
      (setf godot-row (gdboxer-make-row self))
      (putprop self godot-row :gdnode)
      (fill-in-godot-row godot-row (screen-obj-actual-obj self)))
    godot-row))

;; (defmethod initialize-instance :after ((self row)  &rest init-plist)
;;   (fetch-godot-obj self))

;;;
;;; Filling in screen-objs
;;;


;; TODO This will need to be adjusted for ports
(defun fill-in-screen-objs (&optional (obj *initial-box*))
  (cond
   ((box? obj)

    (if (fixed-size? obj)
      (multiple-value-bind (wid hei) (fixed-size obj)
        (godot-call (fetch-godot-obj obj) "set_fixed_box_size" wid hei))
      (godot-call (fetch-godot-obj obj) "reset_box_size"))

    (do-box-rows ((row obj))
      (allocate-screen-obj-for-use-in row (car (screen-objs obj)))
      (fill-in-screen-objs row))

    (let ((top (boxtop obj)))
      (when (eq (type-of top) 'graphics-sheet)
        (let ((godot-graphics-sheet (fetch-godot-obj top)))
          (godot-update-graphics-sheet top top)
          (godot-call (fetch-godot-obj obj) "set_graphics_boxtop" godot-graphics-sheet))))

    (set-display-style (car (screen-objs obj)) (display-style obj))
    (gdboxer-update-screen-box (fetch-godot-obj obj) (car (screen-objs obj))) ;; adjust for ports
    (putprop (car (screen-objs obj)) (fetch-godot-obj obj) :gdnode)) ;; adjust for ports
   ((row? obj)
    nil)))

(defun update-row-typography (obj) ; obj should be a row
  (when obj
    (let ((godot-row (fetch-godot-obj obj))
          (cha-no 0)
          (cur-bfd nil)
          (cur-font nil)
          (cur-color nil))
        (do-row-chas ((cha obj))
          (cond ((box? cha)
                 (when (null (screen-objs cha))
                   (allocate-screen-obj-for-use-in cha (car (screen-objs obj))))
                 (fill-in-screen-objs cha))
            (t
             (setf cur-bfd (closest-bfd obj cha-no))
             (setf cur-font (bfd-font-no cur-bfd)
                   cur-color (bfd-color cur-bfd))

             (godot-call godot-row "set_cha_font" cha-no cur-font (font-name cur-font) (font-size cur-font) (gboolean (bold-font? cur-font)) (gboolean (italic-font? cur-font)))
             (godot-call godot-row "set_cha_color" cha-no (aref cur-color 1) (aref cur-color 2) (aref cur-color 3) (aref cur-color 4))))

          (incf cha-no)))))

(defun update-selected-regions (&optional (regions (selected-region-list *boxer-pane*)))
  (cond (regions
         (godot-call-main "reset_highlights")
         (dolist (region regions)
         (with-region-top-level-bps (region :start-bp-name start-bp :stop-bp-name  stop-bp)
           (flet ((first-row? (row) (eq row (bp-row start-bp)))
                   (last-row?  (row) (eq row (bp-row stop-bp))))
             (do-region-rows (rr region)
               (let ((start-idx 0)
                     (end-idx (length-in-chas rr)))
                 (when (first-row? rr)
                   (setf start-idx (bp-cha-no start-bp)))
                 (when (last-row? rr)
                   (setf end-idx (bp-cha-no stop-bp)))
                 (godot-call-main "highlight_row" (fetch-godot-obj rr) start-idx end-idx)))))))
    (t
     (godot-call-main "reset_highlights"))))

(defmethod push-selected-region :after ((self boxer-canvas) region)
  (update-selected-regions))

(defmethod delete-selected-region :after ((self boxer-canvas) region)
  (update-selected-regions))

(defmethod set-interval-bps :after (interval bp1 bp2)
  ;; TODO at the moment this method is only used for *region-being-defined*, if that changed we would
  ;; need to check for that.
  (update-selected-regions))

;;;
;;; CHAS
;;;

(defmethod chas-array-slide-chas-pos :after (chas-array strt-cha-no
                                  distance old-active-length)
  (let ((row (chas-array-parent-row chas-array)))
    (when row
      (let ((godot-row (fetch-godot-obj row)))
        (format t "%Embedded: chas-array-slide-chas-pos: start: ~A dist: ~A old-length: ~A"
          strt-cha-no distance old-active-length)
        (godot-call godot-row "slide_chas_pos" strt-cha-no distance)
        ))))

(defmethod chas-array-slide-chas-neg :after (chas-array strt-cha-no
                                  distance old-active-length)
  (let ((row (chas-array-parent-row chas-array)))
    (when row
      (let ((godot-row (fetch-godot-obj row)))
        (format t "%Embedded: chas-array-slide-chas-neg: start: ~A dist: ~A old-length: ~A"
          strt-cha-no distance old-active-length)))))

(DEFMETHOD DELETE-CHA-AT-CHA-NO :after ((SELF ROW) CHA-NO)
  (let ((godot-row (fetch-godot-obj self)))
    (when godot-row
      ;; Delete-cha-at-cha-no works by setting a cha, then sliding the size of chas-array
      ;; Once we implement slide-cha-neg in godot, and array sizing from regular slide chas,
      ;; this entire defmethod :after may not be necessary anymore
      (godot-call godot-row "sync_row_size" (length-in-chas self)))))

(defmethod delete-chas-between-cha-nos :after ((self row) strt-cha-no stop-cha-no)
  (let ((row (fetch-godot-obj self)))
    (when row
      (godot-call-main "_on_gd_boxer_boxer_delete_chas_between_cha_nos" row strt-cha-no stop-cha-no))))

;;;
;;; ROWS
;;;

(defun godot-insert-cha-signal (godot-row cha cha-no)
  (when (and godot-row (not (ffi:null-pointer-p godot-row)))
    (if (cha? cha)
      (godot-call godot-row "set_cha" (char-code cha) cha-no)
      (godot-call godot-row "set_cha" (fetch-godot-obj cha) cha-no))))

(defun fill-in-godot-row (godot-row row)
  "Fill in the godot-row with the contents of row, assuming nothing has been added to it yet."
  (when (chas-array row)
    (let ((cha-no 0))
      (do-row-chas ((cha row))
        (godot-insert-cha-signal godot-row cha cha-no)
        (incf cha-no)))))

(defmethod make-row :around (list)
  (let* ((new-row (call-next-method))
         (insert-pos 0)
         (godot-row (fetch-godot-obj new-row)))
    new-row))

(defmethod set-name :after ((self box) new-name-row)
  ;; TODO Occasionally new-name-row is a String, but I think that's literally just for the
  ;; WORLD name-row, but still revisit this.

  ;; TODO sgithens 2026-04-02 There are some issues here still with WASM and new-name-row being
  ;; a simple array? (concatenate 'string new-name-row) doesn't seem to fully solve it
  #-emscripten
  (let* ((godot-box (fetch-godot-obj self))
         (godot-name-row nil))
    (setf godot-name-row (gdboxer-get-name-row godot-box))
    (putprop new-name-row godot-name-row :gdnode)
    ;; Populate the new row, assuming the name has already been set in this name-row
    ;; TODO replace with fill-in-godot-row
    (let ((cha-no 0))
      (do-row-chas ((cha new-name-row))
        (godot-insert-cha-signal godot-name-row cha cha-no)
        (incf cha-no)))))

(defmethod fixup-screen-obj (obj)
  nil)

(defmethod fixup-screen-obj ((self row))
  "Returns the first screen-obj, creating it if necessary."
  ;; See lodisp screen-row-at-row-no for creation mechanics. TODO refactor
  (let ((scr-row (car (screen-objs self))))
    (unless scr-row
      (setf scr-row (make-instance 'screen-row))
      (re-init scr-row self))
    scr-row))

(defmethod fixup-screen-obj ((self box))
  "Returns the box first screen-obj"
  (let ((scr-box (car (screen-objs self))))
    (unless scr-box
      (setf scr-box (make-instance 'screen-box))

      (setf (screen-obj-actual-obj scr-box) self)
      (setf (slot-value self 'screen-objs) (list (cons self scr-box)))

      (when (superior-box self)
        (push (cons (car (screen-objs (superior-box self))) scr-box)
                (slot-value self 'screen-objs))))
    scr-box))

(defun gdboxer-make-box-internal (box scr-box)
  (let ((godot-box (gdboxer-make-box box scr-box)))
    (cond ((doit-box? box)
           (godot-call godot-box "toggle_to_doit"))
          ((data-box? box)
           (godot-call godot-box "toggle_to_data"))
          (t
           nil))
    godot-box))

(defmethod (setf superior-box) :after (sup-box row)
  (when sup-box
    (let* ((godot-box (fetch-godot-obj sup-box))
           (godot-row nil))
      (setf godot-row (if (name-row? row)
                        (gdboxer-get-name-row godot-box)
                        (fetch-godot-obj row)))
      (unless godot-row
        (format t "setf superior-box with nil row.")
        (error "Does this ever happen?")
        (setf godot-row (gdboxer-make-row row)) ;; <--- this needs to be updated to be a screen row!
        (putprop row godot-row :gdnode)
        (fill-in-godot-row godot-row row))
      ;; TODO TODO TODO, this null pointer check is because I'm still figuring out how to get the name row...
      ;; because we make this box and try to get the name-row before it's added to the scene treee...
      ;; so I can add the turtle boxes now, but the names of the rows aren't showing up

      ;; Name Row Stuff
      (cond
        ((and (name-row? row) (not (ffi:null-pointer-p godot-row)))
         (putprop row godot-row :gdnode)
         (fill-in-godot-row godot-row row)
         (godot-call godot-row "set_superior_box" godot-box))
        ((name-row? row) ;; must be null still, we'll set the special godot property to fill it in later
         (gdboxer-set-property godot-box "queued_name" (coerce (name sup-box) 'string))
         (gdboxer-set-property godot-box "queued_name_row_boxerref" row)))))

  (when (not (name-row? row))
    (godot-call (fetch-godot-obj row) "set_superior_box" (fetch-godot-obj sup-box))))

(defmethod (setf next-row) :after (value row)
  ;; We're going to implement this for cases where the value is not nil, meaning an
  ;; actual row is getting put in next.
  (when value
    (godot-call (fetch-godot-obj row) "set_next_row" (fetch-godot-obj value))))

(defmethod delete-row-at-row-no :after ((box box) pos &optional (check-closet t))
  ;; TODO sgithens Does this get a negative value or something for the closet row?
  (let ((godot-box (fetch-godot-obj box)))
    (godot-call godot-box "delete_row_at_row_no" pos)))

(defmethod kill-box-contents :before ((self box) &optional (check-closet t))
  (let ((godot-box (fetch-godot-obj self)))
    (dotimes (i (length-in-rows self))
      (godot-call godot-box "delete_row_at_row_no" 0))))

(defun godot-insert-row-at-row-no (godot-box godot-row pos)
  (godot-call godot-box "insert_row_at_row_no" godot-row pos)
  godot-row)

;;;
;;; DISPLAY STYLES
;;;
(defun godot-update-display-style (disp-style)
  (let ((style (display-style-style disp-style))
        (box (display-style-parent disp-style))
        (godot-box nil))
    (when box
      (setf godot-box (fetch-godot-obj box))
      (gdboxer-set-graphics-mode-p godot-box (if (display-style-graphics-mode? disp-style) 1 0))
      (cond
        ((fixed-size? box)
        (gdboxer-set-property godot-box "display_style" 3))
        ((eq style :normal)
        (gdboxer-set-property godot-box "display_style" 2))
        ((eq style :shrunk)
        (gdboxer-set-property godot-box "display_style" 1))
        ((eq style :supershrunk)
        (gdboxer-set-property godot-box "display_style" 0))
        (t
        (error "Unknown godot-update-display-style-style: ~A" style))))))

(defmethod (setf display-style-style) :after (new-style dis-style)
  (godot-update-display-style dis-style))

(defmethod (setf display-style-graphics-mode?) :after (new-graphics-mode dis-style)
  (godot-update-display-style dis-style))

(defmethod set-fixed-size :after ((self box) new-fixed-wid new-fixed-hei)
  ;; TODO
)

;;;
;;; BOXES
;;;

(defmethod (setf superior-row) :after (row box)
  (when (and row box)
    (let ((godot-row (fetch-godot-obj row))
          (godot-box (fetch-godot-obj box)))
      ;; Set up the attached screen-box, which will always be there for the main tree. There may be extra ones
      ;; for port subtrees
      ;; (format t "~%Superior row after: ~A ~A~%" (name box) (superior-box row))
      ;; (let ((new-scr-box (allocate-screen-obj-for-use-in box (car (screen-objs (superior-box row))))))
      ;;   (setf (screen-obj-actual-obj new-scr-box) box)
      ;;   (gdboxer-update-screen-box godot-box new-scr-box)
      ;; )
      )))

;; Full Screening Boxes
(defmethod set-outermost-screen-box-in-window :before ((window boxer-canvas) new-outermost-screen-box)
  ;; TODO Check if it's the *initial-box* first
  ;; (let* ((cur-outermost-screenbox (slot-value window 'outermost-screen-box))
  ;;        (cur-outermost-box  (screen-obj-actual-obj cur-outermost-screenbox))
  ;;        (cur-parent-row (superior-row cur-outermost-box)))

  ;; )

  (godot-call-main "set_outermost_screenbox" (fetch-godot-obj new-outermost-screen-box)))


(defmethod display-style-list :before ((self box))
  (setf (display-style-parent (slot-value self 'display-style-list)) self))

(defmethod (setf display-style-list) :after (new-style box)
  (godot-update-display-style new-style))

(defmethod set-type :after ((self box) new-type)
  (let ((godot-box (fetch-godot-obj self)))
    (when godot-box
      (cond ((equalp (symbol-name new-type) "DOIT-BOX")
           (godot-call godot-box "toggle_to_doit"))
          ((equalp (symbol-name new-type) "DATA-BOX")
           (godot-call godot-box "toggle_to_data"))
          (t
           nil)))))

;; For some reasion it's very important that this one be :before
(defmethod (setf first-inferior-row) :before (row box)
  (when (and row box)
    (let ((godot-row (fetch-godot-obj row))
          (godot-box (fetch-godot-obj box)))
      (godot-insert-row-at-row-no godot-box godot-row 0))))

(defmethod (setf display-style-list) :after (ds box)
  (setf (display-style-parent ds) box)
  (godot-update-display-style ds))

(defmethod insert-row-at-row-no :after ((box box) row row-no
                                       &optional (check-closet t))
  "This could either be a brand new row (which doens't have a gdnode) or an existing
   row that just needs to be moved to a different place."
  (let ((godot-row (fetch-godot-obj row))
        (godot-box (fetch-godot-obj box)))
      (progn
        (when (and godot-box (not (eq row-no (row-row-no box row))))
          ;; I'm not sure this putprop is really necessary??
          (putprop row (godot-insert-row-at-row-no godot-box godot-row row-no) :gdnode)))))

(defmethod insert-row-after-row :after ((box box) row after-row &optional (check-closet t))
  (let ((after-row-no (row-row-no box after-row))
        (godot-row (fetch-godot-obj row))
        (godot-box (fetch-godot-obj box)))
    (godot-insert-row-at-row-no godot-box godot-row (1+ after-row-no))))

(defmethod godot-update-boxtop (obj)
  nil)

(defmethod godot-update-boxtop ((self box))
  (let ((godot-box (fetch-godot-obj self))
        (boxtop (getprop self :boxtop))
        (boxtop_code 1))
    ;; See Box.gd enum BoxtopType
    (cond ((eq boxtop :name-only)
           (setf boxtop_code 3))
      ((eq boxtop :framed)
       (setf boxtop_code 2))
      ((eq boxtop :folder)
       (setf boxtop_code 4))
      ((eq boxtop :xref)
       (setf boxtop_code 6))
      ((eq boxtop :standard)
       (setf boxtop_code 1))
      (t
      ;;  (format t "UNKNOWS BOXTOP TYPE: ~A~%" boxtop)
      ;;  (setf boxtop 0)
       ))
    (gdboxer-set-property godot-box "boxtop_type" boxtop_code)))

;;;
;;; SCREEN-BOXES
;;;

(defmethod screen-obj-actual-obj ((self boxer-canvas))
  nil
)

(defmethod shrunken? (obj)
  nil)

(defmethod shrunken? ((self screen-box))
  ;; Overriding existing shrunken to use actual-objs rather than the screen-objs
  (shrunken? (screen-obj-actual-obj self)))

;;;
;;; GRAPHICS-SHEETS
;;;
(defun gboolean (value)
  (if value 1 0))

(defun godot-call (godot-obj func_name &rest args)
  (gdboxer-call-godot (coerce (append (list godot-obj func_name) args) 'vector)))

(defun godot-call-main (func_name &rest args)
  (gdboxer-call-godot-main (coerce (append (list func_name) args) 'vector)))


(defmethod clear-box :after ((self box) &key (bitmap-p t) (graphics-list-p t))
  (godot-call (fetch-godot-obj self) "clear_box" (gboolean bitmap-p) (gboolean graphics-list-p)))

(defun godot-init-graphics-sheet (box)
  ;; For use in on-ready. If this is a graphics box, then update it's sheet
  (when (graphics-box? box)
    (godot-update-graphics-sheet box (graphics-info box)))
  (when (sprite-box? box)
    (godot-update-graphics-object box)))

(defun godot-update-graphics-object (box)
  (let* ((godot-box (fetch-godot-obj box)))
    (gdboxer-set-property godot-box "flipped_box_type" 2)))

(defun godot-update-graphics-sheet (box sheet)
  ;; `box` can either be the box or the graphics-sheet itself (for boxtops)
  (let* ((godot-box (fetch-godot-obj box))
         (pixmap (graphics-sheet-bit-array sheet)))
    ;; draw-wid draw-hei
    (godot-call godot-box "set_draw_dims" (graphics-sheet-draw-wid sheet) (graphics-sheet-draw-hei sheet))

    ;; bit-array
    (when pixmap
      (gdboxer-set-graphics-sheet-bit-array godot-box (ogl-pixmap-width pixmap) (ogl-pixmap-height pixmap) (ogl-pixmap-texture pixmap)))

    ;; draw-mode

    ;; graphics-command-list
    (let ((gl (graphics-sheet-graphics-list sheet)))
      (when gl
        (do-vector-contents (com gl)
          (let ((command (coerce com 'list)))
            (push-graphics-command godot-box (nth 0 command) (nth 1 command) (nth 2 command) (nth 3 command) (nth 4 command) (nth 5 command))))))

    ;; background
    (let ((value (graphics-sheet-background sheet)))
      (when value
        (godot-call godot-box "set_background" (aref value 1) (aref value 2) (aref value 3) (aref value 4))))
  ))

(defmethod (setf graphics-sheet-background) :after (value sheet)
  (when value
    (let ((box (graphics-sheet-superior-box sheet)))
      (when (and box (fetch-godot-obj box))
        (godot-call (fetch-godot-obj box) "set_background" (aref value 1) (aref value 2) (aref value 3) (aref value 4))))))

(defmethod (setf graphics-info) :after ((sheet graphics-sheet) box)
  (let* ((godot-box (fetch-godot-obj box)))
    (gdboxer-set-property godot-box "flipped_box_type" 1)
    (godot-update-graphics-sheet box sheet)))



;;;
;;; GRAPHICS-OBJECTS
;;;

(defun apply-graphics-list (godot-obj gl)
  (when gl
    (do-vector-contents (com gl)
      (let ((command (coerce com 'list)))
        (push-graphics-command godot-obj (nth 0 command) (nth 1 command) (nth 2 command) (nth 3 command) (nth 4 command) (nth 5 command))))))

;; Adding removing sprites from a box
(defmethod add-graphics-object :after ((self box) turtle)
  (format t "add-graphics-object box: ~A graphics-obj: ~A~%" self turtle)
  (format t "   the shape2: ~A~%" (box-interface-value (slot-value turtle 'shape)))
  (let ((godot-box    (fetch-godot-obj self))
        (godot-turtle (fetch-godot-obj turtle)))
    (godot-call godot-box "add_turtle" godot-turtle)

    ;; shape
    (apply-graphics-list godot-turtle (box-interface-value (slot-value turtle 'shape)))
    ;; position
    (gdboxer-set-property godot-turtle "position_x" (box-interface-value (slot-value turtle 'x-position)))
    (gdboxer-set-property godot-turtle "position_y" (box-interface-value (slot-value turtle 'y-position)))
    ;; heading
    (gdboxer-set-property godot-turtle "rotation_degrees" (box-interface-value (slot-value turtle 'heading)))
    ;; size
    (gdboxer-set-property godot-turtle "locked_scale" (box-interface-value (slot-value turtle 'sprite-size)))
    ;; shown?
    (gdboxer-set-property godot-turtle "visible" (gboolean (box-interface-value (slot-value turtle 'shown?))))

    ))

(defmethod remove-graphics-object :after ((self box) old-object)
  (format t "remove-graphics-object box: ~A graphics-obj: ~A" self old-object))

(defmethod (setf graphics-info) :after ((sheet graphics-object) box)
  (format t "setf graphics-info with Turtle type object~%")
  (let* ((godot-box (fetch-godot-obj box)))
    (gdboxer-set-property godot-box "flipped_box_type" 2)))

(defmethod move-to :after ((self graphics-object) x-dest y-dest
                    &optional dont-update-box)
  (let* ((godot-turtle (fetch-godot-obj self)))
    (gdboxer-set-property godot-turtle "position_x" x-dest)
    (gdboxer-set-property godot-turtle "position_y" y-dest)))

(defmethod turn-to :after ((self turtle) new-heading &optional dont-update-box)
  (let* ((godot-turtle (fetch-godot-obj self)))
    (gdboxer-set-property godot-turtle "rotation_degrees" new-heading)))

(defmethod set-sprite-size ((self turtle) new-size &optional dont-update-box)
  (let* ((godot-turtle (fetch-godot-obj self)))
    (gdboxer-set-property godot-turtle "locked_scale" new-size)))

(defmethod set-shown? ((self graphics-cursor) new-value
                                              &optional dont-update-box (explicit t))
  (let* ((godot-turtle (fetch-godot-obj self)))
    (gdboxer-set-property godot-turtle "visible" (gboolean new-value))))

;;;
;;; Clipboard Cut/Paste
;;;

;; TODO partially duped from clipboard.lisp/paste-text
(defun godot-paste-text (text)
  (unless (null text)
    (dotimes (i (length text))
      (let ((char (aref text i)))
        (if (member char '(#\Newline #\Return #\Linefeed))
            (boxer::insert-row boxer::*point*
                                (boxer::make-initialized-row) :moving)
            (boxer::insert-cha boxer::*point* char :moving))))
    (godot-update-point-location)))

(defun swap-endian-u32 (n)
  "Pixels coming in from Godot need to be swapped for our pixmap pixel format."
  (logand #xFFFFFFFF
          (logior (ash (logand n #x000000FF) 24)
                  (ash (logand n #x0000FF00)  8)
                  (ash (logand n #x00FF0000) -8)
                  (ash (logand n #xFF000000) -24))))

(defun copy-godot-array-to-bitmap (data pixmap w h)
  "This copies the array of pixels from a Godot Image converted to unsigned 32 bit integers
(ie. In Godot: img.get_pixel(x, y).to_rgba32() ) to our pixmap pixel format.

    These are from Boxer                               a       b       g       r
    (make-offscreen-pixel 255 0 0)  4278190335  11111111000000000000000011111111
    (make-offscreen-pixel 0 255 0)  4278255360  11111111000000001111111100000000
    (make-offscreen-pixel 0 0 255)  4294901760  11111111111111110000000000000000

    These are from Godot                        r       g       b       a
    green                             16711935  00000000111111110000000011111111
    blue                                 65535  00000000000000001111111111111111"
  (let ((count 0))
    (dotimes (x w)
      (dotimes (y h)
        (let ((next-pixel (swap-endian-u32 (aref data count))))
          (set-pixmap-pixel pixmap x y next-pixel)
          (incf count))))))

;; TODO refactor this from the duped paste-pict in clipboard.lisp
(defun godot-paste-image (width height data)
  (let* ((gb (boxer::make-box '(())))
         (gs (boxer::make-graphics-sheet width height gb))
         (image (make-ogl-pixmap width height)))
    (copy-godot-array-to-bitmap data image width height)
    (setf (boxer::graphics-sheet-bit-array gs) image)
    (setf (boxer::graphics-info gb) gs)
    (setf (boxer::display-style-graphics-mode? (boxer::display-style-list gb)) T)
    (boxer::insert-cha boxer::*point* gb :moving)
    (godot-init-graphics-sheet gb)))

;;
;; Hacking
;;

(defmethod row-row-no (self row)
 ;; if row is null...
 0)

;; Both of these need to be overridden to avoid calling non embedded code. This
(defmethod ensure-row-is-displayed ((self row) screen-box
                                              &optional (direction -1) scroll-anyway)
  nil)

(defmethod ensure-row-is-displayed ((row name-row) screen-box
                                                   &optional (direction -1) scroll-anyway)
  nil)

(defmethod SCROLL-TO-ACTUAL-ROW (obj) nil)

;; Sometimes nil screen-boxes end up in the mix...
(DEFMETHOD SUPERIOR? (self ANOTHER-BOX)
  "is the arg a superior of the box ?"
  nil)

(defmethod CIRCULAR-PORT? (self &optional ignore) nil)


(defun setup-initial-fonts ()
  (loop for cur-font in *font-cache*
        for i from 0
        do (godot-call-main "get_boxer_font" i (font-name i) (font-size i) (gboolean (bold-font? i)) (gboolean (italic-font? i)))))

(defvar *next-event* #(0 0 0 0 0 0 0 0 0 0 0 0))

(defun update-current-font ()
  (when (point-font-changed? *boxer-pane*)
    (gdboxer-set-main-property "cur_font_size" (font-size (cur-font-no *boxer-pane*)))
    (gdboxer-set-main-property "cur_font_no" (cur-font-no *boxer-pane*))
    (gdboxer-set-main-property "cur_font_color" (cur-font-color *boxer-pane*))))

(defun ecl-boxer-command-loop-internal ()
  (setf boxer-eval::*periodic-eval-action* nil)
  ;; Our overriden impl may not have been active on the first call of redisplay line...
  (redraw-status-line)



  (loop
    (catch 'boxer::boxer-editor-top-level
      (let ((input (fetch-event-from-queue *next-event*)))
        (cond ((null input)
               nil)
              ((equal 0 (aref input 0))
               nil)
              ((equal 1 (aref input 0))
                (godot-handle-boxer-input (aref input 1) (aref input 2)))
              ((equal 2 (aref input 0))
                (godot-handle-mouse-input (aref input 1) (aref input 2) (aref input 3) (aref input 4) (aref input 5) (aref input 6)))
              ((equal 3 (aref input 0))
               (apply (find-symbol (aref input 2) "BOXER")
                 (loop as i from 3 to (+ 2 (aref input 1)) collect (aref input i))))
              ((equal 4 (aref input 0))
               (format t "Lisp: Exiting~%")
               (return))
              ((not (null boxer::*boxer-system-hacker*))
               (error "Unknown object, ~A, in event queue" input))))
      (update-current-font)
      ;; (godot-dimensions *outermost-screen-box* 1)
      (godot-update-point-location))))

(defun push-graphics-command (godot-box arg0 arg1 arg2 arg3 arg4 arg5)
  (cond
    ((= arg0 34)
     ;; We are going to add some more information here, so the command sent to godot will be:
     ;; 34 font-no font-name size bold?-0/1 italic?-0/1
     (let ((font-no arg1))
       (godot-call godot-box "push_graphics_command" arg0 font-no (font-name font-no) (font-size font-no) (gboolean (bold-font? font-no)) (gboolean (italic-font? font-no)))))
    ((= arg0 47)
     (gdboxer-draw-boxer-centered-bitmap godot-box  (ogl-pixmap-texture arg1) arg2 arg3 arg4 arg5))
    (t
     (godot-call godot-box "push_graphics_command" arg0 arg1 arg2 arg3 arg4 arg5))))

(defmethod append-graphics-command :after (gclist com-list)
  (if (graphics-command-list-agent %graphics-list)
    (let* ((agent (graphics-command-list-agent %graphics-list))
          (graphics-box (assoc-graphics-box agent))
          (godot-box (fetch-godot-obj graphics-box)))
      ;; This is not very elegent, however the longest graphics command is never more than 6 params
      (push-graphics-command godot-box (nth 0 com-list) (nth 1 com-list) (nth 2 com-list) (nth 3 com-list) (nth 4 com-list) (nth 5 com-list)))
    (format t " Godot Boxer Append-graphics-list NULL %graphics-list")))

;; still being used hardcoded in sleep primitive...
(defun repaint-in-eval (&optional force?)
  nil)

(defun STRING-HEI (font-no)
  ;; TODO TODO TODO
  16)

(defun string-wid (font-no string)
  ;; TODO TODO TODO
  10)

(defun godot-open-file (path)
  (format t "~%godot-open-file: ~A~%" path)
  (com-open-box-file path))

;;;
;;; Opening .box files from Godot's res:// file system
;;;
;;; Files in res:// are packed into the exported .pck (e.g. on WASM) where ECL can't open them, so we
;;; read their bytes through Godot and load the box from memory. The box isn't marked as a file box,
;;; since there's nowhere to save it back to. Exports need "*.box" in their include_filter.
;;;

(defun godot-res-path? (name)
  (and (stringp name)
       (> (length name) 6)
       (string-equal "res://" name :end2 6)))

(defun godot-read-res-box (name)
  (let ((octets (gdboxer-get-file-as-bytes name)))
    (when (null octets)
      (boxer-eval::primitive-signal-error :file-or-directory-not-found name))
    ;; With verbosity on, load-box reports progress as a percentage of *current-file-length*,
    ;; which is only set up for real files.
    (let ((*file-system-verbosity* nil))
      (with-open-stream (stream (ext:make-sequence-input-stream octets))
        (load-binary-box-from-stream-internal stream)))))

(defvar *core-read-internal* (fdefinition 'read-internal))

;; Used by the OPEN primitive and com-open-box-file.
(defun read-internal (name)
  (if (godot-res-path? name)
      (godot-read-res-box name)
      (funcall *core-read-internal* name)))

(defun bw::SHIFT-KEY-PRESSED? () nil)

(defun godot-update-point-location ()
  "Update the location of point in Godot, using the current Boxer *point*."
  ;; This is an interesting issue, the cursors in Boxer have never really supported the issue of
  ;; existing in the target box as well as the ports box. This might be a good time to add multiple
  ;; cursor support in Godot Boxer to support this properly. For now we'll set the cursor to the
  ;; first screen obj on the row.
  (let ((godot-row (fetch-godot-obj (car (screen-objs (bp-row *point*))))));; (fetch-godot-obj (bp-row *point*))))
    (when godot-row
      (gdboxer-point-location godot-row (bp-cha-no *point*)))))

(defun godot-handle-boxer-input (data bits)
  (cond
    ((eq data -1)
     (handle-boxer-input :up bits t))
    ((eq data -2)
     (handle-boxer-input :down bits t))
    ((eq data -3)
     (handle-boxer-input :left bits t))
    ((eq data -4)
     (handle-boxer-input :right bits t))
    (t
     (handle-boxer-input data bits))))

(defun mouse-update-selected-region (row pos scr-box)
  "Pop up a box attribute menu, usually bound to a mouse-down."
    (let* ((mark-bp *point*)
           (mouse-bp (MAKE-INITIALIZED-BP :fixed row pos))
           (mark-row (bp-row mark-bp))
           (mouse-row (bp-row mouse-bp))
           (mark-cha-no (bp-cha-no mark-bp))
           (mouse-cha-no (bp-cha-no mouse-bp)))
      (setf (bp-screen-box mouse-bp) scr-box)
      (setf *region-being-defined*
        (if (or (row-> mark-row mouse-row)
                (and (eq mark-row mouse-row)
                    (> mark-cha-no mouse-cha-no)))
          (make-editor-region mouse-bp mark-bp)
          (make-editor-region mark-bp mouse-bp))))
    (setf *region-list* nil)
    (push-selected-region *boxer-pane* *region-being-defined*)
    (cond (*region-list*
           (godot-call-main "reset_highlights")
           (dolist (region *region-list*)
            (with-region-top-level-bps (region :start-bp-name start-bp :stop-bp-name  stop-bp)
              (flet ((first-row? (row) (eq row (bp-row start-bp)))
                     (last-row?  (row) (eq row (bp-row stop-bp))))
                (do-region-rows (rr region)
                  (let ((start-idx 0)
                        (end-idx (length-in-chas rr)))
                    (when (first-row? rr)
                      (setf start-idx (bp-cha-no start-bp)))
                    (when (last-row? rr)
                      (setf end-idx (bp-cha-no stop-bp)))
                    (godot-call-main "highlight_row" (fetch-godot-obj rr) start-idx end-idx)))))))
     (t
      (godot-call-main "reset_highlights")))

    (format t "~%highlighted region: ~A~%" *region-list*)
  boxer-eval::*novalue*)

(defun godot-handle-mouse-input (action-code scr-row pos actual-box bits area-code)
  ;; Action encoding
  ;; Action is: 0 - press/MOUSE-DOWN 1 - click/MOUSE-CLICK 2 - release/MOUSE-UP 3 - double click/ MOUSE-DOUBLE-CLICK

  ;; Area encoding
  ;; 0 :INSIDE
  ;; :OUTSIDE :NAME :SCROLL-BAR :TYPE :BOTTOM-RIGHT :BOTTOM-LEFT
  ;; :TOP-RIGHT :TOP-LEFT
  (let ((click-bp (MAKE-INITIALIZED-BP :fixed (screen-obj-actual-obj scr-row) pos))
        (area (case area-code
                (0 :inside)
                (1 :outside)
                (2 :name)
                (3 :scroll-bar)
                (4 :type)
                (5 :bottom-right)
                (6 :bottom-left)
                (7 :top-right)
                (8 :top-left)
                (otherwise nil))))
    (setf (bp-screen-box click-bp)
          (if (screen-box? actual-box)
              actual-box
              (fixup-screen-obj actual-box)))
    (handle-boxer-mouse-click (lookup-click-name action-code bits area) click-bp 6 0 area))
  (godot-update-point-location))

(DEFUN BOX-SCREEN-POINT-IS-IN ()	  ;returns the box that the screen part of
      ;;  (SCREEN-OBJ-ACTUAL-OBJ (POINT-SCREEN-BOX))
  (point-box)
       )	;*point* refers to

(DEFMETHOD DISPLAYED-SCREEN-OBJS (obj
                                  &OPTIONAL (WINDOW *BOXER-PANE*))
  '())

;;;
;;; Mouse Commands
;;;

(defun call-mouse-bp-com (screen-box com-name)
  "Calls a com-mouse-xyzed boxer command by creating a mouse-bp from the screen box."
  (let ((bp (make-bp :fixed)))
    (setf (bp-row bp) (first-inferior-row (screen-obj-actual-obj screen-box))
          (bp-cha-no bp) 0
          (bp-screen-box bp) screen-box)
  (funcall (symbol-function (find-symbol com-name :boxer)) bp)))

;;;
;;; Draw high
;;;

(defun %set-pen-size (v)
  ;; (setf (boxgl-device-pen-size bw::*boxgl-device*) v)
  nil)

(defun set-pen-color (color)
  ;; (%set-pen-color color)
  nil)

(defmethod set-display-style ((self box) new-value)
  ;; sgithens hack, make sure this gets set on new boxes...
  (setf (display-style-parent (display-style-list self)) self)

  (setf (display-style-style (display-style-list self)) new-value))

;; Needed from repaint...
(defmethod set-scroll-to-actual-row ((self screen-box) new-value)
  nil)

(defmethod clear-graphics-canvas (obj)
  ;; TODO this needs to be overridden for each implementation
  nil)

;;;
;;; Overridden Boxer Commands
;;;

(defun window-system-dependent-redraw-status-line (string)
  (godot-call-main "set_status_line" string))

(defboxer-command com-mouse-boxsize-closet-properties-pop-up (&optional (mouse-bp (mouse-position-values (bw::boxer-pane-mouse-x) (bw::boxer-pane-mouse-y))))
  "Pop up a box attribute menu, typically bound to a mouse-down."
  (reset-region) (reset-editor-numeric-arg)
  (let* ((screen-box (bp-screen-box mouse-bp))
         (edbox (screen-obj-actual-obj screen-box)))
    (setf *hotspot-mouse-box* edbox
          *hotspot-mouse-screen-box* screen-box)
    (format t "~%ECL com-mouse-boxsize-closet-properties-pop-up scr-box: ~A godot-obj: ~A~%" (bp-screen-box mouse-bp) (fetch-godot-obj (bp-screen-box mouse-bp)))
    (godot-call-main "closet_properties_pop_up")
    )

  boxer-eval::*novalue*)

(defboxer-command com-mouse-box-types-pop-up (&optional (mouse-bp (mouse-position-values (bw::boxer-pane-mouse-x) (bw::boxer-pane-mouse-y))))
  "Pop up a box attribute menu, usually bound to a mouse-down."
  (reset-region) (reset-editor-numeric-arg)
  (let* ((screen-box (bp-screen-box mouse-bp))
         (edbox (screen-obj-actual-obj screen-box)))
    (setf *hotspot-mouse-box* edbox
          *hotspot-mouse-screen-box* screen-box)
    (godot-call-main "box_types_pop_up"))
  boxer-eval::*novalue*)

;;;
;;; Keybindings
;;;
(boxer-eval::defboxer-key (bu::a-key 8) com-select-box-contents)
