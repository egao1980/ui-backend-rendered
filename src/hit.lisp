(in-package #:ui-backend-rendered)

;;; What is under a point. The items that are drawn are the items that are hit.

(defstruct (entry (:constructor make-entry (native layer rectangle clip states tick context
                                                   ink))
                  (:copier nil))
  "LAYER of NATIVE's picture. INK is what it may paint, for the damage. Two entries that say
the same have the same picture."
  (native nil :read-only t)
  (layer :under :read-only t)           ; :under :over :float, :shade or :tooltip
  (rectangle nil :read-only t)
  (clip nil :read-only t)
  (states '() :read-only t)
  (tick 0 :read-only t)
  (context nil :read-only t)
  (ink nil :read-only t))

(defstruct (hit (:constructor make-hit (native part index x y &optional modifiers))
                (:copier nil))
  "A point of the window and what stands there in front: a native and one of its parts."
  (native nil :read-only t) (part :self :read-only t) (index nil :read-only t)
  (x 0 :read-only t) (y 0 :read-only t)
  (modifiers '() :read-only t))

(defun same-hit-p (one other)
  "True when both are the same part of the same native, or both nothing."
  (if (and one other)
      (and (eq (hit-native one) (hit-native other))
           (eq (hit-part one) (hit-part other))
           (equal (hit-index one) (hit-index other)))
      (eq one other)))

(defstruct (grab (:constructor make-grab (native part function)) (:copier nil))
  "NATIVE has the pointer until it is released: FUNCTION takes each place it goes to."
  (native nil :read-only t) (part nil :read-only t) (function nil :read-only t))

(defstruct (track (:constructor make-track (native)) (:copier nil))
  "The drawing NATIVE and what it was told of the pointer that is on it."
  (native nil :read-only t)
  (place nil)                           ; (X Y MODIFIERS) in the window, the newest
  (corner nil)                          ; (X Y) of the drawing when it was told something last
  (owed-p nil)                          ; true when it was not told yet that it is there
  (timer nil)                           ; what will tell it
  (buttons '()))                        ; that are down: the drawing has the pointer

(defun live-parts (kind)
  "The parts of widgets of KIND the rules know. The others count as the widget itself."
  (append (list :track :scroll-thumb)
          (loop for (kinds nil parts) in +pointer-bindings+
                when (member kind kinds) append parts)
          (loop for (kinds parts) in +cursors+
                when (member kind kinds) append parts)))

(defun hit-entry (backend entry x y modifiers)
  "The HIT of the point in ENTRY, or NIL."
  (let* ((native (entry-native entry)) (kind (native-kind native)) (layer (entry-layer entry)))
    (when (and (not (member layer '(:shade :tooltip)))
               (holds-point-p (entry-ink entry) x y)
               (or (null (entry-clip entry)) (holds-point-p (entry-clip entry) x y)))
      (let* ((parts (live-parts kind))
             (items (remove-if-not
                     (lambda (item)
                       (and item (eq (item-layer item) layer)
                            (holds-point-p (item-rectangle item) x y)
                            (or (null (item-clip item))
                                (holds-point-p (first (item-clip item)) x y))))
                     (arrange kind (widget-props (backend-run backend) native)
                              (entry-states entry) (entry-rectangle entry)
                              (entry-context entry))))
             (item (find-if (lambda (item) (member (item-part item) parts)) items
                            :from-end t)))
        (cond (item (make-hit native (item-part item) (item-index item) x y modifiers))
              ((and (eq layer :under) (holds-point-p (entry-rectangle entry) x y))
               (make-hit native :self nil x y modifiers))
              ;; the frame of an open list, between its rows
              ((and (eq layer :float) items)
               (make-hit native :list nil x y modifiers)))))))

(defun find-hit (backend x y &optional modifiers)
  "What stands in front at the point X, Y of the window, or NIL."
  (loop for entry in (reverse (stage-entries (backend-stage backend)))
        for hit = (hit-entry backend entry x y modifiers)
        when hit return hit))

(defun hit-row (hit)
  "The native of the option or the tree item HIT is on, or NIL."
  (let ((native (and hit (hit-native hit))))
    (when (and native (member (native-kind native) '(:listbox :tree :combobox))
               (member (hit-part hit) '(:row :toggle :option)))
      (row-native native (hit-index hit)))))
