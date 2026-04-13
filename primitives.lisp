;;;; primitives.lisp
;;;; Geometria básica

(defun make-block (x y width height &key (plane :midground) (props nil))
  (make-element
   :type :block
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props props))

(defun make-tower (x y width height &key (plane :midground) (props nil))
  (make-element
   :type :tower
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props props))

(defun make-platform (x y width height &key (plane :midground) (props nil))
  (make-element
   :type :platform
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props props))

(defun make-portal (x y width height &key (plane :midground) (props nil))
  (make-element
   :type :portal
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props props))

(defun make-window-grid (x y width height rows cols
                           &key (plane :midground) (props nil))
  (make-element
   :type :window-grid
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props (append
           (list :rows rows :cols cols)
           props)))

(defun make-cable (points &key (plane :background) (props nil))
  (make-element
   :type :cable
   :x 0
   :y 0
   :width 0
   :height 0
   :points points
   :plane plane
   :props props))

(defun make-hanging-cable (points &key (plane :midground) (props nil))
  (make-cable points
              :plane plane
              :props (append (list :stroke "#2a2a2a" :stroke-width 2.0)
                             props)))

(defun make-cable-anchor (x y &key (width 4) (height 6) (plane :midground) (props nil))
  (make-element
   :type :cable-anchor
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props props))

(defun make-strut (x1 y1 x2 y2 &key (plane :midground) (props nil))
  (make-element
   :type :strut
   :x 0
   :y 0
   :width 0
   :height 0
   :points (list (list x1 y1) (list x2 y2))
   :plane plane
   :props props))

(defun make-node (x y &key (radius 4) (plane :midground) (props nil))
  (make-element
   :type :node
   :x x
   :y y
   :width (* radius 2)
   :height (* radius 2)
   :points nil
   :plane plane
   :props (append (list :radius radius) props)))

(defun make-pit-line (x1 y1 x2 y2 &key (plane :background) (props nil))
  (make-element
   :type :pit-line
   :x 0
   :y 0
   :width 0
   :height 0
   :points (list (list x1 y1) (list x2 y2))
   :plane plane
   :props props))

(defun make-pipe (x y width height &key (plane :midground) (props nil))
  (make-element
   :type :pipe
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props props))

(defun make-pipe-outlet (x y width height &key (plane :midground) (props nil))
  (make-element
   :type :pipe-outlet
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props props))

(defun make-vent (x y width height &key (slats 4) (plane :midground) (props nil))
  (make-element
   :type :vent
   :x x
   :y y
   :width width
   :height height
   :points nil
   :plane plane
   :props (append (list :slats slats) props)))
