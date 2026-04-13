;;;; scene.lisp
;;;; Estado da cena

(defstruct rect
  x
  y
  width
  height)

(defstruct fog-band
  x
  y
  width
  height
  opacity)

(defstruct element
  type         ; :block, :tower, :cable, :window, etc.
  x
  y
  width
  height
  points       ; usado para linhas/cabos/polígonos
  plane        ; :background, :midground, :foreground
  props)       ; plist com dados extras

(defstruct scene
  width
  height
  horizon-y
  dominant-mass
  focal-point
  occupied-areas
  background-elements
  midground-elements
  foreground-elements
  atmosphere-zones
  metadata
  props)

(defun make-empty-scene (&key (width 800) (height 450) (horizon-y 260))
  (make-scene
   :width width
   :height height
   :horizon-y horizon-y
   :dominant-mass nil
   :focal-point nil
   :occupied-areas nil
   :background-elements nil
   :midground-elements nil
   :foreground-elements nil
   :atmosphere-zones nil
   :metadata nil
   :props nil))

(defun scene-add-element (scene element)
  (case (element-plane element)
    (:background
     (push element (scene-background-elements scene)))
    (:midground
     (push element (scene-midground-elements scene)))
    (:foreground
     (push element (scene-foreground-elements scene)))
    (otherwise
     (error "Plano inválido para elemento: ~a" (element-plane element))))
  scene)

(defun scene-all-elements (scene)
  (append
   (reverse (scene-background-elements scene))
   (reverse (scene-midground-elements scene))
   (reverse (scene-foreground-elements scene))))

(defun scene-add-occupied-rect (scene rect)
  (push rect (scene-occupied-areas scene))
  scene)

(defun scene-add-fog-band (scene fog-band)
  (push fog-band (scene-atmosphere-zones scene))
  scene)

(defun inflate-rect (r amount)
  "Expande um retângulo em todas as direções por uma quantidade fixa."
  (make-rect :x (- (rect-x r) amount)
             :y (- (rect-y r) amount)
             :width (+ (rect-width r) (* amount 2))
             :height (+ (rect-height r) (* amount 2))))

(defun rect-overlap-p (r1 r2)
  "Verifica se dois retângulos se sobrepõem."
  (let ((x1 (rect-x r1)) (y1 (rect-y r1)) (w1 (rect-width r1)) (h1 (rect-height r1))
        (x2 (rect-x r2)) (y2 (rect-y r2)) (w2 (rect-width r2)) (h2 (rect-height r2)))
    (not (or (< (+ x1 w1) x2)
             (> x1 (+ x2 w2))
             (< (+ y1 h1) y2)
             (> y1 (+ y2 h2))))))

(defun scene-area-is-occupied-p (scene x y w h &key (margin 0))
  "Verifica se uma área (com margem opcional) intercepta alguma zona ocupada na cena."
  (let ((new-rect (make-rect :x (- x margin)
                             :y (- y margin)
                             :width (+ w (* margin 2))
                             :height (+ h (* margin 2)))))
    (some (lambda (area)
            (rect-overlap-p new-rect area))
          (scene-occupied-areas scene))))
