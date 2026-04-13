;;;; render.lisp
;;;; Exportação SVG

(defun svg-rect (x y width height &key (fill "#888") (stroke "#111") (stroke-width 1))
  (format nil
          "<rect x='~a' y='~a' width='~a' height='~a' fill='~a' stroke='~a' stroke-width='~a' />"
          x y width height fill stroke stroke-width))

(defun svg-line (x1 y1 x2 y2 &key (stroke "#111") (stroke-width 1))
  (format nil
          "<line x1='~a' y1='~a' x2='~a' y2='~a' stroke='~a' stroke-width='~a' />"
          x1 y1 x2 y2 stroke stroke-width))

(defun svg-circle (cx cy r &key (fill "#111") (stroke "none") (stroke-width 0))
  (format nil
          "<circle cx='~a' cy='~a' r='~a' fill='~a' stroke='~a' stroke-width='~a' />"
          cx cy r fill stroke stroke-width))

(defun svg-rect-opacity (x y width height fill opacity
                           &key (stroke "none") (stroke-width 0))
  (format nil
          "<rect x='~a' y='~a' width='~a' height='~a' fill='~a' fill-opacity='~a' stroke='~a' stroke-width='~a' />"
          x y width height fill opacity stroke stroke-width))

(defun svg-polyline (points &key (fill "none") (stroke "#111") (stroke-width 2))
  (let ((points-str
          (format nil "~{~a,~a~^ ~}"
                  (mapcan (lambda (pt)
                            (list (first pt) (second pt)))
                          points))))
    (format nil
            "<polyline points='~a' fill='~a' stroke='~a' stroke-width='~a' stroke-linecap='round' stroke-linejoin='round' />"
            points-str fill stroke stroke-width)))

(defun svg-cable-quadratic-path (points &key (stroke "#2a2a2a") (stroke-width 2)
                                              (stroke-opacity "1.0") (stroke-dasharray nil))
  "Renderiza um único path Bézier com suporte a opacidade e dasharray."
  (destructuring-bind (p1 p2 p3) points
    (format nil
            "<path d='M ~a ~a Q ~a ~a, ~a ~a' fill='none' stroke='~a' stroke-width='~a' stroke-opacity='~a'~a stroke-linecap='round' />"
            (float (first p1)) (float (second p1))
            (float (first p2)) (float (second p2))
            (float (first p3)) (float (second p3))
            stroke stroke-width stroke-opacity
            (if stroke-dasharray
                (format nil " stroke-dasharray='~a'" stroke-dasharray)
                ""))))

(defun fog-band->svg (fog-band)
  (svg-rect-opacity
   (fog-band-x fog-band)
   (fog-band-y fog-band)
   (fog-band-width fog-band)
   (fog-band-height fog-band)
   "#bcbcbc"
   (fog-band-opacity fog-band)))

(defun element->svg (element)
  (case (element-type element)
    (:block
     (svg-rect (element-x element)
               (element-y element)
               (element-width element)
               (element-height element)
               :fill "#6f6f6f"))

    (:tower
     (svg-rect (element-x element)
               (element-y element)
               (element-width element)
               (element-height element)
               :fill "#5a5a5a"))

    (:platform
     (svg-rect (element-x element)
               (element-y element)
               (element-width element)
               (element-height element)
               :fill "#7a7a7a"))

    (:portal
     (svg-rect (element-x element)
               (element-y element)
               (element-width element)
               (element-height element)
               :fill "#1a1a1a"
               :stroke "#000000"))

    (:window-grid
     (render-window-grid element))

    (:cable
     (let* ((pts    (element-points element))
            (stroke (or (getf (element-props element) :stroke) "#282828"))
            (width  (or (getf (element-props element) :stroke-width) 1.8))
            (shadow-w (+ width 1.2))
            ;; Highlight: reflexo mais forte (cinza médio) para ser visível no céu claro
            (hi-w   (max 0.8 (* width 0.35)))
            (hi-color "#888888")
            (hi-opacity "0.55")
            (hi-dash "3,5"))
       (concatenate 'string
         ;; Camada 1: sombra profunda
         (svg-cable-quadratic-path pts :stroke "#0a0a0a" :stroke-width shadow-w :stroke-opacity "0.35")
         ;; Camada 2: corpo principal
         (svg-cable-quadratic-path pts :stroke stroke :stroke-width width)
         ;; Camada 3: highlight metálico
         (svg-cable-quadratic-path pts :stroke hi-color :stroke-width hi-w
                                       :stroke-dasharray hi-dash :stroke-opacity hi-opacity))))

    (:strut
     (let ((p1 (first (element-points element)))
           (p2 (second (element-points element))))
       (svg-line (first p1) (second p1) (first p2) (second p2)
                 :stroke "#1a1a1a"
                 :stroke-width 4.5)))

    (:node
     (let ((r (or (getf (element-props element) :radius) 4)))
       (svg-circle (element-x element)
                   (element-y element)
                   r
                   :fill "#111")))

    (:pit-line
     (let ((p1 (first (element-points element)))
           (p2 (second (element-points element))))
       (svg-line (first p1) (second p1) (first p2) (second p2)
                 :stroke "#111"
                 :stroke-width 1.5)))

    (:pipe
     (svg-rect (element-x element)
               (element-y element)
               (element-width element)
               (element-height element)
               :fill "#3a3a3a"
               :stroke "#111"
               :stroke-width 1))

    (:pipe-outlet
     (render-pipe-outlet element))
    
    (:vent
     (render-vent element))

    (otherwise
     "")))

(defun render-vent (element)
  "Renderiza painel de malha industrial com diamond mesh clipada ao bounds."
  (let* ((x    (float (element-x element)))
         (y    (float (element-y element)))
         (w    (float (element-width element)))
         (h    (float (element-height element)))
         ;; ID único para o clipPath (usa coordenadas para evitar colisão)
         (clip-id (format nil "vent-clip-~a-~a" (round x) (round y)))
         (mesh-size 7)
         (mesh-lines ""))

    ;; Gerar linhas diagonais simples — o clipPath garante o confinamento
    ;; Direção /: offset varia cobrindo a diagonal longa do rect
    (loop for off from 0 to (+ w h) by mesh-size do
      (setf mesh-lines
            (concatenate 'string mesh-lines
              (svg-line (+ x off) y x (+ y off)
                        :stroke "#585858" :stroke-width 0.7))))
    ;; Direção \
    (loop for off from (- h) to w by mesh-size do
      (setf mesh-lines
            (concatenate 'string mesh-lines
              (svg-line (+ x off) y (+ x off h) (+ y h)
                        :stroke "#585858" :stroke-width 0.7))))

    (concatenate 'string
      ;; Definição do clipPath
      (format nil "<defs><clipPath id='~a'><rect x='~a' y='~a' width='~a' height='~a'/></clipPath></defs>"
              clip-id x y w h)
      ;; Fundo escuro (recesso)
      (svg-rect x y w h :fill "#141414" :stroke "#222" :stroke-width 1.5)
      ;; Malha dentro do clip
      (format nil "<g clip-path='url(#~a)'>~a</g>" clip-id mesh-lines)
      ;; Moldura por cima (cobre as bordas das linhas que tocam o edge)
      (svg-rect x y w h :fill "none" :stroke "#1a1a1a" :stroke-width 2.0))))

(defun render-window-grid (element)
  (let* ((x (element-x element))
         (y (element-y element))
         (w (element-width element))
         (h (element-height element))
         (rows (or (getf (element-props element) :rows) 2))
         (cols (or (getf (element-props element) :cols) 3))
         (cell-w (/ (float w) cols))
         (cell-h (/ (float h) rows))
         (parts (list)))
    ;; fundo da área da grade
    (push (svg-rect x y w h :fill "#4a4a4a") parts)

    ;; células internas
    (dotimes (r rows)
      (dotimes (c cols)
        (let ((cx (+ x (* c cell-w) 2))
              (cy (+ y (* r cell-h) 2))
              (cw (max 1 (- cell-w 4)))
              (ch (max 1 (- cell-h 4))))
          (push (svg-rect cx cy cw ch
                          :fill "#bdbdbd"
                          :stroke "#4a4a4a"
                          :stroke-width 0.5)
                parts))))
    (apply #'concatenate 'string (reverse parts))))

(defun render-pipe-outlet (element)
  "Renderiza um cano de saída com collar de profundidade, highlight de volume e boca com aro escuro."
  (let* ((x      (float (element-x element)))
         (y      (float (element-y element)))
         (w      (float (element-width element)))
         (h      (float (element-height element)))
         (props  (element-props element))
         (side   (or (getf props :side) :left))
         (has-drip (getf props :has-drip))
         (scene-h  (float (or (getf props :scene-h) 450)))
         (parts  (list))

         ;; Tampa/Aro da boca: ponta que aponta pro vazio
         (tip-x    (if (eq side :left) (+ x w) x))
         (cap-w    1.5)
         (tip-cx   (if (eq side :left) (- tip-x (/ cap-w 2.0)) (+ tip-x (/ cap-w 2.0)))) ; centro H da tampa
         (cap-h    (+ h 1.0))
         (cap-x    (if (eq side :left) (- tip-x cap-w) tip-x))
         (cap-y    (- (+ y (/ h 2.0)) (/ cap-h 2.0)))

         ;; Collar: flange onde o cano sai da parede
         (collar-w 4.0)
         (collar-h (* h 1.6))
         (collar-x (if (eq side :left) x (- (+ x w) collar-w)))
         (collar-y (- (+ y (/ h 2.0)) (/ collar-h 2.0))))

    ;; 1. Sombra projetada abaixo do corpo
    (push (svg-rect x (+ y h) w 2.0 :fill "#000" :stroke "none") parts)

    ;; 2. Corpo do cano
    (push (svg-rect x y w h :fill "#3a3a3a" :stroke "#111" :stroke-width 1) parts)

    ;; 3. Collar na junção com a parede (perspectiva 3D)
    (push (svg-rect collar-x collar-y collar-w collar-h
                    :fill "#222" :stroke "#111" :stroke-width 0.5) parts)

    ;; 4. Highlight no topo (linha de luz)
    (push (svg-rect x y w 1.5 :fill "#585858" :stroke "none") parts)

    ;; 5. Boca (aro escuro na ponta, sem círculo)
    (push (svg-rect cap-x cap-y cap-w cap-h :fill "#111" :stroke "#0a0a0a" :stroke-width 0.5) parts)

    ;; 6. Drip — nasce da borda inferior da boca e vai até o fundo
    (when has-drip
      (let* ((drip-w  2.5)
             (drip-x  (- tip-cx (/ drip-w 2.0)))
             (drip-y  (+ y h))
             (drip-h  (- scene-h drip-y)))
        (push (svg-rect-opacity drip-x drip-y drip-w drip-h "#000" 0.30) parts)))

    (apply #'concatenate 'string (reverse parts))))

(defun scene->svg (scene)
  "Converte a estrutura da cena para um arquivo SVG."
  (let ((parts (list))
        (sky-color (or (getf (scene-props scene) :sky-color) "#d6d6d6"))
        (ground-color (or (getf (scene-props scene) :ground-color) "#9a9a9a")))
    ;; abertura do svg
    (push (format nil
                  "<svg xmlns='http://www.w3.org/2000/svg' width='~a' height='~a' viewBox='0 0 ~a ~a'>"
                  (scene-width scene)
                  (scene-height scene)
                  (scene-width scene)
                  (scene-height scene))
          parts)

    ;; céu
    (push (svg-rect 0 0
                    (scene-width scene)
                    (scene-horizon-y scene)
                    :fill sky-color
                    :stroke "none"
                    :stroke-width 0)
          parts)

    ;; chão
    (push (svg-rect 0
                    (scene-horizon-y scene)
                    (scene-width scene)
                    (- (scene-height scene) (scene-horizon-y scene))
                    :fill ground-color
                    :stroke "none"
                    :stroke-width 0)
          parts)

    ;; fundo
    (dolist (el (reverse (scene-background-elements scene)))
      (push (element->svg el) parts))

    ;; névoa
    (dolist (fog (reverse (scene-atmosphere-zones scene)))
      (push (fog-band->svg fog) parts))

    ;; meio
    (dolist (el (reverse (scene-midground-elements scene)))
      (push (element->svg el) parts))

    ;; frente
    (dolist (el (reverse (scene-foreground-elements scene)))
      (push (element->svg el) parts))

    ;; linha do horizonte
    (push (svg-line 0
                    (scene-horizon-y scene)
                    (scene-width scene)
                    (scene-horizon-y scene)
                    :stroke "#3a3a3a"
                    :stroke-width 1)
          parts)

    ;; fechamento
    (push "</svg>" parts)

    (apply #'concatenate 'string (reverse parts))))

(defun write-scene-svg (scene output-path)
  (with-open-file (out output-path
                       :direction :output
                       :if-exists :supersede
                       :if-does-not-exist :create)
    (write-string (scene->svg scene) out))
  output-path)
