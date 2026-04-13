;;;; generator.lisp
;;;; Lógica de geração de cenas

(defun random-range (min max)
  (+ min (random (1+ (- max min)))))

(defun maybe (chance)
  (< (random 1.0) chance))

(defun generate-horizon (height)
  (random-range (floor (* height 0.55))
                (floor (* height 0.72))))

(defun generate-corridor-horizon (height)
  "Gera um horizonte intermediário, ideal para o arquétipo de corredor."
  (random-range (floor (* height 0.50))
                (floor (* height 0.65))))

(defun generate-dominant-tower (scene)
  (let* ((scene-w (scene-width scene))
         (scene-h (scene-height scene))
         (horizon (scene-horizon-y scene))
         (tower-width (random-range 60 110))
         (max-tower-height (- horizon 20))
         (min-h (min 160 max-tower-height))
         (max-h (min 280 max-tower-height))
         (tower-height (random-range min-h max-h))
         (x (if (maybe 0.5)
                (random-range 120 260)
                (random-range 420 580)))
         (y (- horizon tower-height))
         (tower (make-tower x y tower-width tower-height
                            :plane :midground)))
    (setf (scene-dominant-mass scene) tower)
    (scene-add-element scene tower)
    (scene-add-occupied-rect scene
                             (make-rect :x x :y y :width tower-width :height tower-height))
    tower))

(defun generate-base-platform (scene tower)
  (let* ((tower-x (element-x tower))
         (tower-y (element-y tower))
         (tower-w (element-width tower))
         (tower-h (element-height tower))
         (platform-width (+ tower-w (random-range 40 140)))
         (platform-height (random-range 12 24))
         (platform-x (- (+ tower-x (floor tower-w 2))
                        (floor platform-width 2)))
         (platform-y (+ tower-y tower-h (- (floor platform-height 2))))
         (platform (make-platform platform-x platform-y
                                  platform-width platform-height
                                  :plane :foreground)))
    (scene-add-element scene platform)
    (scene-add-occupied-rect scene
                             (make-rect :x platform-x :y platform-y
                                        :width platform-width :height platform-height))
    platform))

(defun generate-portal-for-tower (scene tower)
  (let* ((tower-x (element-x tower))
         (tower-y (element-y tower))
         (tower-w (element-width tower))
         (tower-h (element-height tower))
         (portal-width (max 16 (floor (* tower-w 0.22))))
         (portal-height (max 28 (floor (* tower-h 0.18))))
         (portal-x (+ tower-x (floor (/ (- tower-w portal-width) 2))))
         (portal-y (+ tower-y tower-h (- portal-height)))
         (portal (make-portal portal-x portal-y portal-width portal-height
                              :plane :midground)))
    (scene-add-element scene portal)
    portal))

(defun generate-window-grid-for-tower (scene tower)
  (when (maybe 0.75)
    (let* ((tower-x (element-x tower))
           (tower-y (element-y tower))
           (tower-w (element-width tower))
           (tower-h (element-height tower))
           (grid-width (max 20 (floor (* tower-w 0.45))))
           (grid-height (max 40 (floor (* tower-h 0.32))))
           (grid-x (+ tower-x (floor (/ (- tower-w grid-width) 2))))
           (grid-y (max (+ tower-y 20)
                        (+ tower-y (random-range 20 50))))
           (rows (random-range 3 5))
           (cols (random-range 2 3))
           (grid (make-window-grid grid-x grid-y
                                   grid-width grid-height
                                   rows cols
                                   :plane :midground)))
      (scene-add-element scene grid)
      grid)))

(defun generate-side-post (scene side)
  (let* ((horizon (scene-horizon-y scene))
         (post-width (random-range 8 16))
         (post-height (random-range 70 140))
         (x (if (eq side :left)
                (random-range 40 140)
                (random-range 660 760)))
         (y (- horizon post-height))
         (post (make-tower x y post-width post-height
                           :plane :background
                           :props (list :role :side-post))))
    (scene-add-element scene post)
    (scene-add-occupied-rect scene
                             (make-rect :x x :y y
                                        :width post-width
                                        :height post-height))
    post))

(defun generate-cable-between-points (x1 y1 x2 y2 &key (plane :background))
  (let* ((distance (abs (- x2 x1)))
         (mid-x (floor (/ (+ x1 x2) 2)))
         (avg-y (floor (/ (+ y1 y2) 2)))
         (sag (+ 2 (floor (/ distance 80))))
         (mid-y (+ avg-y sag))
         (p1 (list x1 y1))
         (p2 (list mid-x mid-y))
         (p3 (list x2 y2)))
    (make-cable (list p1 p2 p3) :plane plane)))

(defun generate-cables-for-tower (scene tower)
  (let* ((tower-x (element-x tower))
         (tower-y (element-y tower))
         (tower-w (element-width tower))
         (tower-anchor-x (+ tower-x (floor tower-w 2)))
         (tower-anchor-y (+ tower-y 12))
         (left-post (when (maybe 0.7)
                      (generate-side-post scene :left)))
         (right-post (when (maybe 0.7)
                       (generate-side-post scene :right))))

    (when left-post
      (let* ((post-x (element-x left-post))
             (post-y (element-y left-post))
             (post-w (element-width left-post))
             (post-anchor-x (+ post-x (floor post-w 2)))
             (post-anchor-y (+ post-y 8))
             (cable (generate-cable-between-points
                     tower-anchor-x tower-anchor-y
                     post-anchor-x post-anchor-y
                     :plane :background)))
        (scene-add-element scene cable)))

    (when right-post
      (let* ((post-x (element-x right-post))
             (post-y (element-y right-post))
             (post-w (element-width right-post))
             (post-anchor-x (+ post-x (floor post-w 2)))
             (post-anchor-y (+ post-y 8))
             (cable (generate-cable-between-points
                     tower-anchor-x tower-anchor-y
                     post-anchor-x post-anchor-y
                     :plane :background)))
        (scene-add-element scene cable)))))

(defun clamp-fog-height (fog-y fog-height max-bottom)
  (let ((fog-bottom (+ fog-y fog-height)))
    (if (> fog-bottom max-bottom)
        (max 10 (- max-bottom fog-y))
        fog-height)))

(defun generate-fog-bands (scene)
  (let* ((w (scene-width scene))
         (horizon (scene-horizon-y scene)))

    ;; 1. Camada Principal: Massa aérea imponente e alta
    (let* ((fog-y (max 0 (- horizon (random-range 170 230))))
           (fog-height (random-range 110 170))
           (max-bottom (- horizon (random-range 70 110)))
           (final-height (clamp-fog-height fog-y fog-height max-bottom)))
      (scene-add-fog-band
       scene
       (make-fog-band :x 0 :y fog-y :width w :height final-height
                      :opacity (+ 0.18 (* (random 1.0) 0.06)))))

    ;; 2. Camada de Volume: Mais perto da torre, mas ainda aérea
    (when (maybe 0.8)
      (let* ((fog-y (max 0 (- horizon (random-range 120 170))))
             (fog-height (random-range 70 120))
             (max-bottom (- horizon (random-range 35 70)))
             (final-height (clamp-fog-height fog-y fog-height max-bottom)))
        (scene-add-fog-band
         scene
         (make-fog-band :x 0 :y fog-y :width w :height final-height
                        :opacity (+ 0.10 (* (random 1.0) 0.05))))))

    ;; 3. Camada de Dispersão: Bruma alta e suave
    (when (maybe 0.6)
      (let* ((fog-y (max 0 (- horizon (random-range 220 280))))
             (fog-height (random-range 60 110))
             (max-bottom (- horizon (random-range 110 150)))
             (final-height (clamp-fog-height fog-y fog-height max-bottom)))
        (scene-add-fog-band
         scene
         (make-fog-band :x 0 :y fog-y :width w :height final-height
                        :opacity (+ 0.06 (* (random 1.0) 0.04))))))))

(defun generate-tower-solitary-scene (&key (width 800) (height 450))
  (let* ((horizon (generate-horizon height))
         (scene (make-empty-scene :width width
                                  :height height
                                  :horizon-y horizon))
         (tower (generate-dominant-tower scene)))
    (generate-base-platform scene tower)
    (generate-portal-for-tower scene tower)
    (generate-window-grid-for-tower scene tower)
    (generate-cables-for-tower scene tower)
    (generate-fog-bands scene)
    scene))

(defun mass-inner-edge-left (mass)
  "Retorna a borda interna (direita) da massa lateral esquerda."
  (+ (element-x mass) (element-width mass)))

(defun mass-inner-edge-right (mass)
  "Retorna a borda interna (esquerda) da massa lateral direita."
  (element-x mass))

(defun mass-outer-edge-left (mass)
  "Retorna a borda externa (esquerda) da massa lateral esquerda."
  (element-x mass))

(defun mass-outer-edge-right (mass)
  "Retorna a borda externa (direita) da massa lateral direita."
  (+ (element-x mass) (element-width mass)))

(defun generate-single-catwalk (scene x1 x2 target-y thickness &key (plane :midground))
  "Gera uma passarela alinhada perfeitamente entre x1 e x2."
  (let* ((width (- x2 x1))
         (catwalk (make-platform x1 target-y width thickness :plane plane)))
    (scene-add-element scene catwalk)
    (scene-add-occupied-rect scene (make-rect :x x1 :y target-y :width width :height thickness))
    catwalk))

(defun generate-catwalks-for-corridor (scene x1 x2 target-y thickness)
  "Gera a passarela usando as coordenadas exatas da ponte como referência."
  (when (< x1 x2)
    (generate-single-catwalk scene x1 x2 target-y thickness)
    (generate-struts-for-bridge scene x1 x2 target-y thickness)))

(defun generate-struts-for-bridge (scene x1 x2 bridge-y thickness)
  "Gera os suportes estruturais em módulos de treliça (3 barras por lado) com nós visíveis."
  (let* ((bridge-bottom (+ bridge-y thickness))
         ;; Pontos de Ancoragem na Ponte
         ;; Tip-offset 0 garante que a barra externa 'agarre' exatamente o canto final da ponte.
         (tip-offset 0)
         (inner-offset (random-range 45 75))
         ;; Ponto de Ancoragem na Parede (Embutido e mais baixo)
         (wall-embed 8)
         (wall-drop (random-range 75 105))
         (wall-fix-y (+ bridge-bottom wall-drop))
         ;; Nó Articulado (Joint) - Mais baixo conforme solicitado
         (joint-out (random-range 22 42))
         (joint-drop (random-range 42 58))
         (joint-y (+ bridge-bottom joint-drop))
         (node-radius (random-range 3 4)))
    
    ;; --- Lado Esquerdo ---
    (let ((anchor-tip-x (+ x1 tip-offset))
          (anchor-inner-x (+ x1 inner-offset))
          (joint-x (+ x1 joint-out))
          (wall-anchor-x (- x1 wall-embed)))
      ;; Barra 1: Parede -> Nó (Embutida na massa)
      (scene-add-element scene (make-strut wall-anchor-x wall-fix-y joint-x joint-y :plane :background))
      ;; Barra 2: Ponte (Ponta EXATA) -> Nó
      (scene-add-element scene (make-strut anchor-tip-x bridge-bottom joint-x joint-y :plane :background))
      ;; Barra 3: Ponte (Interna) -> Nó
      (scene-add-element scene (make-strut anchor-inner-x bridge-bottom joint-x joint-y :plane :background))
      ;; Nó: Placa de junção
      (scene-add-element scene (make-node joint-x joint-y :radius node-radius :plane :midground)))

    ;; --- Lado Direito ---
    (let ((anchor-tip-x (- x2 tip-offset))
          (anchor-inner-x (- x2 inner-offset))
          (joint-x (- x2 joint-out))
          (wall-anchor-x (+ x2 wall-embed)))
      ;; Barra 1: Parede -> Nó (Embutida na massa)
      (scene-add-element scene (make-strut wall-anchor-x wall-fix-y joint-x joint-y :plane :background))
      ;; Barra 2: Ponte (Ponta EXATA) -> Nó
      (scene-add-element scene (make-strut anchor-tip-x bridge-bottom joint-x joint-y :plane :background))
      ;; Barra 3: Ponte (Interna) -> Nó
      (scene-add-element scene (make-strut anchor-inner-x bridge-bottom joint-x joint-y :plane :background))
      ;; Nó: Placa de junção
      (scene-add-element scene (make-node joint-x joint-y :radius node-radius :plane :midground)))))

(defun generate-pipes-for-wall (scene wall-element side bridge-y bridge-thickness)
  "Gera um sistema de canos vertical e horizontal para a parede, registrando ocupação detalhada."
  (let* ((wall-x      (element-x wall-element))
         (wall-y      (element-y wall-element))
         (wall-w      (element-width wall-element))
         (wall-bottom (+ wall-y (element-height wall-element)))
         (scene-h     (scene-height scene))
         (p-w         (random-range 5 8))
         (spine-x     (if (eq side :left)
                          (random-range (+ wall-x 20) (- (+ wall-x wall-w) p-w 25))
                          (random-range (+ wall-x 20) (- (+ wall-x wall-w) p-w 25))))
         (nfz-top    (- bridge-y 22))
         (nfz-bottom (+ bridge-y bridge-thickness 22))
         (from-scene-top (maybe 0.5))
         (seg1-start (if from-scene-top 0 wall-y))
         (seg1-end   (- nfz-top p-w))
         (seg2-start (+ nfz-bottom p-w))
         (seg2-end   scene-h))

    (labels ((elbow (at-y segment-min segment-max)
               "Gera ramo horizontal com registro de ocupação inflada."
               (let* ((embed 4)
                      (outer-edge (if (eq side :left)
                                      (mass-outer-edge-left wall-element)
                                      (mass-outer-edge-right wall-element)))
                      (target-x (if (eq side :left) (- outer-edge embed) (+ outer-edge embed)))
                      (ex (if (eq side :left) target-x (+ spine-x p-w)))
                      (ew (if (eq side :left) (- spine-x target-x) (- target-x ex))))
                 (when (and (>= at-y wall-y) (<= at-y wall-bottom)
                            (>= at-y segment-min) (<= at-y segment-max))
                   (let ((p (make-pipe ex at-y ew p-w)))
                     (scene-add-element scene p)
                     (scene-add-occupied-rect scene (inflate-rect (make-rect :x ex :y at-y :width ew :height p-w) 4))))))

             (clamp (at-y)
               "Adiciona clamp decorativo com registro de ocupação."
               (when (and (>= at-y wall-y) (<= at-y wall-bottom))
                 (let ((c (make-pipe (- spine-x 2) at-y (+ p-w 4) 4)))
                   (scene-add-element scene c)
                   (scene-add-occupied-rect scene (inflate-rect (make-rect :x (- spine-x 2) :y at-y :width (+ p-w 4) :height 4) 2)))))

             (t-branch (within-y-min within-y-max)
               "Gera ramo T intermediário com validação."
               (let ((effective-min (max within-y-min wall-y))
                     (effective-max (min within-y-max wall-bottom)))
                 (when (> (- effective-max effective-min) 60)
                   (let ((ty (random-range (+ effective-min 25) (- effective-max 25))))
                     (elbow ty within-y-min within-y-max))))))

      ;; Segmento 1
      (when (and (< seg1-start seg1-end) (> seg1-end wall-y))
        (let ((p (make-pipe spine-x seg1-start p-w (- seg1-end seg1-start))))
          (scene-add-element scene p)
          (scene-add-occupied-rect scene (inflate-rect (make-rect :x spine-x :y seg1-start :width p-w :height (- seg1-end seg1-start)) 5)))
        (unless from-scene-top (elbow seg1-start seg1-start seg1-end))
        (elbow seg1-end seg1-start seg1-end)
        (t-branch seg1-start seg1-end)
        (clamp (+ seg1-start 10))
        (clamp (- seg1-end 10)))

      ;; Segmento 2
      (when (< seg2-start seg2-end)
        (let ((p (make-pipe spine-x seg2-start p-w (- seg2-end seg2-start))))
          (scene-add-element scene p)
          (scene-add-occupied-rect scene (inflate-rect (make-rect :x spine-x :y seg2-start :width p-w :height (- seg2-end seg2-start)) 5)))
        (elbow seg2-start seg2-start seg2-end)
        (t-branch seg2-start seg2-end)
        (clamp (+ seg2-start 10))
        (clamp (- seg2-end 15))))))

(defun generate-pipe-outlets-for-wall (scene wall-element side bridge-y)
  "Gera uma saída de cano narrativa na borda interna da parede, apontando para o vazio."
  (when t  ; sempre gera outlet
    (let* ((wall-x (element-x wall-element))
           (wall-w (element-width wall-element))
           (horiz (scene-horizon-y scene))
           (outlet-w (random-range 22 36))
           (outlet-h (random-range 9 14))
           ;; Y: sempre abaixo do horizonte, fora da zona do fosso superior
           (y (+ horiz (random-range 20 80)))
           ;; X: Garante que o cano nasce da borda interna da parede e aponta para o vão
           (x (if (eq side :left)
                  (+ wall-x wall-w) ; Borda direita da massa esquerda
                  (- wall-x outlet-w))) ; Borda esquerda da massa direita
           (has-drip t) ; sempre tem drip — simplifica e garante consistência visual
           (outlet (make-pipe-outlet x y outlet-w outlet-h
                                     :plane :midground
                                     :props (list :side side
                                                  :has-drip has-drip
                                                  :scene-h (scene-height scene)))))
      (scene-add-element scene outlet)
      (scene-add-occupied-rect scene (inflate-rect (make-rect :x x :y y :width outlet-w :height outlet-h) 6)))))

(defun generate-pit-atmosphere (scene)
  "Gera bandas de névoa densas, baixas e horizontais dentro do fosso para sugerir profundidade."
  (let* ((horizon (scene-horizon-y scene))
         (h (scene-height scene))
         (pit-h (- h horizon)))
    ;; Banda de névoa principal (mais densa no fundo)
    (scene-add-fog-band scene
                        (make-fog-band
                         :x 0 :y (+ horizon (* pit-h 0.25))
                         :width (scene-width scene) :height (* pit-h 0.75)
                         :opacity 0.22))
    ;; Banda de névoa de 'borda' (mais sutil)
    (scene-add-fog-band scene
                        (make-fog-band
                         :x 0 :y horizon
                         :width (scene-width scene) :height (* pit-h 0.3)
                         :opacity 0.12))))

(defun generate-pit-detailing (scene)
  "Gera linhas de estrutura sutis (níveis técnicos) no fosso industrial."
  (let* ((horizon (scene-horizon-y scene))
         (h (scene-height scene))
         (pit-h (- h horizon))
         (w (scene-width scene)))
    ;; Adiciona 2 linhas horizontais discretas sugerindo níveis de construção
    (let ((y1 (+ horizon (* pit-h 0.35)))
          (y2 (+ horizon (* pit-h 0.65))))
      (scene-add-element scene (make-pit-line 0 y1 w y1))
      (scene-add-element scene (make-pit-line 0 y2 w y2)))))

(defun generate-hanging-cables-for-corridor (scene bridge-x1 bridge-x2 bridge-y wall-top)
  "Gera exatamente 2 cabos pendentes pesados, um de cada lado, com textura de aço."
  (let* ((num-cables 2)
         (width (scene-width scene))
         (irregular-idx (random num-cables))
         ;; Pequena folga da ponte reduzida para permitir cabos mais longos e expressivos
         (y-ceiling (- bridge-y 15))
         (void-mid (/ (+ bridge-x1 bridge-x2) 2.0)))
    (dotimes (i num-cables)
      (let* ((side (if (= i 0) :left :right))
             (type (if (maybe 0.5) :top :wall))
             (is-irregular (= i irregular-idx))
             (points nil))
        (case type
          (:top
           (let* ((gap 15)
                  ;; Garante que o cabo de teto fique na sua metade (esquerda ou direita)
                  (tx (if (eq side :left)
                          (random-range (+ bridge-x1 gap) (- void-mid 10))
                          (random-range (+ void-mid 10) (- bridge-x2 gap))))
                  (max-len (max 10 (- y-ceiling 10)))
                  (length (if is-irregular
                              (random-range (min 150 max-len) max-len)
                              (random-range (min 220 max-len) max-len)))
                  ;; Quase perfeitamente vertical para peso máximo
                  (end-x (+ tx (random-range -2 2)))
                  (end-y (min length y-ceiling))
                  ;; Curvatura muito discreta
                  (mid-x (float (+ tx (/ (- end-x tx) 2) (random-range -1.5 1.5))))
                  (mid-y (float (min (+ (* end-y 0.65) (random-range 4 8)) y-ceiling))))
             (setf points (list (list (float tx) 0.0)
                                (list mid-x mid-y)
                                (list (float end-x) (float end-y))))))
          (:wall
           (let* (;; ty fixo no topo da parede, caindo em direção à ponte
                  (ty (float wall-top))
                  ;; Cap de baixo para parede: perto da ponte mas sem tocar
                  (y-floor (- bridge-y 10))
                  (max-drop (max 10 (- y-floor ty)))
                  (length (if is-irregular
                              (random-range (min 30 max-drop) max-drop)
                              (random-range (min 80 max-drop) max-drop)))
                  ;; RIGIC ANCHORING: Usa o lado atribuído obrigatoriamente
                  (tx (if (eq side :left) (float bridge-x1) (float bridge-x2)))
                  ;; Curva sutil para o centro (vazio)
                  (dx (if (eq side :left) (random-range 12 25) (random-range -25 -12)))
                  (end-x (+ tx dx))
                  (end-y (min (+ ty length) y-floor))
                  ;; Controle a 65% da queda real para peso realista
                  (mid-x (float (+ tx (/ dx 2) (if (eq side :left) (random-range 1 4) (random-range -4 -1)))))
                  (mid-y (float (min (+ ty (* (- end-y ty) 0.65) (random-range 5 10)) y-floor))))
             (setf points (list (list tx ty) (list mid-x mid-y) (list end-x end-y))))))

        (when points
          (let* ((start-p (first points))
                 (anchor (if (eq type :top)
                             (make-cable-anchor (- (first start-p) 3.0) 0.0 :width 6.0 :height 3.0)
                             (let* ((ax (if (< (first start-p) (/ width 2)) 
                                            (- (first start-p) 3.5)
                                            (first start-p))))
                               (make-cable-anchor ax (- (second start-p) 4.0) :width 3.5 :height 8.0)))))
            (scene-add-element scene anchor)
            (scene-add-element scene (make-hanging-cable points :plane :midground))))))))

(defun generate-vents-for-wall (scene wall-element side bridge-y bridge-thickness)
  "Gera painéis de malha metálica respeitando zonas ocupadas por tubos e outlets."
  (let* ((wall-x      (element-x wall-element))
         (wall-y      (element-y wall-element))
         (wall-w      (element-width wall-element))
         (wall-bottom (+ wall-y (element-height wall-element)))
         (horizon     (scene-horizon-y scene))
         (bridge-bot  (+ bridge-y bridge-thickness))
         ;; Zona segura: abaixo da ponte, acima do horizonte
         (zone-top    (+ bridge-bot 12))
         (zone-bottom (- horizon 12))
         (margin      8)   ; margem ao redor de cada grade
         (max-tries   5))  ; tentativas antes de desistir

    ;; Tenta gerar 1-2 grades por parede
    (dotimes (i (random-range 1 3))
      (let ((placed nil))
        (dotimes (try max-tries)
          (unless placed
            (let* ((v-w  (random-range 45 80))
                   (v-h  (random-range 20 35))
                   ;; X dentro da parede com margem das bordas
                   (tx   (+ wall-x (random-range 10 (max 11 (- wall-w v-w 10)))))
                   ;; Y na zona segura
                   (ty   (random-range zone-top (max (1+ zone-top) (- zone-bottom v-h)))))
              (when (and (< ty zone-bottom)
                         (<= (+ ty v-h) wall-bottom)
                         (not (scene-area-is-occupied-p scene tx ty v-w v-h :margin margin)))
                (scene-add-element scene (make-vent tx ty v-w v-h))
                (scene-add-occupied-rect scene (make-rect :x tx :y ty :width v-w :height v-h))
                (setf placed t)))))))))

(defun generate-industrial-corridor-scene (&key (width 800) (height 450))
  "Gera a estrutura base de um corredor industrial: duas massas laterais e um fosso enevoado."
  (let* ((horizon (random-range 230 270))
         (scene (make-empty-scene :width width
                                  :height height
                                  :horizon-y horizon)))
    ;; 1. Configurar o Clima (Props)
    (setf (scene-props scene) 
          (list :sky-color "#d6d6d6" 
                :ground-color "#1e1e24")) ; Cinza chumbo profundo

    ;; 2. DEFINIÇÃO DA PONTE (Anchor principal)
    (let* ((void-width (random-range 200 280))
           (void-center (+ (floor width 2) (random-range -20 20)))
           (bridge-x1 (- void-center (floor void-width 2)))
           (bridge-x2 (+ void-center (floor void-width 2)))
           (bridge-y (- horizon (random-range 80 130)))
           (bridge-thickness (random-range 8 12))
           ;; Derivação das massas
           (wall-cap-base (- bridge-y (random-range 12 18)))
           (left-y (- wall-cap-base (random-range -2 2)))
           (right-y (- wall-cap-base (random-range -2 2))))

      ;; 3. Gerar Massas Laterais
      (let* ((left-x 0)
             (left-h (- height left-y))
             (left-wall (make-tower left-x left-y bridge-x1 left-h :plane :midground)))
        (scene-add-element scene left-wall)
        ;; A massa da parede não deve bloquer detalhes que nascem nela mesma.
        (generate-pipes-for-wall scene left-wall :left bridge-y bridge-thickness)
        (generate-pipe-outlets-for-wall scene left-wall :left bridge-y)
        (generate-vents-for-wall scene left-wall :left bridge-y bridge-thickness))

      (let* ((right-w (- width bridge-x2))
             (right-h (- height right-y))
             (right-wall (make-tower bridge-x2 right-y right-w right-h :plane :midground)))
        (scene-add-element scene right-wall)
        (generate-pipes-for-wall scene right-wall :right bridge-y bridge-thickness)
        (generate-pipe-outlets-for-wall scene right-wall :right bridge-y)
        (generate-vents-for-wall scene right-wall :right bridge-y bridge-thickness))

      ;; 4. Adicionar Travessia e Suportes
      (generate-catwalks-for-corridor scene bridge-x1 bridge-x2 bridge-y bridge-thickness)
      ;; REGISTRO OBRIGATÓRIO DA PONTE PARA EVITAR SOBREPOSIÇÃO DE GRADES
      (scene-add-occupied-rect scene (make-rect :x (min bridge-x1 bridge-x2) :y (- bridge-y 5) :width (abs (- bridge-x2 bridge-x1)) :height (+ bridge-thickness 10)))
      
      ;; 5. Detalhes do Fosso e Atmosfera
      (generate-pit-detailing scene)
      (generate-pit-atmosphere scene)
      
      ;; 6. Cabos Pendentes (Narrativo)
      (generate-hanging-cables-for-corridor scene bridge-x1 bridge-x2 bridge-y (min left-y right-y))
      
      scene)))
