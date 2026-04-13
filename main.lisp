;;;; main.lisp
;;;; Ponto de entrada do projeto Galatea

(load "scene.lisp")
(load "primitives.lisp")
(load "render.lisp")
(load "generator.lisp")

(defun main ()
  ;; Inicializa o gerador de números aleatórios com o tempo atual
  (setf *random-state* (make-random-state t))

  (let ((scn (generate-industrial-corridor-scene :width 800 :height 450)))
    (write-scene-svg scn "generated_scene.svg")
    (format t "Cena gerada em: generated_scene.svg~%")))

(main)
