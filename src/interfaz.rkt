#lang eopl
;Autores: Adriana Milena Noscue Dagua 2477336, Sebastian Cucalon Astorquiza 2477344
;Santiago Torres Rojas 2380301, Nicolle Camila Hoyos Puin 2380608

(require "sintaxis.rkt"
         "ambiente.rkt"
         "almacen.rkt"
         "valores.rkt"
         "primitivas.rkt"
         "tipos.rkt"
         "interprete.rkt")

(provide (all-defined-out))

(define valor->texto
  (lambda (v)
    (valor->texto-prim v)))

<<<<<<< Updated upstream
=======
;; chequear-programa: programa -> programa
;; Propósito: valida estáticamente los tipos del programa antes de evaluarlo.
;; Si hay error de tipos, type-of-programa lanza eopl:error y detiene la ejecución.
<<<<<<< Updated upstream
>>>>>>> Stashed changes
=======
>>>>>>> Stashed changes
(define chequear-programa
  (lambda (pgm)
    (type-of-programa pgm)
    pgm))

;; tipo-del-programa: string -> string
;; Propósito: parsea un programa en texto, infiere/verifica su tipo y lo devuelve
;; como cadena legible (usado por prueba-tipo en pruebas-txlang.rkt).
(define tipo-del-programa
  (lambda (texto)
    (let* ((pgm (scan&parse texto))
           (t (type-of-programa pgm)))
      (tipo->texto t))))

<<<<<<< Updated upstream
<<<<<<< Updated upstream
(define interpretar
  (lambda (texto)
    (let ((pgm (scan&parse texto)))
      (begin
        (inicializar-almacen!)
        (chequear-programa pgm)
        (cases programa pgm
          (un-programa (decls cuerpo)
            (value-of cuerpo (ambiente-vacio))))))))

(define correr
  (lambda (texto) (valor->texto (interpretar texto))))
=======
;; interpretar: string -> valor
;; Propósito: parsea, chequea tipos y evalúa. Si falla el chequeo de tipos,
;; el programa nunca se ejecuta.
(define interpretar
  (lambda (texto)
    (let ((pgm (scan&parse texto)))
=======
;; interpretar: string -> valor
;; Propósito: parsea, chequea tipos y evalúa. Si falla el chequeo de tipos,
;; el programa nunca se ejecuta.
(define interpretar
  (lambda (texto)
    (let ((pgm (scan&parse texto)))
>>>>>>> Stashed changes
      (chequear-programa pgm)
      (eval-program pgm))))

(define correr
  (lambda (texto)
<<<<<<< Updated upstream
    (valor->texto (interpretar texto))))
>>>>>>> Stashed changes
=======
    (valor->texto (interpretar texto))))
>>>>>>> Stashed changes
