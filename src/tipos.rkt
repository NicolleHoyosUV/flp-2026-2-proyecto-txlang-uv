#lang eopl
;Autores: Adriana Milena Noscue Dagua 2477336, Sebastian Cucalon Astorquiza 2477344
;Santiago Torres Rojas 2380301, Nicolle Camila Hoyos Puin 2380608

(require "sintaxis.rkt"
         "unparse.rkt")

(provide (all-defined-out))


;; Representación interna para expresiones que no retornan (abort)

;; abort(E) es compatible con cualquier tipo esperado (Sección 2.5).
(define-datatype tipo-especial tipo-especial?
  (any-type))

(define tipo-o-especial?
  (lambda (x)
    (or (tipo? x) (tipo-especial? x))))

;; TAD Ambiente de Tipos (tenv)

(define-datatype tenvironment tenvironment?
  (empty-tenv)
  (extend-tenv
   (ids (list-of symbol?))
   (types (list-of tipo?))
   (saved-tenv tenvironment?)))

(define apply-tenv
  (lambda (tenv sym)
    (cases tenvironment tenv
      (empty-tenv ()
        (eopl:error 'type-of "Identificador no declarado en el ambiente de tipos: ~s" sym))
      (extend-tenv (ids types saved-tenv)
        (let loop ((l-ids ids) (l-types types))
          (cond ((null? l-ids) (apply-tenv saved-tenv sym))
                ((eqv? (car l-ids) sym) (car l-types))
                (else (loop (cdr l-ids) (cdr l-types)))))))))


;; Tabla de declaraciones de registros para el chequeador

;; Lista de pares: (nombre-registro . ((campo1 . tipo1) (campo2 . tipo2) ...))
(define tabla-tipos-registros '())

(define registrar-tipos-registros!
  (lambda (decls)
    (set! tabla-tipos-registros '())
    (for-each
     (lambda (decl)
       (cases decl-registro decl
         (una-decl-registro (nombre-reg ids-campos tipos-campos)
           (if (assq nombre-reg tabla-tipos-registros)
               (eopl:error 'type-of "El registro '~s' está declarado más de una vez" nombre-reg)
               (begin
                 (verificar-campos-unicos-tipo! nombre-reg ids-campos 'record)
                 (let ((pares (map cons ids-campos tipos-campos)))
                   (set! tabla-tipos-registros
                         (cons (cons nombre-reg pares) tabla-tipos-registros))))))))
     decls)
    ;; Validar que todos los tipos referenciados dentro de los registros existan
    (for-each
     (lambda (entry)
       (for-each
        (lambda (campo-par)
          (validar-tipo-declarado! (cdr campo-par)))
        (cdr entry)))
     tabla-tipos-registros)))

(define verificar-campos-unicos-tipo!
  (lambda (nombre-reg ids contexto)
    (let loop ((resto ids))
      (if (not (null? resto))
          (if (memq (car resto) (cdr resto))
              (eopl:error 'type-of "Campo duplicado '~s' en registro '~s' (~s)"
                          (car resto) nombre-reg contexto)
              (loop (cdr resto)))
          #t))))

(define validar-tipo-declarado!
  (lambda (t)
    (cases tipo t
      (int-type () #t)
      (float-type () #t)
      (bool-type () #t)
      (string-type () #t)
      (char-type () #t)
      (unit-type () #t)
      (ref-type (inner) (validar-tipo-declarado! inner))
      (proc-type (args ret)
        (for-each validar-tipo-declarado! args)
        (validar-tipo-declarado! ret))
      (record-type (id)
        (if (assq id tabla-tipos-registros)
            #t
            (eopl:error 'type-of "Tipo de registro no declarado: ~s" id))))))


;; Utilidades de comparación y unificación de tipos

(define tipo->texto
  (lambda (t)
    (if (tipo-especial? t)
        "<any/abort>"
        (unparse-tipo t))))

(define tipos-iguales?
  (lambda (t1 t2)
    (cond
      ((or (tipo-especial? t1) (tipo-especial? t2)) #t)
      ((and (int-type? t1) (int-type? t2)) #t)
      ((and (float-type? t1) (float-type? t2)) #t)
      ((and (bool-type? t1) (bool-type? t2)) #t)
      ((and (string-type? t1) (string-type? t2)) #t)
      ((and (char-type? t1) (char-type? t2)) #t)
      ((and (unit-type? t1) (unit-type? t2)) #t)
      ((and (ref-type? t1) (ref-type? t2))
       (tipos-iguales? (ref-type->inner t1) (ref-type->inner t2)))
      ((and (proc-type? t1) (proc-type? t2))
       (let ((args1 (proc-type->args t1))
             (args2 (proc-type->args t2))
             (ret1 (proc-type->ret t1))
             (ret2 (proc-type->ret t2)))
         (and (= (length args1) (length args2))
              (todos-iguales? args1 args2)
              (tipos-iguales? ret1 ret2))))
      ((and (record-type? t1) (record-type? t2))
       (eqv? (record-type->id t1) (record-type->id t2)))
      (else #f))))

(define todos-iguales?
  (lambda (l1 l2)
    (cond ((null? l1) #t)
          ((tipos-iguales? (car l1) (car l2))
           (todos-iguales? (cdr l1) (cdr l2)))
          (else #f))))

;; Predicados y extractores auxiliares sobre el datatype tipo
(define int-type? (lambda (t) (and (tipo? t) (cases tipo t (int-type () #t) (else #f)))))
(define float-type? (lambda (t) (and (tipo? t) (cases tipo t (float-type () #t) (else #f)))))
(define bool-type? (lambda (t) (and (tipo? t) (cases tipo t (bool-type () #t) (else #f)))))
(define string-type? (lambda (t) (and (tipo? t) (cases tipo t (string-type () #t) (else #f)))))
(define char-type? (lambda (t) (and (tipo? t) (cases tipo t (char-type () #t) (else #f)))))
(define unit-type? (lambda (t) (and (tipo? t) (cases tipo t (unit-type () #t) (else #f)))))
(define ref-type? (lambda (t) (and (tipo? t) (cases tipo t (ref-type (i) #t) (else #f)))))
(define proc-type? (lambda (t) (and (tipo? t) (cases tipo t (proc-type (a r) #t) (else #f)))))
(define record-type? (lambda (t) (and (tipo? t) (cases tipo t (record-type (id) #t) (else #f)))))

(define ref-type->inner (lambda (t) (cases tipo t (ref-type (i) i) (else #f))))
(define proc-type->args (lambda (t) (cases tipo t (proc-type (a r) a) (else #f))))
(define proc-type->ret (lambda (t) (cases tipo t (proc-type (a r) r) (else #f))))
(define record-type->id (lambda (t) (cases tipo t (record-type (id) id) (else #f))))

;; Combina dos tipos compatibles (si uno es any-type, prevalece el concreto)
(define unificar-tipos
  (lambda (t1 t2 exp-contexto)
    (cond
      ((tipo-especial? t1) t2)
      ((tipo-especial? t2) t1)
      ((tipos-iguales? t1 t2) t1)
      (else
       (eopl:error 'type-of
                   "Error de tipos en ~a: esperaba ~a, pero encontró ~a"
                   (unparse-expresion exp-contexto)
                   (tipo->texto t1)
                   (tipo->texto t2))))))

;; Verifica que el tipo encontrado coincida con el esperado
(define check-equal-type!
  (lambda (t-encontrado t-esperado exp-contexto)
    (if (tipos-iguales? t-encontrado t-esperado)
        #t
        (eopl:error 'type-of
                    "Error de tipos en ~a: esperaba ~a, pero encontró ~a"
                    (unparse-expresion exp-contexto)
                    (tipo->texto t-esperado)
                    (tipo->texto t-encontrado)))))

;; Chequeador de Primitivas

(define type-of-primitiva
  (lambda (prim args-exps tenv exp-completa)
    (let ((arg-types (map (lambda (e) (type-of e tenv)) args-exps)))
      (cases primitiva prim
        ;; Aritméticas (+, -, *, /): ambos operandos int o ambos float
        (add-prim () (check-aritmetica-binaria arg-types exp-completa))
        (sub-prim () (check-aritmetica-binaria arg-types exp-completa))
        (mult-prim () (check-aritmetica-binaria arg-types exp-completa))
        (div-prim () (check-aritmetica-binaria arg-types exp-completa))

        ;; Módulo (%): solo acepta enteros
        (mod-prim ()
          (check-aridad! prim arg-types 2 exp-completa)
          (check-equal-type! (car arg-types) (int-type) exp-completa)
          (check-equal-type! (cadr arg-types) (int-type) exp-completa)
          (int-type))

        ;; Relacionales de orden (>, <, >=, <=): ambos int o ambos float -> bool
        (gt-prim () (check-relacional-orden arg-types exp-completa))
        (lt-prim () (check-relacional-orden arg-types exp-completa))
        (geq-prim () (check-relacional-orden arg-types exp-completa))
        (leq-prim () (check-relacional-orden arg-types exp-completa))

        ;; Igualdad (==, !=): cualquier par del mismo tipo -> bool
        (eq-prim () (check-igualdad arg-types exp-completa))
        (diff-prim () (check-igualdad arg-types exp-completa))

        ;; Booleanas (and, or, not)
        (and-prim ()
          (check-aridad! prim arg-types 2 exp-completa)
          (check-equal-type! (car arg-types) (bool-type) exp-completa)
          (check-equal-type! (cadr arg-types) (bool-type) exp-completa)
          (bool-type))
        (or-prim ()
          (check-aridad! prim arg-types 2 exp-completa)
          (check-equal-type! (car arg-types) (bool-type) exp-completa)
          (check-equal-type! (cadr arg-types) (bool-type) exp-completa)
          (bool-type))
        (not-prim ()
          (check-aridad! prim arg-types 1 exp-completa)
          (check-equal-type! (car arg-types) (bool-type) exp-completa)
          (bool-type))

        ;; Cadenas y conversión
        (concat-prim ()
          (check-aridad! prim arg-types 2 exp-completa)
          (check-equal-type! (car arg-types) (string-type) exp-completa)
          (check-equal-type! (cadr arg-types) (string-type) exp-completa)
          (string-type))
        (length-prim ()
          (check-aridad! prim arg-types 1 exp-completa)
          (check-equal-type! (car arg-types) (string-type) exp-completa)
          (int-type))
        (to-string-prim ()
          (check-aridad! prim arg-types 1 exp-completa)
          (string-type))
        (to-number-prim ()
          (check-aridad! prim arg-types 1 exp-completa)
          (check-equal-type! (car arg-types) (string-type) exp-completa)
          (int-type))

        ;; print: acepta cualquier tipo y devuelve unit
        (print-prim ()
          (check-aridad! prim arg-types 1 exp-completa)
          (unit-type))))))

(define check-aridad!
  (lambda (prim arg-types esperada exp-completa)
    (if (= (length arg-types) esperada)
        #t
        (eopl:error 'type-of
                    "Error de aridad en ~a: esperaba ~s argumentos, pero encontró ~s"
                    (unparse-expresion exp-completa)
                    esperada
                    (length arg-types)))))

(define check-aritmetica-binaria
  (lambda (arg-types exp-completa)
    (check-aridad! 'aritmetica arg-types 2 exp-completa)
    (let ((t1 (car arg-types))
          (t2 (cadr arg-types)))
      (cond
        ((and (int-type? t1) (tipos-iguales? t2 (int-type))) (int-type))
        ((and (float-type? t1) (tipos-iguales? t2 (float-type))) (float-type))
        ((and (tipo-especial? t1) (or (int-type? t2) (float-type? t2) (tipo-especial? t2))) t2)
        ((not (or (int-type? t1) (float-type? t1) (tipo-especial? t1)))
         (eopl:error 'type-of
                     "Error de tipos en ~a: esperaba int o float, pero encontró ~a"
                     (unparse-expresion exp-completa)
                     (tipo->texto t1)))
        (else
         (eopl:error 'type-of
                     "Error de tipos en ~a: esperaba ~a, pero encontró ~a"
                     (unparse-expresion exp-completa)
                     (tipo->texto t1)
                     (tipo->texto t2)))))))

(define check-relacional-orden
  (lambda (arg-types exp-completa)
    (check-aridad! 'relacional arg-types 2 exp-completa)
    (let ((t1 (car arg-types))
          (t2 (cadr arg-types)))
      (cond
        ((and (or (int-type? t1) (float-type? t1)) (tipos-iguales? t1 t2)) (bool-type))
        ((and (tipo-especial? t1) (or (int-type? t2) (float-type? t2) (tipo-especial? t2))) (bool-type))
        ((not (or (int-type? t1) (float-type? t1) (tipo-especial? t1)))
         (eopl:error 'type-of
                     "Error de tipos en ~a: esperaba int o float, pero encontró ~a"
                     (unparse-expresion exp-completa)
                     (tipo->texto t1)))
        (else
         (eopl:error 'type-of
                     "Error de tipos en ~a: esperaba ~a, pero encontró ~a"
                     (unparse-expresion exp-completa)
                     (tipo->texto t1)
                     (tipo->texto t2)))))))

(define check-igualdad
  (lambda (arg-types exp-completa)
    (check-aridad! 'igualdad arg-types 2 exp-completa)
    (unificar-tipos (car arg-types) (cadr arg-types) exp-completa)
    (bool-type)))


;; Chequeador de Expresiones (type-of)

(define type-of
  (lambda (exp tenv)
    (cases expresion exp

      ;; 1. Literales
      (num-exp (n) (int-type))
      (float-exp (n) (float-type))
      (string-exp (s) (string-type))
      (char-exp (c) (char-type))
      (true-exp () (bool-type))
      (false-exp () (bool-type))
      (unit-exp () (unit-type))

      ;; 2. Identificador
      (var-exp (id) (apply-tenv tenv id))

      ;; 3. Ligaduras locales (let): las ligaduras se evalúan en el ambiente exterior
      (let-exp (ids exps body)
        (let ((tipos-vals (map (lambda (e)
                                 (let ((t (type-of e tenv)))
                                   (if (tipo-especial? t)
                                       (eopl:error 'type-of
                                                   "Error de tipos en ~a: no se puede ligar una expresión abort sin tipo concreto"
                                                   (unparse-expresion e))
                                       t)))
                               exps)))
          (type-of body (extend-tenv ids tipos-vals tenv))))

      ;; 4. Secuencia (begin)
      (begin-exp (exp1 exps)
        (let loop ((actual exp1) (resto exps))
          (let ((t (type-of actual tenv)))
            (if (null? resto)
                t
                (loop (car resto) (cdr resto))))))

      ;; 5. Condicional (if / elif / else)
      (if-exp (test-exp then-exp elif-tests elif-thens else-exp)
        (check-equal-type! (type-of test-exp tenv) (bool-type) test-exp)
        (let ((t-then (type-of then-exp tenv)))
          (let loop ((tests elif-tests)
                     (thens elif-thens)
                     (t-acum t-then))
            (if (null? tests)
                (let ((t-else (type-of else-exp tenv)))
                  (unificar-tipos t-acum t-else exp))
                (begin
                  (check-equal-type! (type-of (car tests) tenv) (bool-type) (car tests))
                  (let ((t-rama (type-of (car thens) tenv)))
                    (loop (cdr tests)
                          (cdr thens)
                          (unificar-tipos t-acum t-rama exp))))))))

      ;; 6. Ciclo (while)
      (while-exp (cond-exp body-exp)
        (check-equal-type! (type-of cond-exp tenv) (bool-type) cond-exp)
        (type-of body-exp tenv)
        (unit-type))

      ;; 7. Primitivas
      (prim-exp (prim exps)
        (type-of-primitiva prim exps tenv exp))

      ;; 8. Referencias (ref, deref, set)
      (ref-exp (e)
        (let ((t (type-of e tenv)))
          (if (tipo-especial? t)
              (eopl:error 'type-of
                          "Error de tipos en ~a: no se puede crear ref sobre abort"
                          (unparse-expresion exp))
              (ref-type t))))

      (deref-exp (e)
        (let ((t (type-of e tenv)))
          (cases tipo t
            (ref-type (inner) inner)
            (else
             (eopl:error 'type-of
                         "Error de tipos en ~a: esperaba ref(T), pero encontró ~a"
                         (unparse-expresion exp)
                         (tipo->texto t))))))

      (set-exp (e1 e2)
        (let ((t1 (type-of e1 tenv))
              (t2 (type-of e2 tenv)))
          (if (ref-type? t1)
              (begin
                (check-equal-type! t2 (ref-type->inner t1) exp)
                (unit-type))
              (eopl:error 'type-of
                          "Error de tipos en ~a: esperaba ref(T), pero encontró ~a"
                          (unparse-expresion exp)
                          (tipo->texto t1)))))

      ;; 9. Procedimientos y aplicación (proc, apply)
      (proc-exp (ids tipos body)
        (for-each validar-tipo-declarado! tipos)
        (let ((ret-type (type-of body (extend-tenv ids tipos tenv))))
          (if (tipo-especial? ret-type)
              (eopl:error 'type-of
                          "Error de tipos en ~a: el cuerpo del procedimiento no puede tener tipo indeterminado"
                          (unparse-expresion exp))
              (proc-type tipos ret-type))))

      (apply-exp (rator rands)
        (let ((t-rator (type-of rator tenv))
              (t-rands (map (lambda (e) (type-of e tenv)) rands)))
          (if (proc-type? t-rator)
              (let ((expected-args (proc-type->args t-rator))
                    (ret-type (proc-type->ret t-rator)))
                (if (= (length expected-args) (length t-rands))
                    (begin
                      (for-each (lambda (t-arg t-esp rand-exp)
                                  (check-equal-type! t-arg t-esp rand-exp))
                                t-rands expected-args rands)
                      ret-type)
                    (eopl:error 'type-of
                                "Error de aridad en ~a: esperaba ~s argumentos, pero encontró ~s"
                                (unparse-expresion exp)
                                (length expected-args)
                                (length t-rands))))
              (eopl:error 'type-of
                          "Error de tipos en ~a: esperaba un procedimiento, pero encontró ~a"
                          (unparse-expresion exp)
                          (tipo->texto t-rator)))))

      ;; 10. Recursión mutua (letrec)
      (letrec-exp (ret-types proc-names arg-idss arg-typess proc-bodies letrec-body)
        (for-each validar-tipo-declarado! ret-types)
        (for-each (lambda (ts) (for-each validar-tipo-declarado! ts)) arg-typess)
        (let* ((proc-types (map (lambda (args-t ret-t) (proc-type args-t ret-t))
                                arg-typess ret-types))
               (tenv-rec (extend-tenv proc-names proc-types tenv)))
          (for-each (lambda (arg-ids arg-types body ret-type)
                      (let ((t-body (type-of body (extend-tenv arg-ids arg-types tenv-rec))))
                        (check-equal-type! t-body ret-type body)))
                    arg-idss arg-typess proc-bodies ret-types)
          (type-of letrec-body tenv-rec)))

      ;; 11. Transacciones (atomic, abort)
      (atomic-exp (body id handler)
        (let ((t-body (type-of body tenv))
              (t-handler (type-of handler (extend-tenv (list id) (list (string-type)) tenv))))
          (unificar-tipos t-body t-handler exp)))

      (abort-exp (e)
        (check-equal-type! (type-of e tenv) (string-type) e)
        (any-type))

      ;; 12. Registros (new, field)
      (new-record-exp (nombre-reg ids-campos exps-campos)
        (let ((decl (assq nombre-reg tabla-tipos-registros)))
          (if (not decl)
              (eopl:error 'type-of "El registro '~s' no ha sido declarado" nombre-reg)
              (let ((campos-esperados (cdr decl)))
                (verificar-campos-unicos-tipo! nombre-reg ids-campos 'new)
                ;; Verificar que no falten campos
                (for-each
                 (lambda (par-esp)
                   (if (not (memq (car par-esp) ids-campos))
                       (eopl:error 'type-of
                                   "Error en ~a: falta el campo '~s' del registro '~s'"
                                   (unparse-expresion exp)
                                   (car par-esp)
                                   nombre-reg)
                       #t))
                 campos-esperados)
                ;; Verificar que no sobren campos y que cada tipo coincida
                (for-each
                 (lambda (id-dado exp-dada)
                   (let ((par-esp (assq id-dado campos-esperados)))
                     (if (not par-esp)
                         (eopl:error 'type-of
                                     "Error en ~a: el campo '~s' no existe en el registro '~s'"
                                     (unparse-expresion exp)
                                     id-dado
                                     nombre-reg)
                         (check-equal-type! (type-of exp-dada tenv) (cdr par-esp) exp-dada))))
                 ids-campos exps-campos)
                (record-type nombre-reg)))))

      (field-exp (exp-reg nombre-campo)
        (let ((t-reg (type-of exp-reg tenv)))
          (if (record-type? t-reg)
              (let* ((nombre-reg (record-type->id t-reg))
                     (decl (assq nombre-reg tabla-tipos-registros)))
                (if (not decl)
                    (eopl:error 'type-of "El registro '~s' no ha sido declarado" nombre-reg)
                    (let ((par-campo (assq nombre-campo (cdr decl))))
                      (if par-campo
                          (cdr par-campo)
                          (eopl:error 'type-of
                                      "Error en ~a: el campo '~s' no existe en el registro '~s'"
                                      (unparse-expresion exp)
                                      nombre-campo
                                      nombre-reg)))))
              (eopl:error 'type-of
                          "Error de tipos en ~a: esperaba un registro, pero encontró ~a"
                          (unparse-expresion exp)
                          (tipo->texto t-reg))))))))


;; Punto de entrada del chequeador para un programa completo

;; type-of-programa: programa -> tipo
(define type-of-programa
  (lambda (pgm)
    (cases programa pgm
      (un-programa (decls body)
        (registrar-tipos-registros! decls)
        (type-of body (empty-tenv))))))