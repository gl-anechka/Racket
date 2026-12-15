#lang racket

; задание 2.I
; реализация остального в лекции
;(define (fun2-1 tree)
  ; Поиск пути от корня до листа
;  (define (helper t)
;    (claim (not (equal? t #())))
;    (let ((x (vector-ref t 0))
;          (left (vector-ref t 1))
;          (right (vector-ref t 2)))
;      (claim (positive? x))
;      (if (and (equal? left #()) (equal? right #()))
;          (list x)
;          (cons x (helper (amb left right))))))

;  (writeln (helper tree))
;  (amb))


; задание 2.II
(require racket/stream)
(require math/number-theory)

(define (fun2-2 lst)
  ; генерация бесконечного потока праймориалов:
  ; p — последнее использованное простое число, result — текущий праймориал
  (define primorials
    (let loop ((p 1) (result 1))
      (stream-cons
       result
       (let ((next (next-prime p)))
         (loop next (* result next))))))

  ; накопление суммы произведений элементов
  ; списка и соответствующих праймориалов
  (let loop ((lst lst)
             (s primorials)
             (result 0))
    (if (null? lst) result
        (loop (cdr lst)
              (stream-rest s)
              (+ result (* (car lst) (stream-first s)))))))





; задание 2.III
(require racket/class)
(require scheme/mpair)

(define queue%
  (class object%
    (super-new)
    (field (front '()) (rear '()) (len 0))
    (define/public (is-empty?) (= len 0))  ; проверка очереди на пустоту
    (define/public (length) len)  ; получение длины очереди
    
    ; добавление элемента в конец очереди
    (define/public (insert-last e)
      (let ((node (mcons e '())))
        (if (is-empty?)
            (set! front node)
            (set-mcdr! rear node))
        (set! rear node)
        (set! len (add1 len))))

    ; добавление элемента в начало очереди
    (define/public (insert-front e)
      (let ((node (mcons e front)))
        (when (is-empty?) (set! rear node))
        (set! front node)
        (set! len (add1 len))))

    ; удаление элемента из начала очереди
    (define/public (delete)
      (if (is-empty?)
          (error "Empty queue")
          (begin
            (set! front (mcdr front))
            (set! len (sub1 len))
            (when (is-empty?)
              (set! rear '())))))))

(define (make) (new queue%))  ; конструктор пустой очереди




; задание 2.IV
(define-syntax set-from-vect!
  (syntax-rules ()
    ((_ v ... vect)
     (let ((vec vect) (i 0))
       (begin
         (set! v (vector-ref vec i))
         (set! i (add1 i))
       )
       ...
      )
     )
  )
)




; задание 2.V
(define (fun2-v-cps tree cc)
  ; Обход дерева в CPS:
  ; min-v, max-v — минимум и максимум
  ; среди уже посещённых вершин,
  ; k — текущее продолжение
  (let loop ((t tree)
             (min-v (tree-data tree))
             (max-v (tree-data tree))
             (сс (lambda (min-v max-v) (cc (- max-v min-v))))
            )
    (cond
      ((empty-tree? t) (сс min-v max-v))
      (else (loop
             (tree-left t)
             (min min-v (tree-data t))
             (max max-v (tree-data t))
             (lambda (min-l max-l) (loop (tree-right t) min-l max-l сс)))
      )
    )
  )
)