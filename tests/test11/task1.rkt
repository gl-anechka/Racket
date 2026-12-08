#lang scheme/base

; реализация Y-комбинатора
(define (Y f)
  ((lambda (x) (x x))
   (lambda (g) (f (lambda args(apply (g g) args))))
  )
)

; итерационная функция для четверного факториала
(define (iter-n!!!! i)
  (let loop ((i i) (result 1))
    (if (<= i 0) result  ; <= чтобы не зацикливалось при i < 4
        (loop (- i 4) (* result i))
    )
  )
)


; ответ
; функция с комбинатором (меняем loop на вызов комбинатора)
(define (n!!!! i)
  (
   (Y (lambda (f)
        (lambda (i result)
          (if (<= i 0) result  ; <= чтобы не зацикливалось при i < 4
              (f (- i 4) (* result i))
           )
         )
       )
    )
    i 1
  )
)