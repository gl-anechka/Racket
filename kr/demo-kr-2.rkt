#lang racket

; 2.I
; макрос, работающий как сокращенный if
(define-syntax when
  (syntax-rules ()
    ((_ test) test)
    ((_ test expr ...)
     (if test
         (begin expr ...)
         #f)
     )
  )
)


; 2.II
; ханойские башни
(require racklog)

; next - количество оставшихся колец
; log1 - перенос верхних колец
; log2 - перенос верхних колец после перемещения большого кольца
(define %hanoi
  (%rel (n r1 r2 r3 log next log1 log2)
    [(0 r1 r2 r3 '())]
    [(n r1 r2 r3 log)
     (%> n 0)
     (%is next (sub1 n))
     (%hanoi next r1 r3 r2 log1)
     (%hanoi next r2 r1 r3 log2)
     (%is log (append log1 (list (list r1 '-> r3)) log2))
    ]
  )
)


; 2.IV
; возвращает n-ый бит в двоичном числе 1101000100...
; (единицы стоят по степеням двойки)

; тогда можно возвращать 1, если n - степень двойки
; и 0 иначе
(define (nthbit n)
  (if (zero? (bitwise-and n (sub1 n)))
      1
      0
  )
)


; 2.VI
; бесконечный поток из всех натуральных чисел, представимых в виде
; произведения 3^m*5^n
(require racket/stream)

; умножает каждый элемент потока на число
(define (stream-scale s f)
  (stream-map (lambda (x) (* x f)) s))

; слияние двух потоков в один
(define (merge-streams s1 s2)
  (let ((x (stream-first s1))
        (y (stream-first s2)))
    (cond
      ((< x y) (stream-cons x (merge-streams (stream-rest s1) s2)))
      ((< y x) (stream-cons y (merge-streams (stream-rest s2) s1)))
      (else (stream-cons x (merge-streams (stream-rest s1) (stream-rest s2))))
    )
  )
)

; итоговый поток
(define stream3^m5^n
  (stream-cons
   1
   (merge-streams
    (stream-scale stream3^m5^n 3)
    (stream-scale stream3^m5^n 5))
  )
)