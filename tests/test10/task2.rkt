#lang scheme/base
(require racket/class)


; интерфейс дерева
(define 2tree<%>
  (interface () isEmpty? printTree)
)


; пустое дерево - реализация интерфейса
(define empty2tree%
  (class* object% (2tree<%>)
    (super-new)
    
    (define/public (isEmpty?) #t)  ; признак пустого дерева
    (define/public (printTree) (void))  ; пустое дерево ничего не выводит
  )
)


; непустое дерево - реализация интерфейса
(define nonempty2tree%
  (class* object% (2tree<%>)
    (super-new)

    ; инициализация атрибутов класса при создании экземпляра
    (init-field tag
                data
                (left (new empty2tree%))  ; потомки по умолчанию будут пустыми
                (right (new empty2tree%)))

    ; геттеры
    (define/public (get-tag) tag)
    (define/public (get-data) data)
    (define/public (get-left) left)
    (define/public (get-right) right)

    ; сеттеры
    (define/public (set-tag! t) (set! tag t))
    (define/public (set-data! d) (set! data d))
    (define/public (set-left! tr) (set! left tr))
    (define/public (set-right! tr) (set! right tr))

    (define/public (isEmpty?) #f)  ; признак непустого дерева
    (define/public (printTree)  ; печатаем сначала корень, потом правого и левого потомкоа
      (display tag)
      (display " ")
      (send right printTree)
      (send left printTree)
    )
  )
)