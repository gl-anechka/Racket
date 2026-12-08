; Практическое задание "Доктор". Сентябрь 2026
#lang scheme/base

; Подключаем Racket-библиотеки для векторов и списков, на всякий случай
(require racket/vector)
(require racket/list)


; ----- ДОП ЗАДАНИЕ -----
; Описание: пятая стратегия генерации ответа - с помощью нейросети

(require racket/string)  ; работа со строками
(require json)  ; преобразования в json и обратно
(require net/http-client)  ; отправка запросов по http
(require openssl) ; защищенное соединение
(require racket/port)  ; работа с портами ввода-вывода


; функция преобразования списка в строку,
; так как API принимает текст
(define (list2str response)
  (string-join  ; объединение строк в одну, принимает список и разделитель
   (map (lambda (word) (format "~a" word))  ; format "~a" преобразует в строку
                                            ; используется он, потому что на входе могут попасться числа
    ; "~a" - на текущее место подставляется текстовое представление, которое вернется в формате "текст"
        response)
   " "
   )
)


; функция преобразования строки в список
; response -- строка с ответом нейросети
(define (str2list response)
  (map string->symbol (string-split (string-downcase response)))
)
; при таком обращении знаки препинания останутся как части слов


; вспомогательная функция формирования сообщений для нейросети
(define (make-ai-message role content)
  (make-immutable-hash
   (list (cons 'role role) (cons 'content content))
  )
)


; начальный промт
(define ai-prompt
  (string-append
   "You are a conversational program inspired by ELIZA. "
   "Your task is to respond to the patient's messages "
   "in the style of a supportive psychologist. "
   "Do not pretend to be a real doctor, make diagnoses "
   "or give medical advice. "
   "Keep your responses simple, short and natural. "
   "Use the conversation history to ask follow-up questions "
   "and recall details the patient has shared earlier. "
   "Avoid repeating questions that have already been answered. "
   "Respond only in English."
  )
)


; формирование запроса
;  тело запроса:
;    model: openrouter/free
;    message: [role: user, content: <реплика пациента>]
;    stream: false
; возвращает немутируемую хеш-таблицу, которую затем преобразуем в JSON
(define (make-ai-request user-response dialog-history)
  (make-immutable-hash
   (list
    (cons 'model "openrouter/free")  ; выбранная модель
    (cons 'messages  ; список всех сообщений, передаваемых нейросети
          (append
           (list (make-ai-message "system" ai-prompt))  ; определяет поведение модели
           dialog-history  ; все предыдущие реплики пациента и ответы доктора, чтобы "помнить" историю и контекст
           (list (make-ai-message "user" (list2str user-response)))  ; послденее сообщение
          )
     )
    (cons 'stream #f)  ; отключение потоковой генерации ответа, сервер сначала формирует полностью ответ,
                       ; а потом отправляет его целиком в json
   )
  )
)


; отправка запроса нейросети
;     POST /v1/chat/completions HTTP/1.1
;     Authorization: Bearer API_KEY
;     Content-Type: application/json
; возвращает тело ответа сервера в виде строки с JSON
(define (send-ai-request api-key user-response dialog-history)
  ; http-sendrecv возвращает три значения:
  ; статус, список заголовков и входной порт с телом ответа
  ; define-values связывает эти значения с отдельными именами
  (define-values (status headers response)
    (http-sendrecv
     "api.zveno.ai"  ; адрес сервера
     "/v1/chat/completions"  ; endpoint
     #:ssl? (ssl-secure-client-context)  ; установка защищенного соединения
     #:method "POST"  ; отправка данных на сервер
     #:headers (list (string-append "Authorization: Bearer " api-key) "Content-Type: application/json") ; заголовок запроса
     #:data (jsexpr->bytes (make-ai-request user-response dialog-history))  ; тело запроса
    )
  )
  ; port->string из racket/port принимает входной порт, считывает его содержимое до конца и возвращает строку
  (let ((body (port->string response)))
    (close-input-port response) ; закрываем порт после чтения
    (if (regexp-match? #rx#"^HTTP/[^ ]+ 200( |$)" status)  ; проверка доступности сервера
     body ; успешный запрос - возвращаем строку с JSON
     #f
    )
  )
)


; извлечение ответа нейросети
; функция получает строку с JSON  возвращает непосредственно сгенерированный текст
(define (get-ai-response body)
  (let* ((data (string->jsexpr body))  ; string->jsexpr преобразует JSON в структуру данных scheme
         (choices (hash-ref data 'choices))  ; список вариантов ответа нейросети
         (choice (car choices))  ; берем первый вариант ответа
         (message (hash-ref choice 'message))  ; хеш-таблица сообщения
         (content (hash-ref message 'content))  ; непосредственно текст в виде строки
        )
    (str2list content)  ; преобразование текста в список
  )
)


; добавление реплик в историю
; мы храним ВСЕ реплики диалога
(define (add-to-dialog-history user-response doctor-response dialog-history)
  (append dialog-history  ; предыдущая история
          (list (make-ai-message "user" (list2str user-response))  ; реплика пациента
                (make-ai-message "assistant" (list2str doctor-response)))  ; ответ доктора
  )
)

; остальные изменения добавлены в уже реализованные функции
; функция стратегии и чеккер добавлены в самый низ
; -----------------------


; основная функция, запускающая "Доктора"
; параметр name -- имя пациента
(define (visit-doctor name)
  (printf "Hello, ~a!\n" name)
  (print '(what seems to be the trouble?))
  (doctor-driver-loop-v2 name #()) ; изначально история реплик пациента пустая
)


; основная функция, запускающая "Доктора" с нейросетью
; параметр name -- имя пациента
(define (visit-doctor-ai name api-key)
  (printf "Hello, ~a!\n" name)
  (print '(what seems to be the trouble?))
  (doctor-driver-loop-v3 name
                         #()  ; изначально история реплик пациента пустая
                         (list (make-ai-message "assistant" "what seems to be the trouble?"))  ; добавление первой фразы в историю
                         api-key
  )
)


; функция, запускающая "Доктора", многопользовательская версия
; параметр stop_word -- стоп-слово, max_patient -- максимальное количество пациентов в очереди
(define (visit-doctor-v2 stop_word max_patient)
  (let loop ((count max_patient)) ; рекурсивный вызов функции с счетчиком оставшихся в очереди пациентов
    (if (= count 0)
        (print '(time to go home)) ; пациенты закончились
        (let ((name (ask-patient-name))) ; узнаем имя пациента и запоминаем его
          (if (equal? name stop_word)
              (print '(time to go home)) ; попали на стоп-слово
              (begin
                (visit-doctor name) ; вызывем старый обработчик для конкретного пользователя
                (loop (sub1 count)) ; идем в рекурсивный вызов
              )
          )
        )
    )
  )
)


; функция, запускающая "Доктора", многопользовательская версия с нейросетью
; одни раз при запуске доктора получаем api ключ
; параметр stop_word -- стоп-слово, max_patient -- максимальное количество пациентов в очереди
(define (visit-doctor-v3 stop_word max_patient)
  (displayln "Enter API key:")

  (let ((api-key (string-trim (read-line))))  ; read-line считывает строку из текущего входного порта
                                              ; string-trim удаляет пробельные символы в начале и конце строки
      (let loop ((count max_patient)) ; рекурсивный вызов функции с счетчиком оставшихся в очереди пациентов
        (if (= count 0)
            (print '(time to go home)) ; пациенты закончились
            (let ((name (ask-patient-name))) ; узнаем имя пациента и запоминаем его
              (if (equal? name stop_word)
                  (print '(time to go home)) ; попали на стоп-слово
                  (begin
                    (visit-doctor-ai name api-key) ; вызывем старый обработчик для конкретного пользователя
                    (loop (sub1 count)) ; идем в рекурсивный вызов
                   )
                )
             )
         )
       )
  )
)


; ввод имени очередного пациента
(define (ask-patient-name)
 (begin
  (println '(next!))
  (println '(who are you?))
  (print '**)  ; доктор ждет ввода реплики пациента
  (car (read))  ; именем считается первый элемент списка, введенного пользователем
 ) 
)


; цикл диалога Доктора с пациентом
; параметр name -- имя пациента
;(define (doctor-driver-loop name)
;    (newline)
;    (print '**) ; доктор ждёт ввода реплики пациента, приглашением к которому является **
;    (let ((user-response (read)))
;      (cond 
;	    ((equal? user-response '(goodbye)) ; реплика '(goodbye) служит для выхода из цикла
;             (printf "Goodbye, ~a!\n" name)
;             (print '(see you next week)))
;            (else (print (reply user-response)) ; иначе Доктор генерирует ответ, печатает его и продолжает цикл
;                  (doctor-driver-loop name)
;             )
;       )
;      )
;)

; диалог с Доктором, где Доктор запоминает фразы пациента
; параметр name - имя пациента, параметр history - вектор сохраненных фраз пациента
(define (doctor-driver-loop-v2 name history)
    (newline)
    (print '**) ; доктор ждёт ввода реплики пациента, приглашением к которому является **
    (let ((user-response (read)))
      (cond 
	    ((equal? user-response '(goodbye)) ; реплика '(goodbye) служит для выхода из цикла
             (printf "Goodbye, ~a!\n" name)
             (println '(see you next week)))
            (else (print (reply-v2 strategies user-response history)) ; иначе Доктор генерирует ответ, печатает его и продолжает цикл
                  ; добавляем реплику в исторический вектор (ф-ия добавления описана ниже)
                  ; после ответа Доктора, чтобы выбирать ответ только из прошлых фраз
                  (doctor-driver-loop-v2 name (add-to-history user-response history))
             )
       )
      )
)


; диалог с Доктором, где нейросеть запоминает все фразы диалога
; параметр name - имя пациента, параметр history - вектор сохраненных фраз пациента
(define (doctor-driver-loop-v3 name history dialog-history api-key)
    (newline)
    (print '**) ; доктор ждёт ввода реплики пациента, приглашением к которому является **
    (let ((user-response (read)))
      (cond 
	    ((equal? user-response '(goodbye)) ; реплика '(goodbye) служит для выхода из цикла
             (printf "Goodbye, ~a!\n" name)
             (println '(see you next week)))
            (else
             (let ((doctor-response (reply-v3 strategies user-response history dialog-history api-key)))  ; запоминаем ответ доктора
               (display doctor-response)  ; печать фразы как и было
               (doctor-driver-loop-v3 name  ; рекурсивный вызов функции
                                      (add-to-history user-response history)  ; сохранение истории как было
                                      (add-to-dialog-history user-response doctor-response dialog-history)  ; сохранение всей истории диалога
                                      api-key
               )
             )
            )
       )
      )
)

; генерация ответной реплики по user-response -- реплике от пользователя 
;(define (reply user-response)
;      (case (random 0 2) ; с равной вероятностью выбирается один из двух способов построения ответа
;          ((0) (hedge-answer))  ; 1й способ
;          ((1) (qualifier-answer user-response)) ; 2й способ
;      )
;)

; генерация ответной реплики по user-response -- реплике от пациента и исторического вектора history
;(define (reply user-response history)
;  (let ((history? (history-applicable? history))
;        (keywords? (keywords-applicable? user-response)))
;      (case (random
;             (if history? 0 1) ; левая граница зависит от "истории"
;             (if keywords? 4 3) ; правая граница зависит от ключевых слов
;             ) ; с равной вероятностью выбирается один из способов построения ответа
;        ((0) (history-answer history)) ; 3й способ
;        ((1) (hedge-answer))  ; 1й способ
;        ((2) (qualifier-answer user-response)) ; 2й способ
;        ((3) (keyword-answer user-response)) ; 4й способ
;      )
;  )
;)


; функции работы с вектором стратегий
(define (strategy-checker strategy) (vector-ref strategy 0)) ; функция проверки применимости стратегии из вектора стратегий
(define (strategy-weight strategy) (vector-ref strategy 1)) ; вес стратегии из вектора стратегий
(define (strategy-func strategy) (vector-ref strategy 2)) ; сама стратегия из вектора стратегий


; обертки над чеккерами для стратегий, т.к. все они имеют разную сигнатуру надо прийти к одной
(define (always-applicable? user-response history dialog-history api-key) #t) ; для hedge и qualifier
(define (new-history-applicable? user-response history dialog-history api-key) (history-applicable? history)) ; для стратегии с историей (history)
(define (new-keywords-applicable? user-response history dialog-history api-key) (keywords-applicable? user-response)) ; для стратегии ответа по ключевым словам (keywords)
(define (new-ai-applicable? user-response history dialog-history api-key) (ai-applicable? api-key)) ; для стратегии с генерацией ответа нейросетью


; обертки над функциями для стратегий, т.к. все они имеют разную сигнатуру надо прийти к одной
(define (func-hedge user-response history dialog-history api-key) (hedge-answer)) ; для hedge
(define (func-qualifier user-response history dialog-history api-key) (qualifier-answer user-response)) ; для qualifier
(define (func-history user-response history dialog-history api-key) (history-answer history)) ; для history
(define (func-keywords user-response history dialog-history api-key) (keyword-answer user-response)) ; для keywords
(define (func-ai user-response history dialog-history api-key) (ai-answer api-key user-response dialog-history)) ; для api


; создание описания одной стратегии по функции-чекеру, весу и обработчику стратегии
(define (make-strategy checker weight func)
  (vector checker weight func)
)

; создание вектора со стратегиями ответов, вычисляется один раз
(define strategies
  (vector (make-strategy always-applicable? 1 func-hedge)
          (make-strategy always-applicable? 1 func-qualifier)
          (make-strategy new-history-applicable? 2 func-history)
          (make-strategy new-keywords-applicable? 6 func-keywords)
          (make-strategy new-ai-applicable? 100 func-ai))
)


; выбирает случайный элемент с учетом веса
; получает вектор стратегий и функцию, возвращающую вес элемента вектора
(define (pick-random-vector-with-weight vctr weight)
  (let* ((total (vector-foldl ; вычисление суммы весов стратегий
                 (lambda (i sum elem) (+ sum (weight elem))) ; функция получения веса элемента
                 0 vctr))
         (dot (random 0 total))) ; выбор случайной точки на прямой от 0 до суммы весов, т.е. геометрическое решение задачи
    (call/cc
     (lambda (exit-cc)
       (vector-foldl ; ищем элемента, в который попадает точка
        (lambda (i left elem)
          (let ((right (+ left (weight elem)))) ; сравниваем с правой границей отрезка
            (if (< dot right) (exit-cc elem) right))) ; попали - немедленный выход, не попали сдвигаемся на правую границу
        0
        vctr
        )
       )
     )
    )
)


; новый вариант reply, где алгоритм не меняется при изменении вектора стратегий
; strategies -- вектор стратегий, user-response -- реплика пациента, history -- исторический вектор
(define (reply-v2 vctr user-response history)
  (reply-v3 vctr user-response history '() "")  ; для обратной совместимости
)


; новый вариант reply, после добавления нейросетевой генерации
; strategies -- вектор стратегий, user-response -- реплика пациента, history -- исторический вектор
(define (reply-v3 vctr user-response history dialog-history api-key)
  (let* ((applicable (vector-filter ; оставляем только применимые стратегии
                      (lambda (strategy)
                        ((strategy-checker strategy) user-response history dialog-history api-key)) ; функция проверки - функция-чеккер из элемента вектора
                      vctr))
         (chosen (pick-random-vector-with-weight applicable strategy-weight)) ; из отфильтрованного списка случайно выбираем стратегию
         (response ((strategy-func chosen) user-response history dialog-history api-key))) ; получаем ответ
    (if response
        response ; стратегия успешно сгенерировала ответ
        (reply-v3 (vector-filter (lambda (strategy) (not (eq? strategy chosen))) applicable)
                  user-response
                  history
                  dialog-history
                  api-key) ; иначе повторяем выбор, исключив неудачную (особенность работы лимитов бесплатной модели)
    )
  )
)


; 1й способ генерации ответной реплики -- случайный выбор одной из заготовленных фраз, не связанных с репликой пользователя
(define (hedge-answer)
       (pick-random-vector #((please go on)
                              (many people have the same sorts of feelings)
                              (many of my patients have told me the same thing)
                              (please continue)
                              (tell me more)
                              (keep going - i am listening)
                              (go at your own pace)
                              (a lot of people feel that way)
                              (you are not alone in this))
         )
)

; случайный выбор одного из элементов непустого вектора
(define (pick-random-vector vctr)
  (vector-ref vctr (random 0 (vector-length vctr)))
)

; 2й способ генерации ответной реплики -- замена лица в реплике пользователя и приписывание к результату случайно выбранного нового начала
(define (qualifier-answer user-response)
        (append (pick-random-vector #((you seem to think that)
                                       (you feel that)
                                       (why do you believe that)
                                       (why do you say that)
                                       (do you often think that)
                                       (deep down you believe that)
                                       (perhaps you believe that)
                                       (from your perspective))
                )
                (change-person user-response)
        )
 )

; замена лица во фразе
(define (change-person phrase)
        (many-replace-v3
		'((am are)
        (are am)
        (i you)
        (me you)
        (mine yours)
        (my your)
        (myself yourself)
        (you i)
        (your my)
        (yours mine)
        (yourself myself)
        (we you)
        (us you)
        (our your)
        (ours yours)
        (ourselves yourselves)
        (yourselves ourselves)
        (shall will))
                      phrase)
 )

; осуществление всех замен в списке lst по ассоциативному списку replacement-pairs
(define (many-replace replacement-pairs lst)
        (cond ((null? lst) lst)
              (else (let ((pat-rep (assoc (car lst) replacement-pairs))) ; Доктор ищет первый элемент списка в ассоциативном списке замен
                      (cons (if pat-rep (cadr pat-rep) ; если поиск был удачен, то в начало ответа Доктор пишет замену
                                (car lst) ; иначе в начале ответа помещается начало списка без изменений
                            )
                            (many-replace replacement-pairs (cdr lst)) ; рекурсивно производятся замены в хвосте списка
                        )
                     )
               )
         )
)

; версия many-replace с хвостовой рекурсией, используется именованный let
; предыдущая версия имела рекурсивный вызов, так как после завершения вызова работает cons (это остаточные вычисления)
(define (many-replace-v2 replacement-pairs lst)
  (let loop ((rest lst) (result '())) ; храним еще не обработанную часть ответа и результирующую
    (if (null? rest) (reverse result) ; поскольку добавление в начало, то ответ перевернут
        (let ((pat-rep (assoc (car rest) replacement-pairs))) ; та же самая логика обработки элемента списка
          (loop (cdr rest)                                   ; только теперь вызывается loop
                (cons (if pat-rep (cadr pat-rep)
                          (car rest)
                      )
                      result
                )
          )
        )
    )
  )
)

; версия many-replace с функциями высшего порядка, тело состоит только из вызова map, функция обработки задать как анонимную
(define (many-replace-v3 replacement-pairs lst)
  (map ; проходится по списку и для каждого слова применяет функцию ниже, список строится в том же порядке
   (lambda (x) ; каждый раз для обработки берем текущее слово
     (let ((pat-rep (assoc x replacement-pairs))) ; ищем в ассоциативном списке замену
       (if pat-rep (cadr pat-rep) ; если поиск удачный (pat-rep вернул не #f), берем замену
           x ; иначе оставляем текущее слово
       )
      )
   )
   lst ; обрабатываемый список
  )
)

; 3я стратегия ответа - выбор ответа из исторического вектора
(define (history-answer history)
  (let* ((unused (vector-filter  ; выбираем неиспользованные реплики, результат пишем в новый вектор unused
                  (lambda (lst) (not (cadr lst))) ; берем только реплики с флагом #f
                  history))
         (chosen (pick-random-vector unused)) ; случайно выбранная реплика, которую надо пометить в историческом векторе как использованную
         (ind (vector-member chosen history)) ; индекс случайно выбранной реплики
        )
     (vector-set! history ind (list (car chosen) #t)) ; меняет элемент вектора по индексу (в нашем случае поменять флаг использованной фразы)
    (append '(earlier you said that) (change-person (car chosen))) ; итоговая фраза Доктора с отсылкой на ранее сказанную реплику
  )
)

; проверка применимости третьей стратегии ответа, возвращает не #f, если есть хотя бы одна фраза с флагом #f
(define (history-applicable? history)
  (vector-member
     #f ; ищем флаг, что фраза не применялась
     history ; вектор, в котором ищем
     (lambda (flag hist) (equal? flag (cadr hist))) ; функция сравнения, берет только флаг из элемента вектора
  )
)

; проверка присутствия реплики в историческом векторе, позволяет хранить только уникальные реплики
(define (is-in-history? user-response history)
  (vector-member ; ищет элемент в векторе и возвращает индекс первого найденного элемента или #f
     user-response
     history ; исторический вектор хранит реплику и флаг использования
     (lambda (user-rep hist) (equal? user-rep (car hist))) ; функция сравнения берет только реплику (без флага) для сравнения
  )
)

; функция добавления новой реплики пациента в исторический вектор,
; проверяет присутсвие реплики в векторе и в случае #f добавляет её в вектор
(define (add-to-history user-response history)
  (if (is-in-history? user-response history) ; проверка присутствия через ранее написанную функцию
      history ; реплика уже есть в векторе
      (vector-append (vector (list user-response #f)) history) ; создаем элемент вектора (реплика #f) и добавляем в голову исторического вектора
  )
)


; 4я стратегия ответа - выбор ответа по ключевому слову
(define (keyword-answer user-response)
  (let* ((keywords (get-key user-response)) ; только ключевые слова
         (keyword (pick-random-list keywords))) ; выбираем случайное ключевое слово
    (pick-random-vector (hash-ref keywords-structure keyword)) ; случайная фраза для этого ключевого слова
  )
)


; чеккер проверка применимости 4-й стратегии ответа
; когда в реплике есть хотя бы одно ключевое слово
(define (keywords-applicable? user-response)
  (ormap (lambda (word) ; проверяем до первого не #f
           (member word keywords-list) ; проверка присутствия слова в списке ключевых слов
                                       ; возвращается хвост списка в случае успеха
         )
         user-response
  )
)


; обрабатывает весь вектор групп
; в основе лежит функция add-group для добавления одной группы
(define (make-keywords-structure groups)
  (vector-foldl
   (lambda (i new-hash group)
     (add-group group new-hash)
   )
   (make-immutable-hash '()) ; немутируемая хеш-таблица
   groups
  )
)


; выбирает из реплик пациента только ключевые слова
; (повторы сохраняются для более вероятного их выбора)
(define (get-key user-response)
  (filter (lambda (word)
            (hash-has-key? keywords-structure word) ; т.е. только те, которые лежат в хеше
          )
          user-response
  )
)


; случайно выбирает одно ключевое слово для построения реплики
; по аналогии с pick-random-vector
(define (pick-random-list lst)
  (list-ref lst (random 0 (length lst)))
)


; добавляет в хэш-таблицу все ключевые слова одной группы вместе с ответами
; group -- обрабатываемая группа, old-hash -- хеш-таблица, которую к этому моменту успели построить
(define (add-group group old-hash)
  (let ((keywords (vector-ref group 0)) ; ключевые слова
        (sentences (vector-ref group 1))) ; шаблоны предложений
    (vector-foldl ; проходимся по всем ключевым словам
     (lambda (i new-hash keyword) ; keyword -- текущее слово, new-hash -- текущая хеш-таблица
       (let ((new-answers (make-keywords-answers sentences keyword))) ; строим готовые ответы
         (if (hash-has-key? new-hash keyword) ; проверка на то, есть ли такое слово в таблице
             (hash-set new-hash keyword
                       (vector-append (hash-ref new-hash keyword) new-answers)) ; есть - берем старые ответы и добисываем к ним новые
             (hash-set new-hash keyword new-answers) ; иначе - создаем запись
         )
       )
     )
     old-hash
     keywords
    )
  )
)


; составляет для вектора шаблонов вектор возможных реплик
; sentences -- вектор шаблонов, keyword -- ключевое слово
(define (make-keywords-answers sentences keyword)
  (vector-map (lambda (sentence)
                (star-replace sentence keyword)
              )
              sentences
  )
)


; подставляет слово вместо * в шаблон предложения
(define (star-replace sentence keyword)
  (map (lambda (word)
         (if (equal? word '*)
             keyword  ; нашли звездочку - меняем
             word  ; иначе не трогаем
         )
       )
       sentence
  )
)


; в Racket нет vector-foldl, реализуем для случая с одним вектором (vect-foldl f init vctr)
; у f три параметра i -- индекс текущего элемента, result -- текущий результат свёртки, elem -- текущий элемент вектора
(define (vector-foldl f init vctr)
 (let ((length (vector-length vctr)))
  (let loop ((i 0) (result init))
   (if (= i length) result
    (loop (add1 i) (f i result (vector-ref vctr i)))))))
	
; аналогично от конца вектора к началу
(define (vector-foldr f init vctr)
 (let ((length (vector-length vctr)))
  (let loop ((i (sub1 length)) (result init))
   (if (= i -1) result
    (loop (sub1 i) (f i result (vector-ref vctr i)))))))


; хеш-таблица для хранения ответов для ключевых слов
(define keywords-structure
  (make-keywords-structure
   '#(
     #( ; начало данных 1й группы
      #(depressed suicide scheme university) ; вектор ключевых слов 1й группы
      #( ; вектор шаблонов для составления ответных реплик 1й группы 
       (when you feel depressed go out for ice cream) ; 1й шаблон 1й группы -- список символов
       (depression is a disease that can be treated)
       (can you tell me more about these feelings ?)
       (it is okay not to be okay sometimes)
       )
      ) ; завершение данных 1й группы
     #( ; начало данных 2й группы
      #(mother father parents brother sister uncle aunt grandma grandpa)
      #(
       (tell me more about your *)
       (i want to know all about your *)
       (why do you feel that way about your * ?)
       (what is your relationship with your * like ?)
       (do you think your family understands you ?)
       )
      )
     #( ; начало данных 3й группы
      #(university scheme lections)
      #(
       (your education is important)
       (how much time do you spend on your studies ?)
       (do your studies make you nervous ?)
       (what do you like least about studying ?)
       (do you feel pressured by your studies ?)
       )
      )
     #( ; начало данных 4й группы (работа)
      #(work job boss colleague office career salary)
      #(
       (how do you feel about your work ?)
       (do you enjoy working with your colleagues ?)
       (is your job causing you stress ?)
       (what would you like to change about your * ?)
       )
      )
     #( ; начало данных 5й группы (мечты и будущее)
      #(dream sleep night future hope goal plan)
      #(
       (what are your hopes for the future ?)
       (do you often think about your goals ?)
       (how do your dreams make you feel when you wake up ?)
       (tell me more about your * ?)
       )
      )
    )
  )
)


; список всех ключевых слов
(define keywords-list (hash-keys keywords-structure))


; 5я стратегия ответа - генерация реплик с помощью нейросети
(define (ai-answer api-key user-response dialog-history)
  (let ((body (send-ai-request api-key user-response dialog-history)))
    (if body
        (get-ai-response body) ; успешный запрос
        #f ; запрос завершился с ошибкой
    )
  )
)


; чеккер применимости 5й стратегии
; стратегия применима, если передан непустой ключ
(define (ai-applicable? api-key)
  (and (string? api-key)
       (not (string=? api-key ""))
  )
)