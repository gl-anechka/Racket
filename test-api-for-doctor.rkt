#lang racket

(require net/http-client
         openssl
         json)

(define (ask-zveno api-key message)
  ; Формируем тело запроса
  (define data
    (hash 'model "openrouter/free"
          'messages
          (list
           (hash 'role "system"
                 'content
                 (string-append
                  "You are a conversational program inspired by ELIZA. "
                  "Respond with one short question in English. "
                  "Do not claim to be a real doctor."))
           (hash 'role "user"
                 'content message))
          'stream #f))

  ; Отправляем HTTPS-запрос
  (define-values (status headers response)
    (http-sendrecv
     "api.zveno.ai"
     "/v1/chat/completions"
     #:ssl? (ssl-secure-client-context)
     #:method "POST"
     #:headers
     (list
      (string-append "Authorization: Bearer " api-key)
      "Content-Type: application/json")
     #:data (jsexpr->bytes data)))

  ; Читаем ответ сервера
  (define body (port->string response))
  (close-input-port response)

  (displayln status)

  ; Извлекаем ответ нейросети
  (if (regexp-match? #rx#"^HTTP/[^ ]+ 200" status)
      (let* ((result (string->jsexpr body))
             (choice (car (hash-ref result 'choices)))
             (message (hash-ref choice 'message)))
        (hash-ref message 'content))
      (error 'ask-zveno "~a" body)))