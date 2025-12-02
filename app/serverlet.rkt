#lang racket

(require 
         web-server/servlet-env
         web-server/http
         web-server/http/request-structs
         net/url
         json
         )
(require "pangram-function.rkt")
;; ------------------------------------------------------------
;; CORS headers for ALL responses
;; ------------------------------------------------------------
(define cors-headers
  (list
   (header #"Access-Control-Allow-Origin" #"*")
   (header #"Access-Control-Allow-Headers" #"Content-Type")
   (header #"Access-Control-Allow-Methods" #"GET, POST, OPTIONS")
   (header #"Access-Control-Allow-Credentials" #"true")))

;; ------------------------------------------------------------
;; Helper: extract query parameters into '((key . value))'
;; ------------------------------------------------------------

;; ------------------------------------------------------------
;; Main handler
;; ------------------------------------------------------------
(define (handle-request req)
  (define url (request-uri req))
  (define query (url-query url))
  (define prefix-pair (assoc 'prefix query))
  
      (cond 
       [(eq? prefix-pair #f)


        (define error-jsexpr
          (hash 'status "failure"
                'message "Did not see prefix in url query."))
        (response/output
          #:code 400
          #:headers cors-headers
          (lambda (out)
            (write-json error-jsexpr out)))]
            
        [else
          (define prefix (cdr prefix-pair))
          (define result (solve-pangram prefix))
          (define success-jsexpr
          (hash 'status "success"
                'message result))
        (response/output
          #:code 200
          #:headers cors-headers
          (lambda (out)
            (write-json success-jsexpr out)))])
       )

;; ------------------------------------------------------------
;; Start the server
;; IMPORTANT: servlet-regexp is REQUIRED to catch OPTIONS.
;; ------------------------------------------------------------
(serve/servlet
 handle-request
 #:port 8080
 #:servlet-regexp #rx".*"
 #:listen-ip #f
 #:launch-browser? #f
 )   ; <-- ensures all requests hit your handler

